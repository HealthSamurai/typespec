(ns typespec.lsp
  "Language Server Protocol over a single standard I/O connection."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.edits :as edits])
  (:import [java.io BufferedInputStream ByteArrayOutputStream EOFException InputStream OutputStream]
           [java.net URI]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Path Paths]))

(defn- read-header-line [^InputStream input]
  (let [line (ByteArrayOutputStream.)]
    (loop []
      (let [byte (.read input)]
        (case byte
          -1 (when (pos? (.size line)) (throw (EOFException. "incomplete LSP header")))
          10 (str/replace (.toString line StandardCharsets/US_ASCII) #"\r$" "")
          (do (.write line byte) (recur)))))))

(defn- read-frame [^InputStream input]
  (when-let [first-line (read-header-line input)]
    (let [headers (loop [line first-line headers {}]
                    (if (empty? line)
                      headers
                      (let [[name value] (str/split line #":" 2)]
                        (when-not value (throw (ex-info "invalid LSP header" {})))
                        (recur (or (read-header-line input) (throw (EOFException. "incomplete LSP header")))
                               (assoc headers (str/lower-case name) (str/trim value))))))
          length (some-> (get headers "content-length") parse-long)
          encoding (some->> (get headers "content-type")
                            (re-find #"(?i)\bcharset\s*=\s*\"?([^;\s\"]+)") second str/lower-case)]
      (when-not (and length (<= 0 length Integer/MAX_VALUE))
        (throw (ex-info "invalid LSP Content-Length" {})))
      (let [bytes (.readNBytes input (int length))]
        (when-not (= length (alength bytes))
          (throw (EOFException. "incomplete LSP message")))
        {:bytes bytes :encoding encoding}))))

(defn- write-frame! [^OutputStream output message]
  (let [body (.getBytes ^String (json/write-str message) StandardCharsets/UTF_8)
        header (.getBytes (str "Content-Length: " (alength body) "\r\n\r\n") StandardCharsets/US_ASCII)]
    (.write output header)
    (.write output body)
    (.flush output)))

(defn- response [id result]
  {:jsonrpc "2.0" :id id :result result})

(defn- error-response [id code message]
  {:jsonrpc "2.0" :id id :error {:code code :message message}})

(defn- decode-message [{:keys [bytes encoding]}]
  (when-not (or (nil? encoding) (#{"utf-8" "utf8"} encoding))
    (throw (ex-info "LSP messages require UTF-8" {})))
  (let [text (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap bytes)))]
    (json/read-str text :extra-data-fn json/on-extra-throw)))

(defn- file-path [uri]
  (when (string? uri)
    (try
      (let [parsed (URI/create uri)]
        (when (= "file" (.getScheme parsed))
          (.getCanonicalPath (.toFile (Paths/get parsed)))))
      (catch IllegalArgumentException e
        (throw (ex-info "invalid document URI" {::error-code -32602} e))))))

(defn- source-path ^Path [root file]
  (when (and (string? file) (not (str/starts-with? file "classpath:")))
    (let [path (io/file file)
          full (if (.isAbsolute path) path (io/file root file))]
      (.toPath (.getCanonicalFile full)))))

(defn- position [[line column]]
  (when (and (pos-int? line) (pos-int? column))
    {:line (dec line) :character (dec column)}))

(defn- document-range [{:keys [start end]}]
  (when-let [start (position start)]
    {:start start :end (or (position end) start)}))

(defn- location [root {:keys [file range]}]
  (when-let [path (source-path root file)]
    (when-let [range (document-range range)]
      {:uri (str (.toUri path)) :range range})))

(defn- diagnostic [root {:keys [range severity code message related]}]
  (when-let [range (document-range range)]
    (let [notes (into [] (keep (fn [note]
                                 (when-let [site (location root note)]
                                   {:location site :message (or (:message note) "")}))) related)]
      (cond-> {:range range :severity (get {"error" 1 "warning" 2 "info" 3 "hint" 4} severity 1)
               :source "typespec" :code code :message message}
        (seq notes) (assoc :relatedInformation notes)))))

(def ^:private capabilities
  {:positionEncoding "utf-16"
   :textDocumentSync {:openClose true :change 2}
   :hoverProvider true
   :definitionProvider true
   :diagnosticProvider {:interFileDependencies true :workspaceDiagnostics false}})

(defn- initialize-root [{:keys [root default-root]} params]
  (let [directory (or root
                      (some-> (get-in params ["workspaceFolders" 0 "uri"]) file-path)
                      (some-> (get params "rootUri") file-path)
                      (get params "rootPath")
                      default-root)
        file (io/file directory)]
    (when-not (.isDirectory file)
      (throw (ex-info "workspace root must be a directory" {::error-code -32602})))
    (.getCanonicalPath file)))

(defn- source-position [{:strs [line character]}]
  (when-not (and (nat-int? line) (nat-int? character)
                 (<= line Integer/MAX_VALUE) (<= character Integer/MAX_VALUE))
    (throw (ex-info "position requires a nonnegative line and character" {::error-code -32602})))
  [(inc line) (inc character)])

(defn- change-text [source {:strs [text range] :as change}]
  (when-not (string? text)
    (throw (ex-info "document change requires text" {::error-code -32602})))
  (if (contains? change "range")
    (edits/apply-text-change source {:range {:start (source-position (get range "start"))
                                            :end (source-position (get range "end"))}
                                     :text text})
    text))

(defn- open-document [state method params]
  (let [{:strs [uri version text]} (get params "textDocument")
        path (file-path uri)
        current (get-in state [:documents path])
        changes (get params "contentChanges")]
    (if (and path (re-find #"\.cljc?$" path) (integer? version)
             (or (nil? current) (> version (:version current))))
      (let [replacement (if (= method "textDocument/didOpen")
                          text
                          (when (and current (vector? changes) (seq changes))
                            (reduce change-text (:text current) changes)))]
        (if (string? replacement)
          (assoc-in state [:documents path]
                    {:version version :text replacement
                     :snapshot (delay (edits/source-snapshot (.getBytes ^String replacement StandardCharsets/UTF_8)))})
          state))
      state)))

(defn- notification [state method params]
  (if (= :ready (:phase state))
    (case method
      ("textDocument/didOpen" "textDocument/didChange") (open-document state method params)
      "textDocument/didClose" (update state :documents dissoc (file-path (get-in params ["textDocument" "uri"])))
      state)
    state))

(defn- document-result [{:keys [root documents]} {:keys [inspect diagnostics]} method params]
  (let [uri (get-in params ["textDocument" "uri"])
        _ (when-not (string? uri)
            (throw (ex-info "textDocument requires a URI" {::error-code -32602})))
        path (file-path uri)
        buffers (update-vals documents #(deref (:snapshot %)))]
    (case method
      "textDocument/diagnostic"
      (let [selected? (memoize #(= path (some-> (source-path root %) str)))]
        {:kind "full"
         :items (if path
                  (into [] (comp (filter #(selected? (:file %)))
                                 (keep (partial diagnostic root)))
                        (diagnostics root buffers))
                  [])})

      ("textDocument/hover" "textDocument/definition")
      (let [[line col] (source-position (get params "position"))]
        (when path
          (let [{:keys [type range definitions]} (inspect root buffers path line col)]
            (if (= method "textDocument/definition")
              (not-empty (into [] (keep (partial location root)) definitions))
              (when type
                (let [range (document-range range)]
                  (cond-> {:contents {:kind "plaintext" :value type}}
                    range (assoc :range range)))))))))))

(defn- message-result [state opts message]
  (let [{:strs [id jsonrpc method params]} message
        request? (and (map? message) (contains? message "id"))
        valid-id? (or (string? id) (integer? id))]
    (try
      (cond
        (or (not= "2.0" jsonrpc) (not (string? method)) (and request? (not valid-id?)))
        [state (error-response (when valid-id? id) -32600 "invalid request")]

        (and (= method "exit") (not request?))
        [state nil (if (= :shutdown (:phase state)) 0 1)]

        (not request?) [(notification state method params)]

        (= :shutdown (:phase state)) [state (error-response id -32600 "server is shut down")]

        (and (= :new (:phase state)) (not= "initialize" method))
        [state (error-response id -32002 "server has not initialized")]

        (and (some? params) (not (map? params)))
        [state (error-response id -32602 "params must be an object")]

        (= "initialize" method)
        (if (= :new (:phase state))
          [(assoc state :phase :ready :root (initialize-root opts params))
           (response id {:capabilities capabilities :serverInfo {:name "typespec"}})]
          [state (error-response id -32600 "server is already initialized")])

        (= "shutdown" method) [(assoc state :phase :shutdown) (response id nil)]

        (#{"textDocument/diagnostic" "textDocument/hover" "textDocument/definition"} method)
        [state (response id (document-result state opts method params))]

        :else [state (error-response id -32601 "method not found")])
      (catch Exception e
        [state (when request? (error-response id (get (ex-data e) ::error-code -32603)
                                              (or (ex-message e) "internal error")))]))))

(defn serve!
  "Handles LSP messages and returns the process exit status."
  [input output opts]
  (let [input (BufferedInputStream. input)]
    (loop [state {:phase :new :documents {}}]
      (if-let [frame (read-frame input)]
        (let [[next-state reply exit-status]
              (try (message-result state opts (decode-message frame))
                   (catch Exception e
                     [state (error-response nil -32700 (or (ex-message e) "invalid JSON"))]))]
          (when reply (write-frame! output reply))
          (if (some? exit-status) exit-status (recur next-state)))
        0))))
