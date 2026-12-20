(ns typespec.lsp
  "Language Server Protocol over a single standard I/O connection."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.cancellation :as cancellation]
            [typespec.edits :as edits])
  (:import [java.io BufferedInputStream ByteArrayOutputStream EOFException InputStream OutputStream]
           [java.net URI]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Path Paths]
           [java.util.concurrent ConcurrentHashMap LinkedBlockingQueue]
           [java.util.concurrent.atomic AtomicBoolean]))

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

(defn- request-id? [id]
  (or (string? id) (integer? id)))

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

(defn- diagnostic [root {:keys [quickfix? diagnostic-data?]}
                   {:keys [id file_sha range severity code message related] :as entry}]
  (when-let [range (document-range range)]
    (let [notes (into [] (keep (fn [note]
                                 (when-let [site (location root note)]
                                   {:location site :message (or (:message note) "")}))) related)
          fix (when (and quickfix? file_sha) (edits/safe-fix entry))
          data (cond-> (when diagnostic-data?
                         (select-keys entry [:reasons :missing-cases :type-path :binding-path]))
                 fix (assoc :id id :sha256 file_sha :title (:title fix)))]
      (cond-> {:range range :severity (get {"error" 1 "warning" 2 "info" 3 "hint" 4} severity 1)
               :source "typespec" :code code :message message}
        (seq notes) (assoc :relatedInformation notes)
        (seq data) (assoc :data data)))))

(def ^:private capabilities
  {:positionEncoding "utf-16"
   :textDocumentSync {:openClose true :change 2}
   :hoverProvider true
   :signatureHelpProvider {}
   :completionProvider {}
   :inlayHintProvider {}
   :definitionProvider true
   :selectionRangeProvider true
   :documentHighlightProvider true
   :referencesProvider true
   :documentSymbolProvider true
   :workspaceSymbolProvider true
   :diagnosticProvider {:interFileDependencies true :workspaceDiagnostics true}})

(defn- supports-quickfix? [params]
  (let [client (get params "capabilities")
        action (get-in client ["textDocument" "codeAction"])]
    (and (true? (get-in client ["workspace" "workspaceEdit" "documentChanges"]))
         (true? (get-in client ["textDocument" "diagnostic" "dataSupport"]))
         (map? (get action "codeActionLiteralSupport"))
         (true? (get action "dataSupport"))
         (boolean (some #{"edit"} (get-in action ["resolveSupport" "properties"]))))))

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
                    {:uri uri :version version :text replacement
                     :snapshot (delay (edits/source-snapshot (.getBytes ^String replacement StandardCharsets/UTF_8)))})
          state))
      state)))

(defn- notification [state method params]
  (if (= :ready (:phase state))
    (case method
      ("textDocument/didOpen" "textDocument/didChange") (open-document state method params)
      "textDocument/didClose" (let [path (file-path (get-in params ["textDocument" "uri"]))]
                                (-> state (update :documents dissoc path) (update :diagnostic-ids dissoc path)))
      "$/cancelRequest" (dissoc state :diagnostic-ids)
      state)
    state))

(defn- document-snapshots [documents]
  (update-vals documents #(deref (:snapshot %))))

(defn- quickfixes [uri {:keys [version snapshot]} context]
  (let [only (get context "only")
        sha (some-> snapshot deref :sha256)]
    (if (and sha (or (nil? only) (some #{"" "quickfix"} only)))
      (into []
            (comp (keep (fn [diagnostic]
                          (let [{:strs [id sha256 title]} (get diagnostic "data")]
                            (when (and (= "typespec" (get diagnostic "source"))
                                       (= sha sha256) (string? id) (string? title))
                              {:title title :kind "quickfix" :diagnostics [diagnostic]
                               :data {:uri uri :version version :id id :sha256 sha}}))))
                  (distinct))
            (get context "diagnostics"))
      [])))

(defn- resolve-quickfix [{:keys [root documents]} verify-fix action]
  (let [{:strs [uri version id sha256]} (get action "data")
        path (file-path uri)
        current (get documents path)]
    (if-let [fix (when (and current (= version (:version current)) (string? id)
                            (= sha256 (:sha256 @(:snapshot current))))
                   (verify-fix root (document-snapshots documents) path id sha256))]
      (assoc action "edit"
             {:documentChanges [{:textDocument {:uri uri :version version}
                                 :edits (mapv (fn [{:keys [range text]}]
                                                {:range (document-range range) :newText text})
                                              (:edits fix))}]})
      (throw (ex-info "document or fix no longer matches the diagnostic" {::error-code -32801})))))

(defn- full-diagnostic-report [items]
  ;; Include client-visible details such as quick-fix source hashes.
  {:kind "full" :resultId (if (empty? items) "empty" (edits/text-sha (json/write-str items))) :items items})

(defn- document-uri [params]
  (let [uri (get-in params ["textDocument" "uri"])]
    (when-not (string? uri)
      (throw (ex-info "textDocument requires a URI" {::error-code -32602})))
    uri))

(defn- diagnostic-reports [{:keys [root documents] :as state}
                           {:keys [diagnostics diagnostic-data] :or {diagnostic-data identity}}]
  (let [groups (delay
                 (let [resolve-path (memoize #(some-> (source-path root %) str))]
                   (group-by #(resolve-path (:file %)) (diagnostics root (document-snapshots documents)))))]
    {:groups groups
     :report-for (fn [path]
                   (full-diagnostic-report
                    (if path
                      (into [] (keep (fn [entry]
                                       (cancellation/checkpoint!)
                                       (diagnostic root state (diagnostic-data entry)))) (get @groups path))
                      [])))}))

(defn- retain-diagnostic-report [{:keys [resultId] :as report} previous]
  (if (= resultId previous) {:kind "unchanged" :resultId resultId} report))

(defn- document-diagnostics [{:keys [documents related-diagnostics? diagnostic-ids] :as state}
                             {:keys [prepared-diagnostics] :as opts} params]
  (let [path (file-path (document-uri params))
        related-docs (when (and path related-diagnostics?) (dissoc documents path))
        {:keys [report-for]}
        (or prepared-diagnostics
            (diagnostic-reports state
                                (cond-> opts
                                  (and path (empty? related-docs) (:diagnostics-for opts))
                                  (assoc :diagnostics (partial (:diagnostics-for opts) path)))))
        primary (report-for path)
        related-reports (into {} (map (fn [file] [file (report-for file)])) (keys related-docs))
        changed (into (sorted-map)
                      (keep (fn [[file {:keys [resultId] :as report}]]
                              (when (not= resultId (get diagnostic-ids file))
                                [(get-in related-docs [file :uri]) report])))
                      related-reports)
        ;; Some clients only apply related documents from a full primary report.
        result (if (seq changed)
                 (assoc primary :relatedDocuments changed)
                 (retain-diagnostic-report primary (get params "previousResultId")))
        state (if (and related-diagnostics? path)
                (assoc state :diagnostic-ids
                       (cond-> (update-vals related-reports :resultId)
                         (contains? documents path) (assoc path (:resultId primary))))
                state)]
    [state result]))

(defn- previous-workspace-reports [params]
  (let [ids (get params "previousResultIds" [])]
    (when-not (vector? ids)
      (throw (ex-info "previousResultIds must be an array" {::error-code -32602})))
    (into {}
          (keep (fn [{:strs [uri value]}]
                  (when-not (and (string? uri) (string? value))
                    (throw (ex-info "previousResultIds entries require a URI and value" {::error-code -32602})))
                  (when-let [path (file-path uri)] [path {:uri uri :id value}])))
          ids)))

(defn- workspace-diagnostics [{:keys [documents] :as state} {:keys [prepared-diagnostics] :as opts} params]
  (let [previous (previous-workspace-reports params)
        {:keys [groups report-for]} (or prepared-diagnostics (diagnostic-reports state opts))
        paths (into (sorted-set) (remove nil?) (concat (keys @groups) (keys documents) (keys previous)))]
    {:items (mapv (fn [file]
                    (cancellation/checkpoint!)
                    (let [document (get documents file)
                          {:keys [uri id]} (get previous file)]
                      (assoc (retain-diagnostic-report (report-for file) id)
                             :uri (or (:uri document) uri (str (.toUri (.toPath (io/file file)))))
                             :version (:version document))))
                  paths)}))

(def ^:private symbol-kinds
  {:namespace 3 :class 5 :method 6 :field 8 :interface 11 :function 12 :variable 13 :constant 14})

(defn- document-symbol [{:keys [name kind range selection-range children]}]
  (cond-> {:name name :kind (symbol-kinds kind) :range (document-range range)
           :selectionRange (document-range selection-range)}
    (seq children) (assoc :children (mapv document-symbol children))))

(defn- symbol-location [uri container {:keys [name kind selection-range]}]
  (cond-> {:name name :kind (symbol-kinds kind) :location {:uri uri :range (document-range selection-range)}}
    container (assoc :containerName container)))

(defn- symbol-information [uri container {:keys [name children] :as entry}]
  (cons (symbol-location uri container entry)
        (mapcat #(symbol-information uri name %) children)))

(defn- workspace-result [{:keys [root documents]} workspace-symbols params]
  (let [query (get params "query")
        uri-for (memoize #(str (.toUri (source-path root %))))]
    (when-not (string? query)
      (throw (ex-info "workspace/symbol requires a string query" {::error-code -32602})))
    (mapv (fn [{:keys [file container] :as entry}]
            (symbol-location (uri-for file) container entry))
          (workspace-symbols root (document-snapshots documents) query))))

(defn- refinement-line [file {source :file :keys [predicate proof branch range path]}]
  (str (if (= :trusted proof) "Trusted narrowing by " "Narrowed by ") predicate
       (case branch :truthy " on the truthy branch" :falsey " on the falsy branch" "")
       (when (seq path) (str " for " (pr-str path)))
       (when-let [line (first (:start range))]
         (if (= file source) (str " at line " line) (str " at " source ":" line)))))

(defn- hover-result [{partial? :partial :keys [file type range callable refinements]}]
  (when (or type callable)
    (let [range (document-range (or (:range callable) range))
          summary (if callable
                    (str (:name callable) " " (:type callable)
                         (when (and type (not= type (:type callable)))
                           (str "\n\nExpression type  " type)))
                    type)
          content (cond-> summary
                    (seq refinements) (str "\n\n" (str/join "\n" (distinct (map (partial refinement-line file) refinements))))
                    partial? (str "\n\nPartial project analysis"))]
      (cond-> {:contents {:kind "plaintext" :value content}}
        range (assoc :range range)))))

(defn- document-result [{:keys [root documents hierarchical-symbols? hover-refinements? label-offsets?]}
                        {:keys [inspect hover symbols references highlights selections signature-help completion inlay-hints]} method params]
  (let [uri (document-uri params)
        path (file-path uri)]
    (case method
      "textDocument/codeAction" (quickfixes uri (get documents path) (get params "context"))

      "textDocument/inlayHint"
      (let [start (source-position (get-in params ["range" "start"]))
            end (source-position (get-in params ["range" "end"]))]
        (when (pos? (compare start end))
          (throw (ex-info "range ends before it starts" {::error-code -32602})))
        (if (and inlay-hints (contains? documents path) (not= start end))
          (into [] (keep (fn [{:keys [at type]}]
                           (when (and (not (neg? (compare at start))) (neg? (compare at end)))
                             {:position (position at) :kind 1 :label (str ": " type)})))
                (inlay-hints root (document-snapshots documents) path))
          []))

      "textDocument/completion"
      (let [[line col] (source-position (get params "position"))]
        (when (and completion (contains? documents path))
          (completion root (document-snapshots documents) path line col)))

      "textDocument/signatureHelp"
      (let [[line col] (source-position (get params "position"))]
        (when (and signature-help (contains? documents path))
          (signature-help root (document-snapshots documents) path line col label-offsets?)))

      "textDocument/selectionRange"
      (let [positions (get params "positions")]
        (when-not (vector? positions)
          (throw (ex-info "positions must be an array" {::error-code -32602})))
        (when-let [paths (when (and selections path)
                           (selections path (some-> documents (get path) :snapshot deref)
                                       (mapv source-position positions)))]
          (mapv (fn [ranges]
                  (reduce (fn [parent range]
                            (cond-> {:range (document-range range)} parent (assoc :parent parent)))
                          nil ranges))
                paths)))

      "textDocument/documentSymbol"
      (let [entries (when path (symbols path (some-> documents (get path) :snapshot deref)))]
        (if hierarchical-symbols?
          (mapv document-symbol entries)
          (into [] (mapcat #(symbol-information uri nil %)) entries)))

      "textDocument/documentHighlight"
      (let [[line col] (source-position (get params "position"))]
        (when (and path highlights)
          (not-empty (mapv (fn [range] {:range (document-range range)})
                           (highlights root (document-snapshots documents) path line col)))))

      "textDocument/references"
      (let [[line col] (source-position (get params "position"))]
        (when path
          (let [include-declaration? (true? (get-in params ["context" "includeDeclaration"]))]
            (not-empty (into [] (keep (partial location root))
                             (references root (document-snapshots documents) path line col include-declaration?))))))

      ("textDocument/hover" "textDocument/definition")
      (let [[line col] (source-position (get params "position"))
            hover? (= method "textDocument/hover")]
        (when path
          (let [buffers (document-snapshots documents)
                report (if (and hover? hover (not hover-refinements?) (contains? documents path))
                         (hover root buffers path line col)
                         (inspect root buffers path line col (and hover? hover-refinements?)))]
            (if hover?
              (hover-result report)
              (not-empty (into [] (keep (partial location root)) (:definitions report))))))))))

(def ^:private document-methods
  #{"textDocument/hover" "textDocument/definition" "textDocument/references" "textDocument/documentHighlight"
    "textDocument/selectionRange" "textDocument/documentSymbol" "textDocument/signatureHelp" "textDocument/completion" "textDocument/inlayHint"})

(defn- message-result [state opts message]
  (let [{:strs [id jsonrpc method params]} message
        request? (and (map? message) (contains? message "id"))
        valid-id? (request-id? id)]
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
          (let [client (get-in params ["capabilities" "textDocument"])
                quickfix? (supports-quickfix? params)
                related? (true? (get-in client ["diagnostic" "relatedDocumentSupport"]))
                hover-refinements? (true? (get-in params ["initializationOptions" "hoverRefinements"]))
                hierarchical? (true? (get-in client ["documentSymbol" "hierarchicalDocumentSymbolSupport"]))]
            [(assoc state :phase :ready :root (initialize-root opts params)
                          :diagnostic-data? (true? (get-in client ["diagnostic" "dataSupport"]))
                          :quickfix? quickfix? :related-diagnostics? related? :hierarchical-symbols? hierarchical?
                          :hover-refinements? hover-refinements?
                          :label-offsets? (true? (get-in client ["signatureHelp" "signatureInformation"
                                                                 "parameterInformation" "labelOffsetSupport"])))
             (response id {:capabilities (cond-> capabilities
                                           quickfix? (assoc :codeActionProvider {:codeActionKinds ["quickfix"]
                                                                                :resolveProvider true}))
                           :serverInfo {:name "typespec"}})])
          [state (error-response id -32600 "server is already initialized")])

        (= "shutdown" method) [(assoc state :phase :shutdown) (response id nil)]

        (= "textDocument/diagnostic" method)
        (let [[next-state report] (document-diagnostics state opts params)]
          [next-state (response id report)])

        (= "workspace/diagnostic" method)
        [state (response id (workspace-diagnostics state opts params))]

        (= "workspace/symbol" method)
        [state (response id (workspace-result state (:workspace-symbols opts) params))]

        (or (document-methods method)
            (and (:quickfix? state) (= "textDocument/codeAction" method)))
        [state (response id (document-result state opts method params))]

        (and (:quickfix? state) (= "codeAction/resolve" method))
        [state (response id (resolve-quickfix state (:verify-fix opts) params))]

        :else [state (error-response id -32601 "method not found")])
      (catch Exception e
        [state (when request?
                 (let [data (ex-data e)
                       code (if (::cancellation/canceled data) -32800 (get data ::error-code -32603))]
                   (error-response id code (or (ex-message e) "internal error"))))]))))

(def ^:private cancellable-methods
  (into document-methods ["textDocument/diagnostic" "workspace/diagnostic" "workspace/symbol"
                          "textDocument/codeAction" "codeAction/resolve"]))

(defn- track-request [^ConcurrentHashMap outstanding {:keys [message] :as item}]
  (let [{:strs [jsonrpc id method params]} message]
    (cond
      (not= "2.0" jsonrpc) item
      (and (cancellable-methods method) (request-id? id))
      (let [canceled (AtomicBoolean.)]
        (.put outstanding id canceled)
        (assoc item :canceled canceled))
      (and (= "$/cancelRequest" method) (not (contains? message "id")))
      (let [target (get params "id")]
        (when (request-id? target)
          (when-let [^AtomicBoolean canceled (.get outstanding target)]
            (.set canceled true)))
        item)
      :else item)))

(defn- read-messages! [input ^LinkedBlockingQueue pending outstanding]
  (try
    (loop []
      (if-let [frame (read-frame input)]
        (let [{:keys [message] :as item}
              (try {:message (decode-message frame)}
                   (catch Exception e
                     {:reply (error-response nil -32700 (or (ex-message e) "invalid JSON"))}))]
          (.put pending (track-request outstanding item))
          (when-not (and (= "2.0" (get message "jsonrpc")) (= "exit" (get message "method"))
                         (not (contains? message "id")))
            (recur)))
        (.put pending {:closed? true})))
    (catch InterruptedException _ (.interrupt (Thread/currentThread)))
    (catch Throwable failure (.put pending {:failure failure}))))

(defn- diagnostic-request? [{:keys [message]}]
  (let [{:strs [jsonrpc method id params]} message]
    (and (= "2.0" jsonrpc) (#{"textDocument/diagnostic" "workspace/diagnostic"} method)
         (request-id? id) (map? params))))

(def ^:private pending-limit 16)

(defn- diagnostic-batch [state first-item ^LinkedBlockingQueue pending]
  (if (and (= :ready (:phase state)) (diagnostic-request? first-item))
    (loop [batch [first-item]]
      (if (and (< (count batch) pending-limit) (diagnostic-request? (.peek pending)))
        (recur (conj batch (.poll pending)))
        batch))
    [first-item]))

(defn- process-item [state opts ^ConcurrentHashMap outstanding {:keys [message reply canceled]}]
  (if reply
    [state reply]
    (let [id (get message "id")
          ^AtomicBoolean active-cancel (when (= :ready (:phase state)) canceled)
          result (when-not (and active-cancel (.get active-cancel)) (message-result state opts message))]
      (when canceled (.remove outstanding id canceled))
      (if (and active-cancel (.get active-cancel))
        [state (error-response id -32800 "request canceled")]
        result))))

(defn- respond-batch! [state opts batch output outstanding]
  (let [tokens (when (= :ready (:phase state)) (into [] (keep :canceled) batch))
        canceled? (when (seq tokens) #(every? (fn [^AtomicBoolean token] (.get token)) tokens))
        opts (if (next batch)
               ;; Adjacent pulls observe one project snapshot. Notifications
               ;; and other requests are processed between batches.
               (assoc opts :prepared-diagnostics (update (diagnostic-reports state opts) :report-for memoize))
               opts)]
    ;; A shared diagnostic check continues as long as one pull needs its result.
    (binding [cancellation/*requested?* canceled?]
      (reduce (fn [[state] item]
                (let [[next-state response exit-status] (process-item state opts outstanding item)]
                  (when response (write-frame! output response))
                  (if (some? exit-status) (reduced [next-state exit-status]) [next-state])))
              [state] batch))))

(defn serve!
  "Handles LSP messages and returns the process exit status."
  [input output opts]
  (let [input (BufferedInputStream. input)
        pending (LinkedBlockingQueue. pending-limit)
        outstanding (ConcurrentHashMap.)
        reader (doto (Thread. ^Runnable #(read-messages! input pending outstanding) "typespec-lsp-input")
                 (.setDaemon true)
                 (.start))]
    (try
      (loop [state {:phase :new :documents {}}]
        (let [{:keys [closed? failure] :as item} (.take pending)]
          (cond
            failure (throw failure)
            closed? 0
            :else (let [[next-state exit-status] (respond-batch! state opts (diagnostic-batch state item pending)
                                                                output outstanding)]
                    (if (some? exit-status) exit-status (recur next-state))))))
      (finally (.interrupt reader)))))
