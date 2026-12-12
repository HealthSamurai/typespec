(ns typespec.edits
  "Source snapshots and checked, single-file edit application."
  (:require [clojure.java.io :as io])
  (:import [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption OpenOption StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Arrays HexFormat]))

(defn- sha256 [^bytes bytes]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") bytes)))

(defn text-sha [^String text]
  (sha256 (.getBytes text StandardCharsets/UTF_8)))

(defn safe-fix [diagnostic]
  (let [[fix & others] (filter #(= "safe" (:risk %)) (:fixes diagnostic))]
    (when (and fix (empty? others)) fix)))

(defn source-snapshot
  ([^bytes bytes] (source-snapshot bytes (sha256 bytes)))
  ([^bytes bytes sha]
   (let [text (String. bytes StandardCharsets/UTF_8)]
     {:text text :sha256 sha
      ;; A decoded replacement character can also occur literally in valid UTF-8.
      :lossless? (or (neg? (.indexOf text (int \uFFFD)))
                     (Arrays/equals bytes (.getBytes text StandardCharsets/UTF_8)))})))

(defn read-source-bytes ^bytes [file]
  (Files/readAllBytes (.toPath (io/file file))))

(defn read-source [file]
  (source-snapshot (read-source-bytes file)))

(defn- lines [^String text limit]
  (let [matcher (re-matcher #"\r\n|\n|\r" text)]
    (loop [start 0 out []]
      (if (.find matcher)
        (let [out (conj out [start (.start matcher)])]
          (if (= limit (count out)) out (recur (.end matcher) out)))
        (conj out [start (.length text)])))))

(defn- offset [^String text positions [row col] clamp-column?]
  (when-let [[start end] (when (and (pos-int? row) (pos-int? col)) (get positions (dec row)))]
    (let [requested (+ start (dec col))
          index (if clamp-column? (min end requested) requested)]
      (when (and (<= index end)
                 (not (and (< 0 index (.length text))
                           (Character/isHighSurrogate (.charAt text (dec index)))
                           (Character/isLowSurrogate (.charAt text index)))))
        index))))

(defn source-offset
  "Return the UTF-16 offset at a one-based source position, or nil outside the document."
  [text row col]
  (offset text (lines text row) [row col] false))

(defn- edit-span [source positions {:keys [range text]} clamp-column?]
  (let [start (offset source positions (:start range) clamp-column?)
        end (offset source positions (:end range) clamp-column?)]
    (when-not (and start end (<= start end) (string? text))
      (throw (ex-info "edit range is outside the source snapshot" {})))
    [start end text]))

(defn- replace-span [source [start end replacement]]
  (str (subs source 0 start) replacement (subs source end)))

(defn apply-text-change
  "Apply one editor range using one-based UTF-16 positions. Columns past the end
  of a line denote the end of the line."
  [source {:keys [range] :as edit}]
  (let [limit (max (first (:start range)) (first (:end range)))]
    (replace-span source (edit-span source (lines source limit) edit true))))

(defn apply-edits [source edits]
  (let [positions (lines source nil)
        spans (sort-by first (mapv #(edit-span source positions % false) edits))]
    (when (or (empty? spans)
              (some (fn [[[start end] [next-start]]]
                      (or (= start next-start) (> end next-start)))
                    (partition 2 1 spans)))
      (throw (ex-info "edit ranges overlap or are empty" {})))
    (reduce replace-span source (reverse spans))))

(defn publish! [root file expected-sha ^String replacement]
  (let [root (.toPath (.getCanonicalFile (io/file root)))
        file (.getCanonicalFile (io/file file))
        path (.toPath file)]
    (when-not (.startsWith path root)
      (throw (ex-info "edit target is outside the project" {})))
    (let [temporary (Files/createTempFile (.getParent path) ".typespec-edit-" ".clj"
                                          (make-array FileAttribute 0))]
      (try
        (Files/writeString temporary replacement StandardCharsets/UTF_8 (make-array OpenOption 0))
        (try (Files/setPosixFilePermissions temporary (Files/getPosixFilePermissions path (make-array LinkOption 0)))
             (catch UnsupportedOperationException _ nil))
        (if (= expected-sha (:sha256 (read-source file)))
          (do (Files/move temporary path (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE
                                                                        StandardCopyOption/REPLACE_EXISTING]))
              :applied)
          :stale)
        (finally (Files/deleteIfExists temporary))))))
