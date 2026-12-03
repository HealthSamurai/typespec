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

(defn source-snapshot [^bytes bytes]
  (let [text (String. bytes StandardCharsets/UTF_8)]
    {:text text :sha256 (sha256 bytes)
     ;; A decoded replacement character can also occur literally in valid UTF-8.
     :lossless? (or (neg? (.indexOf text (int \uFFFD)))
                    (Arrays/equals bytes (.getBytes text StandardCharsets/UTF_8)))}))

(defn read-source [file]
  (source-snapshot (Files/readAllBytes (.toPath (io/file file)))))

(defn- lines [^String text]
  (let [matcher (re-matcher #"\r\n|\n|\r" text)]
    (loop [start 0 out []]
      (if (.find matcher)
        (recur (.end matcher) (conj out [start (.start matcher)]))
        (conj out [start (.length text)])))))

(defn- offset [^String text positions [row col]]
  (when-let [[start end] (when (and (pos-int? row) (pos-int? col)) (get positions (dec row)))]
    (let [index (+ start (dec col))]
      (when (and (<= index end)
                 (not (and (< 0 index (.length text))
                           (Character/isHighSurrogate (.charAt text (dec index)))
                           (Character/isLowSurrogate (.charAt text index)))))
        index))))

(defn apply-edits [source edits]
  (let [positions (lines source)
        spans (sort-by first
                       (mapv (fn [{:keys [range text]}]
                               (let [start (offset source positions (:start range))
                                     end (offset source positions (:end range))]
                                 (when-not (and start end (<= start end) (string? text))
                                   (throw (ex-info "edit range is outside the source snapshot" {})))
                                 [start end text]))
                             edits))]
    (when (or (empty? spans)
              (some (fn [[[start end] [next-start]]]
                      (or (= start next-start) (> end next-start)))
                    (partition 2 1 spans)))
      (throw (ex-info "edit ranges overlap or are empty" {})))
    (reduce (fn [text [start end replacement]]
              (str (subs text 0 start) replacement (subs text end)))
            source (reverse spans))))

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
