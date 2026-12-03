(ns typespec.watch
  "Watch project inputs and run a check after a batch of file changes."
  (:require [clojure.java.io :as io])
  (:import [java.io File IOException UncheckedIOException]
           [java.nio.file FileSystems FileVisitOption Files LinkOption NoSuchFileException Path
            StandardWatchEventKinds WatchEvent WatchKey WatchService]
           [java.util.concurrent TimeUnit]))

(def ^:private default-link-options (make-array LinkOption 0))
(def ^:private follow-links (into-array FileVisitOption [FileVisitOption/FOLLOW_LINKS]))
(def ^:private watch-kinds (into-array java.nio.file.WatchEvent$Kind
                                     [StandardWatchEventKinds/ENTRY_CREATE
                                      StandardWatchEventKinds/ENTRY_MODIFY
                                      StandardWatchEventKinds/ENTRY_DELETE]))
(def ^:private settle-nanos (* 75 1000000))

(defn- watch-paths [files]
  (into #{}
        (mapcat (fn [file]
                  (let [^File file (io/file file)
                        path (.normalize (.toAbsolutePath (.toPath file)))]
                    (try [path (.toPath (.getCanonicalFile file))]
                         (catch IOException _ [path])))))
        files))

(defn- directory? [^Path path]
  (Files/isDirectory path default-link-options))

(defn- containing-directory [^Path path]
  (loop [candidate (.getParent path)]
    (when candidate
      (if (directory? candidate) candidate (recur (.getParent candidate))))))

(defn- source-directories [^Path path]
  (if (directory? path)
    (try
      (with-open [walk (Files/walk path follow-links)]
        (into [] (filter directory?) (iterator-seq (.iterator walk))))
      ;; A directory can disappear between discovery and registration.
      (catch NoSuchFileException _ [(containing-directory path)])
      (catch UncheckedIOException e
        (if (instance? NoSuchFileException (.getCause e))
          [(containing-directory path)]
          (throw e))))
    [(containing-directory path)]))

(defn- refresh-watches! [^WatchService watcher previous {:keys [sources files]}]
  (let [directories (into #{} (remove nil?)
                          (concat (mapcat source-directories sources) (map containing-directory files)))]
    (doseq [[directory ^WatchKey key] previous :when (not (contains? directories directory))]
      (.cancel key))
    (into {} (keep (fn [^Path directory]
                     (let [^WatchKey old (get previous directory)]
                       (try
                         [directory (if (and old (.isValid old)) old (.register directory watcher watch-kinds))]
                         (catch NoSuchFileException _ nil)))))
          directories)))

(defn- changed-input? [{:keys [sources files]} watched ^Path directory ^WatchEvent event]
  (let [kind (.kind event)]
    (if (= StandardWatchEventKinds/OVERFLOW kind)
      true
      (let [path (.normalize (.resolve directory ^Path (.context event)))]
        (or (some (fn [^Path input] (.startsWith input path)) files)
            (some (fn [^Path source] (.startsWith source path)) sources)
            (and (some (fn [^Path source] (.startsWith path source)) sources)
                 (or (re-find #"\.(cljc?|types\.edn)$" (str (.getFileName path)))
                     (and (= StandardWatchEventKinds/ENTRY_CREATE kind) (directory? path))
                     (and (= StandardWatchEventKinds/ENTRY_DELETE kind) (contains? watched path)))))))))

(defn- settle! [^WatchService watcher]
  (let [deadline (+ (System/nanoTime) settle-nanos)]
    (loop []
      (let [remaining (- deadline (System/nanoTime))]
        (when (pos? remaining)
          (when-let [^WatchKey key (.poll watcher remaining TimeUnit/NANOSECONDS)]
            (.pollEvents key)
            (.reset key)
            (recur)))))))

(defn- wait-for-change! [^WatchService watcher targets watched]
  (loop []
    (let [^WatchKey key (.take watcher)
          directory (.watchable key)
          changed? (some #(changed-input? targets watched directory %) (.pollEvents key))
          valid? (.reset key)]
      (if (or changed? (not valid?))
        (settle! watcher)
        (recur)))))

(defn watch!
  "Calls check! initially and after relevant changes. Targets are refreshed before each check."
  [target-inputs check!]
  (with-open [watcher (.newWatchService (FileSystems/getDefault))]
    (loop [watched {}]
      (let [{:keys [sources files]} (target-inputs)
            targets {:sources (watch-paths sources) :files (watch-paths files)}
            watched (refresh-watches! watcher watched targets)]
        (check!)
        (wait-for-change! watcher targets watched)
        (recur watched)))))
