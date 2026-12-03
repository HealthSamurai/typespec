(ns typespec.watch
  "Watch project inputs and run a check after a batch of file changes."
  (:require [clojure.java.io :as io]
            [typespec.source-tree :as source-tree])
  (:import [java.io File IOException]
           [java.nio.file FileSystems Files LinkOption NoSuchFileException NotDirectoryException
            Path StandardWatchEventKinds WatchEvent WatchKey WatchService]
           [java.nio.file.attribute BasicFileAttributes]
           [java.util.concurrent TimeUnit]))

(def ^:private default-link-options (make-array LinkOption 0))
(def ^:private watch-kinds (into-array java.nio.file.WatchEvent$Kind
                                     [StandardWatchEventKinds/ENTRY_CREATE
                                      StandardWatchEventKinds/ENTRY_MODIFY
                                      StandardWatchEventKinds/ENTRY_DELETE]))
(def ^:private settle-nanos (* 75 1000000))
(def ^:private active-poll-nanos (* 125 1000000))
(def ^:private idle-poll-nanos (* 500 1000000))
(def ^:private active-poll-window-nanos (* 2 1000000000))
(def ^:private maximum-poll-nanos (* 2 1000000000))

(defn- absolute-path [file]
  (.normalize (.toAbsolutePath (.toPath (io/file file)))))

(defn- watch-paths [files]
  (into #{}
        (mapcat (fn [file]
                  (let [^File file (io/file file)
                        path (absolute-path file)]
                    (try [path (.toPath (.getCanonicalFile file))]
                         (catch IOException _ [path])))))
        files))

(defn- directory? [^Path path]
  (Files/isDirectory path default-link-options))

(defn- source-input? [^Path path]
  (re-find #"\.(cljc?|types\.edn)$" (str (.getFileName path))))

(defn- containing-directory [^Path path]
  (loop [candidate (.getParent path)]
    (when candidate
      (if (directory? candidate) candidate (recur (.getParent candidate))))))

(defn- source-directories [^Path path]
  (let [directories (source-tree/reduce-paths path (fn [dirs entry directory?]
                                                     (cond-> dirs directory? (conj entry))) [])]
    (or (seq directories) [(containing-directory path)])))

(defn- directory-aliases [directories]
  (reduce (fn [aliases ^Path path]
            (try
              (update aliases (.toRealPath path default-link-options) (fnil conj []) path)
              (catch NoSuchFileException _ aliases)
              (catch NotDirectoryException _ aliases)))
          {} directories))

(defn- register-directory [^WatchService watcher ^Path directory {:keys [file-key ^WatchKey key]}]
  (try
    (let [^BasicFileAttributes attrs (Files/readAttributes directory BasicFileAttributes default-link-options)
          current-id (.fileKey attrs)]
      {:file-key current-id
       :key (if (and (some? current-id) (= file-key current-id) key (.isValid key))
              key
              (.register directory watcher watch-kinds))})
    (catch NoSuchFileException _ nil)
    (catch NotDirectoryException _ nil)))

(defn- refresh-watches! [watcher previous {:keys [sources files]}]
  (let [directories (into #{} (remove nil?)
                          (concat (mapcat source-directories sources)
                                  (map containing-directory (concat sources files))))
        ;; Register real directories, then route events through every logical path
        ;; under which the directory was discovered.
        aliases (directory-aliases directories)
        registrations (into {} (keep (fn [directory]
                                       (when-let [entry (register-directory watcher directory
                                                                            (get-in previous [:registrations directory]))]
                                         [directory entry])))
                            (keys aliases))
        aliases-by-key (reduce-kv (fn [by-key directory {:keys [key]}]
                                   (update by-key key (fnil into []) (get aliases directory)))
                                 {} registrations)]
    (doseq [^WatchKey key (remove aliases-by-key (keys (:aliases-by-key previous)))]
      (.cancel key))
    {:registrations registrations :aliases-by-key aliases-by-key :paths directories}))

(defn- changed-input? [{:keys [sources files]} watched ^Path directory ^WatchEvent event]
  (let [kind (.kind event)]
    (if (= StandardWatchEventKinds/OVERFLOW kind)
      true
      (let [path (.normalize (.resolve directory ^Path (.context event)))]
        (or (some (fn [^Path input] (.startsWith input path)) files)
            (some (fn [^Path source] (.startsWith source path)) sources)
            (and (some (fn [^Path source] (.startsWith path source)) sources)
                 (or (source-input? path)
                     (contains? watched path)
                     (and (= StandardWatchEventKinds/ENTRY_CREATE kind) (directory? path)))))))))

(defn- settle! [^WatchService watcher]
  (let [deadline (+ (System/nanoTime) settle-nanos)]
    (loop []
      (let [remaining (- deadline (System/nanoTime))]
        (when (pos? remaining)
          (when-let [^WatchKey key (.poll watcher remaining TimeUnit/NANOSECONDS)]
            (.pollEvents key)
            (.reset key)
            (recur)))))))

(defn- wait-for-change! [^WatchService watcher targets {:keys [aliases-by-key paths]}]
  (loop []
    (let [^WatchKey key (.take watcher)
          aliases (get aliases-by-key key)
          changed? (some (fn [event] (some #(changed-input? targets paths % event) aliases)) (.pollEvents key))
          valid? (.reset key)]
      (if (and aliases (or changed? (not valid?)))
        (settle! watcher)
        (recur)))))

(defn- polling-paths [{:keys [sources files]}]
  (let [sources (map absolute-path sources)]
    (reduce (fn [paths source]
              (source-tree/reduce-paths source
                                        (fn [paths path directory?]
                                          (cond directory? (update paths :directories conj path)
                                                (source-input? path) (update paths :files conj path)
                                                :else paths))
                                        paths))
            {:directories (set sources) :files (into #{} (map absolute-path) files)}
            sources)))

(defn- path-stamp [unix? ^Path path]
  (try
    (if unix?
      (Files/readAttributes path "unix:fileKey,lastModifiedTime,size,ctime" default-link-options)
      (let [^BasicFileAttributes attrs (Files/readAttributes path BasicFileAttributes default-link-options)]
        [(.fileKey attrs) (.lastModifiedTime attrs) (.size attrs)]))
    (catch IOException _ nil)))

(defn- polling-snapshot [inputs stamp]
  (update-vals (polling-paths inputs) #(into {} (map (fn [path] [path (stamp path)])) %)))

(defn- stamps-changed? [stamps stamp]
  (some (fn [[^Path path before]]
          (if before
            (not= before (stamp path))
            (and (Files/exists path default-link-options) (some? (stamp path)))))
        stamps))

(defn- wait-for-poll-change! [inputs initial stamp]
  (let [last-check (System/nanoTime)]
    (loop [snapshot initial delay active-poll-nanos]
      (.sleep TimeUnit/NANOSECONDS delay)
      (let [started (System/nanoTime)
            changed? (stamps-changed? (:files snapshot) stamp)
            ;; Directory changes can introduce new sources. Refresh the index to
            ;; check whether a tracked file changed, ignoring unrelated entries.
            next (if (and (not changed?) (stamps-changed? (:directories snapshot) stamp))
                   (polling-snapshot inputs stamp)
                   snapshot)]
        (if (or changed? (not= (:files snapshot) (:files next)))
          (.sleep TimeUnit/NANOSECONDS settle-nanos)
          (let [now (System/nanoTime)
                active? (< (- now last-check) active-poll-window-nanos)
                floor (if active? active-poll-nanos idle-poll-nanos)
                scan-delay (* (if active? 8 16) (- now started))]
            (recur next (min maximum-poll-nanos (max floor scan-delay)))))))))

(defn- watch-polling! [filesystem target-inputs check!]
  (let [stamp (partial path-stamp (contains? (.supportedFileAttributeViews ^java.nio.file.FileSystem filesystem) "unix"))]
    (loop []
      (let [inputs (target-inputs)
            snapshot (polling-snapshot inputs stamp)]
        (check!)
        (wait-for-poll-change! inputs snapshot stamp)
        (recur)))))

(defn- watch-native! [watcher target-inputs check!]
  (loop [watched nil]
    (let [{:keys [sources files]} (target-inputs)
          targets {:sources (watch-paths sources) :files (watch-paths files)}
          watched (refresh-watches! watcher watched targets)]
      (check!)
      (wait-for-change! watcher targets watched)
      (recur watched))))

(defn watch!
  "Calls check! initially and after relevant changes. Targets are refreshed before each check."
  [target-inputs check!]
  (let [filesystem (FileSystems/getDefault)]
    (with-open [watcher (.newWatchService filesystem)]
      (if (= "PollingWatchService" (.getSimpleName (class watcher)))
        (watch-polling! filesystem target-inputs check!)
        (watch-native! watcher target-inputs check!)))))
