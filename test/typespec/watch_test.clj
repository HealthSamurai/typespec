(ns typespec.watch-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [typespec.watch :as watch])
  (:import [java.nio.file Files Path StandardWatchEventKinds WatchEvent]
           [java.nio.file.attribute FileAttribute]))

(defn- event [event-kind event-path]
  (reify WatchEvent
    (kind [_] event-kind)
    (count [_] 1)
    (context [_] event-path)))

(deftest watch-selects-source-and-project-input-events
  (let [^Path root (Files/createTempDirectory "typespec-watch-events" (make-array FileAttribute 0))
        source (.resolve root "src")
        new-directory (.resolve source "new")
        removed-directory (.resolve source "removed")
        targets {:sources [source] :files #{(.resolve root "typespec.edn") (.resolve root "externs.edn")}}
        watched {removed-directory :watch-key}
        relevant? (fn [kind full-path]
                    (boolean (#'watch/changed-input? targets watched root (event kind (.relativize root full-path)))))
        modify StandardWatchEventKinds/ENTRY_MODIFY]
    (try
      (Files/createDirectories new-directory (make-array FileAttribute 0))
      (is (relevant? modify (.resolve source "one.clj")))
      (is (relevant? modify (.resolve source "two.cljc")))
      (is (relevant? modify (.resolve source "two.types.edn")))
      (is (relevant? modify (.resolve root "typespec.edn")))
      (is (relevant? modify (.resolve root "externs.edn")))
      (is (relevant? StandardWatchEventKinds/ENTRY_CREATE new-directory))
      (is (relevant? StandardWatchEventKinds/ENTRY_DELETE removed-directory))
      (is (not (relevant? modify (.resolve source "unrelated.edn"))))
      (is (not (relevant? modify (.resolve root ".typespec/check-cache.edn"))))
      (is (not (relevant? modify (.resolve root "outside.clj"))))
      (is (true? (#'watch/changed-input? targets watched root (event StandardWatchEventKinds/OVERFLOW nil))))
      (finally (doseq [file (reverse (file-seq (.toFile root)))] (io/delete-file file true))))))
