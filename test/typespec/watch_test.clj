(ns typespec.watch-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.watch :as watch])
  (:import [java.nio.file Files LinkOption Path StandardWatchEventKinds WatchEvent]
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

(deftest source-discovery-skips-only-the-cyclic-directory
  (let [attrs (make-array FileAttribute 0)
        root (Files/createTempDirectory "typespec-source-links" attrs)
        source (.resolve root "src")
        nested (.resolve source "nested")
        external (.resolve root "external")
        back (.resolve nested "back")
        linked (.resolve source "linked")]
    (try
      (when (.supportsFileAttributeView (Files/getFileStore root) "posix")
        (Files/createDirectories nested attrs)
        (Files/createDirectory external attrs)
        (Files/createSymbolicLink back source attrs)
        (Files/createSymbolicLink linked external attrs)
        (spit (.toFile (.resolve nested "entry.clj")) "(ns nested.entry)")
        (spit (.toFile (.resolve external "other.cljc")) "(ns other)")
        (is (= (mapv str [(.resolve linked "other.cljc") (.resolve nested "entry.clj")])
               (main/source-files [(.toFile source)])))
        (is (= #{source nested linked} (set (#'watch/source-directories source)))))
      (finally
        (Files/deleteIfExists back)
        (Files/deleteIfExists linked)
        (doseq [file (reverse (file-seq (.toFile root)))] (io/delete-file file true))))))

(deftest watch-retains-only-current-parsed-sources
  (let [root (.toFile (Files/createTempDirectory "typespec-watch-parses" (make-array FileAttribute 0)))
        a (io/file root "src/a.clj")
        b (io/file root "src/b.clj")
        parsed (atom [])
        retained (atom {})
        parse-source parse/parse-string
        run (fn [opts]
              (reset! parsed [])
              (main/run-check root nil (assoc opts ::check/diagnostics-only true ::main/parsed-sources retained)))]
    (try
      (io/make-parents a)
      (spit a "(ns a)\n(inc 10)")
      (spit b "(ns b)\n(inc 10)")
      (with-redefs [parse/parse-string (fn [file text]
                                       (swap! parsed conj file)
                                       (parse-source file text))]
        (is (empty? (:diagnostics (run {}))))
        (is (= [(str a) (str b)] @parsed))
        (let [timestamp (Files/getLastModifiedTime (.toPath a) (make-array LinkOption 0))]
          (spit a "(ns a)\n(inc :x)")
          (Files/setLastModifiedTime (.toPath a) timestamp))
        (is (= ["TSP2345"] (mapv :code (:diagnostics (run {})))))
        (is (= [(str a)] @parsed))
        (is (= {:checked 2 :reused 0} (:incremental (run {:incremental true}))))
        (is (= {:checked 0 :reused 2} (:incremental (run {:incremental true}))))
        (is (empty? @parsed))
        (spit a "(ns a)\n(inc")
        (is (= ["TSP9005"] (mapv :code (:diagnostics (run {})))))
        (is (= [(str a)] @parsed))
        (is (= #{(str b)} (set (keys @retained))))
        (spit a "(ns a)\n(inc 10)")
        (io/delete-file b)
        (let [result (run {})]
          (is (empty? (:diagnostics result)))
          (is (= 1 (:files result))))
        (is (= [(str a)] @parsed))
        (is (= #{(str a)} (set (keys @retained)))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))
