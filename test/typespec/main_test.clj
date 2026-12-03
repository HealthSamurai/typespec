(ns typespec.main-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [typespec.edits :as edits]
            [typespec.main :as main])
  (:import [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest cli-rejects-invalid-option-input
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option --strcit"
                        (#'main/parse-args ["check" "--strcit"])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--root requires a value"
                        (#'main/parse-args ["check" "--root"])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--sha256 requires a value"
                        (#'main/parse-args ["fix" "diagnostic-id" "--sha256" "--json"]))))

(deftest cli-accepts-options-and-literal-paths
  (is (= [{:root "project" :json true} ["check" "src" "--literal" "--json"]]
         (#'main/parse-args ["--root" "project" "check" "src" "--json" "--" "--literal" "--json"])))
  (is (= [{:help true} ["watch"]] (#'main/parse-args ["watch" "-h"]))))

(deftest source-paths-resolve-consistently-across-commands
  (let [root (.toFile (Files/createTempDirectory "typespec-cli-paths" (make-array FileAttribute 0)))
        file (io/file root "src/entry.clj")
        relative ["src/entry.clj"]
        absolute [(str file)]]
    (try
      (io/make-parents file)
      (spit file "(ns entry)\n(inc :x)\n")
      (let [explicit (main/run-check root absolute {})
            overlap (main/run-check root ["src" (str file)] {})]
        (is (= [["src/entry.clj" "TSP2345"]] (mapv (juxt :file :code) (:diagnostics explicit))))
        (is (= (:diagnostics explicit) (:diagnostics overlap)))
        (is (= 1 (:files overlap))))
      (is (= (main/run-baseline root relative {}) (main/run-baseline root absolute {})))
      (is (= [file] (:sources (#'main/watched-inputs root absolute {}))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"source path does not exist: missing"
                            (#'main/validate-check-paths! root ["missing"])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"project root is not a directory"
                            (#'main/validate-check-paths! file [])))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest type-at-can-check-an-unsaved-source-snapshot
  (let [root (.toFile (Files/createTempDirectory "typespec-source-buffer" (make-array FileAttribute 0)))
        api (io/file root "src/api.clj")
        existing (io/file root "src/entry.clj")
        saved "(ns sample)\n(inc 1)\n"
        buffer "(ns sample (:require [overlay.api :as api]))\n(api/title)\n"
        snapshot (edits/source-snapshot (.getBytes buffer StandardCharsets/UTF_8))
        overlay (fn [file] (main/run-check root nil {::main/source-buffer {:file file :snapshot snapshot}}))]
    (try
      (io/make-parents api)
      (spit api "(ns overlay.api)\n(defn title {:t/sig '[:-> string?]} [] \"é\")")
      (spit existing saved)
      (let [replaced (overlay "./src/entry.clj")
            info (main/type-info-at replaced (::main/buffer-file replaced) 2 1)]
        (is (= 2 (:files replaced)))
        (is (= {:file "src/entry.clj" :type "string?" :file_sha (:sha256 snapshot)}
               (select-keys info [:file :type :file_sha])))
        (is (= saved (slurp existing))))
      (let [added (overlay "src/new.clj")]
        (is (= 3 (:files added)))
        (is (= "string?" (main/type-at added "src/new.clj" 2 1)))
        (is (not (.exists (io/file root "src/new.clj")))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))
