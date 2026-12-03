(ns typespec.main-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [typespec.main :as main])
  (:import [java.nio.file Files]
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
