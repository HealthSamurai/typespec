(ns typespec.main-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.main :as main]))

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
