(ns typespec.incomplete-overload-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as c]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(deftest no-proof-ambiguous-result
  (let [node {:op :sym :val 'x :pos {:row 1 :col 1}}
        ctx {:env {} :file {:file "overloads.clj"} :opts {}}]
    (binding [c/*diags* (atom [])]
      (with-redefs [c/infer (fn [_ _] t/unknown)]
        (is (= t/unknown
               (#'c/call-fn ctx node 'f
                {:t :fn :arities [{:params [(t/prim :string)] :ret (t/prim :string)}
                                  {:params [(t/prim :number)] :ret (t/prim :number)}]}
                [node]))))
      (is (= 1 (count @c/*diags*))))))

(deftest fixed-unary-overloads-cover-each-member-of-a-known-union
  (let [source (parse/parse-string "overloads.clj" "(ns overloaded)
(defn decode {:t/sig '([nil? :-> nil?] [string? :-> int?])} [value]
  (when (string? value) (count value)))
(defn direct {:t/sig '[(s/nilable string?) :-> (s/nilable int?)]} [value]
  (decode value))
(defn applied {:t/sig '[(s/nilable string?) :-> (s/nilable int?)]} [value]
  (apply decode [value]))
(defn invalid {:t/sig '[(t/or nil? boolean?) :-> t/unknown]} [value]
  (decode value))")
        result (c/check-files [source] {})
        diagnostics (:diagnostics result)]
    (is (= [[9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= "(s/nilable int?)" (main/type-at result "overloads.clj" 5 3)))
    (is (= "(s/nilable int?)" (main/type-at result "overloads.clj" 7 3)))))

(deftest an-unknown-extern-argument-shows-the-overload-domain
  (let [node {:op :sym :val 'x :pos {:row 1 :col 1}}
        ctx {:env {} :file {:file "overloads.clj"} :opts {}}
        contract (with-meta {:t :fn :arities [{:params [t/nil-t] :ret t/nil-t}
                                             {:params [(t/prim :string)] :ret (t/class-type "java.io.File")}]}
                   {::c/extern-origin {:file "externs.edn"}})]
    (binding [c/*diags* (atom [])]
      (is (= t/unknown (#'c/call-fn ctx node 'file contract [node] [t/unknown])))
      (let [[{:keys [code message]} & others] @c/*diags*]
        (is (empty? others))
        (is (= "TSP210-01" code))
        (is (re-find #"\(s/nilable string\?\)" message))))))

(deftest builtin-style-application
  (doseq [strict [false true]]
    (binding [c/*diags* (atom [])]
      (#'c/apply-type {:env {} :file {:file "numeric.clj"} :opts {:strict strict}}
       {:t :fn :arities [{:params [(t/prim :number)] :ret (t/prim :number)}]}
       [t/unknown] {:op :sym :val 'x :pos {:row 1 :col 1}} "+")
      (is (= "TSP210-01" (:code (first @c/*diags*))))
      (is (= #{:unknown} (:reasons (first @c/*diags*))))
      (is (= (if strict :error :warning) (:severity (first @c/*diags*)))))))

(deftest builtin-proven-mismatch
  (binding [c/*diags* (atom [])]
    (#'c/apply-type {:env {} :file {:file "numeric.clj"} :opts {}}
     {:t :fn :arities [{:params [(t/prim :number)] :ret (t/prim :number)}]}
     [(t/prim :string)] {:op :sym :val 'x :pos {:row 1 :col 1}} "+")
    (is (= "TSP2345" (:code (first @c/*diags*))))
    (is (= :error (:severity (first @c/*diags*))))))

(deftest failed-single-signature-keeps-all-issues-and-the-result
  (let [source (parse/parse-string "single.clj" "(ns single)
(defn label {:t/sig '[string? int? :-> string?]} [s n] (subs s n))
(label \"abc\" 1)
(defn bad [x] (inc (label x nil)))
(label 1 :bad)")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (c/check-files [source] {:strict-nil strict?}))]
        (is (= [[4 20 "TSP2345"] [4 27 "TSP210-01"] [4 29 "TSP2345"]
                [5 8 "TSP2345"] [5 10 "TSP2345"]]
               (mapv (juxt (comp :row :pos) (comp :col :pos) :code) issues))
            (pr-str issues))))))

(deftest incomplete-overloads-exclude-contradicted-candidates
  (let [ctx {:env {} :file {:file "overloads.clj"} :opts {}}
        args (mapv (fn [col] {:op :sym :val 'x :pos {:row 1 :col col}}) [4 6])
        contract {:t :fn :arities [{:params [(t/prim :int) (t/prim :string)] :ret (t/prim :string)}
                                   {:params [(t/prim :int) (t/prim :int)] :ret (t/prim :int)}]}]
    (doseq [[value expected] [[(t/lit "ok") (t/prim :string)] [(t/lit 1) (t/prim :int)]
                              [t/unknown t/unknown]]]
      (binding [c/*diags* (atom [])]
        (is (= expected (#'c/call-fn ctx (first args) 'f contract args [t/unknown value])))
        (is (= (if (= value t/unknown) ["TSP210-01" "TSP210-01"] ["TSP210-01"])
               (mapv :code @c/*diags*)))))))
