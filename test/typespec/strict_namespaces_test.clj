(ns typespec.strict-namespaces-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.parse :as parse]))

(defn- check-sources [sources opts]
  (check/check-files (mapv (fn [[file source]] (parse/parse-string file source)) sources) opts))

(defn- indicated [result code]
  (filterv #(= code (:code %)) (:diagnostics result)))

(deftest local-policy-applies-only-to-its-namespace
  (let [sources [["legacy.clj" "(ns legacy) (defn missing [x] x)"]
                 ["api.clj" "(ns api {:typespec/strict :local} (:require [legacy :as old]))
(defn public [x] (old/missing x))
(defn- private [x] x)
(defn variadic ^String [& xs] \"ok\")
(defn trim-name ^String [^String x] (.trim x))"]]
        ordinary (check-sources sources {})
        strict (check-sources sources {:strict true})
        strict-nil (check-sources sources {:strict-nil true})]
    (is (= [["api.clj" 2] ["api.clj" 4]]
           (mapv (juxt :file (comp :row :pos)) (indicated ordinary "TSP7010"))))
    (is (= ["api.clj" "api.clj" "legacy.clj"] (mapv :file (indicated strict "TSP7010"))))
    (is (empty? (indicated ordinary "TSP2531")))
    (is (= 1 (count (indicated strict-nil "TSP2531"))))
    (is (= [{:namespace 'api :mode :local :status :failed :dependencies []}]
           (:strict-namespaces ordinary)))))

(deftest transitive-policy-traverses-requires-and-qualified-calls
  (let [sources [["api.clj" "(ns api {:typespec/strict :transitive}
                (:require bridge [unavailable.descriptor :as-alias descriptor]))
(defn label {:t/sig '[:-> keyword?]} [] ::descriptor/label)"]
                 ["bridge.clj" "(ns bridge)
(defn get-label {:t/sig '[:-> int?]} [] (store/id 1))"]
                 ["store.clj" "(ns store (:require api))
(defn id {:t/sig '[int? :-> int?]} [x] x)
#_(t/ignore TSP7010 \"existing missing contract\")
(defn missing [x] x)"]
                 ["outside.clj" "(ns outside) (defn missing [x] x)"]]
        opts {:levels {'TSP7010 :off 'TSP730-02 :off}}
        result (check-sources sources opts)]
    (is (= [] (:diagnostics result)))
    (is (= [{:namespace 'api :mode :transitive :status :failed
             :dependencies [{:namespace 'bridge :path '[api bridge] :status :checked}
                            {:namespace 'store :path '[api bridge store] :status :failed}]}]
           (:strict-namespaces result)))
    (is (= (:strict-namespaces result)
           (:strict-namespaces (check-sources (reverse sources) opts))))
    (let [visible (check-sources sources {})]
      (is (= ["api.clj"] (mapv :file (indicated visible "TSP730-02"))))
      (is (re-find #"\[api bridge store\]" (:message (first (indicated visible "TSP730-02"))))))))

(deftest reports-incomplete-and-trusted-namespace-edges
  (let [result (check-sources [["api.clj" "(ns ^{:typespec/strict :transitive} api
                                            (:require [clojure.string :as str] [missing.api :as missing]))
(defn label ^String [^String x] (str/trim x))"]] {})
        dynamic (check-sources [["dynamic.clj" "(ns dynamic {:typespec/strict :transitive})
(defn call {:t/sig '[qualified-symbol? :-> any?]} [x] (requiring-resolve x))"]] {})]
    (is (= :incomplete (get-in result [:strict-namespaces 0 :status])))
    (is (= [{:namespace 'clojure.string :path '[api clojure.string] :status :checked-with-trust}
            {:namespace 'missing.api :path '[api missing.api] :status :incomplete}]
           (get-in result [:strict-namespaces 0 :dependencies])))
    (is (= 1 (count (indicated result "TSP730-03"))))
    (is (= :incomplete (get-in dynamic [:strict-namespaces 0 :status])))
    (is (= 1 (count (indicated dynamic "TSP730-03"))))))

(deftest transitive-policy-includes-literal-prelude-loads
  (let [result (check-sources [["api.clj" "(ns api {:typespec/strict :transitive})
                                             (require '[provider] '[unloaded.schema :as-alias s])
                                             ::s/name"]
                               ["provider.clj" "(ns provider)
                                                 (defn label {:t/sig '[:-> string?]} [] \"text\")"]]
                              {})
        dynamic (check-sources [["api.clj" "(ns api {:typespec/strict :transitive})
                                              (defn start {:t/sig '[symbol? :-> any?]} [lib] (require lib))"]]
                               {})]
    (is (= [{:namespace 'api :mode :transitive :status :checked
             :dependencies [{:namespace 'provider :path '[api provider] :status :checked}]}]
           (:strict-namespaces result)))
    (is (empty? (:diagnostics result)))
    (is (= ["TSP730-03"] (mapv :code (:diagnostics dynamic))))))

(deftest transitive-policy-follows-static-refers-and-reports-dynamic-bindings
  (let [checked (check-sources [["api.clj" "(ns api {:typespec/strict :transitive})
                                              (refer 'provider :only '[label])
                                              (label)"]
                                ["provider.clj" "(ns provider)
                                                   (defn label {:t/sig '[:-> string?]} [] \"text\")"]] {})
        dynamic (check-sources [["api.clj" "(ns api {:typespec/strict :transitive})
                                              (defn bind! {:t/sig '[symbol? :-> any?]} [lib]
                                                (alias 'active lib)
                                                (refer lib))"]] {})]
    (is (empty? (:diagnostics checked)))
    (is (= [{:namespace 'provider :path '[api provider] :status :checked}]
           (get-in checked [:strict-namespaces 0 :dependencies])))
    (is (= ["TSP730-03" "TSP730-03"] (mapv :code (:diagnostics dynamic))))))

(deftest rejects-invalid-and-conflicting-namespace-policies
  (let [result (check-sources [["api.clj" "(ns api {:typespec/strict :local})"]
                               ["extra.clj" "(ns api {:typespec/strict :transitive})"]
                               ["wrong.clj" "(ns wrong {:typespec/strict :off})"]] {})]
    (is (= ["api.clj" "extra.clj" "wrong.clj"] (mapv :file (indicated result "TSP730-01"))))))

(deftest records-trust-in-an-otherwise-checked-local-policy
  (let [result (check-sources [["api.clj" "(ns api {:typespec/strict :local})
(defn label {:t/sig '[:-> string?]} [] #_(t/cast string?) (identity :label))"]] {})]
    (is (= :checked-with-trust (get-in result [:strict-namespaces 0 :status])))
    (is (= 1 (get-in result [:trust :cast])))))

(deftest skips-quoted-data-and-core-comments-in-the-dependency-graph
  (let [result (check-sources [["api.clj" "(ns api {:typespec/strict :transitive}
                 (:require [clojure.core :as core]))
(core/comment (absent.comment/f))
'(absent.quote/f)"]]
                              {})]
    (is (empty? (indicated result "TSP730-03")))
    (is (= ['clojure.core] (mapv :namespace (get-in result [:strict-namespaces 0 :dependencies]))))))
