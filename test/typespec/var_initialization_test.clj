(ns typespec.var-initialization-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]))

(defn- checked
  ([provider consumer] (checked provider consumer {}))
  ([provider consumer opts]
   (check/check-files [(parse/parse-string "consumer.clj"
                                         (str "(ns consumer (:require [provider :as p]))\n" consumer))
                       (parse/parse-string "provider.clj" (str "(ns provider)\n" provider))]
                      opts)))

(defn- codes [result] (mapv :code (:diagnostics result)))

(deftest only-the-load-time-definition-initializes-a-declared-var
  (let [declaration "(declare value)\n"
        valid (checked (str declaration "(do (def value \"ready\"))") "p/value")
        invalid (checked (str declaration "(defn initialize! [] (def value \"ready\"))") "p/value")]
    (is (empty? (codes valid)) (pr-str (:diagnostics valid)))
    (is (= [["consumer.clj" 2 "TSP721-01"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics invalid)))
        (pr-str (:diagnostics invalid)))))

(deftest vars-supply-their-root-contract-to-callback-arguments
  (let [provider (parse/parse-string "provider.clj" "(ns provider (:require [clojure.spec.alpha :as s]))
(s/fdef length-of :args (s/cat :value string?) :ret int?)
(defn length-of [value] (count value))
(s/fdef increase :args (s/cat :value int?) :ret int?)
(defn increase [value] (inc value))
(def ^:dynamic *current* count)
(def scalar \"not a function\")")
        usage (parse/parse-string "usage.clj" "(ns usage (:require [clojure.spec.alpha :as s]))
(s/def ::measure (s/fspec :args (s/cat :text string?) :ret int?))
(s/fdef measure :args (s/cat :f ::measure) :ret int?)
(defn measure [f] (f \"label\"))
(s/fdef keep-var :args (s/cat :v clojure.lang.Var))
(defn keep-var [v] v)")
        client (parse/parse-string "client.clj" "(ns client (:require [usage :as u] [provider :as p]))
(u/measure #'p/length-of)
(u/measure (var p/increase))
(u/measure #'p/*current*)
(let [callback #'p/length-of] (u/measure callback))
(u/keep-var #'p/length-of)
(u/measure #'p/scalar)
(with-redefs [p/length-of count] (u/measure #'p/length-of))")
        issues (:diagnostics (check/check-files [client usage provider] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP210-01"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"\[int\? :-> int\?\]" (:message (first issues))))))

(deftest var-get-requires-a-var
  (let [result (checked "(def ^:dynamic *value* :root)
(defn variable [] #'*value*)"
                        "(var-get (p/variable))
(var-get 42)
(var-get nil)
(var-get)")]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= 3 (binding [*print-length* 3] (var-get #'*print-length*))))
  (is (thrown? ClassCastException (var-get 42))))

(def ^:dynamic *var-set-probe* :root)

(deftest var-set-checks-the-var-and-returns-the-new-value
  (let [result (checked "(def ^:dynamic *value* :root)
(defn set-text [] (binding [*value* :local] (var-set #'*value* \"text\")))"
                        "(subs (p/set-text) 1)
(inc (p/set-text))
(var-set 42 :value)
(var-set #'p/*value*)")]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= ["text" "text"] (binding [*var-set-probe* :local]
                            [(var-set #'*var-set-probe* "text") *var-set-probe*])))
  (is (= :root *var-set-probe*))
  (is (thrown? IllegalStateException (var-set #'*var-set-probe* :outside))))

(deftest alter-var-root-checks-callbacks-and-exports-the-new-type
  (let [result (checked "(def ^:dynamic *value* :root)
(defn replace-value [_ next] next)
(clojure.spec.alpha/fdef replace-value :args (clojure.spec.alpha/cat :old any? :new string?) :ret string?)
(defn set-text [] (alter-var-root #'*value* replace-value \"text\"))"
                        "(subs (p/set-text) 1)
(inc (p/set-text))
(alter-var-root 42 identity)
(alter-var-root #'p/*value* 42)
(alter-var-root #'p/*value* p/replace-value :wrong)
(alter-var-root #'p/*value* (fn [] :wrong))
(alter-var-root #'p/*value*)
(alter-var-root #'p/*value* (fn [_ value] (subs value 0)) \"text\")
(alter-var-root #'p/*value* (fn [_ value] (subs value 0)) 42)")]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"]
            [7 "TSP2554"] [8 "TSP2554"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [n (create-ns (gensym "typespec.alter-probe"))]
    (try
      (let [v (.setDynamic ^clojure.lang.Var (intern n 'value :root))]
        (is (= [[:root :extra] :local]
               (with-bindings {v :local} [(alter-var-root v vector :extra) @v])))
        (is (= [:root :extra] @v))
        (is (thrown? clojure.lang.ArityException (alter-var-root v (fn [] :wrong)))))
      (finally (remove-ns (ns-name n))))))

(deftest literal-var-references-preserve-stable-values-across-files
  (let [result (checked "(def ^:const text \"text\")
(def ^String label \"label\")
(defn reference [] #'label)
(defn read-text [] (var-get (var text)))
(defn alternatives [choice] (if choice #'label #'text))"
                        "(subs (p/read-text) 0)
(inc (p/read-text))
(subs @(p/reference) 0)
(inc @(p/reference))
(subs (var-get (p/alternatives nil)) 0)
(deref #'p/label 10 :timeout)
(with-redefs [p/label 3] @#'p/label)
(defn pick [choice ^clojure.lang.Var other] (if choice #'p/label other))
(var-get (pick nil #'p/label))")]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (doseq [row [8 10]]
      (is (= "t/unknown" (main/type-at result "consumer.clj" row 1))))))

(deftest var-object-reads-account-for-initialization-and-mutation
  (let [result (checked "(declare pending)
(def ^:dynamic ^String *label* \"label\")
(def ^String label \"label\")
(defn change! [] (alter-var-root #'label (constantly 8)))"
                        "(var p/pending)
(var-get #'p/pending)
(binding [p/*label* 3] @#'p/*label*)
@#'p/label")]
    (is (= [[3 "TSP721-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (doseq [row [3 4 5]]
      (is (= "t/unknown" (main/type-at result "consumer.clj" row 1))))))

(deftest make-hierarchy-preserves-its-map-across-files
  (let [result (checked "(defn hierarchy [] (make-hierarchy))"
                        "(derive (p/hierarchy) :child :parent)
(mapv #(assoc % :entry #{}) ((juxt :parents :descendants :ancestors) (p/hierarchy)))
(inc (p/hierarchy))
(inc (:parents (p/hierarchy)))
(make-hierarchy 3)")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= {:parents {} :descendants {} :ancestors {}} (make-hierarchy))))

(deftest derive-distinguishes-explicit-and-global-hierarchies
  (let [result (checked "(defn hierarchy [] {:parents {} :ancestors {} :descendants {}})
(defn local-derive [] (derive (hierarchy) :child 'parent))"
                        "(assoc (p/local-derive) :info true)
(inc (p/local-derive))
(derive String :consumer/parent)
(derive :consumer/child :consumer/parent)
(derive :child :consumer/parent)
(derive :consumer/child :parent)
(derive 8 :consumer/parent)
(derive (p/hierarchy) String Object)
(derive (p/hierarchy) String :parent)
(derive :consumer/child)")]
    (is (= [[3 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]
            [9 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "nil?" (main/type-at result "consumer.clj" 4 1))))
  (is (isa? (derive (make-hierarchy) String :parent) String :parent))
  (is (isa? (derive (make-hierarchy) :child 'parent) :child 'parent))
  (is (thrown? AssertionError (derive :child :typespec.test/parent))))

(deftest isa-predicate-exports-boolean-results
  (let [result (checked "(defn parent-class? [] (isa? String Object))
(defn related? [] (isa? (derive (make-hierarchy) :child :parent) :child :parent))"
                        "(if (p/parent-class?) :yes :no)
(inc (p/related?))
(isa? [String :x] [Object :x])
(isa? nil :same :same)
(isa? :x)
(isa? nil :x :y :other)")]
    (is (= [[3 "TSP2345"] [6 "TSP2554"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "boolean?" (main/type-at result "consumer.clj" 4 1))))
  (is (true? (isa? [String :x] [Object :x])))
  (is (false? (isa? [Object :x] [String :x])))
  (is (true? (isa? nil :same :same))))

(deftest hierarchy-readers-return-nullable-nonempty-sets
  (let [result (checked "(defn direct-parents [] (parents String))"
                        "(if-let [p (p/direct-parents)] (count p) 0)
(inc (p/direct-parents))
(when-let [p (ancestors String)] (count p))
(descendants (make-hierarchy) :tag)
(descendants String)
(parents)
(ancestors nil :tag :extra)")]
    (is (= [[3 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable (s/coll-of any? :kind set? :min-count 1))"
           (main/type-at result "consumer.clj" 5 1))))
  (is (contains? (parents String) Object))
  (is (contains? (ancestors String) Object))
  (is (nil? (descendants nil :tag)))
  (is (= #{:child} (descendants (derive (make-hierarchy) :child :parent) :parent)))
  (is (thrown? UnsupportedOperationException (descendants String))))

(deftest current-namespace-uses-the-built-in-var-hint
  (let [result (checked "(defn current [] *ns*)"
                        "(ns-name (p/current))
(.getName clojure.core/*ns*)
(.getName *ns*)
(inc (p/current))
(let [*ns* 3] (inc *ns*))")]
    (is (= [[5 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "symbol?" (main/type-at result "consumer.clj" 2 1))))
  (let [shadow (parse/parse-string "shadow.clj"
                                  "(ns shadow (:refer-clojure :exclude [*ns*]))
(def ^String *ns* \"value\")
(subs *ns* 0)
(.length *ns*)")]
    (is (empty? (codes (check/check-files [shadow] {})))))
  (is (= 'clojure.lang.Namespace (:tag (meta #'*ns*))))
  (is (instance? clojure.lang.Namespace *ns*)))

(deftest symbol-preserves-the-name-of-a-known-var
  (let [result (checked "(def ^String text \"text\")
(defn reference [] #'text)"
                        "(subs (namespace (symbol (p/reference))) 0)
(subs (var-get (find-var (symbol (p/reference)))) 0)
(inc (var-get (find-var (symbol (p/reference)))))
(find-var (symbol (var p/text)))")]
    (is (= [[4 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "clojure.lang.Var" (main/type-at result "consumer.clj" 5 1))))
  (is (identical? #'map (find-var (symbol #'map)))))

(deftest inferred-identifiers-retain-qualification-across-namespaces
  (let [result (checked "(defn qualified [] (symbol \"provider\" \"label\"))
(defn simple [] :label)
(defn display [s] (str s))
(clojure.spec.alpha/fdef display :args (clojure.spec.alpha/cat :value qualified-symbol?) :ret string?)"
                        "(p/display (p/qualified))
(subs (namespace (p/qualified)) 0)
(subs (namespace (p/simple)) 0)
(p/display (p/simple))")]
    (is (= [[4 "TSP2531"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "qualified-symbol?" (main/type-at result "consumer.clj" 3 18)))
    (is (= "nil?" (main/type-at result "consumer.clj" 4 7)))))

(deftest requiring-resolve-checks-qualification-and-returns-optional-vars
  (let [result (checked "(defn target [] :ready)
(defmulti dispatch identity)
(defn lookup [] (requiring-resolve 'clojure.core/__typespec_missing_var))
(defn available [] (when-let [v (lookup)] (bound? v)))"
                        "(p/available)
(bound? (p/lookup))
(requiring-resolve 'map)
(requiring-resolve :map)
(requiring-resolve)
(bound? (requiring-resolve 'provider/target))
(bound? (requiring-resolve 'provider/dispatch))
(bound? (requiring-resolve 'clojure.core/map))")]
    (is (= [[3 "TSP2531"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable boolean?)" (main/type-at result "consumer.clj" 2 1))))
  (is (identical? #'map (requiring-resolve 'clojure.core/map)))
  (is (nil? (requiring-resolve 'clojure.core/__typespec_missing_var)))
  (is (thrown? IllegalArgumentException (requiring-resolve 'map))))

(deftest requiring-resolve-retains-the-fully-qualified-var
  (let [result (checked "(def ^String label \"label\")
(defn reference [] (requiring-resolve 'provider/label))"
                        "(subs (var-get (p/reference)) 0)
(inc @(p/reference))
(requiring-resolve 'p/label)")]
    (is (= [[3 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable clojure.lang.Var)" (main/type-at result "consumer.clj" 4 1)))))

(deftest invoking-a-var-uses-its-known-function-contract
  (let [result (checked "(defn service [x] (str x))
(clojure.spec.alpha/fdef service :args (clojure.spec.alpha/cat :input int?) :ret string?)
(def ^:const selector :label)
(def ^:const text \"data\")"
                        "(subs (#'p/service 1) 0)
(#'p/service :wrong)
((requiring-resolve 'provider/service))
(let [f (var p/service)] (inc (f 2)))
(subs (#'p/selector {:label \"name\"}) 0)
(#'p/text 1)
(with-redefs [p/service (constantly nil)] (#'p/service :anything))")]
    (is (= [[3 "TSP2345"] [4 "TSP2554"] [5 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= :root ((var identity) :root)))
  (is (thrown? clojure.lang.ArityException ((var identity)))))

(deftest standard-library-var-values-use-built-in-contracts
  (let [api (parse/parse-string "api.clj" "(ns api
  (:require [clojure.spec.alpha :as s] [clojure.string :as str])
  (:refer-clojure :rename {subs cut}))
(s/fdef title :args (s/cat :text string?) :ret string?)
(defn title [text] (apply #'cut [text 0]))
(s/fdef trim-title :args (s/cat :text string?) :ret string?)
(defn trim-title [text] ((var-get #'str/trim) text))
(#'cut 42 0)
(apply #'cut [42 0])
((deref #'str/trim) 42)
(with-redefs [cut (fn [x _] x)] (#'cut 42 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/title \"yes\") 0)
(subs (a/trim-title \" yes \") 0)
(a/title 42)
(a/trim-title :bad)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["api.clj" 9 "TSP2345"] ["api.clj" 10 "TSP2345"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [file (parse/parse-string "rewrite.clj"
                                "(ns rewrite (:refer-clojure :rename {subs cut})
  (:require [clojure.spec.alpha :as s]))
(defn override! [] (alter-var-root #'cut (constantly (fn [x _] x))))
(s/fdef changed :args (s/cat) :ret int?)
(defn changed [] (#'cut 42 0))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= ["TSP210-01"] (mapv :code issues)) (pr-str issues))))

(deftest apply-uses-the-known-contract-behind-a-var
  (let [result (checked "(defn service [x y] (str x y))
(clojure.spec.alpha/fdef service :args (clojure.spec.alpha/cat :x int? :y string?) :ret string?)"
                        "(subs (apply #'p/service 1 [\"text\"]) 0)
(apply (requiring-resolve 'provider/service) [1 :wrong])
(apply #'p/service [1])
(inc (apply (var p/service) [1 \"text\"]))
(apply #'p/service 1 (take 1 [\"text\"]))")]
    (is (= [[3 "TSP2345"] [4 "TSP2554"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= "12" (apply (requiring-resolve 'clojure.core/str) 1 [2]))))

(deftest namespace-maps-preserve-their-entry-types
  (let [result (checked "(defn vars [] (ns-publics 'clojure.core))
(defn classes [] (ns-imports (the-ns 'clojure.core)))"
                        "(when-let [v (get (p/vars) 'map)] (bound? v))
(when-let [k (get (p/classes) 'String)] (class? k))
(when-let [k (get (p/classes) 'String)] (bound? k))
(ns-interns 3)
(ns-aliases)
(when-let [n (get (ns-aliases 'clojure.core) 's)] (ns-name n))
(when-let [v (get (ns-refers 'clojure.core) 'map)] (bound? v))
(when-let [v (get (ns-map 'clojure.core) 'map)] (bound? v))")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [n (the-ns 'clojure.core)]
    (is (identical? #'map (get (ns-publics n) 'map)))
    (is (= String (get (ns-imports n) 'String)))))

(deftest intern-exposes-the-var-type-across-files
  (let [result (checked "(defn marker [] (intern *ns* 'marker 3))"
                        "(bound? (p/marker))
(inc (p/marker))
(intern 'provider 'empty-marker)
(intern *ns* :marker)
(intern *ns* 'provider/marker)
(intern :bogus 'marker 2)
(intern *ns*)")]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [n (create-ns (gensym "typespec.intern-probe"))]
    (try
      (let [v (intern n 'marker)]
        (is (var? v))
        (is (not (bound? v)))
        (is (identical? v (intern (ns-name n) 'marker 3)))
        (is (= 3 @v)))
      (is (thrown? IllegalArgumentException (intern n 'other/marker)))
      (finally (remove-ns (ns-name n))))))

(deftest namespace-accessors-export-namespace-and-symbol-types
  (let [result (checked "(defn core-ns [] (the-ns 'clojure.core))
(defn ns-label [] (ns-name (core-ns)))"
                        "(name (p/ns-label))
(inc (p/ns-label))
(ns-name 42)
(the-ns :bogus)
(the-ns)
(ns-resolve (p/core-ns) 'clojure.core/map)")]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable clojure.lang.Var)" (main/type-at result "consumer.clj" 7 1))))
  (let [known (find-ns 'clojure.core)]
    (is (identical? known (the-ns 'clojure.core)))
    (is (identical? known (the-ns known)))
    (is (= 'clojure.core (ns-name known) (ns-name 'clojure.core)))))

(deftest find-ns-preserves-a-nullable-namespace
  (let [result (checked "(defn core-ns [] (find-ns 'clojure.core))
(defn lookup [] (when-let [space (core-ns)] (ns-resolve space 'clojure.core/map)))"
                        "(p/lookup)
(ns-resolve (p/core-ns) 'map)
(find-ns :core)
(find-ns)
(find-ns 'clojure.core 'user)")]
    (is (= [[3 "TSP2531"] [4 "TSP2345"] [5 "TSP2554"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable clojure.lang.Var)" (main/type-at result "consumer.clj" 2 1))))
  (is (instance? clojure.lang.Namespace (find-ns 'clojure.core)))
  (is (nil? (find-ns 'typespec.fixture.__missing_ns)))
  (is (thrown? ClassCastException (find-ns :core))))

(deftest ns-resolve-checks-the-namespace-and-refines-the-result
  (let [result (checked "(defn lookup [] (ns-resolve 'clojure.core 'clojure.core/map))
(defn maybe-bound [] (when-let [v (lookup)] (bound? v)))"
                        "(p/maybe-bound)
(bound? (p/lookup))
(when-let [v (ns-resolve 'clojure.core 'String)] (bound? v))
(ns-resolve :core 'map)
(ns-resolve 'clojure.core :map)
(ns-resolve 'clojure.core)
(when-let [v (ns-resolve 'clojure.core {} 'clojure.core/map)] (bound? v))")]
    (is (= [[3 "TSP2531"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable boolean?)" (main/type-at result "consumer.clj" 2 1))))
  (is (identical? #'map (ns-resolve (find-ns 'clojure.core) 'clojure.core/map)))
  (is (= String (ns-resolve 'clojure.core 'String)))
  (is (nil? (ns-resolve 'clojure.core {'map :local} 'map))))

(deftest class-predicate-narrows-the-successful-branch-after-resolve
  (let [result (checked "(clojure.spec.alpha/fdef inspect :args (clojure.spec.alpha/cat :name symbol?) :ret string?)
(defn inspect [name]
  (let [klass (resolve name)]
    (when-not (clojure.core/class? klass) (throw (IllegalArgumentException.)))
    (.getName ^Class klass)))"
                        "(subs (p/inspect 'String) 0)
(inc (p/inspect 'String))
(p/inspect nil)")]
    (is (= [["consumer.clj" 3 "TSP2345"] ["consumer.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [class-name (fn [sym]
                     (let [klass (resolve sym)]
                       (when-not (class? klass) (throw (IllegalArgumentException.)))
                       (.getName ^Class klass)))]
    (is (= "java.lang.String" (class-name 'String)))
    (is (thrown? IllegalArgumentException (class-name 'clojure.core/map)))))

(deftest resolve-distinguishes-qualified-symbols-from-class-names
  (let [result (checked "(defn lookup [] (resolve 'clojure.core/map))
(defn maybe-bound [] (when-let [v (lookup)] (bound? v)))"
                        "(p/maybe-bound)
(bound? (p/lookup))
(when-let [v (resolve 'String)] (bound? v))
(resolve :wrong)
(resolve)
(when-let [v (resolve {} 'clojure.core/map)] (bound? v))")]
    (is (= [[3 "TSP2531"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable boolean?)" (main/type-at result "consumer.clj" 2 1))))
  (is (identical? #'map (resolve 'clojure.core/map)))
  (is (= String (resolve 'String)))
  (is (nil? (resolve {'clojure.core/map :shadowed} 'clojure.core/map))))

(deftest find-var-preserves-nullable-vars-across-namespaces
  (let [result (checked "(defn lookup [] (find-var 'clojure.core/__typespec_missing_var))
(defn maybe-bound [] (when-let [v (lookup)] (bound? v)))"
                        "(p/maybe-bound)
(bound? (p/lookup))
(find-var 'map)
(find-var :map)
(find-var)")]
    (is (= [[3 "TSP2531"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable boolean?)" (main/type-at result "consumer.clj" 2 1))))
  (is (identical? #'map (find-var 'clojure.core/map)))
  (is (nil? (find-var 'clojure.core/__typespec_missing_var)))
  (is (thrown? IllegalArgumentException (find-var 'map))))

(deftest find-var-retains-the-interned-value-for-full-names
  (let [result (checked "(def ^String label \"label\")
(defn lookup [] (find-var 'provider/label))"
                        "(bound? (p/lookup))
(subs (var-get (p/lookup)) 0)
(inc @(p/lookup))
(bound? (find-var 'clojure.core/map))
(find-var 'p/label)")]
    (is (= [[4 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable clojure.lang.Var)" (main/type-at result "consumer.clj" 6 1)))))

(deftest binding-predicates-check-var-arguments-and-return-booleans
  (let [result (checked "(def ^:dynamic *value* 3)
(defn root-bound [] (bound? #'*value*))
(defn thread-bound [] (thread-bound? #'*value*))"
                        "(p/root-bound)
(p/thread-bound)
(inc (p/root-bound))
(bound?)
(thread-bound?)
(bound? #'p/*value* #'p/*value*)
(bound? :wrong)
(thread-bound? nil)")]
    (is (= [[4 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["boolean?" "boolean?"] (mapv #(main/type-at result "consumer.clj" % 1) [2 3]))))
  (is (and (bound?) (thread-bound?)))
  (is (bound? #'*print-length*))
  (is (binding [*print-length* 1] (thread-bound? #'*print-length*)))
  (is (thrown? ClassCastException (bound? :not-a-var))))

(deftest distinguishes-a-var-from-its-root-value
  (let [result (checked "(defn init [] (def context :ready))"
                        "#'p/context\n(var p/context)\np/context\np/contex")]
    (is (= ["TSP721-01" "TSP2305"] (codes result)) (pr-str (:diagnostics result)))
    (is (= [4 5] (mapv #(get-in % [:pos :row]) (:diagnostics result))))
    (is (= #{:possibly-unbound-var} (get-in result [:diagnostics 0 :reasons])))
    (is (= "clojure.lang.Var" (main/type-at result "consumer.clj" 2 1)))
    (is (= "clojure.lang.Var" (main/type-at result "consumer.clj" 3 1)))
    (is (= "t/unknown" (main/type-at result "consumer.clj" 4 1))))
  (let [result (checked "(declare pending)" "p/pending" {:strict true})]
    (is (= [["TSP721-01" :error]] (mapv (juxt :code :severity) (:diagnostics result))))))

(deftest distinguishes-nil-from-an-omitted-initializer
  (let [result (checked "(def no-init)
                         (def nil-root nil)
                         (do (defonce once nil))
                         (defn maybe-replace [] (def nil-root :later))
                         (declare later)
                         (defn read-later [] later)
                         (defmulti dispatch identity)
                         (defmethod dispatch :read [_] (def method-var later))
                         (def later nil)
                         (declare initialized)
                         (defn initialized [] nil)"
                        "p/no-init\np/nil-root\np/once\np/later\n(p/initialized)\np/method-var")]
    (is (= ["TSP721-01" "TSP721-01"] (codes result)) (pr-str (:diagnostics result)))
    (is (= [["consumer.clj" 2] ["consumer.clj" 7]]
           (mapv (juxt :file (comp :row :pos)) (:diagnostics result))))))

(deftest resolves-reference-forms-to-private-standard-vars
  (let [result (checked ""
                        "#'clojure.core/global-hierarchy
(var clojure.core/global-hierarchy)
#'clojure.core/global-hierarchyy
clojure.core/global-hierarchy")
        diagnostics (:diagnostics result)]
    (is (= [[4 "TSP2305" "clojure.core has no var global-hierarchyy"]
            [5 "TSP2305" "Var clojure.core/global-hierarchy is private"]]
           (mapv (juxt (comp :row :pos) :code :message) diagnostics))
        (pr-str diagnostics))
    (is (= ["clojure.lang.Var" "clojure.lang.Var"]
           (mapv #(main/type-at result "consumer.clj" % 1) [2 3])))))

(deftest def-and-defonce-check-their-initializer-hints
  (let [result (checked "(def ^String good \"ready\")
(def ^String wrong (identity 42))
(defonce ^{:tag String} bad-once {:label \"ready\"})
(defonce ^String maybe nil)
(def ^String pending)"
                        "p/good\np/maybe\np/pending")
        diagnostics (:diagnostics result)]
    (is (= [["consumer.clj" 4 "TSP721-01"] ["provider.clj" 3 "TSP2322"] ["provider.clj" 4 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= "hint String contradicts the type of the initializer: 42"
           (:message (second diagnostics))))))

(deftest initialized-var-hints-reach-other-namespaces
  (let [result (checked "(def ^String label \"ready\")
(defonce ^String fallback \"default\")
(def ^java.io.File location (java.io.File. \"settings\"))
(def ^String pending)
(def ^String redefined \"old\")
(def redefined 42)
(defn size [^String label] (.length label))"
                        "(.length p/label)\n(p/size p/fallback)\n(p/size p/location)\np/redefined\np/pending")
        diagnostics (:diagnostics result)]
    (is (= [["consumer.clj" 4 "TSP2345"] ["consumer.clj" 6 "TSP721-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= "t/unknown" (main/type-at result "consumer.clj" 5 1)))))

(deftest arglists-distinguish-a-hinted-function-var-from-a-hinted-value
  (let [result (checked "(def ^String ^{:arglists '([text])} render
  (if (= \"enabled\" (System/getProperty \"demo.render\")) identity (constantly \"\")))
(def ^String ^{:arglists '([])} broken (fn [] 42))
(def ^String ^{:arglists '([text & more])} join-text (fn [^String text & more] (str text more)))
(def ^String ordinary 42)"
                        "(.length (p/render \"ok\"))
(p/render)
(p/render \"one\" \"two\")
(.length (p/join-text \"one\" \"two\"))
(p/join-text)")
        issues (:diagnostics result)]
    (is (= [["consumer.clj" 3 "TSP2554"] ["consumer.clj" 4 "TSP2554"]
            ["consumer.clj" 6 "TSP2554"] ["provider.clj" 4 "TSP2322"]
            ["provider.clj" 6 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "int" (main/type-at result "consumer.clj" 2 1)))))

(deftest conditional-top-level-functions-are-checked-without-assuming-initialization
  (let [result (checked "(when (= \"enabled\" (System/getProperty \"demo.functions\"))
  (defn size [^String value] (.length value))
  (defn caller [] (size \"ok\"))
  (defn broken ^String [] 42)
  (size 42))
(if (= \"a\" (System/getProperty \"demo.branch\"))
  (defn choice [^String x] (.length x))
  (defn choice [] :other))"
                        "#'p/size
(p/size \"text\")
#'p/choice")
        issues (:diagnostics result)]
    (is (= [["consumer.clj" 3 "TSP721-01"] ["provider.clj" 5 "TSP2322"]
            ["provider.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "clojure.lang.Var" (main/type-at result "consumer.clj" 4 1)))))

(deftest scalar-casts-in-const-initializers-preserve-types-across-namespaces
  (let [result (checked "(def ^:const scale (double (/ 5 2)))
(def ^:const limit (long 8.5))
(def ^:const label (char 65))
(def ^:const changed (double 2))
(def changed :runtime)"
                        "(clojure.spec.alpha/fdef needs-double :args (clojure.spec.alpha/cat :value double?) :ret double?)
(defn needs-double [value] value)
(needs-double p/scale)
(inc p/limit)
(needs-double p/limit)
(subs p/label 0)
p/changed")
        issues (:diagnostics result)]
    (is (= [["consumer.clj" 6 "TSP2345"] ["consumer.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/unknown" (main/type-at result "consumer.clj" 8 1)))))

(deftest scalar-const-vars-preserve-literal-types-at-consumers
  (let [result (checked "(def ^:const mode :auto)
(def ^{:const true} wrong \"123\")
(def ^:const absent nil)
(def ^:const label \"ready\")
(def ^{:const false} ^:const ordinary :manual)
(def ^:const reassigned :auto)
(def reassigned :manual)"
                        "(clojure.spec.alpha/fdef choose :args (clojure.spec.alpha/cat :mode #{:auto :manual}))
(defn choose [mode] mode)
(choose p/mode)
(choose p/wrong)
(choose p/absent)
(.length p/label)
p/ordinary
p/reassigned")
        diagnostics (:diagnostics result)]
    (is (= [["consumer.clj" 5 "TSP2345"] ["consumer.clj" 6 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [":auto" "nil?" ":manual" "t/unknown"]
           (mapv (fn [[row col]] (main/type-at result "consumer.clj" row col))
                 [[4 9] [6 9] [8 1] [9 1]])))))

(deftest stable-literal-collection-roots-are-typed-at-var-reads
  (let [result (checked "(def deployment {:mode :ready :port 443})
(def invalid {:mode :ready :port \"443\"})
(defonce cert [\"root\" 2])
(def bad-cert [42 2])
(def ^:dynamic *dynamic-deployment* {:mode :ready :port 443})
(def replaced {:mode :ready :port 443})
(defn replace! [] (alter-var-root #'replaced (constantly {:mode :ready :port \"changed\"})))
(def rebound {:mode :ready :port 443})
(def calculated {:mode :ready :port (+ 400 43)})"
                        "(clojure.spec.alpha/def ::mode #{:ready})
(clojure.spec.alpha/def ::port int?)
(clojure.spec.alpha/fdef deploy :args
  (clojure.spec.alpha/cat :opts (clojure.spec.alpha/keys :req-un [::mode ::port])
                         :cert (clojure.spec.alpha/tuple string? int?)) :ret int?)
(defn deploy [{:keys [port]} [_ generation]] (+ port generation))
(deploy p/deployment p/cert)
(deploy p/invalid p/cert)
(deploy p/deployment p/bad-cert)
(deploy p/*dynamic-deployment* p/cert)
(deploy p/replaced p/cert)
(with-redefs [p/rebound {:mode :ready :port \"changed\"}] (deploy p/rebound p/cert))
(deploy p/calculated p/cert)")
        diagnostics (:diagnostics result)]
    (is (= [["consumer.clj" 9 "TSP2322"] ["consumer.clj" 10 "TSP2345"]
            ["consumer.clj" 11 "TSP210-01"] ["consumer.clj" 12 "TSP210-01"]
            ["consumer.clj" 13 "TSP210-01"] ["consumer.clj" 13 "TSP210-01"]
            ["consumer.clj" 14 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest literal-core-constructors-preserve-stable-collection-roots
  (let [options (parse/parse-string "options.clj" "(ns options (:refer-clojure :rename {array-map ordered}))
(def defaults (ordered :label \"ready\"))
(def invalid (hash-map :label 42))
(defonce row (vector \"primary\" 7))
(def bad-row (vector :primary 7))
(def names (hash-set \"start\" \"stop\"))
(def bad-names (hash-set \"start\" 7))
(def replacement (ordered :label \"ready\"))
(defn replace! [] (alter-var-root #'replacement (constantly {:label false})))
(def runbook (list \"start\" \"stop\"))")
        custom (parse/parse-string "custom.clj" "(ns custom (:refer-clojure :exclude [vector]))
(defn vector [a b] [b a])
(def row (vector \"primary\" 7))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/fdef configure :args (s/cat :settings (s/keys :req-un [::label])
                              :row (s/tuple string? int?)
                              :names (s/coll-of string? :kind set?)))
(defn configure [{:keys [label]} [idx count] names] [label idx count names])
(s/fdef validate-plan :args (s/cat :steps (s/coll-of string? :kind list?)))
(defn validate-plan [steps] steps)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [options :as o] [custom :as c]))
(a/configure o/defaults o/row o/names)
(a/configure o/invalid o/row o/names)
(a/configure o/defaults o/bad-row o/names)
(a/configure o/defaults o/row o/bad-names)
(a/configure o/replacement c/row o/names)
(a/validate-plan o/runbook)
(with-redefs [clojure.core/list (fn [& values] values)] :done)")
        diagnostics (:diagnostics (check/check-files [client api options custom] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP210-01"] ["client.clj" 6 "TSP210-01"] ["client.clj" 7 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest stable-quoted-collections-preserve-symbols-and-positions
  (let [result (checked "(def task '{:worker stage/run :retries 2})
(def invalid '{:worker \"stage/run\" :retries 2})
(defonce ticket (quote [stage/save 7]))
(def bad-ticket '[stage/save \"7\"])
(defonce handlers '(stage/run stage/save))
(def wrong-handlers '(stage/run 42))
(def replaced '[stage/run 3])
(defn replace! [] (alter-var-root #'replaced (constantly [42 \"x\"])))"
                        "(clojure.spec.alpha/def ::worker symbol?)
(clojure.spec.alpha/def ::retries int?)
(clojure.spec.alpha/fdef run-task :args
  (clojure.spec.alpha/cat :task (clojure.spec.alpha/keys :req-un [::worker ::retries])
                         :ticket (clojure.spec.alpha/tuple symbol? int?)
                         :handlers (clojure.spec.alpha/coll-of symbol? :kind list?)))
(defn run-task [{:keys [worker retries]} [ticket n] handlers] [worker retries ticket n handlers])
(run-task p/task p/ticket p/handlers)
(run-task p/invalid p/ticket p/handlers)
(run-task p/task p/bad-ticket p/handlers)
(run-task p/task p/ticket p/wrong-handlers)
(run-task p/task p/replaced p/handlers)")
        diagnostics (:diagnostics result)]
    (is (= [["consumer.clj" 10 "TSP2322"] ["consumer.clj" 11 "TSP2345"]
            ["consumer.clj" 12 "TSP2345"] ["consumer.clj" 13 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest literal-const-collections-preserve-map-fields-and-tuple-positions
  (let [result (checked "(def ^:const deployment {:mode :auto :port 443})
(def ^:const invalid {:mode :auto :port \"443\"})
(def ^:const cert [\"root\" 2])
(def ^:const bad-cert [42 2])
(def ^:const calculated {:port (+ 400 43)})"
                        "(clojure.spec.alpha/def ::mode #{:auto :manual})
(clojure.spec.alpha/def ::port int?)
(clojure.spec.alpha/fdef deploy :args
  (clojure.spec.alpha/cat :opts (clojure.spec.alpha/keys :req-un [::mode ::port])
                         :cert (clojure.spec.alpha/tuple string? int?)) :ret int?)
(defn deploy [{:keys [port]} [_ generation]] (+ port generation))
(deploy p/deployment p/cert)
(deploy p/invalid p/cert)
(deploy p/deployment p/bad-cert)
(.size p/deployment)
p/calculated")
        diagnostics (:diagnostics result)]
    (is (= [["consumer.clj" 9 "TSP2322"] ["consumer.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= "value of :port: \"443\" is not assignable to ::port (int?)" (:message (first diagnostics))))
    (is (= "int" (main/type-at result "consumer.clj" 11 1)))
    (is (= "t/unknown" (main/type-at result "consumer.clj" 12 1)))))

(deftest regex-roots-have-a-type-across-namespaces-when-they-are-stable
  (let [result (checked "(def pattern #\"(x)\")
(defonce other #\"y\")
(def ^:dynamic *pattern* #\"x\")
(def changeable #\"x\")
(defn change! [] (def changeable :bad))
(def altered #\"x\")
(defn alter! [] (alter-var-root #'altered (constantly :bad)))"
                        "(re-find p/pattern \"x\")
(.find (re-matcher p/other \"y\"))
(inc p/pattern)
(re-find p/*pattern* \"x\")
(re-find p/changeable \"x\")
(with-redefs [p/pattern :wrong]
  (re-find p/pattern \"x\"))
(re-find p/altered \"x\")")
        diagnostics (:diagnostics result)]
    (is (= [["consumer.clj" 4 "TSP2345"] ["consumer.clj" 5 "TSP210-01"]
            ["consumer.clj" 6 "TSP210-01"] ["consumer.clj" 8 "TSP210-01"]
            ["consumer.clj" 9 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= "java.util.regex.Pattern" (main/type-at result "consumer.clj" 2 10)))))

(deftest stable-scalar-initializers-type-normal-var-reads
  (let [result (checked
                 "(def ^:private min-long -9007199254740991)
(def lower-bound (bigint min-long))
(def label \"ready\")
(defonce limit 7)
(def ^:dynamic *dynamic* 1)
(def writable \"before\")
(defn rewrite! [] (alter-var-root #'writable (constantly 2)))
(def replaced 1)
(defn install! [] (def replaced :changed))
(def repeated \"first\")
(def repeated 42)
(clojure.spec.alpha/fdef count-id
  :args (clojure.spec.alpha/cat :x integer?) :ret integer?)
(defn count-id [x] x)"
                 "(p/count-id p/limit)
(subs p/label 0)
(p/count-id p/label)
(subs p/limit 0)
(p/count-id p/*dynamic*)
(p/count-id p/writable)
(p/count-id p/replaced)
(p/count-id p/repeated)
(with-redefs [p/label 42] (subs p/label 0))")
        issues (:diagnostics result)]
    (is (= (mapv (fn [row]
                   ["consumer.clj" row (if (<= row 5) "TSP2345" "TSP210-01")])
                 (range 4 11))
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "7" (main/type-at result "consumer.clj" 2 13)))))

(deftest with-redefs-fn-keeps-root-reads-scoped-to-the-callback
  (let [result (checked "(def limit 7)
(def ^:const constant-limit 8)"
                        "(identity p/limit)
(with-redefs-fn {#'p/limit (inc p/limit)}
  (fn [] [p/limit p/constant-limit]))
(clojure.core/with-redefs-fn {#'p/limit 9}
  #(identity p/limit))
(let [f (fn [] p/limit)]
  (f)
  (with-redefs-fn {#'p/limit 9} f)
  (f))
(let [f (fn [] p/limit)]
  (with-redefs-fn {#'p/limit 9} f)
  (f))
(let [saved p/limit
      f (fn [] saved)]
  (with-redefs-fn {#'p/limit 9} f))
(with-redefs-fn {#'p/limit 9}
  (do p/limit (fn [] p/limit)))
p/limit")
        at (fn [row col] (main/type-at result "consumer.clj" row col))]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["7" "7" "t/unknown" "8" "t/unknown" "t/unknown" "7" "7"]
           (mapv (fn [[row col]] (at row col))
                 [[2 11] [3 33] [4 11] [4 19] [6 14] [17 1] [18 7] [19 1]])))
    (is (= ["7" "t/unknown" "7" "t/unknown" "7" "7"]
           (mapv #(at % 3) [8 9 10 12 13 16]))))
  (let [source (parse/parse-string "opaque.clj" "(ns opaque)
(defn choose [_] :original)
(let [f (comp (fn [_] (choose :unused)) (fn [_] :fixed))
      replacements (hash-map #'choose (constantly 42))]
  (with-redefs-fn replacements (fn [] (f nil))))")
        result (check/check-files [source] {})]
    (is (= "t/unknown" (main/type-at result "opaque.clj" 5 3)))))

(deftest stable-conversion-initializers-export-runtime-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(def ^:private scalar -9007199254740991)
(def exact (bigint scalar))
(defonce wide (biginteger \"9007199254740991000\"))
(def decimal (bigdec \"3.14\"))
(def floating (double scalar))
(def rewritten (bigint 12))
(defn rewrite! [] (alter-var-root #'rewritten (constantly :changed)))
(def ^:dynamic *dynamic* (bigint 12))
(s/fdef accept-int :args (s/cat :n integer?) :ret integer?)
(defn accept-int [n] n)
(s/fdef accept-decimal :args (s/cat :n #(instance? java.math.BigDecimal %)) :ret int?)
(defn accept-decimal [^java.math.BigDecimal n] (.scale n))")
        shadow (parse/parse-string "shadow.clj" "(ns shadow (:refer-clojure :exclude [bigint]))
(defn bigint [_] \"custom\")
(def custom (bigint 42))
(def builtin (clojure.core/bigint 42))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [shadow :as s]))
(a/accept-int a/exact)
(a/accept-int a/wide)
(a/accept-int s/builtin)
(a/accept-decimal a/decimal)
(inc (.scale a/decimal))
(a/accept-int a/floating)
(a/accept-int a/decimal)
(a/accept-int a/rewritten)
(a/accept-int a/*dynamic*)
(a/accept-int s/custom)
(with-redefs [a/exact :changed] (a/accept-int a/exact))")
        result (check/check-files [client shadow api] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 6 "TSP7023"] ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]
            ["client.clj" 9 "TSP210-01"] ["client.clj" 10 "TSP210-01"]
            ["client.clj" 11 "TSP210-01"] ["client.clj" 12 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "java.math.BigInteger" (main/type-at result "client.clj" 3 15)))))

(deftest locking-body-can-change-a-scalar-root
  (let [result (checked
                 "(defonce system nil)
(defn setup! []
  (when-not system
    (locking #'system
      (when-not system
        (alter-var-root #'system (constantly {:label \"started\"}))))))
(defn label []
  (when-not system (setup!))
  (subs (:label system) 0))"
                 "(p/label)")
        issues (:diagnostics result)]
    (is (= ["TSP210-01"] (mapv :code issues)) (pr-str issues))))

(deftest compiled-regex-initializers-supply-stable-types-and-captures
  (let [api (parse/parse-string "api.clj" "(ns api)
(def captured (re-pattern \"(a)?b\"))
(defonce constructed (re-pattern (str \"b\" \"+\")))
(def ^:dynamic *dynamic* (re-pattern \"b\"))
(def rewritten (re-pattern \"b\"))
(defn rewrite! [] (alter-var-root #'rewritten (constantly :wrong)))")
        shadow (parse/parse-string "shadow.clj" "(ns shadow (:refer-clojure :exclude [re-pattern]))
(defn re-pattern [_] :not-a-pattern)
(def value (re-pattern \"b\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [shadow :as s] [clojure.string :as str]))
(when-let [[whole optional] (re-find a/captured \"b\")] (str/trim whole))
(.find (re-matcher a/constructed \"bb\"))
(inc a/captured)
(re-find a/*dynamic* \"b\")
(re-find a/rewritten \"b\")
(re-find s/value \"b\")
(with-redefs [a/captured :wrong] (re-find a/captured \"b\"))")
        issues (:diagnostics (check/check-files [client shadow api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP210-01"]
            ["client.clj" 6 "TSP210-01"] ["client.clj" 7 "TSP210-01"] ["client.clj" 8 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest follows-local-sequences-without-assuming-calls-to-initializers
  (let [result (checked "(declare root)
                         (def snapshot root)
                         (do (def root nil) (def later root))
                         (defn initialize [] (do (def local nil)) local)
                         (defn conditional [flag] (when flag (def maybe-root nil)) maybe-root)
                         (declare handler)
                         (defn install [] (def handler identity))"
                        "(p/initialize)\np/local\n(p/handler 1)\np/root")]
    (is (= (repeat 4 "TSP721-01") (codes result)) (pr-str (:diagnostics result)))
    (is (= [["consumer.clj" 3] ["consumer.clj" 4] ["provider.clj" 3] ["provider.clj" 6]]
           (mapv (juxt :file (comp :row :pos)) (:diagnostics result))))))

(deftest load-time-functions-keep-captured-types-across-namespaces
  (let [result (checked "(require '[clojure.spec.alpha :as s])
(clojure.spec.alpha/fdef decorate
  :args (clojure.spec.alpha/cat :parts (clojure.spec.alpha/tuple string? int?))
  :ret string?)
(declare label-size)
(label-size \"early\")
(let [{:keys [suffix]} {:suffix \"!\"}
      length count]
  (do
    (defn label-size [^String label] (length label))
    (let [tail suffix]
      (defn decorate [[label number]] (str label number tail))
      (defn broken [] (inc tail)))))
(do (defn ready [] 42))
(let [defn (constantly nil) shadowed nil]
  (defn shadowed [] 1))
(comment (defn ignored [] 1))"
                        "(inc (p/label-size \"ok\"))
(p/label-size 42)
(subs (p/decorate [\"ok\" 42]) 0)
(p/decorate [42 \"bad\"])
(inc (p/ready))
p/shadowed
p/ignored")
        diagnostics (:diagnostics result)]
    (is (= [["consumer.clj" 3 "TSP2345"]
            ["consumer.clj" 5 "TSP2345"]
            ["consumer.clj" 7 "TSP2305"] ["consumer.clj" 8 "TSP2305"]
            ["provider.clj" 7 "TSP721-01"] ["provider.clj" 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest finds-defs-in-code-and-skips-data-and-opaque-macros
  (let [result (checked "(defmacro discard [& _] nil)
                         (defn init [flag] (if flag (def branch nil) nil))
                         (defn lazy-init [] #(do (def deferred nil)))
                         (comment (def only-comment nil))
                         '(def quoted nil)
                         (discard (def macro-data nil))
                         (let [x 1] (case x (def case-label) nil))
                         (let [declare identity] (declare shadowed))
                         (defn explicit [] (clojure.core/declare nested-declaration))
                         (def f (fn ([x] (def from-fn nil)) ([] nil)))"
                        "p/branch\np/deferred\np/from-fn\np/nested-declaration\np/only-comment\np/quoted\np/macro-data\np/case-label\np/shadowed")
        consumer-diags (filter #(= "consumer.clj" (:file %)) (:diagnostics result))]
    (is (= (concat (repeat 4 "TSP721-01") (repeat 5 "TSP2305"))
           (mapv :code consumer-diags)) (pr-str (:diagnostics result)))))

(deftest declared-signatures-do-not-establish-root-initialization
  (let [result (checked "(declare make)
                         (defn install [] (def make identity))
                         (clojure.spec.alpha/fdef make :args (clojure.spec.alpha/cat :x string?) :ret string?)"
                        "(p/make 1)")]
    (is (= ["TSP721-01"] (codes result)) (pr-str (:diagnostics result)))
    (is (= "t/unknown" (main/type-at result "consumer.clj" 2 1)))))

(deftest only-the-eager-wrapper-proves-initialization
  (let [result (checked "(time (def measured nil))
                         (def task (future (def async-root nil)))
                         (def lazy-value (lazy-seq (def deferred-root nil) nil))
                         (defn install [] (time (def local-root nil)) local-root)"
                        "p/measured\np/async-root\np/deferred-root\np/local-root")]
    (is (= (repeat 3 "TSP721-01") (codes result)) (pr-str (:diagnostics result)))
    (is (= [["consumer.clj" 3] ["consumer.clj" 4] ["consumer.clj" 5]]
           (mapv (juxt :file (comp :row :pos)) (:diagnostics result))))))

(deftest a-foreign-binding-vector-does-not-prove-a-global-read
  (let [result (checked "(defn install [] (def state nil))
                         (lifecycle/start [state config]
                           (count [state])
                           provider/state)
                         (count [state])"
                        "p/state")]
    (is (= (repeat 3 "TSP721-01") (codes result)) (pr-str (:diagnostics result)))
    (is (= [["consumer.clj" 2] ["provider.clj" 5] ["provider.clj" 6]]
           (mapv (juxt :file (comp :row :pos)) (:diagnostics result))))))


(deftest alter-var-root-locates-opaque-callback-inputs
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(def state 4)
(def other 5)
(defn safe []
  (alter-var-root #'state (fn [old] (if (int? old) (inc old) 0))))
(defn unverified []
  (alter-var-root #'state inc))
(defn unverified-inline []
  (alter-var-root #'state (fn [old] (inc old))))
(defn dynamically-passed [reference]
  (alter-var-root reference inc))
(defn ambiguous [flag]
  (alter-var-root (if flag #'state #'other) inc))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))
            origin (fn [diagnostic]
                     (let [{:keys [reason pos symbol]} (:unknown-origin diagnostic)]
                       [(get-in diagnostic [:pos :row]) (:code diagnostic) reason (:row pos) (:col pos) symbol]))]
        (is (= [[7 "TSP210-01" :unknown-var-root 7 19 "fixture/state"]
                [9 "TSP210-01" :unknown-var-root 9 19 "fixture/state"]
                [11 "TSP210-01" :untyped-parameter 10 27 "reference"]
                [11 "TSP210-01" :untyped-parameter 10 27 "reference"]
                [13 "TSP210-01" nil nil nil nil]]
               (mapv origin issues))
            (pr-str issues))))))

(deftest stable-keyword-roots-narrow-literal-comparisons
  (let [result (checked "(def unrestricted :unrestricted)
(def rebound :unrestricted)
(def ^:dynamic *dynamic-mode* :unrestricted)
(defonce once-mode :unrestricted)
(def disabled :disabled)"
                        "(defn proven {:t/sig '[(s/or :unrestricted #{:unrestricted} :groups (s/coll-of int? :kind vector?)) :-> boolean?]} [policy]
  (boolean (or (= p/unrestricted policy) (seq policy))))
(defn inverse {:t/sig '[(s/or :unrestricted #{:unrestricted} :groups (s/coll-of int? :kind vector?)) :-> boolean?]} [policy]
  (if (not= policy p/unrestricted) (boolean (seq policy)) true))
(defn mutable {:t/sig '[(s/or :unrestricted #{:unrestricted} :groups (s/coll-of int? :kind vector?)) :-> boolean?]} [policy]
  (with-redefs [p/rebound :disabled]
    (boolean (or (= policy p/rebound) (seq policy)))))
(defn shadowed {:t/sig '[(s/or :unrestricted #{:unrestricted} :groups (s/coll-of int? :kind vector?)) keyword? :-> boolean?]} [policy unrestricted]
  (boolean (or (= policy unrestricted) (seq policy))))
(defn dynamic-root {:t/sig '[(s/or :unrestricted #{:unrestricted} :groups (s/coll-of int? :kind vector?)) :-> boolean?]} [policy]
  (binding [p/*dynamic-mode* :disabled]
    (boolean (or (= p/*dynamic-mode* policy) (seq policy)))))
(defn once-root {:t/sig '[(s/or :unrestricted #{:unrestricted} :groups (s/coll-of int? :kind vector?)) :-> boolean?]} [policy]
  (boolean (or (= policy p/once-mode) (seq policy))))
(defn wrong-marker {:t/sig '[(s/or :unrestricted #{:unrestricted} :groups (s/coll-of int? :kind vector?)) :-> boolean?]} [policy]
  (boolean (or (= p/disabled policy) (seq policy))))")
        issues (:diagnostics result)]
    (is (= [[8 "TSP2345"] [10 "TSP2345"] [13 "TSP2345"] [17 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest lazy-cat-does-not-initialize-a-var-at-load-time
  (let [r (checked "(def xs (lazy-cat [] (do (def pending 1) [pending])))" "p/pending")]
    (is (= [["consumer.clj" "TSP721-01"]]
           (mapv (juxt :file :code) (:diagnostics r))))))

(deftest a-hinted-composition-is-still-callable
  (let [result (checked "(import java.time.ZonedDateTime)
(defn source [] (System/getProperty \"zone\"))
(def ^ZonedDateTime clock (comp (fn [zone] (ZonedDateTime/now)) source))
(def ^ZonedDateTime instant (ZonedDateTime/now))
(def ^ZonedDateTime broken (comp (fn [_] 42) source))"
                        "(p/clock)
(p/instant)")]
    (is (= [["consumer.clj" 3 "TSP2345"] ["provider.clj" 6 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code)
                 (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest vars-in-map-fields-supply-callback-contracts
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(defn measure {:t/sig '[string? :-> int?]} [x] (count x))
(defn wrong {:t/sig '[int? :-> int?]} [x] (inc x))
(def ^:dynamic *f* measure)
(def scalar 42)")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [provider :as p]))
(s/def ::f (s/fspec :args (s/cat :text string?) :ret int?))
(s/def ::options (s/keys :req-un [::f]))
(s/fdef call :args (s/cat :options ::options) :ret any?)
(defn call [options] options)
(call {:f #'p/measure})
(call {:f (var p/wrong)})
(call {:f #'p/*f*})
(call {:f #'p/scalar})
(with-redefs [p/measure count] (call {:f #'p/measure}))
(s/fdef options :args (s/cat) :ret ::options)
(defn options [] {:f #'p/measure})
(s/def ::v clojure.lang.Var)
(s/fdef keep-var :args (s/cat :options (s/keys :req-un [::v])))
(defn keep-var [opts] opts)
(keep-var {:v #'p/measure})")
        ds (:diagnostics (check/check-files [api provider] {}))]
    (is (= [[7 "TSP2322"] [8 "TSP210-01"] [9 "TSP2322"] [10 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))
    (is (re-find #"\[int\? :-> int\?\]" (:message (first ds))))))

(deftest unchecked-fields-with-the-same-contract-have-distinct-sites
  (let [file (parse/parse-string "routes.clj" "(ns routes (:require [clojure.spec.alpha :as s]))
(s/def ::handler (s/fspec :args (s/cat :text string?) :ret int?))
(s/def ::api ::handler)
(s/def ::auth ::handler)
(s/def ::routes (s/keys :req-un [::api ::auth]))
(def ^:dynamic *f* count)
(s/fdef serve :args (s/cat :routes ::routes))
(defn serve [routes] routes)
(serve {:api #' *f*
        :auth (var *f*)})
(s/fdef routes :args (s/cat) :ret ::routes)
(defn routes [] {:api #'*f*
                 :auth #'*f*})")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[9 14] [10 15] [12 23] [13 24]]
           (mapv (juxt (comp :row :pos) (comp :col :pos)) ds)) (pr-str ds))
    (is (every? #(= "TSP210-01" (:code %)) ds))
    (is (= 4 (count (distinct (map :id ds)))))))

(deftest nilable-callbacks-accept-nil-but-not-a-var-bound-to-nil
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(defn measure {:t/sig '[string? :-> int?]} [x] (count x))
(def absent nil)")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [provider :as p]))
(s/def ::f (s/nilable (s/fspec :args (s/cat :text string?) :ret int?)))
(s/def ::options (s/keys :opt-un [::f]))
(s/fdef call :args (s/cat :f ::f))
(defn call [f] (when f (f \"x\")))
(call nil)
(call #'p/absent)
(call #'p/measure)
(s/fdef options :args (s/cat :options ::options))
(defn options [m] m)
(options {:f nil})
(options {:f #'p/absent})
(options {:f #'p/measure})
(s/fdef ok :args (s/cat) :ret ::f)
(defn ok [] #'p/measure)
(s/fdef bad :args (s/cat) :ret ::f)
(defn bad [] #'p/absent)")
        ds (:diagnostics (check/check-files [api provider] {}))]
    (is (every? #(re-find #"root can be nil" (:message %)) ds))
    (is (= [[7 "TSP2345"] [12 "TSP2322"] [17 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))
