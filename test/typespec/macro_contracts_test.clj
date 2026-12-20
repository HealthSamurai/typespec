(ns typespec.macro-contracts-test
  (:require [clojure.java.io :as io]
            [clojure.spec.alpha :as s]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [typespec.check :as check]
            [typespec.edits :as edits]
            [typespec.macro-contracts :as macros]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.parallel :as parallel]
            [typespec.types :as t])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def contract '{:shape :binding-body :bindings [:app/context map?] :ret (t/or map? nil?)})
(def contracts {'system/defstart contract
                'system/defstop (assoc contract :ret 'any?)})
(def prelude
  "(ns app (:require [system :as sys :refer [defstart]] [clojure.spec.alpha :as s]))
   (s/def :app/db string?)
   (s/def :app/context (s/keys :req-un [:app/db]))
   (defn query {:t/sig '[:app/context string? :-> map?]} [ctx sql] {})")
(defn checked
  ([body] (checked body contracts))
  ([body cs]
   (check/check-files [(parse/parse-string "app.clj" (str prelude body))]
                      {:macro-contracts cs})))
(defn codes [r] (set (map :code (:diagnostics r))))

(deftest named-function-macro-contract-checks-lexical-implementations
  (let [implementation (parse/parse-string "dispatch/api.clj" "(ns dispatch.api) (defmacro define [& forms] nil)")
        facade (parse/parse-string "dispatch/facade.clj" "(ns dispatch.facade (:require [dispatch.api] [potemkin :as p]))
(p/import-vars [dispatch.api define])")
        source "(ns app (:require [dispatch.facade :as d]))
(d/define local-step \"Two arities.\" enterprise.steps
  ([] (local-step 1))
  ([n] (if (int? n) (recur (inc n)) (inc \"wrong\"))))
(d/define with-options :feature :test :fallback (inc \"wrong option\")
  ([{:keys [x]}] (if (int? x) (inc x) 0)))
(d/define malformed :unknown :test [n] (inc \"opaque\"))
(d/define invalid-tail foo (inc \"opaque\"))
(let [define str] (define 42))"
        config '{dispatch.api/define {:shape :named-function-body :namespace-prefix? true
                                      :option-keys #{:feature :fallback}}}
        result (check/check-files [(parse/parse-string "app.clj" source) implementation facade]
                                  {:macro-contracts config})]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [7 "TSP7032"] [8 "TSP7032"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest named-functions-with-malli-bodies-use-the-registry
  (let [source "(ns app (:require [dsl :as d] [registry :as r]))
(r/def ::quantity :int)
(d/define wrong :- :string \"Documentation.\" remote.ns :feature :test
  [x :- ::quantity] (inc x))
(d/define good :- ::quantity [] 1)
(d/define plain \"Documentation.\" [x :- :int] (inc x))"
        contracts '{dsl/define {:shape :named-function-body :malli? true :namespace-prefix? true
                                :option-keys #{:feature} :read-schemas? true :registry-def registry/def}}
        result (check/check-files [(parse/parse-string "app.clj" source)] {:macro-contracts contracts})]
    (is (= [[4 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest codepoint-case-contract-checks-branches-with-integer-labels
  (let [source "(ns app (:require [dsl :as d]))
(defn direct [c]
  (d/choose c (\\a \\b) (inc c) :space (inc \"wrong\") 0))
(defn number {:t/sig '[:-> int?]} []
  (d/codepoint \\a))
(d/codepoint \"wrong\")
(d/choose 97 \\a 0 97 1)
(d/choose 97 :unknown 0)"
        contracts '{dsl/choose {:shape :codepoint-case :label-groups {:space [9 32]}}
                    dsl/codepoint {:shape :literal-codepoint}}
        result (check/check-files [(parse/parse-string "app.clj" source)] {:macro-contracts contracts})]
    (is (= [[3 "TSP2345"] [6 "TSP7032"] [7 "TSP7032"] [8 "TSP7032"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest malli-functions-use-annotated-parameters-results-and-rest
  (let [source "(ns app (:require [dsl :as d]))
(let [f (d/fn :- :int [x :- :int] (inc x))] (f \"wrong\"))
(d/fn :- :string [x :- :int] (inc x))
(d/fn :- :int [& xs :- [:+ :int]] (first xs))
((d/fn :- :int [& xs :- [:+ :int]] (first xs)))
(let [named (clojure.core/fn [] :outer)]
  ((d/fn named :- :keyword [] (named))))
(d/fn :- :int [])"
        config '{dsl/fn {:shape :malli-fn :read-schemas? true}}
        result (check/check-files [(parse/parse-string "app.clj" source)]
                                  {:macro-contracts config :strict-nil true})]
    (is (= [[2 "TSP2345"] [3 "TSP2322"] [5 "TSP2554"] [8 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest deferred-body-macro-results-are-independent-of-the-delayed-body
  (let [source "(ns app (:require [deferred.api :as d]))
(let [^String value \"ready\"] (d/submit (inc value)))
(d/repeat [n 0] (when (zero? n) (recur (inc n))))
(d/repeat [n 0] (recur n n))
(d/repeat [n] (inc \"hidden\"))
(inc (d/submit (throw (Exception. \"later\"))))
(inc (d/repeat [] (throw (Exception. \"later\"))))
(let [submit identity] (submit 42))"
        opts '{:macro-contracts {deferred.api/submit {:shape :deferred-body :ret string?}
                                 deferred.api/repeat {:shape :deferred-body :ret string? :loop? true}}}
        result (check/check-files [(parse/parse-string "app.clj" source)] opts)
        diagnostics (:diagnostics result)]
    (is (= [[2 "TSP2345"] [4 "TSP2554"] [5 "TSP7032"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest lint-as-checks-original-forms-with-lexical-bindings
  (let [source "(ns app (:require [dsl :as d :refer [with-item]]))
(d/with-item [n 1] (inc n))
(d/layer [text \"bad\"] (inc text))
(with-item [n] (inc n))
(let [with-item (fn [n] n)] (with-item 42))
(d/choose true (inc 1) (inc \"unreachable\"))"
        result (check/check-files [(parse/parse-string "app.clj" source)]
                                  {:lint-as '{dsl/with-item clojure.core/let
                                              dsl/layer dsl/with-item
                                              dsl/choose clojure.core/if}
                                   ::check/coverage true})
        diagnostics (:diagnostics result)]
    (is (= [[3 "TSP2345"] [4 "TSP610-02"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= "typespec.edn" (get-in (last diagnostics) [:related 0 :file])))
    (is (some #(contains? (set (:trust %)) :lint-as) (get-in result [:coverage :expressions])))
    (is (= "2" (main/type-at result "app.clj" 2 1)))))

(deftest lint-as-rejects-cycles-and-keeps-configured-contract-precedence
  (let [file (parse/parse-string "app.clj" "(ns app (:require [dsl :as d]))
(defn same [x] x)
(d/read-all (inc \"checked by explicit rule\"))")
        result (check/check-files [file]
                                  {:lint-as '{dsl/one dsl/two dsl/two dsl/one
                                              dsl/read-all clojure.core/let
                                              app/same clojure.core/do
                                              dsl/other clojure.core/not-supported}
                                   :macro-contracts '{dsl/read-all {:shape :expression-args}}})
        config (filter #(= "TSP610-01" (:code %)) (:diagnostics result))]
    (is (= {:lint-as-cycle 2 :conflicting-macro-contract 1 :function-lint-source 1 :unsupported-lint-target 1}
           (frequencies (map (comp first :reasons) config))))
    (is (= #{"TSP610-01" "TSP2345"} (codes result)))))

(deftest vector-comprehension-contracts-check-bindings-results-and-eager-exits
  (let [source "(ns app (:require [dsl :as d] [clojure.spec.alpha :as s]))
(defn items {:t/sig '[:-> (s/coll-of int? :kind vector? :count 2)]} []
  (d/collect [n [1 2] :let [incremented (inc n)]] incremented))
(d/collect [x [\"bad\"]] (inc x))
(d/collect [x] x)
(defn never-body {:t/sig '[:-> int?]} []
  (d/collect [x [1]] (throw (Exception.))) \"unreachable\")
(defn never-source {:t/sig '[:-> int?]} []
  (d/collect [x (throw (Exception.))] x) \"unreachable\")
(defn empty-result {:t/sig '[:-> (s/coll-of int? :kind vector? :count 0)]} []
  (d/collect [x []] (throw (Exception.))))
(d/collect [x [1] :when false] (inc \"never run\"))"
        macros '{dsl/collect {:shape :vector-comprehension}}
        result (check/check-files [(parse/parse-string "app.clj" source)] {:macro-contracts macros})]
    (is (= [[4 "TSP2345"] [5 "TSP7032"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest comprehensions-preserve-small-identifier-domains
  (let [file (parse/parse-string "app.clj" "(ns app (:require [dsl :as d]))
(defn simple {:t/sig '[simple-keyword? :-> simple-keyword?]} [value] value)
(doseq [tag [:case :if]] (simple tag))
(d/collect [tag [:case :if]] (simple tag))
(doseq [tag [:case :other/if]] (simple tag))")
        result (check/check-files [file] {:macro-contracts '{dsl/collect {:shape :vector-comprehension}}})]
    (is (= [[5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest imports-lint-as-data-only-when-enabled
  (let [root (.toFile (Files/createTempDirectory "typespec-lint-as-" (make-array FileAttribute 0)))
        source (io/file root "src" "app.clj")
        config (io/file root ".clj-kondo" "config.edn")]
    (try
      (io/make-parents source)
      (io/make-parents config)
      (spit source "(ns app (:require [dsl :as d]))\n(d/with-item [n 1] (inc n))")
      (spit config "{:lint-as {dsl/with-item clojure.core/let}
                     :hooks {:analyze-call {dsl/with-item hooks/never-run}}}")
      (let [result (main/run-check root nil {:clj-kondo-lint-as true})]
        (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
        (is (= ".clj-kondo/config.edn" (get-in result [:env :macro-contracts 'dsl/with-item :origin])))
        (is (nil? (get-in (main/run-check root nil {}) [:env :macro-contracts 'dsl/with-item]))))
      (finally
        (doseq [item (reverse (file-seq root))]
          (io/delete-file item true))))))

(deftest imports-schema-definitions-before-indexing-vars
  (let [root (.toFile (Files/createTempDirectory "typespec-schema-lint-as-" (make-array FileAttribute 0)))
        config (io/file root ".clj-kondo" "config.edn")
        provider (io/file root "src" "provider.clj")
        client (io/file root "src" "client.clj")
        dsl (io/file root "src" "dsl.clj")]
    (try
      (io/make-parents config)
      (io/make-parents provider)
      (spit config "{:lint-as {dsl/declare-schema schema.core/defn
                               dsl/public-form dsl/declare-schema
                               dsl/defn- schema.core/defn
                               dsl/method schema.core/defmethod
                               dsl/existing-function schema.core/defn}}")
      (spit dsl "(ns dsl)\n(defn existing-function [x] x)")
      (spit provider "(ns provider (:require [dsl :as d]))
(d/public-form label :- :string [value :- :any] (+ 1 2))
(d/defn- hidden [value :- :any] value)
(defmulti captions type)
(d/method captions String [value :- :string] (inc \"invalid\"))")
      (spit client "(ns client (:require [provider :as p]))
(subs (p/label :value) 0)
(p/hidden 42)")
      (let [unchecked (main/run-check root [] {})
            checked (main/run-check root [] {:clj-kondo-lint-as true})
            issues (:diagnostics checked)
            macros (get-in checked [:env :macro-contracts])]
        (is (nil? (get-in unchecked [:env :vars 'provider/label])))
        (is (= {:shape :malli-defn :origin ".clj-kondo/config.edn"}
               (get macros 'dsl/public-form)))
        (is (= [[".clj-kondo/config.edn" 1 "TSP610-01"]
                ["src/client.clj" 2 "TSP2345"] ["src/client.clj" 3 "TSP2305"]
                ["src/provider.clj" 5 "TSP2345"]]
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= #{:function-lint-source} (:reasons (first issues)))))
      (finally
        (doseq [item (reverse (file-seq root))]
          (io/delete-file item true))))))

(deftest function-like-macro-contracts-check-eager-arguments-and-arity
  (let [source "(ns app (:require [dsl :as d]))
(subs (d/identity-value \"label\") 1)
(inc (d/identity-value 42))
(d/identity-value 1 2)
(d/length 42)
(d/length \"valid\")"
        result (check/check-files [(parse/parse-string "app.clj" source)]
                                  {:macro-contracts '{dsl/identity-value {:shape :expression-args :sig (t/all [a] [a :-> a])}
                                                      dsl/length {:shape :expression-args :sig [string? :-> int?]}}})]
    (is (= [[4 "TSP2554"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest conditional-macro-contract-keeps-the-path-where-arguments-are-skipped
  (let [source "(ns app (:require [dsl :as d]))
(defn conditional {:t/sig '[:-> int?]} [] (d/maybe (throw (Exception.))) \"reached\")
(defn eager {:t/sig '[:-> int?]} [] (d/eager (throw (Exception.))) \"unreachable\")
(defn prove-result {:t/sig '[:-> (s/nilable int?)]} [] (d/maybe 1))
(d/maybe :bad-argument)"
        result (check/check-files [(parse/parse-string "app.clj" source)]
                                  {:strict-nil true
                                   :macro-contracts
                                   '{dsl/maybe {:shape :expression-args :evaluation :conditional :sig [int? :-> int?]}
                                     dsl/eager {:shape :expression-args :evaluation :eager :ret int?}}})]
    (is (= [[2 "TSP2322"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable int?)" (main/type-at result "app.clj" 4 56)))))

(deftest literal-macro-wrappers-inherit-expression-argument-contracts
  (let [framework (parse/parse-string "framework.clj" "(ns framework)
(defmacro logf [level & args] `(str ~level ~@args))
(defmacro tracef [& args] `(logf :trace ~@args))
(defmacro infof [& args] `(tracef \"info\" ~@args))
(defmacro computed [& args] `(logf (identity :debug) ~@args))
(defmacro loop-a [& args] `(loop-b ~@args))
(defmacro loop-b [& args] `(loop-a ~@args))")
        client (parse/parse-string "client.clj" "(ns client (:require [framework :as f]))
(f/tracef (inc 1))
(f/infof (inc \"invalid\"))
(f/computed (inc \"opaque\"))
(f/loop-a 1)")
        result (check/check-files [client framework] {:macro-contracts '{framework/logf {:shape :expression-args}}})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP7031"] ["client.clj" 5 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest body-function-macros-project-call-site-binding-forms
  (let [provider (parse/parse-string "jobs.clj" "(ns jobs (:require [clojure.spec.alpha :as s]))
(s/def ::entry (s/tuple string? int?))
(s/fdef run-item :args (s/cat :index int? :f (s/fspec :args (s/cat :entry ::entry) :ret string?)) :ret string?)
(defn run-item [n f] (f [\"row\" n]))
(defmacro with-item [[binding n] & body] `(run-item ~n (fn [~binding] ~@body)))
(defmacro with-binding [n binding & body] `(run-item ~n (^:once fn* [~binding] ~@body)))")
        client (parse/parse-string "client.clj" "(ns client (:require [jobs :as j]))
(subs (j/with-item [[label n] 7] (str label (inc n))) 0)
(subs (j/with-item ([label n] 7) (str label (inc n))) 0)
(j/with-item [[label n] 7] (subs n 0))
(j/with-item [[label n] \"wrong\"] label)
(j/with-item [] \"no binding\")
(j/with-item [[label n]] label)
(subs (j/with-binding 4 [label n] (str label (inc n))) 0)
(j/with-binding 4 :not-binding \"body\")")
        issues (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP7032"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP7032"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest body-function-macros-check-forwarded-arguments-and-callbacks
  (let [framework (parse/parse-string "framework.clj" "(ns framework (:require [clojure.spec.alpha :as s]))
(s/fdef run-label :args (s/cat :label string? :body (s/fspec :args (s/cat) :ret string?)) :ret string?)
(defn run-label [_ f] (f))
(defmacro with-label [label & body] `(run-label ~label (fn [] ~@body)))
(defmacro with-once [label & body] `(run-label ~label (^:once fn* [] ~@body)))
(defmacro computed [label & body] `(run-label ~(str label) (fn [] ~@body)))")
        facade (parse/parse-string "facade.clj" "(ns facade (:require [framework :as f] [potemkin :as p]))
(p/import-macro f/with-label run)")
        client (parse/parse-string "client.clj" "(ns client (:require [framework :as f] [facade :as m]))
(let [value \"label\"] (subs (m/run \"ok\" (subs value 0)) 0))
(m/run 7 \"body\")
(f/with-label \"ok\" (inc \"wrong\") \"body\")
(f/with-label \"ok\" 42)
(f/with-label)
(inc (f/with-once \"ok\" \"only string\"))
(f/computed \"form\" (inc \"opaque\"))")
        issues (:diagnostics (check/check-files [client facade framework] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2554"] ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest expression-macro-results-are-typed-across-files-and-wrappers
  (let [framework (parse/parse-string "demo/i18n.clj"
                    "(ns demo.i18n (:require [clojure.spec.alpha :as s]))
(s/def ::text string?)
(defmacro translate [& args] `(str ~@args))
(defmacro label [& args] `(translate \"Label: \" ~@args))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [demo.i18n :as i]))
(subs (i/translate \"value\") 0)
(subs (i/label \"value\") 0)
(inc (i/translate \"value\"))
(i/translate \"value\" (inc :wrong))")
        opts {:macro-contracts '{demo.i18n/translate {:shape :expression-args :ret :demo.i18n/text}}}
        result (check/check-files [client framework] opts)
        issues (:diagnostics result)]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= :demo.i18n/text (get-in result [:env :macro-contracts 'demo.i18n/translate :ret :name])))
    (let [invalid (assoc-in opts [:macro-contracts 'demo.i18n/translate :ret] :demo.i18n/missing)
          issues (:diagnostics (check/check-files [framework client] invalid))]
      (is (some #(and (= "TSP9004" (:code %)) (re-find #"unknown type reference" (:message %))) issues)))))

(deftest configured-macro-expression-arguments-retain-caller-types
  (let [framework (parse/parse-string "framework.clj" "(ns framework)
(defmacro tracef [enabled & args] `(when ~enabled (str ~@args)))")
        facade (parse/parse-string "facade.clj" "(ns facade (:require [framework :as f] [potemkin :as p]))
(p/import-macro f/tracef trace)")
        client (parse/parse-string "client.clj" "(ns client (:require [framework :as f] [facade :as l]))
(let [n 1] (f/tracef true \"value\" [(inc n)]))
(let [n \"invalid\"] (l/trace true \"value\" (inc n)))")
        files [client facade framework]
        configured (check/check-files files {:macro-contracts '{framework/tracef {:shape :expression-args}}})]
    (is (= ["TSP7031" "TSP7031"] (mapv :code (:diagnostics (check/check-files files {})))))
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics configured)))
        (pr-str (:diagnostics configured)))
    (is (= "t/unknown" (main/type-at configured "client.clj" 2 12)))))

(deftest jvm-macro-branches-inherit-unchanged-expression-arguments
  (let [source (parse/parse-string
                "ui.cljc"
                "(ns ui (:require [net.cgrand.macrovich :as m]))
(defmacro render-clj [text & args] `(str ~text ~@args))
(defmacro plural-clj [n text] `(str ~n ~text))
(defmacro render [text & args]
  (m/case :cljs (throw (Exception. \"skip\")) :clj `(render-clj ~text ~@args)))
(defmacro plural [n text]
  (m/case :clj `(plural-clj ~n ~text) :cljs nil))
(defmacro alternate [x]
  (m/case :cljs `(render-clj ~x) :clj nil))
(defmacro order-changed [text n]
  (m/case :clj `(plural-clj ~n ~text) :cljs nil))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [ui :as u]))
(subs (u/render \"ok\" (inc 1)) 0)
(u/render \"ok\" (inc \"bad\"))
(subs (u/plural 1 \"label\") 0)
(u/plural \"bad\" \"label\")
(u/render)
(u/alternate \"opaque\")
(u/order-changed \"label\" 1)")
        opts {:macro-contracts '{ui/render-clj {:shape :expression-args :ret string?}
                                 ui/plural-clj {:shape :expression-args :sig [int? string? :-> string?]}}}
        result (check/check-files [client source] opts)
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [6 "TSP7031"] [7 "TSP7031"] [8 "TSP7031"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest configured-setting-macros-index-generated-accessors-and-specs
  (let [framework (parse/parse-string "framework.clj" "(ns framework)
(defmacro defsetting [& forms] (throw (Exception. \"checker must not run this macro\")))")
        api (parse/parse-string "api.clj" "(ns api (:require [framework :refer [defsetting]] [clojure.spec.alpha :as s]))
(s/fdef level! :args (s/cat :value (s/nilable string?)) :ret string?)
(defsetting level (str \"level\") :default \"info\")
(defsetting read-only \"fixed\" :base {:setter :none})
(defsetting overridden \"custom\" :base unknown-base :setter (fn [x] x))
(defsetting custom \"custom\" :base {:setter :none} {:setter (fn [x] x)})
(defsetting broken (inc \"wrong\"))
(defsetting invalid \"invalid\" :default)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/level)
(subs (a/level! \"debug\") 0)
(a/level! 42)
(a/level! \"one\" \"two\")
(a/overridden! 22)
(a/custom! 22)
(a/read-only! :invalid)")
        result (check/check-files [client api framework]
                                  {:macro-contracts '{framework/defsetting {:shape :setting-accessors}}})
        issues (:diagnostics result)]
    (is (= [["api.clj" 7 "TSP2345"] ["api.clj" 8 "TSP7031"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2554"] ["client.clj" 8 "TSP2305"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/unknown" (main/type-at result "client.clj" 2 1)))))

(deftest setting-macros-read-default-getter-types-across-files
  (let [framework (parse/parse-string "framework.clj" "(ns framework)
(defmacro defsetting [& forms] (throw (Exception. \"checker must not run this macro\")))")
        api (parse/parse-string "api.clj" "(ns api (:require [framework :refer [defsetting]] [clojure.spec.alpha :as s]))
(defsetting port \"Port\" :type :positive-integer)
(defsetting retries \"Retries\" :type :integer)
(defsetting flag \"Flag\" {:type :boolean})
(defsetting label \"Label\")
(defsetting custom \"Custom\" :type :boolean :getter (fn [] \"custom\"))
(defsetting inherited \"Inherited\" :base {:type :boolean})
(defsetting disabled \"Disabled\" :type :positive-integer :default -1 :enabled? (constantly false))
(defsetting explicit \"Explicit\" :type :boolean)
(s/fdef explicit :args (s/cat) :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(if-some [port (a/port)] (inc port) 0)
(when-some [label (a/label)] (subs label 0))
(when-some [flag (a/flag)] (inc flag))
(when-some [n (a/retries)] (subs n 0))
(subs (a/label) 0)
(subs (a/explicit) 0)
(a/custom)
(a/inherited)
(a/disabled)")
        result (check/check-files [client api framework]
                                  {:macro-contracts '{framework/defsetting {:shape :setting-accessors :read-types? true}}})
        issues (:diagnostics result)]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/unknown" (main/type-at result "client.clj" 8 1)))
    (is (= "t/unknown" (main/type-at result "client.clj" 9 1)))
    (is (= "t/unknown" (main/type-at result "client.clj" 10 1)))))

(deftest setting-macros-preserve-non-nil-site-wide-defaults
  (let [api (parse/parse-string "api.clj" "(ns api (:require [framework :refer [defsetting]]))
(defsetting startup \"Startup\" :type :double :default 0.0)
(defsetting delay-ms \"Delay\" :type :integer :default 48)
(defsetting mode \"Mode\" :type :keyword :default :appdb :setter :none)
(defsetting label \"Label\" :default \"\")
(defsetting flag \"Flag\" :type :boolean :default false)
(defsetting port \"Port\" :type :positive-integer :default 80)
(defsetting local-delay \"Local\" :type :integer :default 3 :database-local :allowed)
(defsetting local-flag \"Local Flag\" :type :boolean :default true :user-local :only)
(defsetting unknown-delay \"Unknown\" :type :integer :default nil)
(defsetting invalid-default \"Invalid\" :type :integer :default \"3\")")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(+ 10 (a/startup))
(* 60 (a/delay-ms))
(name (a/mode))
(subs (a/label) 0)
(defn flag {:t/sig '[:-> boolean?]} [] (a/flag))
(inc (a/port))
(inc (a/local-delay))
(defn local-flag {:t/sig '[:-> boolean?]} [] (a/local-flag))
(inc (a/unknown-delay))
(inc (a/invalid-default))
(subs (a/startup) 0)")
        result (check/check-files [client api]
                                  {:macro-contracts '{framework/defsetting {:shape :setting-accessors :read-types? true}}})
        issues (:diagnostics result)]
    (is (= [[7 "TSP2531"] [8 "TSP2531"] [9 "TSP2322"] [10 "TSP2531"]
            [11 "TSP2531"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest setting-macros-recognize-integer-default-expressions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [framework :refer [defsetting]]))
(defsetting size \"Size\" :type :integer :default (* 10 1024 1024))
(defsetting incremented \"Incremented\" :type :integer :default (inc (+ 2 3)))
(defsetting mixed \"Mixed\" :type :integer :default (* 10 1.5))
(defsetting per-user \"Per-user\" :type :integer :default (* 10 2) :user-local :allowed)")
        shadow (parse/parse-string "shadow.clj" "(ns shadow
  (:refer-clojure :exclude [*])
  (:require [framework :refer [defsetting]]))
(defn * [& _] nil)
(defsetting size \"Size\" :type :integer :default (* 10 2))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [shadow :as s]))
(inc (a/size))
(inc (a/incremented))
(inc (a/mixed))
(inc (a/per-user))
(inc (s/size))")
        mutation (parse/parse-string "mutation.clj" "(ns mutation)
(defn replace! [] (alter-var-root #'clojure.core/* (constantly (fn [& _] nil))))")
        opts {:macro-contracts '{framework/defsetting {:shape :setting-accessors :read-types? true}}}
        problems (fn [sources]
                   (let [ds (:diagnostics (check/check-files sources opts))]
                     (mapv (juxt (comp :row :pos) :code) (filter #(= "client.clj" (:file %)) ds))))]
    (is (= [[4 "TSP2531"] [5 "TSP2531"] [6 "TSP2531"]]
           (problems [client api shadow])))
    (is (= [[2 "TSP2531"] [4 "TSP2531"] [5 "TSP2531"] [6 "TSP2531"]]
           (problems [client api shadow mutation])))))

(deftest setting-macros-read-default-setter-types-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [framework :refer [defsetting]] [clojure.spec.alpha :as s]))
(defsetting port \"Port\" :type :positive-integer)
(defsetting retries \"Retries\" :type :integer)
(defsetting flag \"Flag\" {:type :boolean})
(defsetting ratio \"Ratio\" :type :double)
(defsetting label \"Label\")
(defsetting mode \"Mode\" :type :keyword)
(defsetting custom \"Custom\" :type :boolean :setter (fn [x] x))
(defsetting explicit \"Explicit\" :type :boolean)
(s/fdef explicit! :args (s/cat :value keyword?) :ret int?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/port! 8)
(a/port! \"8\")
(a/retries! 4N)
(a/retries! false)
(a/flag! \"false\")
(a/flag! nil)
(a/ratio! 1/2)
(a/mode! :test/mode)
(a/mode! 'test/mode)
(a/mode! \"test/mode\")
(when-some [label (a/label! \"ok\")] (subs label 0))
(a/port! -1)
(a/retries! 1.5)
(a/flag! :on)
(a/ratio! :big)
(a/label! 8)
(a/mode! 8)
(inc (a/flag! false))
(a/custom! :any)
(inc (a/explicit! :valid))")
        result (check/check-files [client api]
                                  {:macro-contracts '{framework/defsetting {:shape :setting-accessors :read-types? true}}})
        issues (:diagnostics result)]
    (is (= (mapv #(vector % "TSP2345") (range 13 20))
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/unknown" (main/type-at result "client.clj" 20 1)))))

(deftest endpoint-parameters-preserve-spec-positions-and-callbacks
  (doseq [source ["[]" "[a b]" "[a b c d]" "[a b c d e]" "[a b c d e f]"
                  "[a :- :int {:keys [b]} :- [:map [:b :string]] [c] d :- nil]"
                  "[a b c :- :int respond raise]" "[a b c d :- :int respond raise]"
                  "[&]" "[a &]" "[a :-]" "[a :- :int :- :string]"
                  "[a b c d :- :int raise]" "[a b c d e f g]" "[a [:as]]"]]
    (let [nodes (:children (first (:forms (parse/parse-string "params.clj" source))))]
      (is (= (s/conform ::macros/endpoint-params nodes)
             (#'macros/endpoint-parameters nodes))
          source))))

(deftest malli-endpoint-bodies-are-checked-in-binding-scope
  (let [framework (parse/parse-string "framework.clj" "(ns framework)
(defmacro defendpoint [& args] (throw (Exception. \"macro must not run\")))")
        logic (parse/parse-string "logic.clj" "(ns logic (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (str value))")
        api (parse/parse-string "api.clj" "(ns api (:require [framework :as f] [logic :as l]))
(f/defendpoint :get \"/ok\"
  \"Returns a label.\" {:multipart false}
  [_route {:keys [text] :or {text \"ok\"}}]
  (l/label (if (string? text) text \"\")))
(f/defendpoint :post [\"/:id\" :id #\"[0-9]+\"] :- :string
  [{:keys [id]} :- [:map [:id :int]] _query {:keys [name]} :- :map]
  (l/label 4))
(f/defendpoint :get \"/async\"
  [_route _query _body _request respond raise]
  (respond (l/label \"ok\")))
(f/defendpoint :get \"/async-without-request\"
  [_route _query _body respond raise]
  (respond (l/label 5)))
(f/defendpoint :get \"/bad-binding\" [[:as]]
  (l/label 6))
(f/defendpoint :get \"/empty\" [])")
        opts {:macro-contracts '{framework/defendpoint {:shape :malli-defendpoint}}}
        issues (:diagnostics (check/check-files [api logic framework] opts))]
    (is (= [[8 "TSP2345"] [14 "TSP2345"] [15 "TSP7031"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest large-malli-siblings-do-not-hide-builtin-leaves
  (let [check-fields
        (fn [width]
          (let [file (parse/parse-string
                      "api.clj"
                      (str "(ns api (:refer-clojure :exclude [boolean?]) (:require [framework :as f]))
(f/defendpoint :post \"/api\"
  [_ _ {:keys [id label flag shadow nested]} :-
   [:map
    [:payload [:tuple " (apply str (repeat width ":int ")) "]]
    [:id nat-int?]
    [:label :string]
    [:flag clojure.core/boolean?]
    [:shadow boolean?]
    [:nested [:map [:x :int]]]]]
  [(inc id) (subs label 0) (inc label) (inc flag) (inc shadow) (inc (:x nested))])"))
                opts {:macro-contracts '{framework/defendpoint {:shape :malli-defendpoint :read-schemas? true}}}]
            (:diagnostics (check/check-files [file] opts))))
        small (check-fields 1)]
    (is (= ["TSP2345" "TSP2345" "TSP210-01"] (mapv :code small)))
    (doseq [width [512 1024]]
      (let [large (check-fields width)]
        (is (= ["TSP2345" "TSP2345" "TSP210-01" "TSP210-01"] (mapv :code large)))
        (is (= (mapv :message small) (mapv :message (take 3 large))))
        (is (= [9 10] (mapv (comp :row :pos) (keep :unknown-origin large))))))))

(deftest endpoint-unknowns-distinguish-missing-unreadable-and-disabled-schemas
  (let [file (parse/parse-string "core.clj" "(ns api (:require [framework :as f]))
(f/defendpoint :get \"/untyped\"
  [_ _ _ request]
  [(inc request) (dec request)])
(f/defendpoint :post \"/destructured\"
  [_ _ {:keys [id]}]
  (inc id))
(f/defendpoint :get \"/unknown\"
  [_ _ _ request :- dynamic-schema]
  (inc request))
(f/defendpoint :post \"/known\"
  [_ _ {:keys [id]} :- [:map [:id :int]]]
  (inc id))
(f/defendpoint :post \"/wrong\"
  [_ _ {:keys [id]} :- [:map [:id :string]]]
  (inc id))
(f/defendpoint :post \"/opaque-field\"
  [_ _ {:keys [id]} :- [:map [:id dynamic-schema]]]
  (inc id))")
        issues (fn [read?]
                 (:diagnostics
                  (check/check-files [file] {:macro-contracts
                                             {'framework/defendpoint (cond-> {:shape :malli-defendpoint}
                                                                       read? (assoc :read-schemas? true))}})))
        enabled (issues true)
        disabled (issues false)]
    (is (= ["TSP210-01" "TSP210-01" "TSP210-01" "TSP210-01" "TSP2345" "TSP210-01"]
           (mapv :code enabled)))
    (is (= [[:untyped-parameter "request" 3] [:untyped-parameter "request" 3]
            [:untyped-parameter-pattern nil 6] [:unresolved-malli-schema "dynamic-schema" 9]
            [:unresolved-malli-schema "dynamic-schema" 18]]
           (mapv (juxt :reason :symbol (comp :row :pos)) (keep :unknown-origin enabled))))
    (is (= (repeat 7 "TSP210-01") (map :code disabled)))
    (is (= (repeat 4 :malli-schema-reading-disabled)
           (map (comp :reason :unknown-origin) (drop 3 disabled))))))

(deftest opaque-malli-fields-point-to-the-declaring-file
  (let [registry (parse/parse-string "registry.clj" "(ns entries (:require [registry :as r]))
(r/def ::params [:map [:id missing-id] [:count :int] [:label :string]])")
        reader (parse/parse-string "reader.clj" "(ns reader (:require [framework :as f] [entries :as e]))
(f/defendpoint :post \"/entries\"
  [_ _ {:keys [id count label]} :- ::e/params]
  [(inc id) (dec id) (inc count) (inc label)])
(f/defendpoint :post \"/list\"
  [_ _ xs :- [:vector missing-list]]
  (mapv inc xs))
(f/defendpoint :post \"/index\"
  [_ _ idx :- [:map-of :keyword missing-item]]
  (inc (:v idx)))
(f/defendpoint :post \"/tuple\"
  [_ _ xs :- [:tuple missing-first :int]]
  [(inc (first xs)) (inc (second xs))])")
        opts {:macro-contracts '{framework/defendpoint {:shape :malli-defendpoint
                                                       :read-schemas? true :registry-def registry/def}}}
        issues (:diagnostics (check/check-files [reader registry] opts))
        origins (keep :unknown-origin issues)]
    (is (= ["TSP210-01" "TSP210-01" "TSP2345" "TSP210-01" "TSP210-01" "TSP210-01"]
           (mapv :code issues)))
    (is (= (repeat 5 :unresolved-malli-schema) (map :reason origins)))
    (is (= [["registry.clj" 2 28] ["registry.clj" 2 28] ["reader.clj" 6 23]
            ["reader.clj" 9 33] ["reader.clj" 12 22]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos)) origins)))))

(deftest malli-endpoint-parameters-use-decoded-schema-types
  (let [logic (parse/parse-string "logic.clj" "(ns logic (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (str value))")
        api (parse/parse-string "api.clj" "(ns api (:require [framework :as f] [logic :as l]))
(f/defendpoint :post \"/good\"
  [_ _ {:keys [count label]} :- [:map [:count :int] [:label :string]]]
  [(inc count) (l/label label)])
(f/defendpoint :post \"/bad\"
  [_ _ {:keys [count label]} :- [:map [:count :int] [:label :string]]]
  [(inc label) (l/label count)])
(f/defendpoint :post \"/optional\"
  [_ _ {:keys [count]} :- [:map [:count {:optional true} :int]]]
  (inc count))
(f/defendpoint :get \"/request\"
  [_ _ _ {:keys [id]} :- [:map [:id :string]]]
  (l/label id))
(f/defendpoint :post \"/opaque\"
  [_ _ {:keys [value]} :- [:map [:value unknown-schema]]]
  (l/label value))")
        opts {:macro-contracts '{framework/defendpoint {:shape :malli-defendpoint :read-schemas? true}}}
        issues (:diagnostics (check/check-files [api logic] opts))]
    (is (= [[7 "TSP2345"] [7 "TSP2345"] [10 "TSP2531"] [16 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-endpoints-resolve-schema-registries-across-files
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [registry :as r]))
(r/def ::label :string)
(r/def ::request [:map [:label ::label] [:count :int]])
(r/def ::ambiguous :string)
(r/def ::ambiguous :int)")
        logic (parse/parse-string "logic.clj" "(ns logic (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (str value))")
        api (parse/parse-string "api.clj" "(ns api (:require [framework :as f] [logic :as l] [schema :as s]))
(f/defendpoint :post \"/good\"
  [_ _ {:keys [count label]} :- ::s/request]
  [(inc count) (l/label label)])
(f/defendpoint :post \"/bad\"
  [_ _ {:keys [count label]} :- [:ref ::s/request]]
  [(inc label) (l/label count)])
(f/defendpoint :post \"/ambiguous\"
  [_ _ value :- ::s/ambiguous]
  (inc value))")
        opts {:macro-contracts
              '{framework/defendpoint {:shape :malli-defendpoint
                                       :read-schemas? true :registry-def registry/def}}}
        issues (:diagnostics (check/check-files [api logic schema] opts))]
    (is (= [["api.clj" 7 "TSP2345"] ["api.clj" 7 "TSP2345"] ["api.clj" 10 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-endpoints-check-response-schemas-before-encoding
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [registry :as r]))
(r/def ::label :string)
(r/def ::response [:map [:label ::label] [:count [:int {:min 1}]]])")
        logic (parse/parse-string "logic.clj" "(ns logic (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (str value))")
        api (parse/parse-string "api.clj" "(ns api (:require [framework :as f] [logic :as l] [schema :as s]))
(f/defendpoint :get \"/good\" :- ::s/response
  []
  {:label (l/label \"ok\") :count 1})
(f/defendpoint :get \"/wrong\" :- ::s/response
  []
  {:label 123 :count 0})
(f/defendpoint :get \"/missing\" :- [:map [:label :string]]
  []
  {:other \"ok\"})
(f/defendpoint :get \"/empty\" :- :string [])
(f/defendpoint :get \"/nilable\" :- [:maybe :string] [] nil)
(f/defendpoint :get \"/throw\" :- :string [] (throw (Exception. \"no response\")))
(f/defendpoint :get \"/opaque\" :- unknown-schema [] [])")
        opts {:macro-contracts
              '{framework/defendpoint {:shape :malli-defendpoint
                                       :read-schemas? true :registry-def registry/def}}}
        issues (:diagnostics (check/check-files [api logic schema] opts))]
    (is (= [[7 "TSP2322"] [7 "TSP2322"] [10 "TSP2741"] [11 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"value of :label" (:message (first issues))))
    (is (re-find #"value of :count" (:message (second issues))))))

(deftest syntax-quoted-constructors-check-only-forwarded-runtime-expressions
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.util ArrayList]))
(defn validate [forms] (assert (sequential? forms)))
(defmacro pack [& forms]
  (validate forms)
  `(ArrayList. ~(vec forms)))
(defmacro label [initial ignored] `(StringBuilder. ~initial))
(defmacro record-like [value & args] `(MissingRecord. ~value ~(vec args) {}))
(defmacro computed [value] `(StringBuilder. ~(str value)))
(defmacro empty-label [] `(StringBuilder.))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [potemkin :as p]))
(p/import-macro a/pack packed)
(inc (.size (packed 1 \"ok\")))
(subs (.toString (a/label \"ok\" (inc \"ignored\"))) 0)
(packed (inc \"bad\"))
(a/label true :ignored)
(a/label \"missing\")
(a/record-like (inc \"bad\") :ok)
(a/computed :syntax)
(inc (.length (a/empty-label)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2554"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest potemkin-imports-preserve-cross-namespace-contracts-and-macro-status
  (let [origin (parse/parse-string "origin.clj" "(ns origin (:require [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :text string?) :ret int?)
(defn size [text] (count text))
(defmacro twice [x] x)")
        facade (parse/parse-string "facade.cljc" "(ns facade (:require [origin :as impl] [potemkin :as p]))
#?(:clj (p/import-vars [impl size twice]))
(do (p/import-vars [impl :refer [size] :rename {size renamed}]))
(inc (size \"local\"))
(size 0)")
        bridge (parse/parse-string "bridge.clj" "(ns bridge (:require [facade :as f] [potemkin.namespaces :refer [import-vars]]))
(import-vars f/renamed)")
        client (parse/parse-string "client.clj" "(ns client (:require [facade :as f] [bridge :as b]))
(inc (f/size \"text\"))
(inc (b/renamed \"text\"))
(f/size 42)
(b/renamed 42)
(f/twice 1)
(f/typo \"text\")")
        result (check/check-files [client bridge facade origin] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP7031"] ["client.clj" 7 "TSP2305"]
            ["facade.cljc" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest potemkin-import-reports-a-missing-source-at-the-import
  (let [source (parse/parse-string "source.clj" "(ns example.source)
(def known 1)")
        facade (parse/parse-string "facade.clj" "(ns example.facade (:require [example.source :as src] [potemkin :as p]))
(p/import-vars [src missing] [external.library supplied])")
        client (parse/parse-string "client.clj" "(ns example.client (:require [example.facade :as f]))
(f/supplied 1)")
        diagnostics (:diagnostics (check/check-files [facade source client] {}))]
    (is (= [["facade.clj" 2 21 "TSP2305"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest individual-potemkin-imports-retain-types-and-macro-syntax
  (let [origin (parse/parse-string
                "origin.clj"
                "(ns origin (:require [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :value string?) :ret int?)
(defn size [value] (count value))
(def ^String label \"ready\")
(defmacro twice [x] x)")
        facade (parse/parse-string
                "facade.clj"
                "(ns facade (:require [origin :as impl] [potemkin :as p] [foreign :as ext]
  [potemkin.namespaces :refer [import-macro]]))
(p/import-fn impl/size length)
(p/import-def impl/label nil)
(import-macro impl/twice duplicate)
(import-macro ext/syntax foreign-syntax)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [facade :as f]))
(inc (f/length \"text\"))
(f/length 42)
(subs f/label 0)
(f/duplicate 1)
(f/foreign-syntax (inc \"syntax\"))")
        ds (:diagnostics (check/check-files [client facade origin] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP7031"] ["client.clj" 6 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest source-forwarders-reexport-vars-through-the-jvm-branch
  (let [wrapper (parse/parse-string
                 "wrapper.clj"
                 "(ns wrapper (:require [potemkin :as p] [net.cgrand.macrovich :as m]))
(defmacro direct [& forms] `(p/import-vars ~@forms))
(defmacro import-fns
  \"Forward the original forms.\"
  {:style/indent [:form]}
  [& forms]
  (m/case :cljs (throw (Exception. \"must not run\")) :clj `(p/import-vars ~@forms)))
(defmacro unrelated [& forms]
  (m/case :cljs `(p/import-vars ~@forms) :clj nil))
(defmacro add-extra [& forms] `(p/import-vars [unknown hidden] ~@forms))")
        origin (parse/parse-string
                "origin.clj"
                "(ns origin (:require [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :value string?) :ret int?)
(defn size [value] (count value))")
        facade (parse/parse-string
                "facade.clj"
                "(ns facade (:require [wrapper :as w :refer [direct]] [origin :as impl]))
(w/import-fns [impl size])
(direct [impl :refer [size] :rename {size another}])
(w/unrelated [impl :refer [size] :rename {size unrelated}])
(w/add-extra [impl size])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [facade :as f]))
(inc (f/size \"good\"))
(f/another 42)
(f/unrelated \"good\")")
        ds (:diagnostics (check/check-files [client facade origin wrapper] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2305"]
            ["facade.clj" 4 "TSP7031"] ["facade.clj" 5 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest source-forwarders-reexport-individual-vars-and-preserve-arity
  (let [wrapper (parse/parse-string
                 "wrapper.clj"
                 "(ns wrapper (:require [potemkin :as p] [net.cgrand.macrovich :as m]))
(defmacro emit
  ([source] `(emit ~source nil))
  ([source target] (m/case :clj `(p/import-fn ~source ~target) :cljs nil)))
(defmacro declare-value [source] `(p/import-def ~source nil))
(defmacro syntax [source] (m/case :cljs nil :clj `(p/import-macro ~source)))")
        origin (parse/parse-string
                "origin.clj"
                "(ns origin (:require [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :value string?) :ret int?)
(defn size [value] (count value))
(def ^String label \"ready\")
(defmacro twice [x] x)")
        facade (parse/parse-string
                "facade.clj"
                "(ns facade (:require [wrapper :as w :refer [emit]] [origin :as impl]))
(emit impl/size)
(w/emit impl/size length)
(w/declare-value impl/label)
(w/syntax impl/twice)
(w/emit impl/size unused extra)
(w/emit impl/missing missing)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [facade :as f]))
(inc (f/size \"ok\"))
(f/length 42)
(subs f/label 0)
(f/twice 1)
(f/unused \"ok\")")
        issues (:diagnostics (check/check-files [client facade origin wrapper] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP7031"] ["client.clj" 6 "TSP2305"]
            ["facade.clj" 6 "TSP2554"] ["facade.clj" 7 "TSP2305"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-declaration-contracts-check-bodies-and-index-functions
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:refer-clojure :exclude [defn-])
  (:require [schema.declarations :as m :refer [defn-]] [clojure.spec.alpha :as s]))
(s/def ::code int?)
(s/fdef code :args (s/cat :m (s/keys :req-un [::code])) :ret int?)
(m/defn code :- :int
  \"Read a code.\"
  {:private false}
  [{:keys [code]} :- [:map [:code :int]]]
  (inc code))
(defn- label
  ([^String x :- :string] (.toUpperCase x))
  ([[^String x :- :string :as pair :- [:tuple :string]] & more :- [:* :string]]
    (.toUpperCase x)))
(m/defn wrong [^String x :- external.schema/name] (inc x))
(m/defn unsupported [x :-] (inc \"hidden\"))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a]))
(inc (a/code {:code 42}))
(a/code {:code \"bad\"})
(a/code)")
        config '{schema.declarations/defn {:shape :malli-defn}
                 schema.declarations/defn- {:shape :malli-defn :private? true}}
        result (check/check-files [client api] {:macro-contracts config})
        ds (:diagnostics result)]
    (is (= [["api.clj" 14 "TSP2345"] ["api.clj" 15 "TSP7031"]
            ["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (true? (get-in result [:env :vars 'api/label :private?])))
    (is (nil? (find-ns 'schema.declarations)))))

(deftest malli-scalar-annotations-check-bodies-and-callers
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m] [clojure.spec.alpha :as s]))
(m/defn label :- :string [value :- :string] (subs value 0))
(m/defn size :- :int
  ([] 0)
  ([value :- :string] (count value))
  ([x :- :string y :- :string] (+ (count x) (count y))))
(m/defn wrong :- :int [] \"wrong\")
(m/defn flag :- :boolean [value :- :boolean] value)
(m/defn opaque [value :- :schema/custom] value)
(s/fdef known :args (s/cat :value string?) :ret string?)
(m/defn known :- custom/schema [value :- custom/schema] (subs value 0))")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(subs (a/label \"ok\") 0)
(a/label 42)
(inc (a/size \"a\" \"b\"))
(a/size \"a\" :bad)
(a/flag false)
(a/flag nil)
(a/opaque :custom)
(a/known \"ok\")")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 7 "TSP2322"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-maybe-annotations-preserve-nilability-across-files
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn normalize :- :string [value :- [:maybe :string]]
  (if (nil? value) \"\" (subs value 0)))
(m/defn result :- [:maybe [:maybe :string]] [flag :- :boolean]
  (when-not flag \"value\"))
(m/defn invalid :- [:maybe :string] [] 42)
(m/defn opaque [value :- [:maybe custom/schema]] value)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/normalize nil)
(a/normalize \"ok\")
(a/normalize :wrong)
(let [value (a/result false)] (when (some? value) (subs value 0)))
(inc (a/result false))
(a/opaque nil)
(a/opaque 7)")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 6 "TSP2322"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-map-annotations-check-fields-and-destructuring
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn display :- :string
  [{:keys [port note]} :- [:map [:port :int] [:note {:optional true} :string]]]
  (str (inc port) \":\" (or note \"\")))
(m/defn nested :- :int [payload :- [:map [:options [:map [:port :int]]]]]
  (get-in payload [:options :port]))
(m/defn incomplete :- [:map [:port :int]] [] {})
(m/defn opaque [payload :- [:map [:known :string] [:opaque custom/schema]]] payload)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/display {:port 2})
(a/display {:port 2 :note \"ok\" :more :extra})
(a/display {})
(a/display {:port \"2\"})
(a/display {:port 2 :note nil})
(a/nested {:options {:port 3}})
(a/nested {:options {}})
(a/opaque {:known \"ok\" :opaque :value})
(a/opaque {:known \"ok\"})")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 7 "TSP2741"] ["client.clj" 4 "TSP2741"] ["client.clj" 5 "TSP2322"]
            ["client.clj" 6 "TSP2322"] ["client.clj" 8 "TSP2741"] ["client.clj" 10 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-string-annotations-check-utf16-length-bounds
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [malli.experimental :as m]))
(m/defn label :- [:string {:min 2 :max 4}] [value :- [:string {:min 2 :max 4}]] value)
(m/defn invalid :- [:string {:min 8 :max 8}] [] \"short\")
(m/defn empty-label :- [:and {:json-schema {:minLength 1}} [:string {:min 1}] [:fn some?]] [] \"\")
(m/defn unknown-size [value :- :string] (label value))
(m/defn fixed-size :- [:string {:min 2 :max 2}] [] \"ok\")
(m/defn overlap [value :- [:and [:string {:min 1 :max 7}] [:string {:min 2 :max 4}]]] value)
(m/defn bounded-map [m :- [:map [:label [:string {:max 4}]]]] m)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/label \"ok\")
(a/label \"four\")
(a/label \"😀\")
(a/label \"x\")
(a/label \"extra\")
(a/label :wrong)
(a/label (a/fixed-size))
(a/overlap \"extra\")
(a/bounded-map {:label \"extra\"})")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 3 "TSP2322"] ["api.clj" 4 "TSP2322"] ["api.clj" 5 "TSP210-01"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:string-length} (:reasons (nth issues 2))))))

(deftest malli-open-map-annotations-allow-schema-and-field-metadata
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn labels :- :string
  [{:keys [label note]} :- [:map {:description \"Labels\" :closed false
                                 :decode/normalize identity :encode/example identity :default {}}
                           [:label {:title \"Label\" :optional nil} :string]
                           [:note {:optional true :json-schema/example \"note\"} :string]]]
  (str (subs label 0) (or note \"\")))
(m/defn open [m :- [:map {:closed nil} [:label :string]]] m)
(m/defn closed [m :- [:map {:closed true} [:label :string]]] m)
(m/defn local-registry [m :- [:map {:registry {:int :string}} [:label :int]]] m)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/labels {:label \"Start\"})
(a/labels {:label \"Start\" :note \"More\" :extra 1})
(a/labels {})
(a/labels {:label :wrong})
(a/labels {:label \"Start\" :note nil})
(a/open {:label \"Start\" :extra 1})
(a/open {})
(a/closed {:label \"Start\"})
(a/local-registry {:label \"Start\"})")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 4 "TSP2741"] ["client.clj" 5 "TSP2322"]
            ["client.clj" 6 "TSP2322"] ["client.clj" 8 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-closed-map-annotations-check-exact-keys
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn label :- :string
  [{:keys [label] :or {label \"missing\"}} :-
   [:map {:closed true} [:id :int] [:label {:optional true} :string]]] label)
(m/defn merged [input :- [:merge [:map {:closed true} [:id :int]] [:map [:label :string]]]] input)
(m/defn reopened [input :- [:merge [:map {:closed true} [:id :int]]
                                   [:map {:closed nil} [:label :string]]]] input)
(m/defn dispatched [input :-
  [:multi {:dispatch :kind}
   [:valid [:map {:closed true} [:kind [:= :valid]] [:value :int]]]
   [:impossible [:map {:closed true} [:value :string]]]]] input)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label {:id 1})
(a/label {:id 1 :label \"Label\"})
(a/label {:id 1 :extra true})
(a/label {:label \"Label\"})
(a/label {:id \"not an int\"})
(a/merged {:id 1 :label \"Label\"})
(a/merged {:id 1 :label \"Label\" :extra true})
(a/reopened {:id 1 :label \"Label\" :extra true})
(a/dispatched {:kind :valid :value 1})
(a/dispatched {:kind :impossible :value \"Text\"})")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= #{["client.clj" 4] ["client.clj" 5] ["client.clj" 6] ["client.clj" 8] ["client.clj" 11]}
           (into #{} (map (juxt :file (comp :row :pos))) issues))
        (pr-str issues))
    (is (= #{4 8}
           (into #{} (comp (filter #(= "TSP2353" (:code %))) (map (comp :row :pos))) issues))
        (pr-str issues))))

(deftest malli-closed-map-diagnostics-find-the-incompatible-field
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn accepts [input :- [:map {:closed true}
                            [:user [:map {:closed true} [:active :boolean]]]]] input)
(m/defn caller [input :- [:map {:closed true}
                            [:user [:map {:closed true} [:active [:maybe :boolean]]]]]]
  (accepts input))")
        issues (:diagnostics
                (check/check-files [api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["TSP2345" [:user :active]]] (mapv (juxt :code :type-path) issues)) (pr-str issues))
    (is (re-find #"at \[:user :active\]" (:message (first issues))))))

(deftest sourced-try-wrappers-check-body-and-catch-fallback
  (let [file (parse/parse-string "wrapper.clj"
                                "(ns wrapper)
(defmacro safe [& body] `(try ~@body (catch Exception e# (if (ex-data e#) nil (throw e#)))))
(safe :ok)
(safe (inc :wrong))
(let [e (Error.)] (safe (throw e)))
(loop [] (safe (recur)))
(defmacro other [& body] `(try ~@body (catch Exception e# :other)))
(other (inc :wrong))
(defmacro malformed [& body] `(try ~@body (catch Exception e nil)))
(malformed :wrong)")
        result (check/check-files [file] {})
        issues (:diagnostics result)]
    (is (= [[4 "TSP2345"] [6 "TSP420-02"] [8 "TSP7031"] [10 "TSP7031"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "(s/nilable :ok)" (main/type-at result "wrapper.clj" 3 1)))))

(deftest malli-schema-and-ref-wrappers-preserve-cross-namespace-contracts
  (let [schemas (parse/parse-string "rules.clj"
                  "(ns rules (:require [demo.registry :as reg]))
(reg/def ::row [:map [:label :string]])
(reg/def ::labels [:schema {:decode/normalize vec} [:vector :string]])
(reg/def ::recursive [:ref ::recursive])")
        api (parse/parse-string "api.clj"
              "(ns api (:require [rules :as r] [malli.experimental :as m]))
(m/defn label :- :string [{:keys [label]} :- [:ref ::r/row]] (subs label 0))
(m/defn labels :- ::r/labels [words :- ::r/labels] (mapv #(subs % 0) words))
(m/defn pair :- [:schema {:title \"pair\"} [:tuple :string :int]] [] [\"ok\" 2])
(m/defn bad-pair :- [:schema nil [:tuple :string :int]] [] [2 \"wrong\"])
(m/defn recursive [data :- [:ref ::r/recursive]] data)
(m/defn local-registry [data :- [:schema {:registry {:string :keyword}} :string]] data)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/label {:label \"ok\"})
(a/label {:label :wrong})
(a/label {})
(a/labels [\"ok\"])
(a/labels [:wrong])
(inc (nth (a/pair) 1))
(a/recursive :unknown)
(a/local-registry :opaque)")
        issues (:diagnostics
                (check/check-files [client schemas api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}}))]
    (is (= [["api.clj" 5 "TSP2322"] ["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"]
            ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-metadata-preserves-tuples-literal-tags-and-alternatives
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [malli.experimental :as m]))
(m/defn tuple :- [:tuple {:description \"label pair\"} :string :int] [] [:wrong 2])
(m/defn one-id [mode :- [:= {:decode/normalize identity} :ready]] mode)
(m/defn render :- :string [mode :- [:enum {:error/message \"invalid mode\"} :on :off]]
  (case mode :on \"yes\"))
(m/defn show [v :- [:or {:title \"string or int\"} :string :int]] (str v))
(m/defn trim [v :- [:maybe {:description \"optional label\"} :string]] (when (some? v) (subs v 0)))
(m/defn flag [v :- [:boolean {:title \"flag\"}]] v)
(m/defn custom [v :- [:tuple {:registry {:string :int}} :string]] v)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/one-id :ready)
(a/one-id :wrong)
(a/render :on)
(a/render :unknown)
(a/show 7)
(a/show \"7\")
(a/show :wrong)
(a/trim nil)
(a/trim \"ok\")
(a/trim :wrong)
(a/flag false)
(a/flag :wrong)
(a/custom [2])")
        issues (:diagnostics (check/check-files [client api]
                                                {:macro-contracts
                                                 '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 2 "TSP2322"] ["api.clj" 5 "TSP8001"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"]
            ["client.clj" 11 "TSP2345"] ["client.clj" 13 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-predicate-schemas-resolve-in-the-declaration-namespace
  (let [schemas (parse/parse-string "rules.clj"
                  "(ns rules (:refer-clojure :rename {string? text?}) (:require [demo.registry :as r]))
(r/def ::version nat-int?)
(r/def ::label text?)
(r/def ::id clojure.core/keyword?)
(r/def ::value :any)")
        shadow (parse/parse-string "shadow.clj"
                  "(ns shadow (:require [demo.registry :as r]))
(defn string? [value] (number? value))
(r/def ::custom string?)")
        api (parse/parse-string "api.clj"
              "(ns api (:refer-clojure :exclude [nat-int?])
  (:require [rules :as r] [shadow :as sh] [malli.experimental :as m]))
(defn nat-int? [value] (keyword? value))
(m/defn version :- ::r/version [value :- ::r/version] value)
(m/defn label :- :string [value :- ::r/label] (subs value 0))
(m/defn identifier [value :- ::r/id] value)
(m/defn custom [value :- ::sh/custom] value)
(m/defn value :- ::r/value [value :- ::r/value] value)
(m/defn local-predicate :- nat-int? [] :allowed)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/version 0)
(a/version -1)
(a/version 1N)
(a/label \"ok\")
(a/label 1)
(a/identifier :label)
(a/identifier \"label\")
(a/custom 1)
(a/value false)
(a/value nil)")
        issues (:diagnostics
                (check/check-files [client schemas shadow api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-multi-annotations-preserve-known-branch-types
  (let [schemas (parse/parse-string "rules.clj"
                  "(ns rules (:require [demo.registry :as reg]))
(reg/def ::label [:map [:kind [:= :label]] [:text :string]])
(reg/def ::counter [:map [:kind [:= :counter]] [:count :int]])
(reg/def ::event
  [:multi {:dispatch :kind :error/fn (fn [_ _] \"invalid event\")}
   [:label {:title \"Label\"} ::label]
   [:counter ::counter]])")
        api (parse/parse-string "api.clj"
              "(ns api (:require [rules :as r] [malli.experimental :as m]))
(m/defn display :- :string [event :- ::r/event]
  (if (= (:kind event) :label) (subs (:text event) 0) (str (inc (:count event)))))
(m/defn bad-return :- ::r/event [] {:kind :counter :count \"wrong\"})
(m/defn with-default [x :- [:multi {:dispatch (fn [v] (if (string? v) :text :other))}
                           [:text :string] [:malli.core/default :boolean]]] x)
(m/defn opaque [x :- [:multi {:dispatch :kind} [:label ::r/label] [:other [:fn custom/validator]]]] x)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/display {:kind :label :text \"ok\"})
(a/display {:kind :counter :count 7})
(a/display {:kind :label :text 7})
(a/display {:kind :wrong :text \"ok\"})
(a/with-default \"ok\")
(a/with-default false)
(a/with-default 42)
(a/opaque {:kind :other})")
        issues (:diagnostics
                (check/check-files [client schemas api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}}))]
    (is (= [["api.clj" 4 "TSP2322"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-and-keeps-map-requirements-in-every-dispatch-branch
  (let [rules (parse/parse-string "rules.clj" "(ns rules (:require [demo.registry :as reg]))
(reg/def ::base [:map [:id :int] [:kind :keyword]])
(reg/def ::text [:map [:text :string]])
(reg/def ::count [:map [:number :int]])
(reg/def ::item
  [:and ::base [:multi {:dispatch :kind} [:text ::text] [:count ::count]]])
(reg/def ::opposite
  [:and [:multi {:dispatch :kind} [:text ::text] [:count ::count]]
        [:map [:kind [:= :text]] [:ok :boolean]]])")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [rules :as r]))
(m/defn text :- :string [row :- [:map [:text :string]]] (subs (:text row) 0))
(m/defn count-text :- :string [row :- [:map [:number :int]]] (str (inc (:number row))))
(m/defn render :- :string [{:keys [kind id] :as row} :- ::r/item]
  (case kind :text (str id (text row)) :count (str id (count-text row))))
(m/defn opposite :- :string [row :- ::r/opposite] (text row))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render {:id 1 :kind :text :text \"abc\"})
(a/render {:id 2 :kind :count :number 3})
(a/render {:id 1 :kind :text})
(a/render {:kind :count :number 3})
(a/render {:id 1 :kind :unknown :text \"abc\"})
(a/render {:id 1 :kind :text :text 9})
(a/opposite {:kind :text :ok true :text \"abc\"})
(a/opposite {:kind :count :ok true :number 9})
(a/opposite {:kind :text :text \"abc\"})")
        issues (:diagnostics (check/check-files [client rules api]
                                               {:macro-contracts
                                                '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                                           :registry-def demo.registry/def}}}))]
    (is (= ["map with :kind = :text requires key :text"
            "map with :kind = :count requires key :id"]
           (mapv :message (take 2 issues))))
    (is (= [["client.clj" 4 "TSP2741"] ["client.clj" 5 "TSP2741"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 9 "TSP2322"] ["client.clj" 9 "TSP2741"] ["client.clj" 10 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-shared-schemas-leave-room-for-later-branches
  (let [fields (str/join " " (map #(str "[:optional" % " {:optional true} :string]") (range 180)))
        schemas (parse/parse-string "rules.clj"
                                   (str "(ns rules (:require [demo.registry :as reg]))
(reg/def ::details [:map " fields "])
(reg/def ::text [:map [:text :string] [:a ::details] [:b ::details] [:c ::details]])
(reg/def ::counter [:map [:count :int] [:shared ::details]])
(reg/def ::event [:and [:map [:kind :keyword] [:scope :string]]
                  [:multi {:dispatch :kind} [:text ::text] [:count ::counter]]])
(reg/def ::left [:map [:title :string] [:other {:optional true} ::right]])
(reg/def ::right [:map [:code :int] [:next {:optional true} ::left]])
(reg/def ::recursive [:map [:left ::left] [:right ::right]])"))
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [rules :as r]))
(m/defn render :- :string [event :- ::r/event]
  (case (:kind event) :text (subs (:text event) 0) :count (str (inc (:count event)))))
(m/defn recursive-label :- [:maybe :string] [value :- ::r/recursive]
  (when-let [next (get-in value [:right :next])] (subs (:title next) 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render {:kind :text :scope \"x\" :text \"y\" :a {} :b {} :c {}})
(a/render {:kind :count :scope \"x\" :count 2 :shared {}})
(a/render {:kind :text :scope \"x\" :text 2 :a {} :b {} :c {}})
(a/render {:kind :count :scope \"x\" :count 2})
(a/recursive-label {:left {:title \"x\"} :right {:code 1 :next {:title \"ok\"}}})
(a/recursive-label {:left {:title \"x\"} :right {:code 1 :next {:title 42}}})")
        issues (:diagnostics (check/check-files [client schemas api]
                                               {:macro-contracts
                                                '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                                           :registry-def demo.registry/def}}}))]
    (is (= "map with :kind = :count requires key :shared" (:message (second issues))))
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2741"] ["client.clj" 7 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-string-dispatch-keeps-known-tags-out-of-the-default
  (let [source "(ns typed-events (:require [malli.core :as mc] [malli.experimental :as mu]))
(mu/defn greet [x :- [:map [:type [:= \"greet\"]] [:name :string]]] (:name x))
(mu/defn add [x :- [:map [:type [:= \"add\"]] [:amount :int]]] (inc (:amount x)))
(mu/defn handle [body :- [:multi {:dispatch :type}
                           [\"greet\" [:map [:type :string] [:name :string]]]
                           [\"add\" [:map [:type :string] [:amount :int]]]
                           [::mc/default [:map {:closed true} [:type :string]]]]]
  (case (:type body) \"greet\" (greet body) \"add\" (add body) nil)
  (if (= (:type body) \"greet\") (greet body) nil)
  (case (:type body) \"greet\" (add body) \"other\" (greet body) nil))
(handle {:type \"other\"})
(handle {:type \"greet\"})
(handle {:type \"add\" :amount 1})
(mu/defn fallback [event :- [:multi {:dispatch :type}
                            [\"greet\" [:map [:name :string]]]
                            [::mc/default [:map [:type :string] [:count :int]]]]]
  (case (:type event)
    \"greet\" (greet event)
    (inc (:count event))))
(fallback {:type \"other\" :count 3})
(fallback {:type \"greet\" :count 3})
(fallback {:type \"greet\" :name \"Alex\"})"
        issues (:diagnostics
                (check/check-files [(parse/parse-string "typed_events.clj" source)]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [[10 "TSP2741"] [10 "TSP2741"] [12 "TSP2741"] [21 "TSP2741"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-keyword-dispatch-checks-implicit-map-tags
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [malli.experimental :as m]))
(m/defn render :- :string
  [event :- [:multi {:dispatch :kind}
             [:text [:map [:text :string]]]
             [:count [:map [:count :int]]]
             [:impossible [:map [:kind [:= :other]] [:opaque :boolean]]]]]
  (if (= (:kind event) :text)
    (subs (:text event) 0)
    (str (inc (:count event)))))
(m/defn plain [x :- [:multi {:dispatch :kind} [:row :map]]] x)
(m/defn fallback [x :- [:multi {:dispatch :kind}
                         [:row [:map [:label :string]]]
                         [:malli.core/default [:map [:number :int]]]]] x)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render {:kind :text :text \"ok\"})
(a/render {:kind :count :count 7})
(a/render {:kind :text :count 7})
(a/render {:text \"ok\"})
(a/render {:kind :other :opaque true})
(a/plain {:kind :row})
(a/plain {})
(a/plain {:kind :other})
(a/fallback {:number 7})
(a/fallback {:kind :other :number 7})")
        issues (:diagnostics (check/check-files [client api]
                                                {:macro-contracts
                                                 '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 4 "TSP2741"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 8 "TSP2741"] ["client.clj" 9 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-merge-maps-use-right-requiredness-and-merge-nested-schemas
  (let [schemas (parse/parse-string "rules.clj"
                  "(ns rules (:require [demo.registry :as reg]))
(reg/def ::base [:map [:label :string] [:port :int] [:meta [:map [:region :string] [:owner :keyword]]]])
(reg/def ::settings
  [:merge {:title \"connection\"} [:ref ::base]
   [:map [:port {:optional true} :string] [:meta [:map [:revision :int] [:owner :string]]]]])")
        api (parse/parse-string "api.clj"
              "(ns api (:require [rules :as r] [malli.experimental :as m]))
(m/defn display :- :string [{:keys [label port meta]} :- ::r/settings]
  (str (subs label 0) (or port \"\") (subs (:owner meta) 0) (inc (:revision meta))))
(m/defn bad-return :- ::r/settings [] {:label \"ok\" :meta {:region \"west\" :owner :bad :revision 1}})
(m/defn right-required [v :- [:merge [:map [:host {:optional true} :string]] [:map [:host :keyword]]]] v)
(m/defn opaque [v :- [:merge [:map [:name :string]] [custom/schema]]] v)
(m/defn opaque-or [v :- [:merge [:or [:map [:a :int]] [:map [:a :int]]] [:map [:b :int]]]] v)
(m/defn bare-map [v :- [:merge [:map [:meta [:map [:region :string]]]] [:map [:meta :map]]]] v)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/display {:label \"ok\" :meta {:region \"west\" :owner \"H\" :revision 1}})
(a/display {:label \"ok\" :port \"5432\" :meta {:region \"west\" :owner \"H\" :revision 1}})
(a/display {:label \"ok\" :port 5432 :meta {:region \"west\" :owner \"H\" :revision 1}})
(a/display {:label \"ok\" :meta {:owner \"H\" :revision 1}})
(a/display {:label \"ok\" :meta {:region \"west\" :owner \"H\"}})
(a/right-required {:host :eu})
(a/right-required {})
(a/opaque {})
(a/opaque-or {})
(a/bare-map {:meta {:region \"west\"}})
(a/bare-map {:meta {}})")
        issues (:diagnostics
                (check/check-files [client schemas api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}}))]
    (is (= [["api.clj" 4 "TSP2322"] ["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2741"]
            ["client.clj" 6 "TSP2741"] ["client.clj" 8 "TSP2741"] ["client.clj" 12 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-rational-predicates-check-map-fields-and-tuple-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn amounts :- [:tuple decimal? ratio?]
  [{:keys [amount ratio]} :- [:map [:amount decimal?] [:ratio clojure.core/ratio?]]]
  [amount ratio])
(m/defn numbers :- rational? [value :- rational?] value)
(m/defn wrong :- [:tuple decimal? ratio?] [] [2.0 1/2])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/amounts {:amount 2M :ratio 1/2})
(a/amounts {:amount 2.0 :ratio 1/2})
(a/amounts {:amount 2M :ratio 1})
(a/numbers 5N)
(a/numbers 1/2)
(a/numbers 3.5)")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 6 "TSP2322"] ["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2322"]
            ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest stable-schema-aliases-preserve-their-types-across-namespaces
  (let [base (parse/parse-string "base.clj" "(ns base)
(def Counter [:int {:min 1}])")
        aliases (parse/parse-string "aliases.clj" "(ns aliases (:require [base :as b]))
(def Copy b/Counter)
(def Height pos-int?)
(def Upper (let [string? :any] string?))")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [aliases :as s]))
(m/defn counter [value :- s/Copy] value)
(m/defn height [value :- s/Height] value)
(m/defn shadowed [value :- s/Upper] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/counter 1)
(a/counter 0)
(a/height 7)
(a/height -2)
(a/shadowed :anything)")
        issues (:diagnostics
                (check/check-files [client api aliases base]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-reads-literal-schemas-returned-by-let
  (let [schemas (parse/parse-string "schemas.clj" "(ns schemas)
(def Positive (let [message \"positive\"] [:int {:min 1 :description message :api/regex #\"[1-9][0-9]*\"}]))
(def Shadowed (let [string? (constantly true)] [:fn string?]))
(def Bound (let [lower 1] [:int {:min lower}]))")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [schemas :as s]))
(m/defn counter [value :- s/Positive] value)
(m/defn shadowed [value :- s/Shadowed] value)
(m/defn opaque-bound [value :- s/Bound] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/counter 1))
(a/counter 0)
(a/counter 7N)
(a/counter :wrong)
(a/shadowed 7)
(a/opaque-bound 2)")
        issues (:diagnostics
                (check/check-files [client schemas api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-integer-bounds-read-stable-source-vars
  (let [options (parse/parse-string "options.clj" "(ns options)
(def ^Long columns 24)
(def ^:dynamic *limit* 12)
(def rebound 12)")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [options :as o]))
(def Width [:int {:min 1 :max o/columns}])
(def Shadow (let [columns 50] [:int {:max columns}]))
(m/defn width [value :- Width] value)
(m/defn mutable [value :- [:int {:max o/*limit*}]] value)
(m/defn rebound [value :- [:int {:max o/rebound}]] value)
(m/defn shadow [value :- Shadow] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [options :as o]))
(a/width 1)
(a/width 24)
(a/width 25)
(a/width 0)
(a/width 24N)
(a/mutable 25)
(with-redefs [o/rebound 50] (a/rebound 25))
(a/shadow 25)")
        issues (:diagnostics
                (check/check-files [client api options]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-length-bounds-read-stable-source-vars
  (let [options (parse/parse-string "options.clj" "(ns options)
(def minimum 2)
(def maximum 3)
(def ^:dynamic *maximum* 3)")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [options :as o]))
(m/defn label [value :- [:string {:min o/minimum :max o/maximum}]] value)
(m/defn names [value :- [:vector {:min o/minimum :max o/maximum} :string]] value)
(m/defn dynamic-label [value :- [:string {:max o/*maximum*}]] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [options :as o]))
(a/label \"ab\")
(a/label \"😀\")
(a/label \"a\")
(a/label \"abcd\")
(a/names [\"a\" \"b\"])
(a/names [\"a\"])
(a/names [\"a\" \"b\" \"c\" \"d\"])
(binding [o/*maximum* 4] (a/dynamic-label \"abcd\"))")
        issues (:diagnostics
                (check/check-files [client api options]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP330-01"] ["client.clj" 8 "TSP330-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-regex-schemas-recognize-core-pattern-construction
  (let [patterns (parse/parse-string "patterns.clj" "(ns patterns)
(def Prefix \"^item-\")
(def Label [:re (re-pattern Prefix)])
(def Explicit [:re (clojure.core/re-pattern (str Prefix \"[0-9]+$\"))])
(def Opaque (let [re-pattern identity] [:re (re-pattern \"^item-\")]))")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [patterns :as p]))
(m/defn label [value :- p/Label] value)
(m/defn explicit [value :- p/Explicit] value)
(m/defn opaque [value :- p/Opaque] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label \"item-1\")
(a/label 7)
(a/explicit (StringBuilder. \"item-1\"))
(a/explicit :bad)
(a/opaque 7)")
        issues (:diagnostics
                (check/check-files [client api patterns]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-resolves-stable-regex-pattern-vars
  (let [patterns (parse/parse-string "patterns.clj" "(ns patterns)
(def Label #\"^item-\")
(def Nested [:re Label])
(def Wrapped [:schema #\"^item-\"])
(def Rebound #\"^other-\")")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [patterns :as p]))
(m/defn direct [value :- p/Label] value)
(m/defn explicit [value :- [:re p/Label]] value)
(m/defn nested [value :- p/Nested] value)
(m/defn opaque [value :- [:re p/Wrapped]] value)
(m/defn rebound [value :- p/Rebound] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [patterns :as p]))
(a/direct \"item-1\")
(a/direct 7)
(a/explicit (StringBuilder. \"item-1\"))
(a/explicit :bad)
(a/nested \"item-1\")
(a/nested 7)
(a/opaque :unproved)
(with-redefs [p/Rebound :any] (a/rebound 7))")
        issues (:diagnostics
                (check/check-files [client api patterns]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-function-contracts-dispatch-an-optional-tail
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn run :- :int [f :- [:=> [:catn [:text :string] [:offset [:? :int]]] :int]]
  (+ (f \"label\") (f \"label\" 1)))
(m/defn invalid :- :int [f :- [:-> :string [:? :int] :int]] (f \"label\" :bad))
(m/defn factory :- [:function [:=> [:cat :string [:? :int]] :int] [:-> :int :int :int :int]] []
  (fn ([text] (count text)) ([text n] (count (subs text n))) ([a b c] (+ a b c))))
(m/defn unsupported [f :- [:function [:-> :string [:? :int] :int]
                                     [:-> :string :string :string [:? :int] :int]]] (f :other))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/run (fn ([text] (count text)) ([text n] (count (subs text n)))))
(a/run (fn [text] (count text)))
(inc ((a/factory) \"text\"))
(inc ((a/factory) \"text\" 1))
(inc ((a/factory) 1 2 3))
((a/factory) \"text\" :bad)
((a/factory))")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 4] ["client.clj" 3] ["client.clj" 7] ["client.clj" 8]]
           (mapv (juxt :file (comp :row :pos)) issues))
        (pr-str issues))
    (is (every? #(= :error (:severity %)) issues))))

(deftest malli-sequence-values-validate-an-optional-tail
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn dimension [value :- [:catn [:tag [:= :dimension]] [:target :string]
                                    [:options [:? [:maybe [:map [:stage :int]]]]]]]
  value)
(m/defn layout [value :- [:cat :keyword [:? [:cat :string :int]]]] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/dimension [:dimension \"text\"])
(a/dimension [:dimension \"text\" nil])
(a/dimension [:dimension \"text\" {:stage 1}])
(a/dimension [:dimension \"text\" {:stage \"bad\"}])
(a/dimension [:dimension])
(a/dimension [:dimension \"text\" nil nil])
(a/layout [:grid])
(a/layout [:grid \"main\" 1])
(a/layout [:grid \"main\"])")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [5 6 7 10] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= :error (:severity %)) issues))))

(deftest fixed-malli-sequence-expressions-preserve-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn label :- :string [[text offset] :- [:catn [:text :string] [:offset :int]]]
  (subs text offset))
(m/defn positional [[text tag] :- [:cat :string :keyword]] (str text tag))
(m/defn empty-count [xs :- [:cat]] (count xs))
(m/defn nested [f :- [:=> [:cat [:cat :string :int]] :int]] (f \"text\" 1))
(m/defn wrapped [f :- [:=> [:cat [:schema [:cat :string :int]]] :int]] (f [\"text\" 1]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label [\"text\" 1])
(a/label (list \"text\" 1))
(a/label [\"text\" :bad])
(a/label [\"text\"])
(a/positional [\"text\" :tag])
(a/positional [\"text\" \"tag\"])
(a/empty-count [])
(a/empty-count nil)
(a/nested (fn [text offset] (count (subs text offset))))
(a/wrapped (fn [[text offset]] (count (subs text offset))))")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 5 "TSP210-01"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP330-01"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-regex-schemas-expect-text-on-the-jvm
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn token [value :- [:re {:title \"token\"} #\"^item-\"]] value)
(m/defn token-length :- :int [^CharSequence value :- #\"^item-\"] (.length value))
(m/defn fields [value :- [:map-of [:re \"^x-\"] :string]] value)
(m/defn unknown [value :- [:re (make-pattern)]] value)
(m/defn raw [value :- #\"^item-\"] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/token \"item-1\")
(a/token (StringBuilder. \"item-1\"))
(a/token :item)
(inc (a/token-length (StringBuilder. \"item-1\")))
(a/token-length 7)
(a/fields {\"x-value\" \"valid\"})
(a/fields {:x-value \"invalid-key\"})
(a/unknown :anything)
(a/raw \"item-2\")
(a/raw 7)")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [4 6 8 11] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= :error (:severity %)) issues))))

(deftest malli-bytes-predicate-preserves-the-primitive-array-type
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn first-byte [value :- bytes?] (aget value 0))
(m/defn hand-off :- clojure.core/bytes? [value :- bytes?] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/first-byte (byte-array [1])))
(a/first-byte (int-array [1]))
(a/first-byte \"text\")
(inc (aget (a/hand-off (byte-array [1])) 0))")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-orn-checks-the-values-of-named-alternatives
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(def Route [:orn
            {:title \"route\"}
            [:host {:title \"host\"} [:tuple [:= :host] :string]]
            [:port [:tuple [:= :port] :int]]])
(m/defn route [value :- Route] value)
(m/defn nested [value :- [:map [:route Route]]] value)
(m/defn opaque [value :- [:orn [:port :int] [:custom other/schema]]] value)
(m/defn duplicate [value :- [:orn [:same :int] [:same :string]]] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/route [:host \"west\"])
(a/route [:port 9000])
(a/route [:host 7])
(a/route [:port \"9000\"])
(a/route [:unknown \"west\"])
(a/nested {:route [:port 9000]})
(a/nested {:route [:port \"9000\"]})
(a/opaque :other)
(a/duplicate :other)")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [4 5 6 8] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= :error (:severity %)) issues))))

(deftest malli-schemas-can-reference-stable-literal-vars
  (let [schemas (parse/parse-string "schemas.clj" "(ns schemas)
(def Field :string)
(def Options [:map [:label Field] [:mode {:optional true} :keyword]])
(defonce Nested [:map [:options Options]])
(def ^:dynamic *Dynamic* [:enum :initial])
(def Rebound [:enum :initial])
(def Duplicate [:enum :initial])
(def Duplicate [:enum :other])")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]
                                              [demo.registry :as reg]
                                              [schemas :as schema :refer [Options]]))
(reg/def ::options Options)
(m/defn copy :- ::options [value :- Options] value)
(m/defn nested [value :- schema/Nested] value)
(m/defn dynamic [value :- schema/*Dynamic*] value)
(m/defn rebound [value :- schema/Rebound] value)
(m/defn duplicate [value :- schema/Duplicate] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [schemas :as schema]))
(a/copy {:label \"valid\" :mode :ready})
(a/copy {:label 7})
(a/copy {})
(a/nested {:options {:label \"valid\"}})
(a/nested {:options {:label \"valid\" :mode 7}})
(a/dynamic :other)
(with-redefs [schema/Rebound :any] (a/rebound :other))
(a/duplicate :other)")
        issues (:diagnostics
                (check/check-files [client api schemas]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"] ["client.clj" 6 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-instance-schema-builders-are-read-from-their-source
  (let [factories (parse/parse-string "factories.clj" "(ns factories)
(defn instance-schema [^Class c] [:fn (partial instance? c)])
(def memoized (memoize (fn [^Class c] [:fn {:title \"instance\"} (partial instance? c)])))
(defn rebound [c] [:fn (partial instance? c)])
(defn ^:dynamic *dynamic* [c] [:fn (partial instance? c)])
(defn computed [c] (if (= c Throwable) :any [:fn (partial instance? c)]))")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]
                                              [demo.registry :as reg]
                                              [factories :as schema :refer [instance-schema]]))
(reg/def ::raise [:=> [:cat (schema/memoized Throwable)] :string])
(m/defn run [f :- ::raise] (f (ex-info \"message\" {})))
(m/defn wrong [f :- ::raise] (f \"not an exception\"))
(m/defn show-file [file :- (instance-schema java.io.File)] (str file))
(m/defn dynamic [value :- (schema/*dynamic* Throwable)] value)
(m/defn rebound [value :- (schema/rebound Throwable)] value)
(m/defn computed [value :- (schema/computed Throwable)] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [factories :as schema]))
(a/run (fn [cause] (str (ex-message cause))))
(a/run (fn [_] :wrong))
(a/show-file (java.io.File. \"file\"))
(a/show-file \"file\")
(a/dynamic :allowed)
(with-redefs [schema/rebound (constantly :any)] (a/rebound :allowed))
(a/computed :allowed)")
        issues (:diagnostics
                (check/check-files [client api factories]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}}))]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["factories.clj" 4 "TSP210-01"] ["factories.clj" 5 "TSP210-01"] ["factories.clj" 6 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-instance-schema-builders-support-memoized-class-unions
  (let [factories (parse/parse-string "factories.clj" "(ns factories)
(defn- classes [& allowed]
  [:fn {:title \"allowed classes\"}
   (fn [value] (some (fn [^Class klass] (instance? klass value)) allowed))])
(def memoized (memoize classes))
(def changed (memoize classes))
(defn shadowed [& allowed]
  [:fn (fn [some] (some (fn [^Class klass] (instance? klass some)) allowed))])")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [factories :as schema]))
(m/defn label :- :string [value :- (schema/memoized Throwable String)] (str value))
(m/defn message :- (schema/memoized String) [error :- (schema/memoized Throwable)] (str (ex-message error)))
(m/defn changed [value :- (schema/changed Throwable)] value)
(m/defn shadowed [value :- (schema/shadowed Throwable)] value)
(m/defn unknown [value :- (schema/memoized Throwable (identity String))] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [factories :as schema]))
(a/label \"ok\")
(a/label (ex-info \"ok\" {}))
(a/label :bad)
(a/message \"wrong\")
(with-redefs [schema/changed (constantly :any)] (a/changed :allowed))
(a/shadowed :allowed)
(a/unknown :allowed)")
        issues (:diagnostics (check/check-files [client api factories]
                                               {:macro-contracts
                                                '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["factories.clj" 4 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-instance-selectors-are-explicit-and-require-stable-vars
  (let [helpers (parse/parse-string "helpers.clj" "(ns helpers)
(defn any-match [f coll] (some f coll))")
        source (parse/parse-string "client.clj" "(ns client (:require [helpers :as h] [malli.experimental :as m]))
(defn instances [& classes]
  [:fn (fn [x] (h/any-match (fn [^Class c] (instance? c x)) classes))])
(m/defn message [error :- (instances Throwable)] (str error))
(message :wrong)")
        override (parse/parse-string "override.clj" "(ns override (:require [helpers :as h]))
(alter-var-root #'h/any-match (constantly (constantly true)))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        configured (assoc opts :malli-instance-selectors '#{helpers/any-match})
        diagnostics (fn [files opts] (mapv :code (:diagnostics (check/check-files files opts))))]
    (is (empty? (diagnostics [source helpers] opts)))
    (is (= ["TSP2345"] (diagnostics [source helpers] configured)))
    (is (empty? (diagnostics [source helpers override] configured)))
    (is (= ["TSP9004"] (diagnostics [source helpers] (assoc opts :malli-instance-selectors #{'some}))))))

(deftest malli-fn-schemas-use-supported-unary-predicates
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn message [cause :- [:fn {:error/message \"Throwable required\"} (partial instance? Throwable)]]
  (.getMessage cause))
(m/defn options [value :- [:map [:id {:optional true} [:fn nil?]]]] value)
(m/defn label [value :- [:fn #(or (nil? %) (string? %))]] value)
(defn custom [_] true)
(m/defn opaque [value :- [:fn custom]] value)
(m/defn check-class [value :- [:fn (fn [x] (instance? java.io.File x))]] value)
(m/defn payload :- [:fn some?] [] {:status :ready})
(m/defn non-nil [value :- [:fn some?]] value)")
        shadow (parse/parse-string "shadow.clj" "(ns shadow (:refer-clojure :exclude [partial]) (:require [malli.experimental :as m]))
(defn partial [& _] (constantly true))
(m/defn opaque [value :- [:fn (partial instance? Throwable)]] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [shadow :as shadow]))
(a/message (IllegalArgumentException. \"error\"))
(a/message \"error\")
(a/options {})
(a/options {:id nil})
(a/options {:id 7})
(a/label \"label\")
(a/label nil)
(a/label :wrong)
(a/opaque :anything)
(a/check-class (java.io.File. \"example\"))
(a/check-class \"example\")
(shadow/opaque :anything)
(:status (a/payload))
(a/non-nil false)
(a/non-nil nil)")
        issues (:diagnostics
                (check/check-files [client api shadow]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 3 "TSP7023"] ["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2322"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 12 "TSP2345"] ["client.clj" 16 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-homogeneous-rest-annotations-check-callers
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn total :- :int [label :- :string & numbers :- [:* {:min 1} :int]]
  (apply + numbers))
(m/defn first-number :- :int [label :- :string & numbers :- [:repeat {:min 1} :int]]
  (first numbers))
(m/defn first-label :- :string [& [label] :- [:+ :string]] label)
(m/defn packed [label :- :string & pairs :- [:* [:cat :int :keyword]]] pairs)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/total \"label\")
(a/total \"label\" 7 9)
(a/total \"label\" 7 :invalid)
(a/first-number \"label\")
(a/first-number \"label\" 7)
(a/first-label)
(a/first-label \"label\" \"extra\")
(a/packed \"label\" 7 :key)")
        opts '{:macro-contracts {malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        diagnostics (:diagnostics (check/check-files [client api] opts))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest malli-named-arrow-arguments-are-positional
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn run :- :int [f :- [:=> [:catn [:label :string] [:offset nil :int]] :int]] (f \"sample\" 1))
(m/defn wrong :- :int [f :- [:=> [:catn [:label :string] [:offset :int]] :int]] (f :wrong 1))
(m/defn factory :- [:=> [:catn {:title \"measure\"} [:label {:title \"label\"} :string]] :int]
  [] (fn [text] (count (subs text 0))))
(m/defn variadic [f :- [:=> [:catn [:values [:* :int]]] :int]] (f 1 2))
(m/defn duplicate [f :- [:=> [:catn [:same :string] [:same :int]] :int]] (f :unknown))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/run (fn [text offset] (count (subs text offset))))
(a/run (fn [text offset] (subs text offset)))
((a/factory) \"label\")
((a/factory) :wrong)
((a/factory))")
        issues (:diagnostics
                (check/check-files [client api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 3 "TSP2345"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-function-alternatives-remain-distinct-across-namespaces
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [malli.experimental :as m] [demo.registry :as reg]))
(reg/def ::convert [:function [:-> :int :string] [:=> [:cat :string :int] :int]])
(m/defn convert :- :string [f :- ::convert] (f 1))
(m/defn bad-input :- :int [f :- ::convert] (f :wrong 1))
(m/defn bad-count [f :- ::convert] (f 1 2 3))
(m/defn make-converter :- ::convert [] (fn ([n] (str n)) ([^String label ^long n] (+ (.length label) n))))
(m/defn incomplete :- ::convert [] (fn [n] (str n)))
(m/defn duplicate [f :- [:function [:-> :string :int] [:-> :int :string]]] (f :unmodeled))
(m/defn no-args :- :int [f :- [:-> :int]] (f))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs ((a/make-converter) 7) 0)
(inc ((a/make-converter) \"label\" 1))
(subs ((a/make-converter) \"label\" 1) 0)
((a/make-converter) \"wrong\")
((a/make-converter))
(a/convert (fn [n] (str n)))
(inc (a/no-args (constantly 7)))")
        result (check/check-files [client api]
                                  {:macro-contracts
                                   '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}})
        issues (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [["api.clj" 4 "TSP2345"] ["api.clj" 5 "TSP2554"] ["api.clj" 7 "TSP2322"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2554"]
            ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest malli-bare-positional-schemas-accept-zero-arguments
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn run :- :int [f :- [:=> :cat :int]] (f))
(m/defn wrong [f :- [:=> :catn :int]] (f 1))
(m/defn factory :- [:function [:=> :cat :string] [:=> [:cat :int] :int]]
  [] (fn ([] \"none\") ([value] (inc value))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/run (constantly 8))
(a/run (fn [value] value))
(subs ((a/factory)) 0)
(inc ((a/factory) 1))
((a/factory) \"wrong\")")
        result (check/check-files [client api]
                                  {:macro-contracts
                                   '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}})
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [["api.clj" 3 "TSP2554"] ["client.clj" 3 "TSP2554"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) errors))
        (pr-str (:diagnostics result)))))

(deftest malli-fixed-arrow-types-check-callbacks-and-returned-functions
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [malli.experimental :as m]))
(m/defn run :- :int [measure :- [:=> [:cat :string] :int]] (measure \"sample\"))
(m/defn bad-input :- :int [measure :- [:=> [:cat :string] :int]] (measure 7))
(m/defn factory :- [:=> [:cat nil :string] :int] [] (fn [value] (count value)))
(m/defn wrong-result :- [:=> [:cat :string] :int] [] (fn [_] :wrong))
(m/defn empty-args :- :int [f :- [:=> [:cat] :int]] (f))
(m/defn variadic [f :- [:=> [:cat [:* :string]] :int]] (f \"left\" \"right\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/run count))
(a/run (fn [] 1))
(a/run (fn [text] (subs text 0)))
(inc ((a/factory) \"string\"))
((a/factory) :wrong)
((a/factory))
(inc (a/empty-args (constantly 7)))
(a/variadic (fn [& _] 7))")
        result (check/check-files [client api]
                                  {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}})
        issues (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [["api.clj" 3 "TSP2345"] ["api.clj" 5 "TSP2322"] ["client.clj" 3 "TSP2554"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest malli-callback-arity-errors-point-to-the-parameter-schema
  (let [schemas (parse/parse-string "rules.clj" "(ns rules (:require [demo.registry :as reg]))
(reg/def ::measure [:=> [:cat :int] :int])")
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [rules :as r]))
(m/defn invoke [f :- [:=> [:cat :int] :int]] (f))
(m/defn valid [f :- [:=> [:cat] :int]] (f))
(m/defn one [f :- ::r/measure] (f 1))
(m/defn two [f :- ::r/measure] (f 2))
(m/defn shadow [f :- ::r/measure] (let [f (fn [a b] a)] (f)))
(m/defn wrong [f :- ::r/measure] (f))
(m/defn either [f :- [:or ::r/measure [:=> [:cat :int] :int]]] (f))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/invoke (fn [] 1))
(a/valid (fn [] 1))
(a/one (fn [] 1))
(a/two (fn [] 2))
(a/one (fn [x] x))")
        opts '{:macro-contracts {malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                        :registry-def demo.registry/def}}}
        issues (:diagnostics (check/check-files [client api schemas] opts))]
    (is (= (repeat 7 "TSP2554") (map :code issues)) (pr-str issues))
    (is (= [["api.clj" 2 2 22] ["api.clj" 6 nil nil] ["api.clj" 7 7 21] ["api.clj" 8 8 22] ["client.clj" 2 2 22]
            ["client.clj" 4 4 19] ["client.clj" 5 5 19]]
           (mapv (fn [{:keys [file pos related]}]
                   (let [schema (:pos (first related))]
                     [file (:row pos) (:row schema) (:col schema)])) issues)))
    (is (= (repeat 6 ["api.clj" "Malli callback schema"])
           (map (juxt :file :message) (keep (comp first :related) issues))))
    (is (= [nil nil ["rules.clj" 2] nil nil ["rules.clj" 2] ["rules.clj" 2]]
           (mapv (fn [issue]
                   (when-let [note (second (:related issue))]
                     [(:file note) (get-in note [:pos :row])])) issues)) (pr-str issues))))

(deftest malli-and-keeps-small-conjuncts-after-a-large-reference
  (let [slots (apply str (for [i (range 525)] (str " [:slot" i " {:optional true} :int]")))
        schemas (parse/parse-string "rules.clj"
                  (str "(ns rules (:require [demo.registry :as reg]))
(reg/def ::large [:map [:id {:optional true} [:maybe :int]]" slots "])
(reg/def ::identified [:and ::large [:map [:id [:int {:min 1}]]]])
(reg/def ::explicit-first [:and [:map [:id [:int {:min 1}]]] ::large])"))
        api (parse/parse-string "api.clj"
              "(ns api (:require [rules :as r] [malli.experimental :as m]))
(m/defn id-number :- :int [{:keys [id]} :- ::r/identified] (inc id))
(m/defn id-first :- :int [{:keys [id]} :- ::r/explicit-first] (inc id))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/id-number {:id 1})
(a/id-number {})
(a/id-number {:id nil})
(a/id-number {:id 0})
(a/id-first {:id 1})
(a/id-first {:id 0})")
        issues (:diagnostics
                (check/check-files [client api schemas]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}}))]
    (is (= [["client.clj" 3 "TSP2741"] ["client.clj" 4 "TSP2322"]
            ["client.clj" 5 "TSP2322"] ["client.clj" 7 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-merge-reapplies-conjuncts-to-the-merged-map-prefix
  (let [schemas (parse/parse-string "rules.clj"
                  "(ns rules (:require [demo.registry :as reg]))
(reg/def ::base [:and
  [:and [:map [:priority :int] [:score :int]] [:map [:score [:int {:min 1}]]]]
  [:fn vendor/valid-score?]])
(reg/def ::settings [:merge [:ref ::base]
  [:and [:map [:priority {:optional true} :string] [:extra :int]] [:map [:extra [:int {:max 4}]]]]])")
        api (parse/parse-string "api.clj"
              "(ns api (:require [rules :as r] [malli.experimental :as m]))
(m/defn score :- :int [{:keys [priority score extra]} :- ::r/settings]
  (when priority (subs priority 0))
  (+ score extra))
(m/defn nested [v :- [:merge [:map [:item [:and [:map [:val :int]] [:map [:val :int]]]]]
                           [:map [:item [:map [:val :string]]]]]] v)
(m/defn opaque [v :- [:merge [:and [:fn vendor/predicate?] [:map [:score :int]]] [:map [:extra :int]]]] v)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/score {:score 1 :extra 2})
(a/score {:score 1 :extra 4 :priority \"high\"})
(a/score {:score 1 :extra 2 :priority 1})
(a/score {:score 0 :extra 2})
(a/score {:score 1 :extra 5})
(a/score {:score 1})
(a/nested {:item {:val \"value\"}})
(a/opaque {})")
        issues (:diagnostics
                (check/check-files [client schemas api]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                               :registry-def demo.registry/def}}}))]
    (is (= [["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2322"] ["client.clj" 6 "TSP2322"]
            ["client.clj" 7 "TSP2741"] ["client.clj" 8 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-defmethod-bodies-use-the-multimethod-spec-across-files
  (let [macro (parse/parse-string "demo/malli.clj"
                "(ns demo.malli (:refer-clojure :exclude [defmethod]))
(defmacro defmethod [& _] nil)")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def :label/kind #{\"label\"})
(s/def :count/kind #{\"count\"})
(s/def ::label string?)
(s/def ::amount int?)
(s/def ::label-message (s/keys :req-un [:label/kind ::label]))
(s/def ::count-message (s/keys :req-un [:count/kind ::amount]))
(s/fdef render :args (s/cat :event (s/or :label ::label-message :count ::count-message)) :ret string?)
(defmulti render :kind)
(s/fdef clip :args (s/alt :full (s/cat :x string?) :start (s/cat :x string? :n int?)) :ret string?)
(defmulti clip (fn [& _] :label))")
        methods (parse/parse-string "methods.clj"
                  "(ns methods (:require [api :as a] [demo.malli :as m]))
(m/defmethod a/render \"label\" :- :string [{:keys [label]} :- :map] (subs label 0))
(m/defmethod a/render \"count\" :- :string [{:keys [amount]} :- :map] (str (inc \"wrong\")))
(m/defmethod a/clip :label :- :string \"Clip a label\" {}
  ([x :- :string] (subs x 0))
  ([x :- :string n :- :int] (subs x n)))
(m/defmethod a/render :unsupported :- :string :opaque)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/render {:kind \"label\" :label \"ok\"}) 0)
(a/render {:kind \"label\" :label 5})
(a/clip \"ok\")
(a/clip \"ok\" 1)")
        issues (:diagnostics
                (check/check-files [client api methods macro]
                                   {:macro-contracts '{demo.malli/defmethod {:shape :malli-defmethod}}}))]
    (is (= [["client.clj" 3 "TSP2345"] ["methods.clj" 3 "TSP2345"] ["methods.clj" 7 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-defmethod-schemas-check-bodies-and-results
  (let [macro (parse/parse-string "demo/malli.clj"
                "(ns demo.malli (:refer-clojure :exclude [defmethod]))
(defmacro defmethod [& _] nil)")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [demo.registry :as reg]))
(reg/def ::label [:map [:text :string]])
(s/fdef label :args (s/cat :text string?) :ret string?)
(defn label [text] (subs text 0))
(defmulti render :kind)
(s/fdef status :args (s/cat :value int?) :ret (s/or :ok string? :error keyword?))
(defmulti status (constantly :default))")
        methods (parse/parse-string "methods.clj"
                  "(ns methods (:require [api :as a] [demo.malli :as m]))
(m/defmethod a/render :label :- :string [{:keys [text]} :- [:ref ::a/label]] (a/label text))
(m/defmethod a/render :wrong-return :- :string [_ :- :map] :bad)
(m/defmethod a/render :wrong-call :- :string [value :- :int] (a/label value))
(m/defmethod a/status :default :- :string [value :- :any] (if (pos-int? value) \"ok\" :negative))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/status 1)
(a/status \"wrong\")")
        issues (:diagnostics
                (check/check-files [client api methods macro]
                                   {:macro-contracts
                                    '{demo.malli/defmethod {:shape :malli-defmethod :read-schemas? true
                                                            :registry-def demo.registry/def}}}))]
    (is (= [["client.clj" 3 "TSP2345"] ["methods.clj" 3 "TSP2322"] ["methods.clj" 4 "TSP2345"]
            ["methods.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #", Malli\)" (:message (last issues))))))

(deftest malli-collection-annotations-check-kind-and-elements
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn normalize :- [:vector :string] [words :- [:sequential :string]]
  (mapv #(subs % 0) words))
(m/defn tags :- [:set :keyword] [labels :- [:set :keyword]] labels)
(m/defn invalid :- [:vector :string] [] [42])
(m/defn opaque [words :- [:vector custom/schema]] words)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/normalize [\"a\"])
(a/normalize (list \"a\"))
(a/normalize #{\"a\"})
(a/normalize [42])
(a/tags #{:ready})
(a/tags #{\"ready\"})
(subs (nth (a/normalize [\"ok\"]) 0 \"unknown\") 0)
(a/opaque [:custom])
(a/opaque (list :custom))")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 5 "TSP2322"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-or-annotations-preserve-supported-alternatives
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn display :- :string [value :- [:or :string :int]]
  (if (string? value) (subs value 0) (str (inc value))))
(m/defn nullable :- [:or :nil :keyword] [flag :- :boolean]
  (when flag :ready))
(m/defn invalid :- [:or :string :int] [] :bad)
(m/defn opaque [value :- [:or :string custom/schema]] value)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/display \"value\")
(a/display 7)
(a/display :wrong)
(let [x (a/nullable true)] (when (some? x) (name x)))
(a/display 7N)
(a/opaque :unknown)")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 6 "TSP2322"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-enum-annotations-check-calls-and-case-coverage
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn render :- :string [mode :- [:enum :ready (quote waiting) false nil]]
  (case mode :ready \"ready\" waiting \"waiting\" false \"off\" nil \"unset\"))
(m/defn incomplete :- :string [mode :- [:enum :ready :waiting]]
  (case mode :ready \"ready\"))
(m/defn digits [number :- [:enum 5]] number)
(def tag :custom)
(m/defn opaque [mode :- [:enum tag :ready]] mode)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/render :ready)
(a/render 'waiting)
(a/render false)
(a/render nil)
(a/render :unknown)
(a/digits 5N)
(a/digits 5.0)
(a/opaque :custom)")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 5 "TSP8001"] ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-tuple-annotations-check-width-and-positions-across-files
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn render :- :string [[label amount] :- [:tuple :string :int]]
  (str (subs label 0) (inc amount)))
(m/defn pair :- [:tuple :string :int] [label :- :string]
  [label 2])
(m/defn invalid :- [:tuple :string :int] [] [\"only\"])
(m/defn empty-tuple :- [:tuple] [] [])
(m/defn with-properties [value :- [:tuple {:title \"test\"} :string]] value)
(m/defn partial [value :- [:tuple :string custom/schema]] value)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/render [\"text\" 2])
(a/render [\"text\"])
(a/render [2 \"text\"])
(a/render (list \"text\" 2))
(subs (nth (a/pair \"ok\") 0) 0)
(inc (nth (a/pair \"ok\") 1))
(nth (a/empty-tuple) 0)
(a/with-properties [\"text\"])
(a/partial [\"text\" :custom])
(a/partial [:wrong :custom])")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 6 "TSP330-01"] ["client.clj" 3 "TSP330-01"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 8 "TSP330-02"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-map-of-annotations-check-keys-values-and-lookups
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn count-points :- :int [scores :- [:map-of :keyword :int]]
  (int (inc (get scores :points 0))))
(m/defn flags :- [:map-of :string :boolean] [request-id :- :string]
  {request-id true})
(m/defn invalid :- [:map-of :string :int] [] {1 2})
(m/defn partial [values :- [:map-of :keyword custom/schema]] values)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/count-points {:points 2})
(a/count-points {})
(a/count-points {\"points\" 2})
(a/count-points {:points \"wrong\"})
(a/count-points nil)
(when (get (a/flags \"req\") \"req\" false) :ok)
(inc (get (a/flags \"req\") \"req\" false))
(a/partial {:key :custom})
(a/partial {\"bad-key\" :custom})")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 6 "TSP2322"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest filters-can-look-up-keys-from-the-same-persistent-map
  (let [source (parse/parse-string
                "api.clj"
                "(ns api (:require [malli.experimental :as m]))
(m/defn matching [labels :- [:map-of [:maybe :keyword] :string]]
  [(filter (fn [k] (subs (get labels k) 0)) (keys labels))
   (filterv #(subs (get labels %1) 0) (keys labels))
   (into #{} (filter #(subs (get labels %) 0)) (keys labels))
   (filter (fn [k] (let [labels (dissoc labels k)] (subs (get labels k) 0))) (keys labels))
   (filter (fn [k] (let [k :unrelated] (subs (get labels k) 0))) (keys labels))
   (filter (fn [k] (if k (recur nil) (subs (get labels k) 0))) (keys labels))
   (into #{} (comp (map (constantly :unrelated)) (filter #(subs (get labels %) 0))) (keys labels))])
(m/defn nullable [labels :- [:map-of :keyword [:maybe :string]]]
  (filter #(subs (get labels % \"fallback\") 0) (keys labels)))
(m/defn different-maps [wanted :- [:map-of :keyword :string] inputs :- [:map-of :keyword :string]]
  (filter #(subs (get wanted %) 0) (keys inputs)))")
        opts {:strict-nil true
              :macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        issues (:diagnostics (check/check-files [source] opts))]
    (is (= [[6 "TSP2531"] [7 "TSP2531"] [8 "TSP2531"] [9 "TSP2531"]
            [11 "TSP2531"] [13 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-enums-can-use-literal-collections-with-into
  (let [api (parse/parse-string "api.clj"
                               "(ns api (:require [malli.experimental :as m] [demo.registry :as r]))
(def choices #{:alpha :beta})
(def ^:dynamic mutable-choices #{:old})
(r/def ::choice (into [:enum {:decode/api keyword}] choices))
(m/defn choose :- ::choice [x :- ::choice] x)
(m/defn fixed [x :- (into [:enum :custom] [:alpha :beta])] x)
(m/defn unstable [x :- (into [:enum] mutable-choices)] x)")
        client (parse/parse-string "client.clj"
                                  "(ns client (:require [api :as a]))
(a/choose :alpha)
(a/choose :missing)
(a/fixed :custom)
(a/fixed :missing)
(a/unstable :new)")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                          :registry-def demo.registry/def}}}
        issues (:diagnostics (check/check-files [client api] opts))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest keyword-dispatch-narrows-a-declared-malli-method-input
  (let [file (parse/parse-string
              "models.clj"
              "(ns models (:require [demo.malli :as m] [demo.registry :as r]))
(r/def ::tag [:or [:map [:type [:= :table]] [:table-id :int]]
                 [:map [:type [:enum \"query\" 'card]] [:url :string]]])
(defmulti render (fn [{tag :type :as _record}] (keyword tag)))
(m/defmethod render :table :- :int [{:keys [table-id]} :- ::tag] (inc table-id))
(m/defmethod render :query :- :string [{:keys [url]} :- ::tag] (subs url 0))
(m/defmethod render :card :- :string [{:keys [url]} :- ::tag] (subs url 0))
(defmulti explicit #(keyword (:type %)))
(m/defmethod explicit :table :- :int [{:keys [table-id]} :- ::tag] (inc table-id))
(defmulti opaque (fn [{:keys [keyword type]}] (keyword type)))
(m/defmethod opaque :table :- :int [{:keys [table-id]} :- ::tag] (inc table-id))")
        opts {:macro-contracts '{demo.malli/defmethod {:shape :malli-defmethod :read-schemas? true
                                                      :registry-def demo.registry/def}}}
        issues (:diagnostics (check/check-files [file] opts))]
    (is (= [[11 "TSP210-01"] [11 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-collection-annotations-preserve-min-and-max
  (let [source (parse/parse-string
                 "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn first-label :- :string
  [words :- [:sequential {:min 1 :max 2} :string]]
  (subs (nth words 0) 0))
(m/defn one-entry :- :int
  [scores :- [:map-of {:min 1 :max 1} :keyword :int]]
  (int (count scores)))
(m/defn empty-labels :- [:vector {:min 1} :string] [] [])
(m/defn empty-set [labels :- [:set {:max 0} :string]] labels)
(def upper 2)
(m/defn dynamic-bounds [labels :- [:vector {:max upper} :string]] labels)")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [api :as a]))
(a/first-label [\"one\"])
(a/first-label (list \"one\" \"two\"))
(a/first-label [])
(a/first-label [\"one\" \"two\" \"three\"])
(a/one-entry {:score 1})
(a/one-entry {:score 1 :total 2})
(a/empty-set #{})
(a/empty-set #{\"one\"})
(a/dynamic-bounds [\"one\"])")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 8 "TSP330-01"] ["client.clj" 4 "TSP330-01"] ["client.clj" 5 "TSP330-01"]
            ["client.clj" 7 "TSP330-01"] ["client.clj" 9 "TSP330-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-string-contracts-use-proved-substring-lengths
  (let [limits (parse/parse-string "limits.clj" "(ns limits)\n(def prefix-length 3)")
        source (parse/parse-string
                "api.clj"
                "(ns api (:require [limits :as limits] [malli.experimental :as m]))
(m/defn prefix :- [:string {:min 3 :max 3}] [text :- :string]
  (subs text 0 limits/prefix-length))
(m/defn tail :- [:string {:min 1 :max 3}] [text :- [:string {:min 3 :max 5}]]
  (subs text 2))
(m/defn unicode :- [:string {:min 2 :max 2}] []
  (subs \"😊!\" 0 2))
(m/defn too-long :- [:string {:max 2}] [text :- :string]
  (subs text 0 3))
(m/defn dynamic :- [:string {:min 1}] [text :- :string start :- :int]
  (subs text start))")
        result (check/check-files [source limits]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}})
        issues (:diagnostics result)]
    (is (= [[9 "TSP2322"] [11 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:string-length} (:reasons (last issues))))))

(deftest malli-registry-annotations-resolve-across-namespaces
  (let [registry (parse/parse-string "registry.clj"
                   "(ns registry (:refer-clojure :exclude [def]))
(defmacro def [& _] nil)")
        schema (parse/parse-string "schema.clj"
                 "(ns schema (:require [registry :as r]))
(r/def ::mode \"Modes\" [:enum :ready :off])
(r/def ::label :string)
(r/def ::entry [:map [:label ::label] [:mode ::mode]])
(r/def ::ambiguous :string)
(r/def ::ambiguous :int)
(r/def ::recursive ::recursive)")
        source (parse/parse-string "api.clj"
                 "(ns api (:require [schema :as s] [malli.experimental :as m]))
(m/defn render :- :string [{:keys [label mode]} :- ::s/entry]
  (str (subs label 0) (case mode :ready \"!\" :off \".\")))
(m/defn incomplete :- :string [mode :- ::s/mode] (case mode :ready \"ready\"))
(m/defn ambiguous [value :- ::s/ambiguous] value)
(m/defn recursive [value :- ::s/recursive] value)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render {:label \"Start\" :mode :ready})
(a/render {:label 42 :mode :ready})
(a/render {:label \"Start\" :mode :wrong})
(a/render {:mode :off})")
        result (check/check-files [client source schema registry]
                                  {:macro-contracts
                                   '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                             :registry-def registry/def}}})
        issues (:diagnostics result)]
    (is (= [["api.clj" 4 "TSP8001"] ["client.clj" 3 "TSP2322"]
            ["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (doseq [sym ['api/ambiguous 'api/recursive]]
      (is (= t/unknown (get-in result [:env :vars sym :type :arities 0 :params 0]))))))

(deftest malli-builtin-annotations-preserve-maps-and-qualified-names
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn key-namespace :- :string [data :- :map value :- :qualified-keyword]
  (subs (namespace value) 0))
(m/defn symbol-namespace :- :string [value :- :qualified-symbol]
  (subs (namespace value) 0))
(m/defn wrong :- :map [] [])
(m/defn present :- :some [value :- :some] value)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/key-namespace {} :app/start)
(a/key-namespace [] :app/start)
(a/key-namespace {} :start)
(a/symbol-namespace 'app/start)
(a/symbol-namespace 'start)
(a/present false)
(a/present nil)")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 6 "TSP2322"] ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-int-annotations-check-inclusive-numeric-bounds
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn port :- [:int {:min 0 :max 7 :error/message \"port outside bounds\"}]
  [value :- [:int {:min 0 :max 7}]]
  value)
(m/defn below :- [:int {:max -1}] [value :- [:int {:max -1}]] value)
(m/defn invalid :- [:int {:min 0 :max 7}] [] 8)
(m/defn top [value :- [:int {:min 9223372036854775807}]] value)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/port 0)
(a/port 7)
(a/port -1)
(a/port 8)
(a/port 5N)
(a/below -1)
(a/below 0)
(a/top 9223372036854775807)")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 6 "TSP2322"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-equality-annotations-preserve-literal-tuple-tags
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn accept :- :int
  [[tag n] :- [:tuple [:= :inline] :int]]
  (case tag :inline n))
(m/defn flag [value :- [:= false]] value)
(m/defn absent [value :- [:= nil nil]] value)
(m/defn invalid :- [:= :inline] [] :other)
(m/defn lower [value :- [:enum nil :a]] value)
(m/defn empty-tuple [value :- [:tuple nil]] value)
(m/defn compared [value :- [:= {} 5]] value)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/accept [:inline 3])
(a/accept [:other 3])
(a/flag false)
(a/flag true)
(a/absent nil)
(a/absent false)
(a/lower :a)
(a/lower nil)
(a/empty-tuple [])
(a/empty-tuple [nil])
(a/compared 5N)
(a/compared 5.0)")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["api.clj" 7 "TSP2322"] ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 11 "TSP330-01"] ["client.clj" 13 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malli-and-annotations-preserve-known-conjuncts
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [malli.experimental :as m]))
(m/defn display :- :string
  [{:keys [label]} :- [:and {:error/message \"input\"} [:map [:label :string]] [:fn some?]]]
  (subs label 0))
(m/defn bounded [value :- [:and [:int {:min 1 :max 8}] [:int {:min 3 :max 5}]]] value)
(m/defn enriched [value :- [:and :map [:map [:label :string]]]] value)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/display {:label \"ok\"})
(a/display {})
(a/display {:label :bad})
(a/bounded 3)
(a/bounded 5)
(a/bounded 2)
(a/bounded 6)
(a/enriched {})
(a/enriched {:label \"ok\"})")
        issues (:diagnostics
                (check/check-files [client source]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [["client.clj" 3 "TSP2741"] ["client.clj" 4 "TSP2322"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest qualified-core-defn-keeps-its-rule-with-a-local-malli-defn
  (let [source (parse/parse-string
                "source.clj"
                "(ns fixture.declarations (:refer-clojure :exclude [defn])
  (:require [clojure.core :as core]))
(defmacro defn [& forms] forms)
(core/defn ordinary [] (inc \"bad\"))
(fixture.declarations/defn annotated [] (inc \"bad\"))")
        ds (:diagnostics
            (check/check-files [source]
                               {:macro-contracts '{fixture.declarations/defn {:shape :malli-defn}}}))]
    (is (= [[4 "TSP2345"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-wrapper-bodies-use-their-original-positions
  (let [r (checked "\n(time (inc \"bad\"))
(clojure.core/future (inc \"bad\") :done)
(lazy-seq (inc \"bad\") nil)
(lazy-seq 42)
(time)")
        ds (:diagnostics r)]
    (is (= [[5 12 "TSP2345"] [6 27 "TSP2345"] [7 16 "TSP2345"]
            [8 11 "TSP2345"] [9 1 "TSP2554"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) ds))
        (pr-str ds))))

(deftest core-wrapper-types-reflect-when-their-bodies-run
  (let [r (checked "\n(count (lazy-seq (map inc [1 2])))
(second (lazy-seq (map inc [1 2])))")]
    (is (= ["2" "3"] (mapv #(main/type-at r "app.clj" % 1) [5 6]))))
  (let [r (checked "\n(time :done)
(future :done)
(future (throw (Exception.)))
(lazy-seq (map inc [1 2]))
(lazy-seq nil)
(lazy-seq (throw (Exception.)))
(time (throw (Exception.)))
(let [time (fn [x y] y)] (time 1 :local))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= [":done" "java.util.concurrent.Future" "java.util.concurrent.Future"
            "(s/coll-of #{2 3} :kind seq?)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq?)" "t/never" ":local"]
           (mapv #(main/type-at r "app.clj" % 1) (range 5 13))))))

(deftest with-test-exposes-wrapped-definitions-across-namespaces
  (let [api (parse/parse-string
             "api.clj"
             "(ns sample.api (:require [clojure.test :as test :refer [with-test]]
                                       [clojure.spec.alpha :as s]))
(s/fdef echo :args (s/cat :x string?) :ret string?)
(test/with-test (defn echo [x] x)
  (echo \"ok\")
  (echo 42))
(with-test (defn answer [] 42)
  (def delayed :test-only))
(clojure.test/with-test (defn upper [^String x] (.toUpperCase x)))
(with-test)")
        client (parse/parse-string
                "client.clj"
                "(ns sample.client (:require [sample.api :as api :refer [answer]]))
(api/echo \"ok\")
(api/echo 42)
(answer)
(api/answer 1)
(api/upper \"ok\")
(api/upper 1)
api/delayed")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 6 "TSP2345"]
            ["api.clj" 10 "TSP2554"]
            ["client.clj" 3 "TSP2345"]
            ["client.clj" 5 "TSP2554"]
            ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP721-01"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest conditional-steps-check-reachable-calls-in-source-order
  (let [r (checked "\n(cond-> 1 true (+ \"bad\"))
                       (cond->> \"bad\" true (+ 1))
                       (cond-> 1 false (+ \"skipped\") true inc)
                       (cond-> 1 true inc (inc \"bad test\") inc)
                       (let [__threaded \"bad\"] (cond-> 1 true (+ __threaded)))")
        ds (:diagnostics r)]
    (is (= (repeat 4 "TSP2345") (mapv :code ds)) (pr-str ds))
    (is (= [5 6 8 9] (mapv (comp :row :pos) ds)))
    (is (= 19 (get-in ds [0 :pos :col]))))
  (is (= #{"TSP2554"} (codes (checked "(cond-> 0 true)")))))

(deftest threaded-value-does-not-shadow-source-names
  (let [r (checked "\n(defn __threaded {:t/sig '[:-> string?]} [] \"abc\")
(->> 1 (subs (__threaded)))
(let [__threaded \"abc\" __threaded_0 \"def\"]
  (->> 1 (subs (str (subs __threaded 0) (subs __threaded_0 0)))))
(->> \"bad\" (subs (__threaded)))")]
    (is (= ["string?" "\"bcdef\""]
           (mapv #(main/type-at r "app.clj" % 1) [6 7])))
    (is (= [[9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest nil-threading-stops-when-no-input-can-reach-the-next-step
  (let [file (parse/parse-string
              "thread.clj"
              "(ns thread)
(some-> nil (as-> value (subs \"text\" :bad)))
(some->> nil (do (subs \"text\" :bad)))
(some-> 1 (as-> value nil) (as-> value :unreachable))
(some-> (Exception.) throw (as-> value :unreachable))
(defn with-nil-path {:t/sig '[boolean? :-> nil?]} [flag]
  (some-> (if flag nil (Exception.)) throw (as-> value :unreachable)))
(some-> false (as-> value (subs \"text\" :bad)))
(some->> 0 (do (subs \"text\" :bad)))")]
    (doseq [strict-nil [false true]]
      (let [result (check/check-files [file] {:strict-nil strict-nil})
            diagnostics (:diagnostics result)]
        (is (= [[8 "TSP2345"] [9 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics))
        (is (= ["nil?" "nil?" "nil?" "t/never" "nil?"]
               (mapv #(main/type-at result "thread.clj" %1 %2)
                     [2 3 4 5 7] [1 1 1 1 3])))))))

(deftest conditional-thread-joins-shapes-and-uses-branch-narrowing
  (let [r (checked "\n(defn thread-value {:t/sig '[(t/or nil? string?) :-> (t/or nil? int?)]}
                          [s] (cond-> s (some? s) count))
                       (defn options {:t/sig '[boolean? :-> map?]}
                          [flag] (cond-> {} flag (assoc :added 1) true (assoc :required \"yes\")))
                       (defn join-types {:t/sig '[boolean? :-> (t/or string? int?)]}
                          [flag] (cond->> 1 flag str))
                       (cond-> :identity)")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= "(s/nilable int?)" (main/type-at r "app.clj" 6 31)))
    (is (= "(t/or (s/keys :req [:added :required]) (s/keys :req [:required]))"
           (main/type-at r "app.clj" 8 34)))
    (is (= "#{\"1\" 1}" (main/type-at r "app.clj" 10 34)))
    (is (= ":identity" (main/type-at r "app.clj" 11 24)))))

(deftest qualified-aliased-and-referred-bodies
  (doseq [head '[system/defstart sys/defstart defstart]]
    (let [r (checked (str "(" head " [ctx config] (query ctx \"sql\"))"))]
      (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))
  (is (empty? (:diagnostics (checked "(sys/defstop [ctx state] (query ctx \"sql\") 42)"))))
  (is (empty? (:diagnostics (checked "(sys/defstart [ctx config])")))))

(deftest body-errors-are-not-hidden
  (doseq [body ["(sys/defstart [ctx config] (query ctx 42))"
                "(system/defstart [ctx config] (query config \"sql\"))"
                "(sys/defstop [ctx state] (query ctx 42))"]]
    (is (seq (:diagnostics (checked body))) body))
  (is (contains? (codes (checked "(sys/defstart [ctx config] (query ctx 42))")) "TSP2345"))
  (is (contains? (codes (checked "(sys/defstart [ctx config] 42)")) "TSP2322"))
  (is (contains? (codes (checked "(sys/defstart [ctx config] (:typo ctx) nil)")) "TSP2339")))

(deftest arglists-defn-registers-generated-function-signatures
  (let [dsl (parse/parse-string "dsl.clj" "(ns dsl)
(defmacro define [fname & arities]
  `(defn ~fname ~@(for [params arities] `(~params 1))))
(defmacro schema [& _])")
        api (parse/parse-string "api.clj" "(ns api (:require [dsl :as d]))
(d/schema :outputs/score :int)
(d/define score [value] [value options & more])
(d/define invalid [left] [right])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/score :item))
(inc (a/score :item {} :extra))
(subs (a/score :item) 0)
(a/score)")
        options {:macro-contracts
                 {'dsl/define {:shape :arglists-defn :read-schemas? true
                               :registry-def 'dsl/schema :return-schema-ns "outputs"}}}
        issues (:diagnostics (check/check-files [client api dsl] options))]
    (is (= [["api.clj" 4 "TSP610-02"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest malformed-shape-fails-closed
  (doseq [body ["(sys/defstart ctx nil)" "(sys/defstart [ctx] nil)"
                "(sys/defstart [ctx cfg extra] nil)" "(sys/defstart [ctx ctx] nil)"
                "(sys/defstart [{:keys [db]} cfg] nil)" "(sys/defstart [ctx &] nil)"
                "(sys/defstart [foo/ctx cfg] nil)" "(sys/defstart)"]]
    (is (contains? (codes (checked body)) "TSP7032") body)))

(deftest malformed-config-fails-closed
  (doseq [cs [nil [] {'defstart contract}
              {'system/defstart (assoc contract :expand 'evil/run)}
              {'system/defstart (dissoc contract :ret)}
              {'system/defstart (assoc contract :shape :anything)}
              {'system/defstart (assoc contract :bindings '(map?))}
              {'system/defstart (assoc contract :bindings ['bogus?])}
              {'system/defstart (assoc contract :ret :missing/type)}
              {'system/defstart (assoc contract :ret '(t/or map? :missing/type))}
              {'system/defstart {:shape :malli-defn :private? :yes}}
              {'system/defstart {:shape :malli-defn :read-schemas? :yes}}
              {'system/defstart {:shape :malli-defn :registry-def 'unqualified}}
              {'system/defstart {:shape :malli-defn :expand 'evil/run}}
              {'clojure.core/let contract}]]
    (is (contains? (codes (checked "" cs)) "TSP9004") (pr-str cs))))

(deftest lexical-shadowing-and-opt-in
  (is (empty? (:diagnostics
               (checked "(let [defstart (fn [n] n)] (defstart 42))"))))
  (let [r (check/check-files
           [(parse/parse-string "system.clj" "(ns system) (defmacro defstart [& xs] (throw (Exception. \"never run\")))")
            (parse/parse-string "app.clj" (str prelude "(sys/defstart [ctx cfg] 42)"))] {})]
    (is (contains? (codes r) "TSP7031"))
    (is (not (contains? (codes r) "TSP2322")))))

(deftest no-namespace-loading-or-macro-execution
  (let [r (checked "(missing.vendor/lifecycle [ctx cfg] (query ctx 42))"
                   {'missing.vendor/lifecycle contract})]
    (is (nil? (find-ns 'missing.vendor)))
    (is (contains? (codes r) "TSP2345")))
  (let [r (check/check-files
           [(parse/parse-string "system.clj"
              "(ns system) (defmacro defstart [& xs] (throw (Exception. \"must not expand\")))")
            (parse/parse-string "app.clj" (str prelude "(sys/defstart [ctx cfg] (query ctx 42))"))]
           {:macro-contracts contracts})]
    (is (contains? (codes r) "TSP2345"))
    (is (not (contains? (codes r) "TSP7031")))))

(def ^:private spec-guard-provider
  "(ns fixture.guard-api (:require [clojure.spec.alpha :as s]))
(s/def ::method #{:get :post})
(s/def ::request (s/keys :req-un [::method]))
(defn accept [ctx request] request)
(defmacro install [ctx {_method :method :as request}]
  `(let [result# (s/conform ~::request ~request)]
     (if (s/invalid? result#)
       (throw (ex-info \"Invalid request\" (s/explain-data ~::request ~request)))
       (accept ~ctx ~request))))")

(deftest macro-reexports-preserve-source-spec-checks
  (let [provider (parse/parse-string "provider.clj" spec-guard-provider)
        bridge (parse/parse-string "bridge.clj"
                                   "(ns fixture.bridge (:require [fixture.guard-api :as g]
                                                                  [potemkin :refer [import-macro]]))
(import-macro g/install activate)")
        facade (parse/parse-string "facade.clj"
                                   "(ns fixture.facade (:require [fixture.bridge :as b]
                                                                  [potemkin :as p]))
(p/import-vars [b activate])")
        client (parse/parse-string "client.clj"
                                   "(ns client (:require [fixture.facade :as f :refer [activate]]))
(activate {} {:method :get})
(f/activate {} {:method :trace})
(f/activate {})")
        ds (:diagnostics (check/check-files [client facade bridge provider] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest macros-inside-top-level-do-retain-their-contracts
  (let [provider (parse/parse-string
                  "portable.cljc"
                  "(ns portable (:require [clojure.spec.alpha :as s]))
(s/def ::kind #{:live})
(defn accept [kind] kind)
#?(:clj
   (do
     (defmacro discard [_] :done)
     (do
       (defmacro validate-kind [kind]
         `(let [value# (s/conform ~::kind ~kind)]
            (if (s/invalid? value#)
              (throw (ex-info \"bad kind\" (s/explain-data ~::kind ~kind)))
              (accept ~kind))))))
   :cljs (defmacro cljs-only [_] :cljs))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [portable :as p]))
#'p/discard
(p/discard (inc \"syntax\"))
(p/validate-kind :live)
(p/validate-kind :typo)
(p/cljs-only :value)")
        ds (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["client.clj" 3 "TSP7031"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2305"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest macros-in-load-time-let-are-visible-across-namespaces
  (let [provider (parse/parse-string
                  "portable.cljc"
                  "(ns portable)
#?(:clj
   (let [{:keys [answer]} {:answer :done}]
     (do
       (let [result answer]
         (defmacro ignore-form [_] result))
       (let [defmacro (constantly nil) shadowed nil]
         (defmacro shadowed [] :unused))))
   :cljs (defmacro cljs-only [_] :cljs))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [portable :as p]))
#'p/ignore-form
(p/ignore-form (inc \"unevaluated\"))
(p/shadowed)
(p/cljs-only :value)")
        ds (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["client.clj" 3 "TSP7031"] ["client.clj" 4 "TSP2305"] ["client.clj" 5 "TSP2305"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest checks-let-macros-that-return-their-first-form
  (let [provider (parse/parse-string
                  "runner.clj"
                  "(ns runner)
(defmacro prog1 [value & body]
  `(let [~'<> ~value] ~@body ~'<>))
(defmacro other [value & body]
  `(let [~'<> ~value] ~@body nil))")
        facade (parse/parse-string
                "facade.clj"
                "(ns facade (:require [runner :as impl] [potemkin :as p]))
(p/import-macro impl/prog1 first-result)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [runner :as r] [facade :as f]))
(inc (r/prog1 41 (str <>)))
(subs (f/first-result \"abc\" (count <>)) 0)
(let [<> 41] (inc (r/prog1 <> (str <>))))
(let [<> 41] (r/prog1 \"abc\" (inc <>)))
(inc (r/prog1 \"abc\" nil))
(r/prog1)
(defn stop {:t/sig '[:-> int?]} [] (r/prog1 \"abc\" (throw (Exception.))))
(r/other 1 (inc \"opaque\"))")
        ds (:diagnostics (check/check-files [client facade provider] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2554"] ["client.clj" 9 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-checks-literal-branches-and-preserves-opaque-pattern-syntax
  (let [provider (parse/parse-string
                  "provider.clj"
                  "(ns provider (:require [clojure.core.match :as m]))
(defn label [value]
  (m/match [value] [(:or :left :right)] \"found\" :else \"absent\"))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [provider :as p] [clojure.core.match :refer [match]]))
(subs (p/label :left) 0)
(inc (p/label :other))
(inc (match [:left] [(:or :left :right)] 41 :else (inc \"unreachable\")))
(match [:left] [:left] (inc \"branch\") :else 0)
(match (inc \"input\") _ 0)
(match [1] [(value :guard odd?)] (inc \"opaque\") :else 0)")
        ds (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-rows-bind-values-across-columns
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.core.match :as m]))
(defn answer []
  (m/match [:left 42]
    [:right _] (inc \"unreachable\")
    [:left n] n
    :else nil))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.core.match :as m]))
(inc (a/answer))
(subs (a/answer) 0)
(m/match [:left \"bad\"] [:left value] (inc value) :else 0)
(let [expected :right] (m/match [:left] [expected] (inc \"unreachable\") :else :else))
(m/match [:left :right] [x x] (inc \"opaque\") :else :else)")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-set-patterns-compare-the-whole-set
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.core.match :as m]))
(defn label []
  (m/match [#{:left :right}] [#{:left :right}] \"match\" :else 42))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.core.match :as m]))
(subs (a/label) 0)
(inc (a/label))
(m/match [:left] [#{:left :right}] (inc \"unreachable\") :else 0)
(m/match [#{}] [#{}] 0 :else (inc \"unreachable\"))
(m/match [7N] [7] (inc \"numeric\") :else 0)
(m/match [\\a] [\\a] 0 :else 1)")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-compares-an-existing-local-without-rebinding
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.core.match :as m]))
(defn count-matching []
  (let [expected :left]
    (m/match [:left 42] [expected n] n :else (inc \"unreachable\"))))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.core.match :as m]))
(inc (a/count-matching))
(subs (a/count-matching) 0)
(let [expected :left] (m/match [:left] [expected] (inc \"bad\") :else 0))
(let [expected nil] (m/match [nil] [expected] 0 :else (inc \"unreachable\")))
(defn unknown-tag [flag]
  (let [expected (if flag :left :right)]
    (m/match [:left] [expected] 0 :else (inc \"reachable\"))))")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-vector-patterns-use-tuple-types
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.core.match :as m] [clojure.spec.alpha :as s]))
(s/fdef number-from :args (s/cat :input (s/tuple #{:value} int?)))
(defn number-from [input]
  (m/match input [:value n] n :else (inc \"unreachable\")))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.core.match :as m]))
(inc (a/number-from [:value 42]))
(subs (a/number-from [:value 42]) 0)
(m/match [[[:value \"bad\"]]] [[[:value n]]] (inc n) :else 0)
(m/match (list :value \"bad\") [:value n] (inc n) :else 0)
(m/match [[:value]] [[:value n]] (inc \"wrong size\") :else 0)
(m/match [[1] [2]] [[x] [x]] (inc \"opaque\") :else 0)")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 7 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-guards-narrow-the-bound-value
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.core.match :as m]))
(defn label [value]
  (m/match [value] [text :guard string?] (subs text 0) :else \"fallback\"))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.core.match :as m]))
(subs (a/label 42) 0)
(inc (a/label :none))
(m/match [\"bad\"] [(text :guard string?)] (inc text) :else 0)
(m/match [5] [(text :guard string?)] (inc \"unreachable\") :else 0)
(m/match [nil] [_ :guard some?] (inc \"unreachable\") :else 0)
(let [string? number?] (m/match [5] [text :guard string?] text :else 0))")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 7 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-set-guards-use-the-truth-of-the-looked-up-element
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.core.match :as m]))
(defn label [value]
  (m/match [value] [text :guard #{\"ok\" \"ready\"}] (subs text 0) :else \"fallback\"))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.core.match :as m]))
(subs (a/label :other) 0)
(inc (a/label \"ok\"))
(m/match [false] [_ :guard #{false nil :ok}] (inc \"unreachable\") :else 0)
(m/match [nil] [_ :guard #{false nil :ok}] (inc \"unreachable\") :else 0)
(m/match [:ok] [_ :guard #{false nil :ok}] (inc \"bad\") :else 0)
(m/match [:ok] [_ :guard #{}] (inc \"unreachable\") :else 0)")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-reuses-checked-guard-facts-across-namespaces
  (let [api (parse/parse-string
             "api.clj"
             "(ns api)
(defn ready? [x] (and (string? x) (not= \"\" x)))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.core.match :as m]))
(defn render [x]
  (m/match [x] [text :guard a/ready?] (subs text 0) :else \"fallback\"))
(m/match [\"ok\"] [text :guard a/ready?] (inc text) :else 0)
(m/match [42] [text :guard a/ready?] (inc \"unreachable\") :else 0)
(with-redefs [a/ready? (constantly true)]
  (m/match [42] [text :guard a/ready?] (inc \"opaque\") :else 0))")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 7 "TSP7031"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-checks-supported-rows-alongside-opaque-rows
  (let [file (parse/parse-string
              "client.clj"
              "(ns client (:require [clojure.core.match :as m] [clojure.string :as s]))
(m/match [\"key\"]
  [_ :guard s/blank?] (inc \"opaque\")
  [\"key\"] (inc \"bad\")
  :else 0)
(m/match [\"key\"]
  [\"key\"] 0
  [_ :guard s/blank?] (inc \"unreachable\")
  :else 0)")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[2 "TSP7031"] [4 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest core-match-map-patterns-use-spec-fields-and-key-presence
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.core.match :as m] [clojure.spec.alpha :as s]))
(s/def ::tag #{:value})
(s/def ::value int?)
(s/fdef value-from :args (s/cat :opts (s/keys :req-un [::tag ::value])))
(defn value-from [opts]
  (m/match opts {:tag :value :value n} n :else (inc \"unreachable\")))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.core.match :as m]))
(inc (a/value-from {:tag :value :value 42}))
(subs (a/value-from {:tag :value :value 42}) 0)
(m/match [{:value \"bad\"}] [{:value n}] (inc n) :else 0)
(m/match [{}] [{:tag n}] (inc \"missing\") :else 0)
(m/match [{:tag nil}] [{:tag nil}] 0 :else (inc \"unreachable\"))
(m/match [{}] [{:tag :clojure.core.match/not-found}] (inc \"sentinel\") :else 0)
(m/match [{:tag :clojure.core.match/not-found}] [{:tag n}] (inc \"absent\") :else 0)")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest explicit-macro-contracts-on-the-reexport-take-precedence
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(defmacro run [[binding] & body] `(let [~binding \"ready\"] ~@body))")
        facade (parse/parse-string "facade.clj" "(ns facade (:require [provider :as p]
                                                                 [potemkin :refer [import-macro]]))
(import-macro p/run inherited)
(import-macro p/run override)")
        client (parse/parse-string "client.clj" "(ns client (:require [facade :as f]))
(f/inherited [text] (subs text 0))
(f/inherited [text] (inc text))
(f/override [text] (subs text 0))
(f/override [text] (count text))")
        opts '{:macro-contracts {provider/run {:shape :binding-body :bindings [string?] :ret any?}
                                facade/override {:shape :binding-body :bindings [string?] :ret string?}}}
        ds (:diagnostics (check/check-files [client facade provider] opts))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest static-spec-macro-argument-checks-work-across-namespaces
  (let [provider (parse/parse-string "provider.clj" spec-guard-provider)
        client (parse/parse-string "client.clj"
                                   "(ns client (:require [fixture.guard-api :as g :refer [install]]
                                                         [clojure.spec.alpha :as s]))
(g/install {} {:method :get})
(g/install {} {:method :trace})
(install {} {})
(install {})
(defn inbound [request] (install {} request))
(let [install (fn [_ request] request)] (install {} {:method :trace}))
(with-redefs [s/conform (fn [_ x] x)] (g/install {} {:method :trace}))")
        result (check/check-files [client provider] {})
        issues (:diagnostics result)]
    (is (= {:spec :fixture.guard-api/request :index 1 :arity 2}
           (get-in result [:env :spec-macro-contracts 'fixture.guard-api/install])))
    (is (= [[4 15 "TSP2322" :error] [5 13 "TSP2741" :error] [6 1 "TSP2554" :error]
            [7 37 "TSP210-01" :warning] [9 40 "TSP7031" :warning]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code :severity) issues))
        (pr-str issues))
    (is (= issues (:diagnostics (check/check-files [provider client] {}))))
    (is (= "t/unknown" (main/type-at result "client.clj" 3 1)))
    (is (= {:cast 0 :any 0 :ignore 0} (:trust result)))
    (is (nil? (find-ns 'fixture.guard-api)))))

(deftest unsupported-spec-templates-retain-the-macro-warning
  (let [client (parse/parse-string "client.clj"
                                   "(ns client (:require [fixture.guard-api :as g]))
(g/install {} {:method :trace})")]
    (doseq [source [(str/replace spec-guard-provider "(s/invalid? result#)" "(s/invalid? different#)")
                    (str/replace spec-guard-provider "~::request" "~(identity ::request)")
                    (str/replace spec-guard-provider "(accept ~ctx ~request)" "(accept ~ctx ~@request)")
                    (str/replace spec-guard-provider "(throw (ex-info" "(do (ex-info")
                    (str/replace spec-guard-provider "(s/conform" "(custom/conform")
                    (str/replace spec-guard-provider "[ctx {_method" "[ctx & {_method")
                    (str spec-guard-provider "\n(defmacro install [& forms] (throw (Exception. \"opaque\")))")]]
      (let [result (check/check-files [client (parse/parse-string "provider.clj" source)] {})]
        (is (= ["TSP7031"] (mapv :code (:diagnostics result))) (pr-str (:diagnostics result)))
        (is (empty? (get-in result [:env :spec-macro-contracts])))))))

(deftest binding-body-contracts-check-leading-and-optional-expressions
  (let [source "(ns app (:require [db :as db] [clojure.spec.alpha :as s]))
(s/def :app/text string?)
(db/hook :user [{:keys [text]}] (subs text 0))
(db/hook :user [{:keys [text]}] (inc text))
(db/hook 12 [{:keys [text]}] (subs text 0))
(db/transaction [conn] (subs conn 0))
(db/transaction [conn 12 {:strict true}] (subs conn 0))
(db/transaction [conn \"wrong\"] (subs conn 0))
(db/transaction [conn 12 {} :extra] (inc \"not checked\"))
(db/hook :user [37] (inc \"not checked\"))
(db/transaction [] \"implicit connection\")"
        opts '{:macro-contracts
               {db/hook {:shape :binding-body :leading [keyword?] :bindings [(s/keys :req-un [:app/text])]
                         :destructure? true :ret string?}
                db/transaction {:shape :binding-body :bindings [string?] :options [int? map?] :min-bindings 0 :ret string?}}}
        result (check/check-files [(parse/parse-string "app.clj" source)] opts)]
    (is (= [[4 "TSP2322"] [4 "TSP2345"] [5 "TSP2345"] [8 "TSP2345"] [9 "TSP7032"] [10 "TSP7032"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest malli-endpoints-can-describe-coercion-of-absent-parameter-maps
  (let [source "(ns api (:require [framework :as f] [schema.registry :as r]))
(r/def ::sort-key [:map [:sort {:default \"name\"} :string]])
(r/def ::tag [:map [:tag {:optional true} [:maybe :string]]])
(f/defendpoint :get \"/list\" [_ {:keys [sort tag]} :- [:maybe [:merge ::sort-key ::tag]]]
  [(subs sort 0) (subs tag 0)])
(r/def ::transformed [:map {:decode/normalize (constantly nil)} [:sort :string]])
(f/defendpoint :get \"/custom\" [_ {:keys [sort]} :- [:maybe ::transformed]]
  (subs sort 0))
(f/defendpoint :get \"/outer-custom\" [_ {:keys [sort]} :- [:maybe {:decode/normalize (constantly nil)} ::sort-key]]
  (subs sort 0))"
        contract '{:shape :malli-defendpoint :read-schemas? true :registry-def schema.registry/def}
        checked (fn [opts]
                  (check/check-files [(parse/parse-string "api.clj" source)]
                                     {:macro-contracts {'framework/defendpoint opts}}))
        before (checked contract)
        after (checked (assoc contract :coerce-nil-maps? true))
        locations (fn [result] (mapv (juxt :code (comp :row :pos) (comp :col :pos)) (:diagnostics result)))]
    (is (= [["TSP2531" 5 10] ["TSP2531" 5 24] ["TSP2531" 8 9] ["TSP2531" 10 9]] (locations before))
        (pr-str (:diagnostics before)))
    (is (= [["TSP2531" 5 24] ["TSP2531" 8 9] ["TSP2531" 10 9]] (locations after))
        (pr-str (:diagnostics after)))))

(deftest configured-methodical-method-bodies-respect-lexical-bindings
  (let [source "(ns app (:require [methodical.core :as m]))
(m/defmethod render :primary [^String value]
  (if next-method (next-method value) (subs value 0)))
(m/defmethod render :around :primary :logging \"log nested\"
  ([^String value] (next-method (subs value 0)))
  ([^String value ^long n] (inc value)))
(m/defmethod render :after :primary [^String value]
  (subs value 0))
(m/defmethod render :primary [42] (inc \"not checked\"))
(m/defmethod render :around :primary ::invalid-key [value] value)"
        options '{:macro-contracts {methodical.core/defmethod {:shape :methodical-defmethod}}}
        result (check/check-files [(parse/parse-string "app.clj" source)] options)]
    (is (= [[6 "TSP2345"] [9 "TSP7032"] [10 "TSP7032"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest configured-methodical-methods-locate-unknown-inputs
  (let [source "(ns example (:require [methodical.core :as m]))
(m/defmethod render :typed [^long n] (inc n))
(m/defmethod render :bad [^String n] (inc n))
(m/defmethod render :primary [n] (inc n) (dec n))
(m/defmethod render :before :primary [{:keys [n]}] (inc n))
(m/defmethod render :around :primary [x & more] (inc (first more)))"
        opts '{:macro-contracts {methodical.core/defmethod {:shape :methodical-defmethod}}}
        diagnostics (:diagnostics (check/check-files [(parse/parse-string "example.clj" source)] opts))]
    (is (= [[3 "TSP2345"] [4 "TSP210-01"] [4 "TSP210-01"] [5 "TSP210-01"] [6 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics)))
    (is (nil? (:unknown-origin (first diagnostics))))
    (is (= [[:untyped-parameter "n" 4 31] [:untyped-parameter "n" 4 31]
            [:untyped-parameter-pattern nil 5 39] [:untyped-rest-element "more" 6 43]]
           (mapv (fn [{:keys [unknown-origin]}]
                   (let [{:keys [reason symbol pos]} unknown-origin]
                     [reason symbol (:row pos) (:col pos)]))
                 (rest diagnostics))))))

(deftest incomplete-malli-dispatch-retains-proved-non-nil-elements
  (let [large-union (apply str (repeat 520 " :int"))
        row (str "[:merge [:map [:payload [:or " large-union "]]] [:map [:kind [:= :data]]]]")
        variant (fn [other]
                  (str "[:multi {:dispatch :kind} [:data " row "] " other "]"))
        source (str "(ns app (:require [malli.experimental :as m]))\n"
                    "(m/defn retain-first :- [:vector {:min 1} :any]\n"
                    "  [rows :- [:sequential {:min 1} " (variant "[:other [:map [:kind [:= :other]]]]") "]]\n"
                    "  (into [] (keep-indexed (fn [index row] (when (zero? index) row))) rows))\n"
                    "(m/defn nullable-first :- [:vector {:min 1} :any]\n"
                    "  [rows :- [:sequential {:min 1} " (variant "[nil :nil]") "]]\n"
                    "  (into [] (keep-indexed (fn [index row] (when (zero? index) row))) rows))")
        opts '{:macro-contracts {malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        result (check/check-files [(parse/parse-string "app.clj" source)] opts)
        diagnostics (:diagnostics result)]
    (is (= [[7 "TSP330-01"]] (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest malli-map-utilities-preserve-schema-entry-constraints
  (let [source (parse/parse-string
                "api.clj"
                "(ns api (:require [malli.experimental :as m] [malli.util :as u]
                                   [demo.registry :as r]))
(def retained [:name :count])
(def ^:dynamic dynamic-keys [:name])
(r/def ::settings [:map {:closed true} [:id :int] [:name :string] [:count {:optional true} :int]])
(r/def ::writable (u/dissoc ::settings :id))
(r/def ::sliced (u/select-keys ::settings retained))
(m/defn writable [{:keys [name]} :- ::writable] (subs name 0))
(m/defn sliced [options :- ::sliced] options)
(m/defn none [options :- (u/select-keys ::settings [])] options)
(m/defn open [options :- (malli.util/dissoc [:map [:id :int] [:name :string]] :id)] options)
(m/defn dynamic [options :- (u/select-keys ::settings dynamic-keys)] options)
(m/defn options [options :- (u/dissoc ::settings :id {})] options)
(r/def ::shadowed (let [select-keys some-other-function] (select-keys ::settings [:name])))
(m/defn shadowed [options :- ::shadowed] options)
(m/defn predicate [options :- (u/dissoc [:and [:map [:name :string]] some?] :id)] options)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a]))
(a/writable {:name \"x\"})
(a/writable {:name \"x\" :id 3})
(a/writable {:count 3})
(a/sliced {:name \"x\" :count \"bad\"})
(a/sliced {:name \"x\" :count 10})
(a/none {})
(a/none {:name \"x\"})
(a/open {:name \"x\" :id \"allowed by the open schema\"})
(a/dynamic {})
(a/options {})
(a/shadowed {})
(a/predicate {})")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                          :registry-def demo.registry/def}}}
        run (fn [files] (->> (:diagnostics (check/check-files files opts))
                             (filter #(and (= "client.clj" (:file %)) (= :error (:severity %))))
                             (mapv (juxt (comp :row :pos) :code))))]
    (is (= [[3 "TSP2353"] [4 "TSP2741"] [5 "TSP2322"] [8 "TSP2353"]]
           (run [client source])))
    (let [override (parse/parse-string "dev.clj" "(ns dev (:require [malli.util :as u]))
(defn with-custom-schema-operator []
  (with-redefs [u/dissoc (fn [schema key] schema)] :done))")]
      (is (= [[5 "TSP2322"] [8 "TSP2353"]] (run [client source override]))))))

(deftest regex-returns-use-the-implementation-string-type
  (let [file (parse/parse-string "paths.clj" "(ns paths (:require [malli.experimental :as m]))
(def Path [:re #\"^.*/$\"])
(m/defn use-string [s :- :string] (subs s 0))
(m/defn valid-path :- Path [x]
  (if (nil? x) \"/default/\" (format \"/%s/\" x)))
(m/defn builder-path :- Path [] (StringBuilder. \"/default/\"))
(m/defn rebound-path :- Path [] (str \"/default/\"))
(use-string (valid-path nil))
(use-string (valid-path :project))
(use-string (builder-path))
(with-redefs [rebound-path builder-path]
  (use-string (rebound-path)))")
        entries (:diagnostics
                 (check/check-files [file] {:macro-contracts
                                           '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [[10 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) entries))
        (pr-str entries))))

(deftest top-level-jvm-body-splicing-exposes-declared-vars
  (let [wrappers (parse/parse-string "wrappers.cljc" "(ns wrappers)
(defmacro jvm [& body] (when (not (:ns &env)) `(do ~@body)))
(defmacro disabled [& body] (when (:ns &env) `(do ~@body)))
(defmacro replaced [& body] `(do ~@body))
(alter-var-root #'replaced (constantly (constantly nil)))")
        source (parse/parse-string "provider.cljc" "(ns provider (:require [wrappers :as w]))
(w/jvm
  (defmacro expand [x] x)
  (defn label ^String [s] (str s)))
(w/disabled (defn never-defined [] 42))
(w/replaced (defn also-absent [] 99))")
        consumer (parse/parse-string "consumer.clj" "(ns consumer (:require [provider :as p]))
(p/label 7)
(p/label)
(p/never-defined)
(p/also-absent)")
        files [wrappers source consumer]
        diagnostics (:diagnostics (check/check-files files {}))
        configured (:diagnostics (check/check-files files {:lint-as '{wrappers/jvm clojure.core/let}}))]
    (is (= [[3 "TSP2554"] [4 "TSP2305"] [5 "TSP2305"]]
           (mapv (juxt (comp :row :pos) :code)
                 (filter #(and (= "consumer.clj" (:file %)) (= :error (:severity %))) diagnostics)))
        (pr-str diagnostics))
    (is (some #(and (= "consumer.clj" (:file %)) (= 2 (get-in % [:pos :row])) (= "TSP2305" (:code %)))
              configured)
        (pr-str configured))))

(deftest body-wrappers-stop-when-their-bodies-change-the-macro-root
  (let [file (parse/parse-string "wrappers.clj" "(ns wrappers)
(defmacro body [& forms] `(do ~@forms))
(body (alter-var-root #'body (constantly (constantly nil))))
(body (defn absent [] :never))
(wrappers/absent)")
        diagnostics (:diagnostics (check/check-files [file] {}))]
    (is (= [[5 "TSP2305"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))))


(def ^:dynamic ^:private *work-context* nil)

(deftest ordered-work-keeps-context-and-input-order
  (let [thread (Thread/currentThread)
        original (.getContextClassLoader thread)
        loader (proxy [ClassLoader] [original])
        inputs (range 128)]
    (try
      (.setContextClassLoader thread loader)
      (binding [*work-context* :caller]
        (is (= (mapv (fn [i] [i :caller loader]) inputs)
               (parallel/ordered-mapv
                (fn [i] [i *work-context* (.getContextClassLoader (Thread/currentThread))])
                inputs))))
      (finally (.setContextClassLoader thread original)))))

(deftest repeated-malli-roots-keep-their-registries
  (let [schemas (parse/parse-string "roots.clj" "(ns roots
  (:require [numeric.registry :as numeric] [text.registry :as text]))
(numeric/def :schema/value :int)
(text/def :schema/value :string)")
        api (parse/parse-string "values.clj" "(ns values
  (:require [numeric.dsl :as numeric] [text.dsl :as text]))
(numeric/defn number-value :- :schema/value [value :- :schema/value] value)
(text/defn text-value :- :schema/value [value :- :schema/value] value)")
        opts {:macro-contracts
              '{numeric.dsl/defn {:shape :malli-defn :read-schemas? true :registry-def numeric.registry/def}
                text.dsl/defn {:shape :malli-defn :read-schemas? true :registry-def text.registry/def}}}
        report (fn [text]
                 (let [client (parse/parse-string "client.clj"
                                                   (str "(ns client (:require [values :as v]))\n"
                                                        "(inc (v/number-value 1))\n"
                                                        "(v/text-value " text ")"))]
                   (:diagnostics (check/check-files [client api schemas] opts))))]
    (is (empty? (report "\"value\"")))
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (report "1"))))))

(deftest setting-result-gaps-point-to-the-declaration
  (let [api (parse/parse-string "api.clj" "(ns api (:require [framework :refer [defsetting]] [clojure.spec.alpha :as s]))
(defsetting port \"Port\" :type :integer :default 80)
(defsetting custom \"Custom\" :type :boolean :getter (fn [] \"x\"))
(defsetting raw \"Raw\" :type :json)
(defsetting inherited \"Inherited\" :base {:type :integer})
(defsetting write \"Write\" :setter (fn [x] x))
(defsetting explicit \"Explicit\" :getter (fn [] 1))
(s/fdef explicit :args (s/cat) :ret int?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/custom))
(subs (a/custom) 0)
(inc (a/raw))
(inc (a/inherited))
(inc (a/write! 1))
(subs (a/explicit) 0)
(subs (a/port) 0)
(inc (a/explicit))
(inc (a/port))")
        run (fn [files enabled?]
              (:diagnostics
               (check/check-files files {:macro-contracts {'framework/defsetting
                                                           {:shape :setting-accessors :read-types? enabled?}}})))]
    (doseq [files [[api client] [client api]]]
      (let [ds (run files true)
            origins (keep :unknown-origin ds)]
        (is (= (concat (repeat 5 "TSP210-01") ["TSP2345" "TSP2345"]) (map :code ds)))
        (is (every? #(= "api.clj" (:file %)) origins))
        (is (= (first origins) (second origins)))
        (is (= [[:unresolved-setting-getter "api/custom" 3 52]
                [:unresolved-setting-getter "api/raw" 4 29]
                [:unresolved-setting-getter "api/inherited" 5 41]
                [:unresolved-setting-setter "api/write!" 6 35]]
               (mapv (juxt :reason :symbol (comp :row :pos) (comp :col :pos)) (distinct origins)))))
      (let [ds (run files false)
            origins (keep :unknown-origin ds)]
        (is (= 7 (count origins)))
        (is (every? #(and (= :setting-type-reading-disabled (:reason %)) (= 13 (:col (:pos %)))) origins))
        (is (= [7] (map (comp :row :pos) (filter #(= "TSP2345" (:code %)) ds))))))))

(deftest direct-function-macros-use-the-callees-argument-and-return-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :x int?) :ret string?)
(defn label [x] (str x))
(defn pass [x] x)
(defmacro tag [x] `(label ~x))
(defmacro same [v] `(pass ~v))")
        facade (parse/parse-string "facade.clj" "(ns facade (:require [api :as a]))
(defmacro chain [x] `(a/tag ~x))
(defmacro tags [& xs] `(a/label ~@xs))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [facade :refer [chain tags]]))
(subs (chain 1) 0)
(inc (a/tag 1))
(chain \"bad\")
(tags 1 2)
(inc (a/same 1))
(inc (a/same \"bad\"))
(let [chain (fn [x] x)] (subs (chain \"ok\") 0))")
        result (check/check-files [client facade api] {})]
    (is (= [[3 6 "TSP2345"] [4 8 "TSP2345"] [5 1 "TSP2554"] [7 6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics result))) (pr-str (:diagnostics result)))
    (is (= "string?" (main/type-at result "client.clj" 2 7)))
    (is (= "1" (main/type-at result "client.clj" 6 6)))
    (is (empty? (:diagnostics
                 (check/check-files [api (parse/parse-string "use.clj" "(ns use (:require [api :as a])) (inc (a/tag \"override\"))")]
                                    {:macro-contracts '{api/tag {:shape :expression-args :sig [string? :-> int?]}}}))))))

(deftest opaque-macro-templates-do-not-inherit-a-function-contract
  (let [file (parse/parse-string "templates.clj" "(ns templates)
(defn label [x] (str x))
(defn- hidden [x] (str x))
(defn replaced [x] (str x))
(defn replaced [x] x)
(defmacro packed [x] `[label ~x])
(defmacro twice [x] `(label ~x ~x))
(defmacro extra [x] `(label :prefix ~x))
(defmacro computed [x] `(label ~(str x)))
(defmacro private-target [x] `(hidden ~x))
(defmacro multiple [x] `(replaced ~x))
(packed 1)
(twice 1)
(extra 1)
(computed 1)
(private-target 1)
(multiple 1)")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= (mapv #(vector % "TSP7031") (range 12 18))
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest malli-enums-from-stable-map-keys
  (let [opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                          :registry-def demo.registry/def}}}
        api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [demo.registry :as r]))
(def modes {:read (Object.) :write nil})
(def ^:dynamic changing {:read 1})
(r/def ::mode (into [:enum {:error/message \"unknown mode\"}] (keys modes)))
(m/defn run [mode :- ::mode] mode)
(m/defn inline [mode :- (into [:enum] (keys {\"fast\" true}))] mode)
(m/defn dynamic [mode :- (into [:enum] (keys changing))] mode)
(m/defn computed [mode :- (into [:enum] (keys {(keyword \"read\") 1}))] mode)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/run :read)
(api/run :unknown)
(api/inline \"fast\")
(api/inline \"slow\")
(api/dynamic :other)
(api/computed :other)")
        errors (fn [files]
                 (->> (:diagnostics (check/check-files files opts))
                      (filter #(= :error (:severity %)))
                      (mapv (juxt :file (comp :row :pos) :code))))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]] (errors [api client])))
    (is (empty? (errors [api client (parse/parse-string "other.clj"
                                                         "(ns other) (alter-var-root #'clojure.core/keys identity)")])))))

(deftest keyword-dispatch-on-the-matching-row
  (let [file (parse/parse-string "dispatch.clj" "(ns dispatch (:require [malli.experimental :as m]))
(def Row [:or [:map {:closed true} [:kind [:= :a]] [:a :int]] [:map {:closed true} [:kind [:= :b]] [:b :int]]])
(m/defn own [{:keys [kind] :as row} :- Row] (inc (kind row)))
(m/defn matched [{:keys [kind]} :- Row other :- [:maybe Row]]
  (when (= kind (:kind other)) (inc (kind other))))
(m/defn unrelated [{:keys [kind]} :- Row other :- Row] (inc (kind other)))
(m/defn different [{:keys [kind]} :- Row other :- Row]
  (when (not= kind (:kind other)) (inc (kind other))))
(m/defn rebound [{:keys [kind]} :- Row other :- Row third :- Row]
  (when (= kind (:kind other)) (let [other third] (inc (kind other)))))
(m/defn missing [{:keys [kind] :as row} :- [:or [:map {:closed true} [:kind [:= :a]] [:a :int]] [:map {:closed true} [:kind [:= :b]]]]]
  (inc (kind row)))
(m/defn incompatible [{:keys [kind] :as row} :- [:or [:map {:closed true} [:kind [:= :a]] [:a :int]] [:map {:closed true} [:kind [:= :b]] [:b :string]]]]
  (inc (kind row)))
(m/defn reverse-match [{:keys [kind]} :- Row other :- Row]
  (when (= (:kind other) kind) (inc (kind other))))")
        opts {:strict-nil true
              :macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        issues (:diagnostics (check/check-files [file] opts))]
    (is (= [[6 "TSP2531"] [8 "TSP2531"] [10 "TSP2531"] [12 "TSP2531"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest private-dispatch-can-use-a-forwarded-keyword-enum
  (let [file (parse/parse-string "example.clj" "(ns example (:require [malli.experimental :as m]))
(defn- render [mode] (let [f ({:up inc :down dec} mode)] (f 1)))
(m/defn run [mode :- [:enum :up :down]] (when-let [x (identity mode)] (apply str (if-let [mode (identity nil)] mode (render mode)) [:ok])))
(defn- shadow [mode] (let [f ({:up inc :down dec} mode)] (f 1)))
(m/defn shadowed [mode :- [:enum :up :down]] (if-some [mode (identity :other)] (shadow mode) nil))
(defn- unsafe [mode] (let [f ({:up inc :down dec} mode)] (f 1)))
(m/defn typo [mode :- [:enum :up :oops]] (unsafe mode))
(defn- optional [mode] (let [f ({:up inc :down dec} mode)] (f 1)))
(m/defn nullable [mode :- [:maybe [:enum :up :down]]] (optional mode))")
        opts {:strict-nil true
              :macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        issues (:diagnostics (check/check-files [file] opts))]
    (is (= [4 6 8] (mapv (comp :row :pos) (filter #(= "TSP2531" (:code %)) issues)))
        (pr-str issues))))

(deftest malli-keyword-default-excludes-explicit-dispatch-values
  (let [source "(ns events (:require [malli.core :as mc] [malli.experimental :as mu]))
(mu/defn hello [row :- [:map [:kind [:= :hello]] [:title :string]]] (subs (:title row) 0))
(mu/defn other [row :- [:map [:count :int]]] (inc (:count row)))
(mu/defn route [row :- [:multi {:dispatch :kind}
                        [:hello [:map [:title :string]]]
                        [::mc/default [:map [:kind :keyword] [:count :int]]]]]
  (case (:kind row) :hello (hello row) (other row))
  (when (= :hello (:kind row)) (hello row))
  (case (:kind row) :hello (other row) :new (hello row) nil))
(route {:kind :hello :count 2})
(route {:kind :new :count 2})
(route {:kind :hello :title \"hi\"})"
        issues (:diagnostics
                (check/check-files [(parse/parse-string "events.clj" source)]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= "map with :kind = :hello requires key :title" (:message (last issues))))
    (is (= [[9 "TSP2741"] [9 "TSP2741"] [10 "TSP2741"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest missing-keys-require-an-unambiguous-tag
  (let [source "(ns tagged-return (:require [malli.experimental :as mu]))
(mu/defn must-return :- [:multi {:dispatch :kind}
                        [:hello [:map [:title :string]]]
                        [:other [:map [:code :int]]]]
  [] {:kind :hello})
(mu/defn ambiguous [m :- [:or [:map [:kind [:= :hello]] [:title :string]]
                             [:map [:kind :keyword] [:count :int]]]] m)
(ambiguous {:kind :hello})
(mu/defn duplicate [m :- [:or [:map [:kind [:= :hello]] [:title :string]]
                             [:map [:kind [:= :hello]] [:count :int]]]] m)
(duplicate {:kind :hello})"
        issues (:diagnostics
                (check/check-files [(parse/parse-string "tagged_return.clj" source)]
                                   {:macro-contracts
                                    '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= [[5 "TSP2741"] [8 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "returned map with :kind = :hello requires key :title" (:message (first issues))))))

(deftest private-partition-width-requires-positive-evidence-at-every-call
  (let [file (parse/parse-string "example.clj" "(ns example (:require [malli.experimental :as m]))
(def default-size 50)
(def positive (let [msg \"positive\"] [:int {:min 1 :description msg}]))
(m/defn store [items :- [:sequential {:min 1} :any]] (count items))
(defn- batches [items n] (transduce (map #(store (vec %))) + 0 (partition-all n items)))
(m/defn run
  ([xs] (batches xs default-size))
  ([xs n :- positive] (batches xs n)))
(defn- direct [xs n] (transduce (map #(store (vec %))) + 0 (partition-all n xs)))
(defn ok [xs] (direct xs 3))
(defn- unsafe [xs n] (transduce (map #(store (vec %))) + 0 (partition-all n xs)))
(defn mixed [xs] (unsafe xs 2) (unsafe xs 0))
(defn- hidden [xs n] (transduce (map #(store (vec %))) + 0 (partition-all n xs)))
(m/defn shadow [xs n :- positive] (let [n 0] (hidden xs n)))
(defn- escaped [xs n] (transduce (map #(store (vec %))) + 0 (partition-all n xs)))
(def saved escaped)
(defn also [xs] (escaped xs 2))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (:diagnostics (check/check-files [file] opts))]
    (is (= [11 13 15] (mapv (comp :row :pos) (filter #(= "TSP330-01" (:code %)) ds))) (pr-str ds))))

(deftest private-partition-sources-preserve-declared-element-types
  (let [file (parse/parse-string "batch.clj" "(ns batch (:require [malli.experimental :as m]))
(m/defn store [xs :- [:sequential {:min 1} :string]] 1)
(defn- good [xs n] (transduce (map #(store (vec %))) + 0 (partition-all n xs)))
(m/defn run [xs :- [:sequential :string]] (good xs 3))
(defn- bad [xs n] (transduce (map #(store (vec %))) + 0 (partition-all n xs)))
(m/defn invalid [xs :- [:sequential :int]] (bad xs 3))
(defn- mixed [xs n] (transduce (map #(store (vec %))) + 0 (partition-all n xs)))
(m/defn typed [xs :- [:sequential :string]] (mixed xs 3))
(defn opaque [xs] (mixed xs 2))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (:diagnostics (check/check-files [file] opts))]
    (is (= [[5 "TSP2345"] [7 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))

(deftest malli-instance-builder-accepts-only-conditional-metadata
  (let [source (parse/parse-string "types.clj" "(ns types (:require [malli.experimental :as m]))
(defn- classes [& allowed]
  [:fn (cond-> {:error/message (str allowed)}
         (seq allowed) (assoc :json-schema {:type :string})
         true (assoc :title \"ok\" :description \"label\"))
   (fn [x] (some (fn [c] (instance? c x)) allowed))])
(def instance-schema (memoize classes))
(defn unknown [c] [:fn (cond-> {} true (assoc :min 1)) (partial instance? c)])
(defn changed [c] [:fn (cond-> {} true (identity)) (partial instance? c)])
(defn shadow [assoc] [:fn (cond-> {} true (assoc :title \"x\")) (partial instance? assoc)])
(m/defn accept [x :- (instance-schema Throwable)] x)
(m/defn opaque [x :- (unknown Throwable) y :- (changed Throwable) z :- (shadow Throwable)] x)
(accept :bad)
(opaque :a :b :c)")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (:diagnostics (check/check-files [source] opts))]
    (is (= [13] (mapv (comp :row :pos) (filter #(= "TSP2345" (:code %)) ds))) (pr-str ds))))

(deftest conditional-instance-builder-needs-an-explicit-selector-and-stable-operations
  (let [source (parse/parse-string "conditional.clj" "(ns conditional (:require [malli.experimental :as m]))
(defn choose [p xs] (some p xs))
(defn- allowed [& classes]
  [:fn (cond-> {} (seq classes) (assoc :description (str classes)))
   (fn [x] (choose (fn [c] (instance? c x)) classes))])
(def schema (memoize allowed))
(m/defn accept [e :- (schema Throwable)] (str e))
(accept :wrong)")
        override (parse/parse-string "override.clj" "(ns override)
(alter-var-root #'clojure.core/assoc (constantly (fn [& _] {})))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        configured (assoc opts :malli-instance-selectors '#{conditional/choose})
        errors (fn [files options]
                 (mapv (comp :row :pos) (filter #(= "TSP2345" (:code %))
                                               (:diagnostics (check/check-files files options)))))]
    (is (empty? (errors [source] opts)))
    (is (= [8] (errors [source] configured)))
    (is (empty? (errors [source override] configured)))))

(deftest malli-instance-mismatches-point-to-the-declared-class
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [registry :as r]))
(defn instance-schema [c] [:fn (partial instance? c)])
(r/def ::pending (instance-schema clojure.lang.IPending))")
        caller (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [schema :as s]))
(m/defn send-result [p :- ::s/pending] (deliver p 42))
(m/defn maybe-send [{:keys [p]} :- [:map [:p {:optional true} [:maybe ::s/pending]]]]
  (some-> p (deliver 42)))
(send-result 42)")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                         :registry-def registry/def}}}
        ds (filter #(= "TSP2345" (:code %)) (:diagnostics (check/check-files [caller schema] opts)))]
    (is (= [2 4 5] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= (repeat 3 #{:malli-instance}) (map :reasons ds)))
    (is (= (repeat 3 ["schema.clj" 3 "Malli instance schema for clojure.lang.IPending"])
           (map (comp (juxt :file (comp :row :pos) :message) first :related) ds)) (pr-str ds)))
  (let [p (delay 1)]
    (is (instance? clojure.lang.IPending p))
    (is (thrown? ClassCastException (deliver p 42)))))

(deftest merged-class-evidence-needs-a-single-source-location
  (let [klass (t/class-type "clojure.lang.IPending")
        left (vary-meta klass assoc ::t/class-origin {:file "left.clj" :pos {:row 1 :col 1}})
        right (vary-meta klass assoc ::t/class-origin {:file "right.clj" :pos {:row 2 :col 4}})]
    (is (= (::t/class-origin (meta left)) (::t/class-origin (meta (t/union left left)))))
    (doseq [inputs [[left right] [right left] [left klass] [klass left]]]
      (is (nil? (::t/class-origin (meta (apply t/union inputs))))))))

(deftest endpoint-response-explains-unconstrained-body-keys
  (let [api (parse/parse-string "api.clj" "(ns api (:require [framework :as f] [malli.experimental :as m]))
(m/defn response :- [:map {:closed true}
                     [:status [:= 202]]
                     [:headers [:map-of :string :string]]
                     [:body [:map-of :keyword :int]]]
  [] {:status 202 :headers {} :body {:id 1}})
(f/defendpoint :get \"/run\" :- [:map [:status [:= 202]] [:body [:map {:closed true} [:id :int]]]]
  [] (response))")
        opts {:macro-contracts
              '{framework/defendpoint {:shape :malli-defendpoint :read-schemas? true}
                malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (:diagnostics (check/check-files [api] opts))]
    (is (= ["TSP2322"] (mapv :code ds)) (pr-str ds))
    (is (= [:body] (:type-path (first ds))) (pr-str ds))
    (is (re-find #"does not guarantee required key :id" (:message (first ds))))))

(deftest schema-wrappers-preserve-only-configured-malli-contracts
  (let [helpers (parse/parse-string "helpers.clj" "(ns helpers)
(defn describe ([schema _] schema) ([schema _ _] schema) ([schema] :any))")
        types (parse/parse-string "types.clj" "(ns types (:require [helpers :as h]))
(def Name (h/describe [:string {:min 1}] \"name\"))
(def Other (h/describe :int))
(def Shadow (let [describe (constantly :any)] (describe :int \"ignored\")))
(def Loop (h/describe Loop \"recursive\"))")
        source (parse/parse-string "client.clj" "(ns client (:require [helpers :as h] [types :as t] [malli.experimental :as m]))
(m/defn label [v :- t/Name] v)
(m/defn inline [v :- (h/describe (h/describe :int \"x\") \"n\" \"y\")] v)
(m/defn other [v :- t/Other] v)
(m/defn shadow [v :- t/Shadow] v)
(label 12)
(label \"ok\")
(inline :oops)
(other :unknown)
(shadow :unknown)
(m/defn recursive [v :- t/Loop] v)
(recursive 1)")
        override (parse/parse-string "override.clj" "(ns override (:require [helpers :as h]))
(alter-var-root #'h/describe (constantly (constantly :any)))")
        files [source types helpers]
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        configured (assoc opts :malli-schema-wrappers '{helpers/describe #{2 3}})
        errors (fn [files opts] (filterv #(= :error (:severity %)) (:diagnostics (check/check-files files opts))))]
    (is (empty? (errors files opts)))
    (is (= [[6 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (errors files configured))) (pr-str (errors files configured)))
    (is (empty? (errors (conj files override) configured)))
    (doseq [bad ['{describe #{2}} '{helpers/describe #{0}} '{helpers/describe #{}} ['helpers/describe]]]
      (is (= ["TSP9004"] (mapv :code (errors files (assoc opts :malli-schema-wrappers bad))))))))

(deftest malli-regex-class-evidence-survives-wrapping-and-rejected-union-members
  (let [schema (parse/parse-string "schema.clj" "(ns schema)
(defn describe [x _] x)
(def Id (describe [:re #\"[a-z]+\"] \"identifier\"))
(def Plain #\"[a-z]+\")")
        caller (parse/parse-string "client.clj" "(ns client (:require [schema :as s] [malli.experimental :as m]))
(m/defn text [x :- :string] x)
(m/defn lookup [x :- [:or :int :string]] x)
(m/defn direct [x :- s/Id] (text x))
(m/defn union-id [x :- [:or :int s/Id]] (lookup x))
(m/defn plain [x :- s/Plain] (text x))
(m/defn ambiguous [x :- [:or s/Plain s/Id]] (text x))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}
              :malli-schema-wrappers '{schema/describe #{2}}}
        ds (filterv #(= "TSP2345" (:code %)) (:diagnostics (check/check-files [caller schema] opts)))
        notes (fn [d] (filter #(= "schema.clj" (:file %)) (:related d)))]
    (is (= [4 5 6 7] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [[3] [3] [4] []] (mapv #(mapv (comp :row :pos) (notes %)) ds)) (pr-str ds))
    (is (re-find #"CharSequence" (or (:message (first (notes (first ds)))) "")))))

(deftest optional-malli-field-nil-links-to-the-schema-across-files
  (let [schema (parse/parse-string "schema.clj" "(ns schema)
(def Config [:map
             [:driver {:optional true} :keyword]])
(def Other [:map [:driver {:optional true} :keyword]])")
        api (parse/parse-string "api.clj" "(ns api (:require [schema :as s] [malli.experimental :as m]))
(m/defn use-driver [d :- :keyword] d)
(m/defn direct [opts :- s/Config] (use-driver (:driver opts)))
(m/defn unpack [{:keys [driver]} :- s/Config] (use-driver driver))
(m/defn saved [opts :- s/Config] (let [d (:driver opts)] (use-driver d)))
(m/defn fallback [opts :- s/Config] (use-driver (:driver opts :default)))
(m/defn ambiguous [opts :- [:or s/Config s/Other]] (use-driver (:driver opts)))
(m/defn defaulted [{:keys [driver] :or {driver nil}} :- s/Config] (use-driver driver))
(m/defn merged [opts :- [:merge s/Config s/Other]] (use-driver (:driver opts)))
(m/defn required [opts :- [:merge s/Config [:map [:driver :keyword]]]] (use-driver (:driver opts)))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (filterv #(= "TSP2531" (:code %)) (:diagnostics (check/check-files [schema api] opts)))
        origins (fn [d] (filter #(= "schema.clj" (:file %)) (:related d)))]
    (is (= [3 4 5 7 8 9] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [[3] [3] [3] [] [] [4]] (mapv #(mapv (comp :row :pos) (origins %)) ds)) (pr-str ds))
    (is (= [:driver] (:binding-path (second ds))))))

(deftest malli-collection-length-links-to-the-declared-bounds
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [registry :as r]))
(r/def ::ids [:sequential {:min 1} :int])
(def Small [:map-of {:max 1} :keyword :int])
(def Other [:sequential {:min 1} :int])")
        caller (parse/parse-string "client.clj" "(ns client (:require [schema :as s] [malli.experimental :as m]))
(m/defn consume [xs :- ::s/ids] xs)
(consume [])
(m/defn empty-result :- ::s/ids [] [])
(m/defn small [xs :- s/Small] xs)
(small {:a 1 :b 2})
(m/defn ambiguous [xs :- [:or s/Other ::s/ids]] xs)
(ambiguous [])
(consume [1])")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                         :registry-def registry/def}}}
        ds (filterv #(= "TSP330-01" (:code %)) (:diagnostics (check/check-files [caller schema] opts)))
        notes (fn [d] (filter #(= "schema.clj" (:file %)) (:related d)))]
    (is (= [3 4 6 8] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [[2] [2] [3] []] (mapv #(mapv (comp :row :pos) (notes %)) ds)) (pr-str ds))))

(deftest mixed-optional-field-mismatches-explain-only-rejected-alternatives
  (let [schema (parse/parse-string "schema.clj" "(ns schema)
(def Config [:map [:id {:optional true} [:maybe [:or :int :string]]]])")
        api (parse/parse-string "api.clj" "(ns api (:require [schema :as s] [malli.experimental :as m]))
(m/defn consume [x :- :int] x)
(m/defn accept-nil [x :- [:maybe :int]] x)
(m/defn direct [opts :- s/Config] (consume (:id opts)))
(m/defn unpack [{:keys [id]} :- s/Config] (consume id))
(m/defn nil-ok [{:keys [id]} :- s/Config] (accept-nil id))
(m/defn consume-key [x :- :keyword] x)
(m/defn wide [x :- [:or [:= :a] [:= :b] [:= :c] [:= :d] [:= :e] [:= :f] [:= :g] [:= :h] :string]] (consume-key x))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (filterv #(= "TSP2345" (:code %)) (:diagnostics (check/check-files [schema api] opts)))
        origins (fn [d] (filter #(= "schema.clj" (:file %)) (:related d)))]
    (is (= [4 5 6 8] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [[2] [2] [] []] (mapv #(mapv (comp :row :pos) (origins %)) ds)) (pr-str ds))
    (is (every? #(re-find #"can be \(s/nilable string\?\)" (:message %)) (take 2 ds)))
    (is (re-find #"x can be string\?" (or (:message (last ds)) "")))))

(deftest rejected-nullable-regex-fields-retain-both-schema-locations
  (let [schema (parse/parse-string "schema.clj" "(ns schema)
(def CardId [:re #\"^card_[0-9]+$\"])
(def Field [:map [:id {:optional true} [:or :int CardId]]])")
        api (parse/parse-string "api.clj" "(ns api (:require [schema :as s] [malli.experimental :as m]))
(m/defn consume [x :- :int] x)
(m/defn direct [f :- s/Field] (consume (:id f)))
(m/defn choose [a :- s/Field b :- s/Field flag :- :boolean]
  (let [id (if flag (:id a) (:id b))] (consume id)))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (filterv #(= "TSP2345" (:code %)) (:diagnostics (check/check-files [schema api] opts)))
        schema-rows (fn [d] (set (for [note (:related d) :when (= "schema.clj" (:file note))]
                                  (get-in note [:pos :row]))))]
    (is (= [3 5] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [#{:malli-regex} #{:malli-regex}] (mapv :reasons ds)))
    (is (= #{2 3} (schema-rows (first ds))) (pr-str ds))
    (is (contains? (schema-rows (second ds)) 2) (pr-str ds))))

(deftest conditional-presence-eliminates-nil-from-explicit-any
  (let [source (parse/parse-string "app.clj" "(ns app (:require [malli.experimental :as m]))
(m/defn unsafe [x :- :any] (.getName (class x)))
(m/defn safe [x :- :any] (when-some [v x] (.getName (class v))))
(m/defn either [x :- any?] (if-some [v x] (.getName (class v)) :none))
(m/defn original [x :- :any] (when-some [v x] (.getName (class x))))
(m/defn negative [x :- :any] (if-some [v x] v (.getName (class x))))
(m/defn still-false [x :- :any] (when-some [v x] (when (false? v) (inc \"bad\"))))
(m/defn maybe-nil [x :- :any flag :- :boolean]
  (when-some [v x] (.getName (class (when flag v)))))
(m/defn guard [x :- :any] (when (some? x) (.getName (class x))))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (filterv #(= :error (:severity %)) (:diagnostics (check/check-files [source] opts)))]
    (is (= [[2 "TSP2531"] [6 "TSP2531"] [7 "TSP2345"] [9 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))

(deftest direct-nilable-call-points-to-the-source-function
  (let [source (parse/parse-string "source.clj" "(ns source (:require [malli.experimental :as m]))
(m/defn lookup :- [:maybe :int] [x] (when x 1))")
        api (parse/parse-string "api.clj" "(ns api (:require [source :refer [lookup] :as s]))
(defn a [x] (inc (s/lookup x)))
(defn b [x] (inc (lookup x)))
(defn shadow [x] (let [lookup (fn [y] (when y 1))] (inc (lookup x))))
(defn builtin [x] (inc (parse-long x)))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (filterv #(= "TSP2531" (:code %)) (:diagnostics (check/check-files [api source] opts)))
        refs (fn [d] (filter #(= "source.clj" (:file %)) (:related d)))]
    (is (= [2 3 4 5] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [[2] [2] [] []] (mapv #(mapv (comp :row :pos) (refs %)) ds)) (pr-str ds))))

(deftest literal-format-templates-guarantee-the-length-of-fixed-text
  (let [source (parse/parse-string "names.clj" "(ns names (:require [malli.experimental :as m]))
(m/defn save [name :- [:string {:min 4}]] name)
(defn file [x] (save (format \"%s.png\" x)))
(defn progress [x] (save (format \"%% = %s\" x)))
(defn dynamic [template x] (save (format template x)))
(defn empty-possible [x] (save (format \"%s\" x)))
(defn width [x] (save (format \"%1$4s\" x)))
(defn short [] (save (format \"%%\")))
(defn shadow [x] (let [format (fn [_ _] \"\")] (save (format \"%s.png\" x))))")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        ds (remove #(= #{:unknown} (:reasons %)) (:diagnostics (check/check-files [source] opts)))]
    (is (= [[5 "TSP210-01"] [6 "TSP210-01"] [7 "TSP210-01"]
            [8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))

(deftest formatted-expression-macros-track-literal-prefixes
  (let [lib (parse/parse-string "logger.clj" "(ns logger)
(defmacro logf [level & xs] `(str ~level ~@xs))
(defmacro infof [& xs] `(logf :info ~@xs))
(defmacro prefixed [& xs] `(infof \"fixed\" ~@xs))
(defmacro passthrough [& xs] `(infof ~@xs))")
        client (parse/parse-string "caller.clj" "(ns caller (:require [logger :as l]))
(l/logf :info \"%d\" \"wrong\")
(l/infof \"%2$s\" 1)
(l/passthrough \"%d\" :bad)
(l/infof \"100%% complete %d\")
(l/prefixed \"%d\" \"ignored\")
(l/infof \"%d\" 2)
(l/infof \"%s\" (inc :bad))
(defn dynamic [s] (l/infof s \"x\"))")
        run (fn [options]
              (check/check-files [client lib]
                                 {:macro-contracts {'logger/logf
                                                    {:shape :expression-args :evaluation :conditional
                                                     :format options}}}))
        issues (:diagnostics (run {:index 1 :literal-message? true}))]
    (is (= [[2 "TSP2345"] [3 "TSP2554"] [4 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (doseq [options [{:index -1} {:index 1 :literal-message? :yes} {:index 1 :extra true} {}]]
      (is (some #(= "TSP9004" (:code %)) (:diagnostics (run options)))))))

(deftest formatted-expression-macros-allow-a-leading-throwable
  (let [lib (parse/parse-string "logger.clj" "(ns logger)
(defmacro logf [level & xs] `(str ~level ~@xs))
(defmacro errorf [& xs] `(logf :error ~@xs))")
        client (parse/parse-string "caller.clj" "(ns caller (:require [logger :as l]))
(l/logf :error (Exception.) \"%d\" :bad)
(l/errorf (IllegalArgumentException.) \"%s\")
(l/errorf \"%s\")
(l/errorf (Exception.) \"%s\" :ok)
(l/errorf nil \"%d\" :ignored)
(defn dynamic [x] (l/errorf x \"%d\" :ignored))
(try (throw (Exception.)) (catch Exception ex (l/errorf ex \"%d\" :bad)))
(l/errorf \"%d\" :bad)
(defn maybe [p] (l/errorf (when p (Exception.)) \"%d\" :ignored))")
        run (fn [flag]
              (:diagnostics
               (check/check-files [client lib]
                                  {:macro-contracts
                                   {'logger/logf {:shape :expression-args :evaluation :conditional
                                                  :format {:index 1 :literal-message? true
                                                           :throwable-first? flag}}}})))
        cases (fn [flag] (mapv (juxt (comp :row :pos) :code) (run flag)))]
    (is (= [[2 "TSP2345"] [3 "TSP2554"] [8 "TSP2345"] [9 "TSP2345"]] (cases true)))
    (is (= [[9 "TSP2345"]] (cases false)))
    (is (some #(= "TSP9004" (:code %)) (run :yes)))))

(deftest argument-diagnostics-locate-the-selected-parameter-contract
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn load-name :- [:maybe :string] [] nil)
(m/defn save
  ([s :- :string] s)
  ([id :- :int
    s :- :string] s))
(defn check-name [s] {:pre [(string? s)]} s)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/save 1 (a/load-name))
(a/save 123)
(a/check-name (a/load-name))
(a/save 1 \"ok\")")
        issues (:diagnostics (check/check-files [api client]
                                                {:macro-contracts
                                                 '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= ["TSP2531" "TSP2345" "TSP2531"] (mapv :code issues)) (pr-str issues))
    (is (= [[2 6] [4] [2 7]] (mapv #(mapv (comp :row :pos) (:related %)) issues)) (pr-str issues))
    (is (= [10 10] (mapv #(get-in (last (:related %)) [:pos :col]) (take 2 issues))))
    (is (every? #(= "api.clj" (:file %)) (mapcat :related issues)))))

(deftest malli-result-diagnostics-select-the-declared-schema
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn wrong :-
  :string [] 1)
(m/defn load-id :-
  [:maybe :int] [] nil)
(m/defn save [n :- :int] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/save (a/load-id))")
        issues (:diagnostics (check/check-files [api client]
                                                {:macro-contracts
                                                 '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}))]
    (is (= ["TSP2322" "TSP2531"] (mapv :code issues)) (pr-str issues))
    (is (= [[3] [5 6]] (mapv #(mapv (comp :row :pos) (:related %)) issues)) (pr-str issues))
    (is (every? #(= "Malli return schema" (get-in % [:related 0 :message])) issues))))

(deftest nullable-reasons-distinguish-optional-fields-parsing-and-unknown-externs
  (let [source (parse/parse-string "client.clj" "(ns client (:require [malli.experimental :as m] [ext.lib :as ext]))
(m/defn read-count [m :- [:map [:count {:optional true} :int]]]
  (inc (:count m)))
(m/defn read-text [s :- :string]
  (inc (parse-long s))
  (let [n (parse-long s)] (inc n)))
(defn external [] (.getName (class (ext/load-object))))
(defn local [x] (.getName (class x)))
(defn other [x] (let [parse-long (fn [_] (when x 1))] (inc (parse-long x))))")
        issues (filterv #(= "TSP2531" (:code %))
                        (:diagnostics (check/check-files [source]
                                                        {:macro-contracts
                                                         '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}})))]
    (is (= [3 5 6 7 8 9] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [#{:optional-key} #{:parse-failure} #{:parse-failure} #{:missing-extern} #{:nullable-class} nil]
           (mapv :reasons issues)))
    (is (= ["parse-failure"] (:reasons (main/diag->json (second issues)))))))

(deftest malli-interface-intersections-require-both-capabilities
  (let [source (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(defn instance-schema [c] [:fn (partial instance? c)])
(m/defn send-a [p :- [:and (instance-schema clojure.lang.IPending) ifn?]]
  (realized? p) (deliver p 42))
(m/defn send-b [p :- [:and ifn? (instance-schema clojure.lang.IPending)]]
  (realized? p) (deliver p 42))
(send-a (promise))
(send-b (promise))
(send-a (delay 1))
(send-b (delay 1))
(send-a inc)
(send-b inc)")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        errors (filterv #(= :error (:severity %)) (:diagnostics (check/check-files [source] opts)))]
    (is (= [9 10 11 12] (mapv (comp :row :pos) errors)) (pr-str errors))
    (is (every? #(and (str/includes? (:message %) "IPending")
                      (str/includes? (:message %) "IFn")) errors))))

(deftest nullable-return-sites-survive-binding-and-aliases
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m]))
(m/defn load-id :-
  [:maybe :int] [] nil)
(m/defn save [x :- :int] x)")
        caller (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/save (api/load-id))
(let [x (api/load-id) y x] (api/save y))
(let [x (api/load-id) x nil] (api/save x))
(let [load-id (fn [] nil) x (load-id)] (api/save x))
(when-let [x (api/load-id)] (api/save x))")
        result (check/check-files [api caller]
                                  {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}})
        ds (filterv #(= "TSP2531" (:code %)) (:diagnostics result))]
    (is (= [2 3 4 5] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [#{:nullable-return} #{:nullable-return} nil nil] (mapv :reasons ds)))
    (is (= [["client.clj" 3] ["api.clj" 3] ["api.clj" 4]]
           (mapv (juxt :file (comp :row :pos)) (:related (second ds)))))
    (is (not-any? #(= "Malli return schema" (:message %)) (mapcat :related (drop 2 ds))))))

(deftest malli-thunk-arity-review-edits
  (let [src "(ns api (:require [malli.experimental :as m]))
(m/defn load-thing [fallback :- [:=> [:cat :any] :int]]
  (if (zero? (rand-int 2)) (fallback) (fallback)))
(m/defn typed [f :- [:=> [:cat :int] :int]] (f))
(m/defn variadic [f :- [:=> [:cat :any :any] :int]] (f))
(m/defn shadow [f :- [:=> [:cat :any] :int]] (let [f (fn [x] x)] (f)))
(m/defn annotated [f :- [:=> [:cat ; keep this
                              :any] :int]] (f))"
        caller (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/load-thing (fn [] 1))")
        issues (fn [s] (filterv #(= "TSP2554" (:code %))
                                (:diagnostics
                                 (check/check-files [caller (parse/parse-string "api.clj" s)]
                                                    '{:macro-contracts {malli.experimental/defn
                                                                        {:shape :malli-defn :read-schemas? true}}}))))
        ds (issues src)
        fixes (distinct (mapcat :fixes ds))
        changed (when-let [fix (first fixes)] (edits/apply-edits src (:edits fix)))]
    (is (= [3 3 4 5 6 8 2] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [3 3] (mapv (comp :row :pos) (filter :fixes ds))))
    (is (= ["review"] (mapv :risk fixes)))
    (is (= (str/replace-first src "[:cat :any]" "[:cat]") changed))
    (is (= [4 5 6 8] (when changed (mapv (comp :row :pos) (issues changed)))))
    (is (= [3 3 4 5 8 2] (mapv (comp :row :pos) (filter #(= #{:callback-arity} (:reasons %)) ds))))))

(deftest malli-closed-map-proof-sites
  (let [api (parse/parse-string "api.clj" "(ns api (:require [malli.experimental :as m] [demo.registry :as reg]))
(reg/def ::closed [:map {:closed true} [:id :int]])
(m/defn accept [row :- ::closed] row)
(m/defn fetch [thunk :- [:=> [:cat] ::closed]] (thunk))
(m/defn rows [coll :- [:vector ::closed]] coll)
(m/defn accept-open [row :- [:map [:id :int]]] row)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [malli.experimental :as m]))
(m/defn caller [row :- [:map [:id :int]]]
  (a/accept row)
  (a/fetch (fn [] row))
  (a/rows [row])
  (a/accept {:id 1})
  (a/accept-open row))")
        opts '{:macro-contracts {malli.experimental/defn {:shape :malli-defn :read-schemas? true
                                                        :registry-def demo.registry/def}}}
        issues (filterv #(contains? (:reasons %) :key-presence)
                        (:diagnostics (check/check-files [api client] opts)))
        sites (mapv #(first (filter (fn [site] (str/includes? (:message site) "extra keys")) (:related %))) issues)]
    (is (= [3 4 5] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= (repeat 3 ["api.clj" 2]) (map (juxt :file (comp :row :pos)) sites)) (pr-str issues))
    (is (str/includes? (or (:message (second sites)) "") "callback result"))))

(deftest argument-type-errors-link-to-effective-parameter-hints
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn set-progress! [^Float progress] {:pre [(float? progress)]} progress)
(defn text [^String x] x)
(defn many ([x] x) ([x ^Long y] y))
(defn explicit {:t/sig '[string? :-> string?]} [^String x] x)
(defn guarded [x] {:pre [(string? x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/set-progress! 0.1)
(a/text 3)
(a/many 1 :x)
(a/explicit false)
(a/guarded 3)
(a/set-progress! (float 0.1))
(a/many 1)")
        ds (filterv #(and (= "client.clj" (:file %)) (= "TSP2345" (:code %)))
                    (:diagnostics (check/check-files [api client] {})))]
    (is (= [2 3 4 5 6] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [2 3 4] (mapv (comp :row :pos) (filter #(contains? (:reasons %) :parameter-hint) ds))))
    (is (= [["api.clj" 2 22] ["api.clj" 3 13] ["api.clj" 4 24]]
           (mapv (fn [d] (let [{:keys [file pos]} (first (:related d))]
                           [file (:row pos) (:col pos)])) (take 3 ds))))
    (is (= "parameter precondition" (get-in (last ds) [:related 0 :message])))))
