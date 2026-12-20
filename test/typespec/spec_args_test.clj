(ns typespec.spec-args-test
  (:require [clojure.spec.alpha :as s]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.project-contracts :as project-contracts]
            [typespec.types :as t]))

(defn- checked [source]
  (check/check-files [(parse/parse-string "spec_args.clj"
                        (str "(ns spec-args (:require [clojure.spec.alpha :as sp]))\n" source))] {}))

(defn- diagnostic-codes [result]
  (mapv :code (:diagnostics result)))

(deftest inline-fspec-resolves-named-keyword-arguments-and-checks-implementation
  (let [api (parse/parse-string "src/api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::limit int?)
(s/def ::args (s/cat :name string? :options (s/keys* :req-un [::limit])))
(s/fdef render :args ::args :ret int?)
(defn render {:t/sig '(s/fspec :args ::args :ret int?)} [name & {:keys [limit]}] limit)
(s/fdef fixed :args (s/cat :name string?) :ret string?)
(defn fixed {:t/sig '(s/fspec :args ::args :ret int?)} [name] name)")
        client (parse/parse-string "src/client.clj" "(ns client (:require [api :as a]))
(a/render \"ok\" :limit 3)
(a/render \"bad\" :limit \"wrong\")
(a/fixed \"ok\")
(a/fixed \"bad\" :limit 3)")
        checked (check/check-files [client api] {})
        issues (:diagnostics checked)]
    (is (= [["src/api.clj" 3 "TSP9002"] ["src/api.clj" 7 "TSP2790"] ["src/client.clj" 3 "TSP2322"]
            ["src/client.clj" 5 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= :sig (get-in checked [:env :vars 'api/render :source])))
    (is (= :fdef (get-in checked [:env :vars 'api/fixed :source])))))

(deftest signature-conflict-links-both-sources-and-the-argument-slot
  (let [fdef (parse/parse-string "src/declarations.clj" "(ns sample (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/cat :x string?) :ret string?)")
        api (parse/parse-string "src/api.clj" "(ns sample)
(defn render {:t/sig '[int? :-> string?]} [x] (str x))
(render 1)
(render \"wrong\")")
        result (check/check-files [fdef api] {})
        [conflict wrong-call] (:diagnostics result)
        json (main/diag->json conflict)]
    (is (= ["TSP2790" "TSP2345"] (mapv :code [conflict wrong-call])))
    (is (= [:arities 0 :params 0] (:type-path conflict)))
    (is (= [":arities" 0 ":params" 0] (:type-path json)))
    (is (= [["src/api.clj" 2 "t/sig declaration"] ["src/declarations.clj" 2 "s/fdef declaration"]]
           (mapv (juxt :file (comp first :start :range) :message) (:related json))))))

(deftest resolved-aliases-can-prove-agreement-between-declarations
  (let [specs (parse/parse-string "src/contracts.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::text string?)
(s/def ::label ::text)
(s/fdef label :args (s/cat :x ::label) :ret ::text)")
        body (parse/parse-string "src/api.clj" "(ns api)
(defn label {:t/sig '[string? :-> string?]} [x] x)
(label 42)")
        result (check/check-files [body specs] {})
        api (first (filter #(= "api/label" (:var %)) (project-contracts/index result identity)))]
    (is (= ["TSP2345"] (diagnostic-codes result)) (pr-str (:diagnostics result)))
    (is (= {:status :equal} (:comparison api)))
    (is (= [[:sig "src/api.clj"] [:fdef "src/contracts.clj"]]
           (mapv (juxt :source :file) (:declarations api))))))

(deftest opaque-contracts-are-unresolved-and-known-disagreements-still-report-a-slot
  (let [file (parse/parse-string "opaque.clj" "(ns example (:require [clojure.spec.alpha :as s]))
(s/def ::opaque (fn [x] (= (:k x) 5)))
(s/fdef guarded :args (s/cat :x ::opaque) :ret string?)
(defn guarded {:t/sig '[string? :-> string?]} [x] x)
(s/fdef both :args (s/cat :x ::opaque :y number?) :ret string?)
(defn both {:t/sig '[string? string? :-> string?]} [x y] y)")
        opts {:levels {'TSP110-01 :warning}}
        result (check/check-files [file] opts)
        [_ unresolved conflict] (:diagnostics result)]
    (is (= ["TSP9002" "TSP110-01" "TSP2790"] (diagnostic-codes result)) (pr-str (:diagnostics result)))
    (is (= #{:opaque-spec} (:reasons unresolved)))
    (is (= [:arities 0 :params 1] (:type-path conflict)))
    (is (false? (get-in result [:env :vars 'example/guarded :complete?])))
    (is (= ["TSP9002" "TSP2790"] (diagnostic-codes (check/check-files [file] {}))))))

(deftest conflicting-fdefs-across-files-do-not-select-a-contract-by-load-order
  (let [left (parse/parse-string "a.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef lookup :args (s/cat :x string?) :ret string?)")
        right (parse/parse-string "z.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef lookup :args (s/cat :x int?) :ret int?)")
        result (check/check-files [right left] {})
        issues (:diagnostics result)]
    (is (= ["TSP722-01"] (diagnostic-codes result)))
    (is (= issues (:diagnostics (check/check-files [left right] {}))))
    (is (= t/unknown (get-in result [:env :vars 'api/lookup :type])))
    (is (= ["a.clj" "z.clj"] (mapv :file (get-in result [:env :vars 'api/lookup :contract-declarations]))))))

(deftest hint-and-partial-precondition-diagnostics-cite-their-contracts
  (let [file (parse/parse-string "roles.clj" "(ns roles (:require [clojure.spec.alpha :as s]))
(s/fdef input :args (s/cat :x string?) :ret string?)
(defn input [^long x] (str x))
(s/fdef result :args (s/cat :x string?) :ret string?)
(defn result ^long [x] x)
(s/fdef narrow :args (s/cat :x number?) :ret number?)
(defn narrow [x] {:pre [(int? x)]} x)
(narrow 1.5)")
        issues (:diagnostics (check/check-files [file] {:levels {'TSP110-02 :warning}}))]
    (is (= [[3 "TSP2322"] [5 "TSP2322"] [7 "TSP110-02"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= [2 4 6] (mapv #(get-in % [:related 0 :pos :row]) issues)))))

(deftest partial-spec-retains-independent-call-arguments-and-results
  (let [file (parse/parse-string "partial.clj" "(ns example (:require [clojure.spec.alpha :as s]))
(s/def ::label (s/and string? #(unmodeled %)))
(s/def ::whole (s/and number? int?))
(s/fdef label :args (s/cat :n ::whole)
  :ret ::label
  :fn (do (throw (Exception. \"checker must not run the relation\"))))
(defn label [n] (str n))
(label \"wrong\")
(inc (label 1))")
        opts {:levels {'TSP112-01 :warning 'TSP112-03 :warning} ::check/coverage true}
        result (check/check-files [file] opts)
        diagnostics (:diagnostics result)
        index (first (project-contracts/index result identity))]
    (is (= [[2 "TSP112-01"] [6 "TSP112-03"] [8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics)) (pr-str diagnostics))
    (is (false? (get-in result [:env :vars 'example/label :complete?])))
    (is (= [:spec-function-relation] (mapv :reason (:gaps index))))
    (is (= [[2 :unmodeled-conjunction] [6 :spec-function-relation]]
           (->> (get-in result [:coverage :gaps])
                (filter #(#{:unmodeled-conjunction :spec-function-relation} (:reason %)))
                (mapv (juxt (comp :row :pos) :reason)))))
    (is (= ["TSP2345" "TSP2345"] (diagnostic-codes (check/check-files [file] {}))))))

(deftest malformed-specs-are-diagnosed-and-conformers-stay-opaque
  (let [result (checked "(sp/def ::odd (sp/or :one int? :two))
(sp/def ::too-many (sp/nilable int? string?))
(sp/fdef nope :args)
(sp/fdef :not-a-var :args (sp/cat :x int?) :ret int?)
(sp/def ::custom (sp/conformer (fn [x] (if (int? x) (str x) ::sp/invalid))))
(sp/fdef ok :args (sp/cat :x int?) :ret int?)
(defn ok [x] x)
(ok \"wrong\")")
        issues (:diagnostics result)]
    (is (= [[2 "TSP9002"] [3 "TSP9002"] [4 "TSP9002"] [5 "TSP9002"] [6 "TSP9002"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= t/unknown (get-in result [:env :specs :spec-args/custom :type])))
    (is (= [:spec-conformer] (mapv :reason (get-in result [:env :spec-gaps]))))))

(deftest opt-in-brands-distinguish-identifiers-across-files
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(defn assume-user {:t/sig '[string? :-> (t/brand string? :user/id)]} [value]
  #_(t/cast (t/brand string? :user/id)) value)
(defn assume-order {:t/sig '[string? :-> (t/brand string? :order/id)]} [value]
  #_(t/cast (t/brand string? :order/id)) value)
(defn label {:t/sig '[(t/brand string? :user/id) :-> string?]} [id] (subs id 0))
(defn forward {:t/sig '[(t/brand string? :user/id) :-> (t/brand string? :user/id)]} [^String id]
  (if (string? id) (let [saved id] saved) (throw (Exception.))))
(defn maybe-label {:t/sig '[(s/nilable (t/brand string? :user/id)) :-> string?]} [id]
  (if (some? id) (label id) \"missing\"))
(defn fake {:t/sig '[string? :-> (t/brand string? :user/id)]} [value] value)
(defn unchecked {:t/sig '[any? :-> (t/brand string? :user/id)]} [value] value)
(defn rewrite {:t/sig '[(t/brand string? :user/id) :-> (t/brand string? :user/id)]} [id] (str id))
(defn flagged {:t/sig '[(t/brand boolean? :feature/enabled) :-> number?]} [value]
  (if value 1 (inc \"unchecked branch\")))
(defn seconds {:t/sig '[(t/brand double? :unit/seconds) :-> double?]} [n] (+ n 1.0))
(defn add-seconds {:t/sig '[(t/brand double? :unit/seconds) :-> (t/brand double? :unit/seconds)]} [n] (+ n 1.0))")
        client (parse/parse-string "client.clj" "(ns client (:require [domain :as d]))
(d/label (d/forward (d/assume-user \"u1\")))
(d/label (d/assume-order \"o1\"))
(d/label \"plain\")
(d/maybe-label nil)
(defn ambiguous [value] (d/label value))
(d/label #_(t/any) \"explicit escape\")")
        result (check/check-files [client domain] {:brands true})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["domain.clj" 11 "TSP2322"] ["domain.clj" 12 "TSP2322"] ["domain.clj" 13 "TSP2322"]
            ["domain.clj" 15 "TSP2345"] ["domain.clj" 17 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= {:cast 2 :any 1 :ignore 0} (:trust result)))
    (is (= "(t/brand string? :user/id)"
           (main/type-at result "client.clj" 2 20)))
    (is (some #(= "TSP9001" (:code %)) (:diagnostics (check/check-files [domain] {}))))))

(deftest invalid-brand-bases-and-identifiers-are-reported
  (let [file (parse/parse-string "domain.clj" "(ns domain)
(defn unqualified {:t/sig '[(t/brand string? :bad) :-> any?]} [id] id)
(defn container {:t/sig '[(t/brand map? :bad/container) :-> any?]} [id] id)
(defn nested {:t/sig '[(t/brand (t/brand string? :id/inner) :id/outer) :-> any?]} [id] id)")
        diagnostics (:diagnostics (check/check-files [file] {:brands true}))]
    (is (= [[2 "TSP9001"] [3 "TSP9001"] [4 "TSP9001"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest precondition-contracts-require-the-predicate-arity
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::text string?)
(defn valid [x] {:pre [(string? x)]} x)
(defn valid-spec [x] {:pre [(s/valid? ::text x)]} x)
(defn malformed [x] {:pre [(string? x 1)]} x)
(defn malformed-spec [x] {:pre [(s/valid? ::text x 1 true)]} x)
(defn spec-with-form [x] {:pre [(s/valid? ::text x 'text)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/valid \"text\")
(api/valid 42)
(api/valid-spec \"text\")
(api/valid-spec 42)
(api/malformed 42)
(api/malformed-spec 42)
(api/spec-with-form \"text\")
(api/spec-with-form 42)")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 5 "TSP2554"] ["api.clj" 6 "TSP2554"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [["api.clj" 4 "parameter precondition"] ["api.clj" 2 "Spec used by precondition"]]
           (mapv (juxt :file (comp :row :pos) :message) (:related (nth (:diagnostics r) 3)))))))

(deftest numeric-preconditions-export-decimal-and-ratio-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn amount [{:keys [value]}]
  {:pre [(decimal? value)]}
  (.scale value))
(defn weight [value] {:pre [(clojure.core/ratio? value)]} value)
(defn units [value] {:pre [(rational? value)]} value)
(s/fdef rational-scale :args (s/cat :value number?))
(defn rational-scale [value]
  {:pre [(rational? value) (decimal? value)]}
  (.scale value))
(defn shadow [decimal? value] {:pre [(decimal? value)]} value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/amount {:value 4.25M}))
(a/amount {:value 4.25})
(a/amount {})
(a/weight 2/3)
(a/weight 2M)
(a/units (biginteger 2))
(a/units 2.0)
(inc (a/rational-scale 4.25M))
(a/shadow string? \"label\")")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 4 "TSP7023"] ["api.clj" 10 "TSP7023"]
            ["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest name-preconditions-preserve-qualification-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn simple [x] {:pre [(simple-keyword? x)]} x)
(defn qualified [x] {:pre [(qualified-symbol? x)]} x)
(defn either [x] {:pre [(qualified-ident? x)]} x)
(defn impossible [x] {:pre [(simple-keyword? x) (qualified-keyword? x)]} x)
(defn shadow [simple-keyword? x] {:pre [(simple-keyword? x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/simple :value)
(a/simple :ns/value)
(a/qualified 'ns/value)
(a/qualified 'value)
(a/either :ns/value)
(a/either 'ns/value)
(a/either :value)
(a/impossible :value)
(a/shadow (constantly true) :ns/value)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP114-01"] ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest inferred-map-aliases-leave-unobserved-keys-unproved
  (let [api (parse/parse-string "render.clj" "(ns render (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::label string?)
(s/fdef needs-id :args (s/cat :row (s/keys :req-un [::id])))
(defn needs-id [row] (:id row))
(defn forwarded [{:keys [label] :as row}] (let [copy row] (needs-id copy)))
(defn read-and-forward [{:keys [id] :as row}] (needs-id row))
(s/fdef explicit :args (s/cat :row (s/keys :opt-un [::id ::label])))
(defn explicit [{:keys [label] :as row}] (needs-id row))")
        client (parse/parse-string "client.clj" "(ns client (:require [render :as r]))
(r/forwarded {:label \"ok\" :id 3})
(r/needs-id {:label \"missing\"})
(r/explicit {})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2741"] ["render.clj" 6 "TSP210-01"]
            ["render.clj" 7 "TSP210-01"] ["render.clj" 9 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nested-map-alias-reads-accept-nil-for-known-nonempty-paths
  (let [provider (parse/parse-string "options.clj" "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::nested (s/keys :req-un [::label]))
(defn label [{:keys [::nested] :as data}]
  (get-in data [::nested :label] \"fallback\"))
(defn maybe-label [{:keys [::nested] :as data}] (get-in data [::nested :label]))
(defn unsafe-empty [{:keys [::nested] :as data}]
  {:pre [(map? (get-in data []))]}
  (get-in data []))
(defn unsafe-computed [{:keys [::nested] :as data} path]
  {:pre [(some? (get-in data path))]}
  (get-in data path))")
        client (parse/parse-string "client.clj" "(ns client (:require [options :as o]))
(o/label nil)
(o/label {::o/nested {:label \"valid\"}})
(o/maybe-label nil)
(o/label {::o/nested {:label 7}})
(o/unsafe-empty nil)
(o/unsafe-computed nil [])")
        issues (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["client.clj" 5 "TSP2322"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nullable-map-forwarding-depends-on-the-actual-callback-contract
  (let [provider (parse/parse-string "options.clj" "(ns options)
(defn nullable {:t/sig '[any? (s/nilable map?) :-> any?]} [value options] value)
(defn strict {:t/sig '[any? map? :-> any?]} [value options] value)
(defn nullable-first {:t/sig '[(s/nilable map?) any? :-> any?]} [options value] value)
(defn strict-first {:t/sig '[map? any? :-> any?]} [options value] value)
(defn mixed {:t/sig '([string? (s/nilable map?) :-> any?]
                       [(s/nilable string?) map? :-> any?])} [value options] value)
(defn direct [process {:keys [label] :as options}] (process label options))
(defn threaded [process {:keys [label] :as options}] (-> label (process options)))
(defn threaded-last [process {:keys [label] :as options}] (->> label (process options)))
(defn deferred [process {:keys [label] :as options}] (delay (process label options)))
(defn closure [process {:keys [label] :as options}] #(process % options))
(defn shadowed [process {:keys [label] :as options}]
  (let [process strict] (process label options)))")
        client (parse/parse-string "client.clj" "(ns client (:require [options :as o]))
(o/direct o/nullable nil)
(o/threaded o/nullable nil)
(o/threaded-last o/nullable-first nil)
(o/deferred o/nullable nil)
(o/closure o/nullable nil)
(o/direct o/strict nil)
(o/threaded-last o/strict-first nil)
(o/shadowed o/nullable nil)
(defn unchecked [process] (o/direct process nil))
(o/direct o/mixed nil)")
        issues (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest set-var-preconditions-use-one-stable-literal-initializer
  (let [options (parse/parse-string "options.clj" "(ns options)
(def styles #{:url :comma nil})
(def ^:dynamic *dynamic-styles* #{:url})
(def repeated #{:url})
(def repeated #{:other})
(def rewritten #{:url})
(defn replace! [] (alter-var-root #'rewritten (constantly #{:other})))
(def rebound #{:url})
(def rebound-fn #{:url})")
        provider (parse/parse-string "api.clj" "(ns api (:require [options :as o :refer [styles]]))
(defn lookup-style [value] {:pre [(styles value)]} value)
(defn use-style [value] {:pre [(contains? o/styles value)]} value)
(defn dynamic-style [value] {:pre [(contains? o/*dynamic-styles* value)]} value)
(defn repeated-style [value] {:pre [(contains? o/repeated value)]} value)
(defn rewritten-style [value] {:pre [(contains? o/rewritten value)]} value)
(defn rebound-style [value] {:pre [(contains? o/rebound value)]} value)
(defn rebound-fn-style [value] {:pre [(contains? o/rebound-fn value)]} value)
(defn shadow-style [styles value] {:pre [(contains? styles value)]} value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [options :as o]))
(a/lookup-style :comma)
(a/lookup-style nil)
(a/use-style nil)
(a/use-style :other)
(binding [o/*dynamic-styles* #{:other}] (a/dynamic-style :other))
(a/repeated-style :other)
(o/replace!)
(a/rewritten-style :other)
(with-redefs [o/rebound #{:other}] (a/rebound-style :other))
(with-redefs-fn {#'o/rebound-fn #{:other}} #(a/rebound-fn-style :other))
(a/shadow-style #{:other} :other)")
        issues (:diagnostics (check/check-files [client options provider] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest finite-set-preconditions-distinguish-lookup-from-membership
  (let [provider (parse/parse-string "dialects.clj" "(ns dialects (:require [clojure.spec.alpha :as s]))
(defn lookup [value] {:pre [(#{:ansi :h2 false nil} value)]} value)
(defn membership [value] {:pre [(contains? #{:ansi false nil} value)]} value)
(defn numeric [value] {:pre [(#{1} value)]} value)
(defn computed [value option] {:pre [(#{:ansi option} value)]} value)
(defn shadow [contains? value] {:pre [(contains? #{:ansi} value)]} value)
(s/fdef code :args (s/cat :value keyword?) :ret (s/or :ansi #{:ansi} :h2 #{:h2}))
(defn code [value] {:pre [(#{:ansi :h2} value)]} value)")
        client (parse/parse-string "client.clj" "(ns client (:require [dialects :as d]))
(d/lookup :ansi)
(d/lookup :postgres)
(d/lookup false)
(d/lookup nil)
(d/membership :ansi)
(d/membership nil)
(d/membership false)
(d/membership :postgres)
(d/numeric 1N)
(d/computed :other :other)
(d/shadow (constantly true) :other)
(d/code :postgres)")
        result (check/check-files [client provider] {})
        issues (:diagnostics result)]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [3 4 5 9])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-key-preconditions-keep-present-nil-and-exclude-absent-keys
  (let [provider (parse/parse-string "options.clj" "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::token (s/nilable string?))
(defn options [{:keys [label] :as data}] {:pre [(contains? data :token)]} (:token data))
(defn direct [data] {:pre [(and (map? data) (contains? data :token))]} (:token data))
(defn polymorphic [data] {:pre [(contains? data :token)]} true)
(s/fdef seen :args (s/cat :data (s/keys :opt-un [::token])) :ret (s/keys :req-un [::token]))
(defn seen [data] {:pre [(contains? data :token)]} data)
(defn either [{:keys [label] :as data}]
  {:pre [(or (contains? data :token) (contains? data :alternate))]}
  (or (:token data) (:alternate data)))
(defn shadow [contains? {:keys [label] :as data}] {:pre [(contains? data :token)]} label)")
        client (parse/parse-string "client.clj" "(ns client (:require [options :as o]))
(o/options {:token nil})
(o/options {})
(o/direct {:token nil})
(o/direct {})
(o/polymorphic #{:token})
(o/seen {:token nil})
(o/either {:alternate \"value\"})
(o/shadow (constantly true) {})")
        result (check/check-files [client provider] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 3 "TSP2741"] ["client.clj" 5 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest fixed-integer-guards-from-preconditions-use-ranges
  (let [provider (parse/parse-string "ids.clj" "(ns ids (:require [clojure.spec.alpha :as s]))
(defn positive [value] {:pre [(pos-int? value)]} value)
(defn natural [value] {:pre [(nat-int? value)]} value)
(defn signed [value] {:pre [(integer? value) ((some-fn pos-int? neg-int?) value)]} value)
(defn impossible [value] {:pre [(pos-int? value) (neg-int? value)]} value)
(s/fdef bounded :args (s/cat :value (s/int-in -5 10)) :ret (s/int-in 1 10))
(defn bounded [value] {:pre [(pos-int? value)]} value)")
        client (parse/parse-string "client.clj" "(ns client (:require [ids :as i]))
(i/positive 1)
(i/positive 0)
(i/positive 1N)
(i/natural 0)
(i/natural -1)
(i/signed -2)
(i/signed 2)
(i/signed 0)
(i/signed 2N)
(i/impossible 1)
(i/bounded 7)")
        result (check/check-files [client provider] {})
        issues (:diagnostics result)]
    (is (= (conj (mapv #(vector "client.clj" % "TSP2345") [3 4 6 9 10 11])
                 ["ids.clj" 5 "TSP114-01"])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest preconditions-distinguish-core-vars-from-shadowed-predicates
  (let [api (parse/parse-string "api.clj" "(ns api (:refer-clojure :exclude [string?]))
(defn string? [x] (number? x))
(defn local-var [x] {:pre [(string? x)]} x)
(defn local-param [number? x] {:pre [(number? x)]} x)
(defn explicit [number? x] {:pre [(clojure.core/number? x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/local-var 42)
(api/local-param string? \"text\")
(api/explicit string? 42)
(api/explicit string? \"text\")")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [f (fn [number? x] {:pre [(number? x)]} x)]
    (is (= "text" (f string? "text")))))

(deftest preconditions-recognize-shadowing-through-parameter-destructuring
  (let [r (checked "(defn by-key [{:keys [string?]} x] {:pre [(string? x)]} x)
(defn by-position [[string?] x] {:pre [(string? x)]} x)
(defn by-rest [x & {:keys [string?]}] {:pre [(string? x)]} x)
(defn explicit [{:keys [string?]} x] {:pre [(clojure.core/string? x)]} x)
(by-key {:string? number?} 42)
(by-position [number?] 42)
(by-rest 42 :string? number?)
(explicit {:string? number?} \"text\")
(explicit {:string? number?} 42)")]
    (is (= [[10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [f (fn [{:keys [string?]} x] {:pre [(string? x)]} x)]
    (is (= 42 (f {:string? number?} 42)))))

(deftest preconditions-keep-the-narrower-compatible-type-in-either-order
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn a [x] {:pre [(int? x) (number? x)]} x)
(defn b [x] {:pre [(number? x) (int? x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/a 2)
(api/b 2)
(api/a 2.5)
(api/b 2.5)")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["int?" "int?"] (mapv #(main/type-at r "client.clj" % 1) [2 3]))))
  (let [f (fn [x] {:pre [(int? x) (number? x)]} x)]
    (is (= 2 (f 2)))
    (is (thrown? AssertionError (f 2.5)))))

(deftest incompatible-preconditions-point-at-the-conflicting-condition
  (let [r (checked "(defn possible [x] {:pre [(int? x) (number? x)]} x)
(defn impossible [x] {:pre [(string? x) (number? x)]} x)
(possible 42)
(impossible 42)
(impossible \"text\")")]
    (is (= [[3 "TSP114-01"] [5 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= 41 (get-in r [:diagnostics 0 :pos :col]))))
  (let [f (fn [x] {:pre [(string? x) (number? x)]} x)]
    (is (thrown? AssertionError (f 42)))
    (is (thrown? AssertionError (f "text")))))

(deftest precondition-nil-tests-preserve-false-and-detect-missing-values
  (let [r (checked "(defn present [x] {:pre [(some? x)]} x)
(defn absent [x] {:pre [(nil? x)]} x)
(present false)
(absent nil)
(present nil)
(absent false)
(defn impossible [x] {:pre [(some? x) (nil? x)]} x)")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP114-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["some?" "nil?"]
           (mapv #(main/type-at r "spec_args.clj" % 1) [4 5]))))
  (let [present (fn [x] {:pre [(some? x)]} x)]
    (is (false? (present false)))
    (is (thrown? AssertionError (present nil)))))

(deftest preconditions-complement-direct-nil-tests
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn present [x] {:pre [(not (nil? x))]} x)
(defn absent [x] {:pre [(not (some? x))]} x)
(defn shadowed [nil? x] {:pre [(not (nil? x))]} x)
(defn compound [x] {:pre [(not (and (nil? x) false))]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/present false)
(api/present nil)
(api/absent nil)
(api/absent false)
(api/shadowed (constantly false) nil)
(api/compound nil)")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [present (fn [x] {:pre [(not (nil? x))]} x)
        absent (fn [x] {:pre [(not (some? x))]} x)]
    (is (false? (present false)))
    (is (nil? (absent nil)))
    (is (thrown? AssertionError (present nil)))
    (is (thrown? AssertionError (absent false)))))

(deftest preconditions-infer-resolved-instance-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.io File]))
(defn file-name [x] {:pre [(instance? File x)]} (.getName x))
(defn shadowed [^Class File x] {:pre [(instance? File x)]} x)
(defn present [x] {:pre [(instance? Object x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/file-name (java.io.File. \"text\"))
(api/file-name \"text\")
(api/shadowed java.lang.String \"text\")
(api/present nil)")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 2 "TSP7023"] ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [f (fn [x] {:pre [(instance? java.io.File x)]} (.getName ^java.io.File x))]
    (is (= "text" (f (java.io.File. "text"))))
    (is (thrown? AssertionError (f "text")))))

(deftest preconditions-extract-facts-from-conjunctions
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn text [x] {:pre [(and (string? x) (seq x))]} x)
(defn index [x] {:pre [(and (number? x) (and (int? x)))]} x)
(defn shadowed [and x] {:pre [(and (string? x))]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/text \"text\")
(api/text 42)
(api/index 0)
(api/index 1.5)
(api/shadowed not 42)")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [f (fn [x] {:pre [(and (string? x) (seq x))]} x)]
    (is (= "text" (f "text")))
    (is (thrown? AssertionError (f 42)))))

(deftest preconditions-infer-unions-only-with-a-fact-for-each-alternative
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn label [x] {:pre [(or (string? x) (keyword? x))]} (name x))
(defn nil-or-positive [x] {:pre [(or (nil? x) (and (number? x) (pos? x)))]} x)
(defn mixed [x y] {:pre [(or (string? x) (number? y))]} x)
(defn opaque [x] {:pre [(or (string? x) (identity x))]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/label \"text\")
(api/label :ok)
(api/label 42)
(api/nil-or-positive nil)
(api/nil-or-positive 42)
(api/nil-or-positive :wrong)
(api/mixed :ok 42)
(api/opaque 42)")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [f (fn [x] {:pre [(or (nil? x) (and (number? x) (pos? x)))]} x)]
    (is (nil? (f nil)))
    (is (= 42 (f 42)))
    (is (thrown? AssertionError (f -1)))
    (is (thrown? AssertionError (f :wrong)))))

(deftest preconditions-read-inline-predicate-combinations
  (let [api (parse/parse-string "api.clj" "(ns api
  (:refer-clojure :rename {some-fn either}))
(defn driver [id]
  {:pre [((either keyword? string?) id)]}
  (name id))
(defn text [x]
  {:pre [((every-pred string? seq) x)]}
  (subs x 1))
(defn label [{:keys [title] :as options}]
  {:pre [((either string? nil?) title)]}
  (when (some? (:title options)) (subs (:title options) 0)))
(defn shadowed [either x] {:pre [((either keyword? string?) x)]} x)
(defn opaque [x] {:pre [((either string? identity) x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/driver :pg)
(a/driver \"pg\")
(a/driver 7)
(a/text \"text\")
(a/text nil)
(a/label {:title \"label\"})
(a/label {})
(a/label {:title 1})
(a/shadowed (fn [_ _] identity) 7)
(a/opaque 7)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 9 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [driver (fn [x] {:pre [((some-fn keyword? string?) x)]} (name x))
        text (fn [x] {:pre [((every-pred string? seq) x)]} (subs x 1))]
    (is (= "pg" (driver :pg) (driver "pg")))
    (is (= "ext" (text "text")))
    (is (thrown? AssertionError (driver 7)))
    (is (thrown? AssertionError (text nil)))))

(deftest later-preconditions-eliminate-disjoint-union-alternatives
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn choose [x]
  {:pre [(or (string? x) (number? x))
         (or (string? x) (keyword? x))
         (number? x)]}
  x)
(defn available [x]
  {:pre [(or (string? x) (number? x))
         (or (string? x) (keyword? x))]}
  x)
(defn present [x]
  {:pre [(some? x) (or (nil? x) (string? x))]}
  x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/choose 42)
(api/available \"text\")
(api/available 42)
(api/present \"text\")
(api/present false)")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 5 "TSP114-01"] ["client.clj" 2 "TSP2345"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["string?" "string?"] (mapv #(main/type-at r "client.clj" % 1) [3 5]))))
  (let [f (fn [x] {:pre [(or (string? x) (number? x))
                         (or (string? x) (keyword? x))]} x)]
    (is (= "text" (f "text")))
    (is (thrown? AssertionError (f 42)))))

(deftest an-unconstrained-spec-precondition-keeps-the-concrete-fact
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::anything any?)
(defn guarded [x] {:pre [(string? x) (s/valid? ::anything x)]} (subs x 0))
(defn reversed [x] {:pre [(s/valid? ::anything x) (string? x)]} (subs x 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/guarded \"text\")
(api/guarded 42)
(api/reversed \"text\")
(api/reversed 42)")
        r (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["string?" "string?"] (mapv #(main/type-at r "client.clj" % 1) [2 4]))))
  (let [f (fn [x] {:pre [(string? x) (s/valid? any? x)]} (subs x 0))]
    (is (= "text" (f "text")))
    (is (thrown? AssertionError (f 42)))))

(deftest explicit-contracts-keep-their-call-types-and-refine-function-bodies
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef text :args (s/cat :x (s/nilable string?)) :ret string?)
(defn text [x] {:pre [(some? x)]} (subs x 0))
(defn tagged {:t/sig '[any? :-> string?]} [x] {:pre [(string? x)]} (subs x 0))
(defn wrong {:t/sig '[any? :-> string?]} [x] {:pre [(string? x)]} (inc x))
(defn malformed {:t/sig '[any? :-> string?]} [x]
  {:pre [(string? x) (number? x 0)]}
  (subs x 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/text \"text\")
(api/text nil)
(api/text 42)
(api/tagged :tag)")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 5 "TSP2322"] ["api.clj" 5 "TSP2345"] ["api.clj" 7 "TSP2554"]
            ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [f (fn [x] {:pre [(some? x)]} (subs x 0))]
    (is (= "text" (f "text")))
    (is (thrown? AssertionError (f nil)))))

(deftest conflicting-preconditions-link-the-unchanged-parameter-contract
  (let [api (parse/parse-string "src/api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn from-inline {:t/sig '[number? :-> number?]} [x]
  {:pre [(string? x)]} x)
(defn from-spec [x] {:pre [(number? x)]} x)
(defn partial-overlap {:t/sig '[(s/nilable string?) :-> string?]} [x]
  {:pre [(string? x)]} x)
(from-inline 1)
(from-inline \"no\")
(defn from-field {:t/sig '[(s/keys :req-un [::name]) :-> any?]} [row]
  {:pre [(number? (get row :name))]} row)")
        spec (parse/parse-string "src/contracts.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef from-spec :args (s/cat :x string?) :ret string?)
(s/def ::name string?)")
        issues (:diagnostics (check/check-files [spec api] {}))]
    (is (= [[3 "TSP114-02"] [4 "TSP114-02"] [8 "TSP2345"] [10 "TSP114-02"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= [["src/api.clj" 2] ["src/contracts.clj" 2]]
           (mapv (fn [d] ((juxt :file (comp :row :pos)) (first (:related d)))) (take 2 issues))))))

(deftest function-preconditions-follow-clojure-source-precedence
  (let [source "(ns example)
(defn from-meta ^{:pre [(string? x)]} [x] (subs x 0))
(defn from-list [x] {:pre ((string? x))} (subs x 0))
(defn from-body ^{:pre [(number? x)]} [x] {:pre [(string? x)]} (subs x 0))
(defn malformed [] {:pre true} :ok)
(defn map-result [] {:pre [false]})
(from-meta 1)
(from-list 1)
(from-body 1)
(mapv (fn [x] {:pre [(string? x)]} (subs x 0)) [\"ok\"])
(mapv (fn [x] {:pre [true]} x) [\"ok\"])
(defn label {:t/sig '[(s/nilable string?) :-> string?]} [x]
  {:pre [(some? x) (string? (subs x 0))]} x)"
        result (check/check-files [(parse/parse-string "example.clj" source)] {})]
    (is (= [[5 "TSP114-04"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result))) (pr-str (:diagnostics result)))
    (is (str/includes? (main/type-at result "example.clj" 6 21) ":pre")))
  (let [f (fn ^{:pre [(number? x)]} [x] {:pre [(string? x)]} (subs x 0))
        empty-pre (fn [] {:pre [false]})
        unchecked (binding [*assert* false] (eval '(fn [x] {:pre [(string? x)]} x)))]
    (is (= "ok" (f "ok")))
    (is (thrown? AssertionError (f 1)))
    (is (= {:pre [false]} (empty-pre)))
    (is (= 1 (unchecked 1)))))

(deftest incomplete-preconditions-are-observable-when-requested
  (let [file (parse/parse-string "sample.clj" "(ns sample)
(defn acceptable [x]
  {:pre [(or (nil? x) (and (number? x) (pos? x)))]} x)
(acceptable nil)
(acceptable -1)")
        result (check/check-files [file] {::check/coverage true :levels {'TSP114-03 :warning}})]
    (is (empty? (:diagnostics (check/check-files [file] {}))))
    (is (= [[3 40 "TSP114-03" :warning]]
           (mapv (fn [d] [(:row (:pos d)) (:col (:pos d)) (:code d) (:severity d)]) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= [:unchecked-precondition] (mapv :reason (get-in result [:coverage :gaps]))))))

(deftest one-or-more-in-calls-and-partial
  (let [r (checked "(sp/fdef total :args (sp/cat :prefix string? :xs (sp/+ int?)) :ret string?)
(defn total [prefix & xs] (if xs prefix nil))
(total \"ok\" 1 2)
(total \"too short\")
(apply total \"too short\" [])
(apply total [\"ok\" 1])
(apply total [\"wrong\" :value])
(let [f (partial total \"too short\")] (f))
(let [f (partial total \"ok\" 1)] (f))
(sp/fdef optional :args (sp/cat :xs (sp/* int?)) :ret any?)
(defn optional [& xs] xs)
(optional)")]
    (is (= ["TSP2554" "TSP2554" "TSP2345" "TSP2554"] (diagnostic-codes r))
        (pr-str (:diagnostics r)))
    (is (str/includes? (:message (first (:diagnostics r))) "expects 2+ argument(s)"))))

(deftest finite-alternatives-in-another-namespace
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as spec]))
(spec/fdef lookup :args (spec/alt :one int? :two (spec/cat :key string? :id int?)) :ret string?)
(defn lookup ([id] (str id)) ([key id] (str key id)))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/lookup 1)
(apply a/lookup [\"key\" 1])
(a/lookup \"key\")
(a/lookup \"key\" :oops)
(apply a/lookup [])")
        r (check/check-files [client api] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["string?" "string?"] (mapv #(main/type-at r "client.clj" % 1) [2 3])))))

(deftest named-argument-regexes-use-their-declaring-namespace
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as spec]))
(spec/def ::pair (spec/cat :text string? :n int?))
(spec/def ::kind (spec/? keyword?))
(spec/def ::count int?)")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/fdef render :args ::alias :ret string?)
(s/def ::alias ::args)
(s/def ::args (s/cat :pair ::d/pair :kind ::d/kind))
(defn render ([text n] (render text n :normal)) ([text n kind] (str text n kind)))
(s/fdef total :args (s/cat :counts (s/+ ::d/count)) :ret int?)
(defn total [& counts] (reduce + counts))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render \"hi\" 2)
(apply a/render [\"hi\" 2 :fast])
(a/render 2 \"hi\")
(a/render \"hi\" 2 \"fast\")
(a/render \"hi\")
(a/total 2 3)
(a/total :wrong)
(a/total)")
        result (check/check-files [client api domain] {})]
    (is (= [["api.clj" 4 "TSP9002"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2554"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2554"]
            ["domain.clj" 2 "TSP9002"] ["domain.clj" 3 "TSP9002"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest named-argument-regexes-preserve-unsupported-cases
  (let [result (checked "(sp/def ::ordinary int?)
(sp/def ::part (sp/cat :x int? :y int?))
(sp/def ::recursive (sp/cat :next ::recursive))
(sp/fdef ordinary :args ::ordinary)
(sp/fdef repeated :args (sp/cat :parts (sp/+ ::part)))
(sp/fdef recursive :args ::recursive)
(sp/fdef missing :args ::missing)")]
    (is (= [[3 "TSP9002"] [4 "TSP9002"] [5 "TSP9002"] [6 "TSP9002"]
            [7 "TSP9002"] [8 "TSP9002"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest filtered-argument-regexes-retain-their-positional-contract
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::args (s/& (s/cat :text string? :offset (s/? int?))
                  #(<= (get % :offset 0) (count (:text %)))))
(s/fdef prefix :args ::args :ret string?)
(defn prefix ([text] text) ([text offset] (subs text 0 offset)))
(s/fdef keep-int :args (s/& int?) :ret int?)
(defn keep-int [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/prefix \"hello\")
(apply a/prefix [\"hello\" 2])
(a/prefix 42)
(a/prefix \"hello\" \"2\")
(a/prefix)
(a/keep-int 1)
(a/keep-int :wrong)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 2 "TSP9002"] ["api.clj" 4 "TSP9002"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2554"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (str/includes? (:message (second diagnostics)) "(fn*")))
  (let [regex (s/& (s/cat :text string? :offset (s/? int?))
                   #(<= (get % :offset 0) (count (:text %))))]
    (is (= [true true false false false]
           (mapv #(s/valid? regex %) [["hello"] ["hello" 2] ["hello" 6] [42] []]))))
  (is (s/valid? (s/& int?) [1])))

(deftest variadic-regex-alternatives-check-each-branch
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/alt :label (s/cat :text string?) :ids (s/+ int?)) :ret string?)
(defn render [& args] (str args))
(s/fdef retain :args (s/cat :kind keyword?
                            :values (s/alt :numbers (s/+ int?) :labels (s/+ string?))) :ret any?)
(defn retain [kind & values] values)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render \"alone\")
(apply a/render [1 2])
(a/render \"alone\" 2)
(a/render :wrong)
(a/render)
(a/retain :k 1 2)
(a/retain :k \"a\" \"b\")
(a/retain :k 1 \"b\")
(apply a/retain [:k])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2554"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [regex (s/alt :label (s/cat :text string?) :ids (s/+ int?))]
    (is (= [true true false false]
           (mapv #(s/valid? regex %) [["alone"] [1 2] ["alone" 2] []])))))

(deftest optional-variadic-regexes-retain-the-absent-branch
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::options (s/cat :format keyword? :widths (s/+ int?)))
(s/fdef columns :args (s/cat :name string? :opts (s/? ::options)) :ret string?)
(defn columns [name & _] name)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/columns \"name\")
(a/columns \"name\" :format 1 2)
(apply a/columns [\"name\" :format 1])
(a/columns \"name\" :format)
(a/columns \"name\" :format \"bad\")
(a/columns 42)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 2 "TSP9002"] ["client.clj" 5 "TSP2554"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [regex (s/cat :name string? :opts (s/? (s/cat :format keyword? :widths (s/+ int?))))]
    (is (= [true true false]
           (mapv #(s/valid? regex %) [["name"] ["name" :format 1] ["name" :format]])))))

(deftest spec-keys-regex-checks-keyword-pairs-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::timeout int?)
(s/def ::verbose boolean?)
(s/def ::extension keyword?)
(s/fdef connect :args (s/cat :host string? :opts (s/keys* :req-un [::timeout] :opt [::verbose]))
  :ret string?)
(defn connect [host & {:keys [timeout]}] (subs host timeout))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/connect \"local\" :timeout 1)
(apply a/connect [\"local\" :timeout 1])
(let [key :timeout] (a/connect \"local\" key 1))
(a/connect \"local\" :timeout \"discarded\" :timeout 1)
(a/connect \"local\" :timeout 1 :verbose \"ordinary extra key\")
(a/connect \"local\")
(a/connect \"local\" :timeout \"1\")
(a/connect \"local\" {:timeout 1})
(a/connect \"local\" :timeout 1 ::a/verbose :wrong)
(a/connect \"local\" :timeout 1 ::a/extension 42)
(a/connect \"local\" 42 1)
(a/connect 42 :timeout 1)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 7 "TSP2741"] ["client.clj" 8 "TSP2322"] ["client.clj" 9 "TSP2554"]
            ["client.clj" 10 "TSP2322"] ["client.clj" 11 "TSP2345"] ["client.clj" 12 "TSP2345"]
            ["client.clj" 13 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-keys-regex-checks-finite-computed-options
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::timeout int?)
(s/def ::limit int?)
(s/def ::selector #{:timeout :limit})
(s/fdef connect :args (s/keys* :req-un [(or ::timeout ::limit)]) :ret int?)
(defn connect [& {:keys [timeout limit]}] (or timeout limit 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef valid :args (s/cat :option ::a/selector) :ret int?)
(defn valid [option] (a/connect option 1))
(s/fdef repeated :args (s/cat :option ::a/selector) :ret int?)
(defn repeated [option] (apply a/connect [option \"ignored\" option 1]))
(s/fdef wrong :args (s/cat :option ::a/selector) :ret int?)
(defn wrong [option] (a/connect option \"1\"))
(s/fdef missing :args (s/cat :option #{:timeout :different}) :ret int?)
(defn missing [option] (a/connect option 1))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[7 "TSP2322"] [7 "TSP2322"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= #{"value of :limit: \"1\" is not assignable to :api/limit (int?)"
             "value of :timeout: \"1\" is not assignable to :api/timeout (int?)"}
           (set (map :message (take 2 issues)))))))

(deftest spec-keys-regex-checks-the-implementation-arity
  (let [result (checked "(sp/def ::timeout int?)
(sp/fdef variadic :args (sp/cat :name string? :opts (sp/keys* :req-un [::timeout])) :ret string?)
(defn variadic [name key value & more] name)
(sp/fdef fixed :args (sp/cat :name string? :opts (sp/keys* :req-un [::timeout])) :ret string?)
(defn fixed [name key value] name)
(sp/fdef empty-options :args (sp/keys*) :ret int?)
(defn empty-options [& {:as opts}] (.size ^java.util.Map opts))")
        issues (:diagnostics result)]
    (is (some #(and (= "TSP2790" (:code %)) (= 6 (get-in % [:pos :row]))) issues))
    (is (= #{6 8} (set (map #(get-in % [:pos :row]) issues))) (pr-str issues))
    (is (some #(and (= "TSP2531" (:code %)) (= 8 (get-in % [:pos :row]))) issues)))
  (is (nil? ((fn [& {:as opts}] opts))))
  (is (s/valid? (s/keys*) [])))

(deftest nested-alternatives-and-optional-before-rest
  (let [spec (s/cat :prefix (s/? string?) :xs (s/+ int?))]
    (is (= [true true false false]
           (mapv #(s/valid? spec %) [[1] ["prefix" 1 2] [] ["prefix"]]))))
  (let [r (checked "(sp/fdef render :args (sp/cat :prefix (sp/? string?) :xs (sp/+ int?)) :ret any?)
(defn render [& xs] xs)
(render 1)
(render \"prefix\" 1 2)
(render)
(apply render [\"prefix\"])
(sp/fdef lookup :args (sp/cat :target (sp/alt :idx int? :name string?) :fallback (sp/? keyword?)) :ret any?)
(defn lookup [target & fallback] [target fallback])
(lookup \"name\" :default)
(lookup 1)
(lookup :wrong)
(sp/fdef nested :args (sp/cat :part (sp/cat :value int? :label string?) :flag boolean?) :ret any?)
(nested 1 \"name\" true)")]
    (is (= ["TSP2554" "TSP2345" "TSP2345"] (diagnostic-codes r))
        (pr-str (:diagnostics r)))))

(deftest checks-implementation-and-fspec-minimum
  (let [r (checked "(sp/fdef render :args (sp/alt :idx int? :name string?) :ret int?)
(defn render [x] x)
(sp/fdef only-zero :args (sp/alt :zero (sp/cat) :one int?) :ret int?)
(defn only-zero [] 0)
(sp/fdef invoke :args (sp/cat :f (sp/fspec :args (sp/cat :xs (sp/+ int?)) :ret int?)) :ret int?)
(defn invoke [f] (f 2))
(defn one {:t/sig '[int? :-> int?]} [x] x)
(invoke one)
(invoke (fn [x & xs] x))")]
    (is (= ["TSP2322" "TSP2790" "TSP2345"] (diagnostic-codes r))
        (pr-str (:diagnostics r)))))

(deftest finite-overloads-as-callbacks-and-equivalent-rest-signatures
  (let [r (checked "(sp/fdef show :args (sp/alt :idx int? :name string?) :ret string?)
(defn show [x] (str x))
(sp/fdef invoke :args (sp/cat :f (sp/fspec :args (sp/alt :idx int? :name string?) :ret string?)) :ret string?)
(defn invoke [f] (f \"text\"))
(invoke show)
(sp/fdef keep-first :args (sp/cat :xs (sp/+ int?)) :ret int?)
(defn keep-first {:t/sig '[int? & int? :-> int?]} [x & xs] x)
(keep-first 2)")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest one-body-proves-each-declared-overload
  (let [r (checked "(defn swapped {:t/sig '([int? :-> int?] [string? :-> string?])} [x]
  (if (int? x) \"wrong\" 1))
(defn correlated {:t/sig '([int? int? :-> int?] [string? string? :-> int?])} [x y]
  (if (int? x) (inc y) (count y)))
(correlated 1 2)
(correlated \"good\" \"text\")")
        issues (:diagnostics r)]
    (is (= [[3 "TSP2322"] [3 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (every? #(str/includes? (:message %) "overload") issues))
    (is (= "(t/or int? string?)" (main/type-at r "spec_args.clj" 2 66)))))

(deftest overlap-results-agree-across-declaration-order-and-apply
  (let [r (checked "(defn broad-first {:t/sig '([number? :-> number?] [int? :-> int?])} [x] x)
(defn narrow-first {:t/sig '([int? :-> int?] [number? :-> number?])} [x] x)
(defn integer-only {:t/sig '[int? :-> int?]} [x] x)
(integer-only (broad-first 1))
(integer-only (narrow-first 1))
(integer-only (apply broad-first [1]))
(integer-only (apply narrow-first [1]))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= "int?" (main/type-at r "spec_args.clj" 5 15)))
    (is (= "int?" (main/type-at r "spec_args.clj" 7 15)))))

(deftest apply-distinguishes-an-impossible-length-from-partial-coverage
  (let [r (checked "(defn pair {:t/sig '[int? int? :-> int?]} [a b] (+ a b))
(defn three {:t/sig '[(s/coll-of int? :kind vector? :min-count 3) :-> t/unknown]} [xs]
  (apply pair xs))
(defn uncertain {:t/sig '[(s/coll-of int? :kind vector? :min-count 1) :-> t/unknown]} [xs]
  (apply pair xs))
(apply pair 1 [2])")]
    (is (= [[4 "TSP2554"] [6 "TSP410-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest function-spec-options-accept-trailing-maps
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef render {:args (s/cat :text string?) :ret string?})
(defn render [text] text)
(s/fdef add :args (s/cat :n int?) :ret string? {:ret int?})
(defn add [n] (inc n))
(s/fdef invoke {:args (s/cat :f (s/fspec {:args (s/cat :n int?) :ret int?})) :ret int?})
(defn invoke [f] (f 2))
(s/fdef broken :args (s/cat :value int?) :ret)
(defn broken [value] value)
(s/def ::broken-callback (s/fspec :args))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render \"valid\")
(a/render 42)
(inc (a/add 2))
(a/add \"2\")
(a/invoke a/add)
(a/invoke a/render)
(a/broken :valid)")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 8 "TSP9002"] ["api.clj" 10 "TSP9002"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest return-only-spec-checks-bodies-and-cross-namespace-calls
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef render :ret string?)
(defn render
  ([] \"default\")
  ([^String label] label)
  ([left right & rest] (str left right (count rest))))
(s/fdef wrong :ret string?)
(defn wrong [] 42)
(s/fdef external :ret int?)
(s/fdef same :ret string?)
(defn same {:t/sig '[int? :-> string?]} [x] (str x))
(s/fdef disagree :ret string?)
(defn disagree {:t/sig '[int? :-> int?]} [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn accepts [^String x] x)
(accepts (a/render))
(accepts (a/render \"valid\"))
(accepts (a/render \"a\" \"b\" \"c\"))
(inc (a/render))
(a/render 42)
(inc (a/external :anything))
(accepts (a/external))")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 8 "TSP2322"] ["api.clj" 13 "TSP2790"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest argument-only-spec-infers-results-per-fixed-arity
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::code int?)
(s/fdef code-of :args (s/cat :row (s/keys :req-un [::code])))
(defn code-of [{:keys [code]}] code)
(s/fdef label :args (s/cat :id int?))
(defn label [id] (str \"object-\" id))
(s/fdef pick :args (s/alt :text (s/cat :x string?) :integer (s/cat :x int?)))
(defn pick [x] x)
(s/fdef varied :args (s/alt :empty (s/cat) :one (s/cat :n int?)))
(defn varied ([n] n) ([] \"none\"))
(s/fdef mutable :args (s/cat))
(defn ^:dynamic mutable [] 1)
(s/fdef external :args (s/cat :x int?))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn text [^String x] x)
(inc (a/code-of {:code 1}))
(text (a/code-of {:code 1}))
(text (a/label 1))
(inc (a/label 1))
(text (a/pick \"valid\"))
(inc (a/pick 2))
(text (a/pick 2))
(text (a/varied))
(inc (a/varied 1))
(inc (a/varied))
(text (a/mutable))
(text (a/external 1))")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 12 "TSP2345"] ["client.clj" 13 "TSP210-01"] ["client.clj" 14 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest argument-only-spec-infers-results-from-an-unambiguous-rest-body
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef first-count :args (s/+ int?))
(defn first-count [& xs] (first xs))
(s/fdef first-or-zero :args (s/cat :message string? :values (s/* int?)))
(defn first-or-zero [message & xs] (or (first xs) 0))
(s/fdef maybe-count :args (s/* int?))
(defn maybe-count [& xs] (first xs))
(s/fdef mixed :args (s/cat :message string? :values (s/* int?)))
(defn mixed ([message] 42) ([message & xs] (str (first xs))))
(s/fdef rest-only :args (s/alt :single (s/cat :message string?)
                              :many (s/cat :message string? :values (s/+ int?))))
(defn rest-only ([message] 42) ([message & xs] (str (first xs))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(inc (a/first-count 2 3))
(str/trim (a/first-count 2 3))
(inc (a/first-or-zero \"ready\"))
(inc (a/maybe-count))
(a/first-count)
(if-some [v (a/maybe-count 3)] (inc v) 0)
(str/upper-case (a/mixed \"ready\"))
(str/upper-case (a/rest-only \"ready\" 3))
(inc (a/rest-only \"ready\"))")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2554"]
            ["client.clj" 8 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest argument-only-spec-keeps-fixed-positions-in-variadic-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef choose :args (s/cat :label string? :amount (s/? int?)))
(defn choose [label & [amount]] (or amount label))
(s/fdef override :args (s/cat :label string? :amount (s/? int?)))
(defn override ([label] 7) ([label & [amount]] (or amount label)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (a/choose \"valid\"))
(inc (a/choose \"valid\" 2))
(inc (a/choose \"invalid\"))
(str/trim (a/choose \"invalid\" 2))
(inc (a/override \"valid\"))
(str/trim (a/override \"invalid\"))")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest keyword-argument-spec-infers-the-result-of-map-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::limit int?)
(s/def ::label string?)
(s/fdef limit-of :args (s/keys* :req-un [::limit]))
(defn limit-of [& {:keys [limit]}] limit)
(s/fdef label-of :args (s/keys* :opt-un [::label]))
(defn label-of [& {:keys [label]}] label)
(s/fdef options :args (s/keys*))
(defn options [& {:as opts}] opts)
(s/fdef total :args (s/cat :base int? :opts (s/keys* :req-un [::limit])))
(defn total [base & {:keys [limit]}] (+ base limit))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(inc (a/limit-of :limit 2))
(str/trim (a/limit-of :limit 2))
(when-some [label (a/label-of :label \"x\")] (str/upper-case label))
(str/upper-case (a/label-of))
(.size ^java.util.Map (a/options))
(inc (a/total 3 :limit 2))
(a/limit-of :limit \"wrong\")")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2531"]
            ["client.clj" 8 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest contains-preconditions-require-keys-in-known-nested-maps
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn require-tag [request]
  {:pre [(map? request) (contains? (get request :meta) :tag) (map? (:meta request))]}
  :ok)
(defn deep [request]
  {:pre [(map? request) (map? (:meta request)) (map? (get-in request [:meta :route]))
         (contains? (get-in request [:meta :route]) \"key\")]}
  :ok)
(defn associative [request]
  {:pre [(map? request) (contains? (:meta request) :tag)]}
  :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/require-tag {:meta {:tag nil}})
(a/require-tag {:meta {:tag false}})
(a/require-tag {:meta {}})
(a/deep {:meta {:route {\"key\" nil}}})
(a/deep {:meta {:route {}}})
(a/associative {:meta (java.util.HashMap. {:tag 1})})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2741" [:meta :tag]]
            ["client.clj" 6 "TSP2741" [:meta :route "key"]]]
           (mapv (juxt :file (comp :row :pos) :code :type-path) issues))
        (pr-str issues))))

(deftest projected-preconditions-check-string-and-symbol-map-keys
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn login [payload]
  {:pre [(map? payload) (string? (get payload \"login\"))]}
  (subs (get payload \"login\") 0))
(defn empty-route [data]
  {:pre [(map? data) (contains? data 'route) (nil? (get data 'route))]}
  :ok)
(defn nested [data]
  {:pre [(map? data) (map? (get data \"route\")) (string? (get-in data [\"route\" 'label]))]}
  (get-in data [\"route\" 'label]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/login {\"login\" \"ok\"})
(a/login {\"login\" 42})
(a/login {})
(a/empty-route {'route nil})
(a/empty-route {})
(a/empty-route {'route 42})
(subs (a/nested {\"route\" {'label \"ok\"}}) 0)
(a/nested {\"route\" {'label 42}})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"]
            ["client.clj" 6 "TSP2741"] ["client.clj" 7 "TSP2322"]
            ["client.clj" 9 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["route" 'label] (:type-path (last issues))))))

(deftest nil-map-key-preconditions-check-cross-namespace-calls
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn label [m]
  {:pre [(map? m) (string? (get-in m [nil]))]}
  (subs (get m nil) 0))
(defn present [m]
  {:pre [(map? m) (contains? m nil)]}
  :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label {nil \"ready\"})
(a/label {nil 7})
(a/label {})
(a/present {nil nil})
(a/present {:other nil})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"]
            ["client.clj" 6 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? true? (map str/starts-with? (map :message issues)
                           ["value of nil:" "required key nil " "required key nil "])))))

(deftest scalar-map-key-preconditions-check-cross-namespace-calls
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn label [m]
  {:pre [(map? m) (contains? m false) (string? (get m 7))]}
  (subs (get m 7) 0))
(defn flag [m]
  {:pre [(map? m) (string? (get-in m [false])) (contains? m 7)]}
  (subs (get m false) 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label {false nil 7 \"ok\"})
(a/label {7 \"ok\"})
(a/label {false nil 7 42})
(a/flag {false \"ok\" 7 nil})
(a/flag {false \"ok\"})
(a/flag {false 42 7 nil})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2741"] ["client.clj" 4 "TSP2322"]
            ["client.clj" 6 "TSP2741"] ["client.clj" 7 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? true? (map str/starts-with? (map :message issues)
                           ["required key false " "value of 7:"
                            "required key 7 " "value of false:"])))))

(deftest nested-field-preconditions-use-required-map-prefixes
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.string :as str]))
(defn label [request]
  {:pre [(map? request) (string? (get-in request [:route :label])) (map? (:route request))]}
  (str/upper-case (get-in request [:route :label])))
(defn lookup-label [request]
  {:pre [(map? request) (string? (get-in request [:route :label]))]}
  (get-in request [:route :label]))
(defn details [request]
  {:pre [(map? request) (map? (:route request)) (map? (get-in request [:route :meta]))
         (or (nil? (:label (get (:route request) :meta)))
             (string? (get-in request [:route :meta :label])))]}
  :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label {:route {:label \"ok\"}})
(a/label {:route {:label 17}})
(a/label {:route {}})
(a/label {})
(a/label {:route \"scalar\"})
(defn route-lookup []
  (reify clojure.lang.ILookup
    (valAt [_ k] (when (= k :label) \"ok\"))
    (valAt [_ k default] (if (= k :label) \"ok\" default))))
(a/lookup-label {:route (route-lookup)})
(a/details {:route {:meta {}}})
(a/details {:route {:meta {:label \"ok\"}}})
(a/details {:route {:meta {:label 17}}})
(a/details {:route {}})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"]
            ["client.clj" 5 "TSP2741"] ["client.clj" 6 "TSP2322"]
            ["client.clj" 14 "TSP2322"] ["client.clj" 15 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest incompatible-field-preconditions-are-reported-at-the-test
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn impossible [opts]
  {:pre [(map? opts)
         (string? (:value opts))
         (number? (get opts :value))]}
  :done)
(defn exact [opts]
  {:pre [(map? opts)
         (number? (:value opts))
         (int? (:value opts))]}
  (:value opts))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/exact {:value 7}))
(a/exact {:value \"7\"})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP114-01"] ["client.clj" 3 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (str/includes? (:message (first issues)) "(:value opts)"))))

(deftest negated-nil-checks-infer-map-field-presence
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn with-label [opts]
  {:pre [(map? opts) (not (nil? (:label opts)))]}
  (:label opts))
(defn no-label [opts]
  {:pre [(map? opts) (not (some? (get opts :label)))]}
  :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/with-label {:label false})
(a/with-label {:label \"ready\"})
(a/with-label {})
(a/with-label {:label nil})
(a/no-label {})
(a/no-label {:label nil})
(a/no-label {:label false})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2741"] ["client.clj" 5 "TSP2322"] ["client.clj" 8 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest predicate-combinators-refine-projected-fields-in-contracts
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn title [opts]
  {:pre [(map? opts) ((some-fn nil? string?) (get opts :title))]}
  (or (:title opts) \"untitled\"))
(defn port [opts]
  {:pre [(map? opts) ((every-pred int? pos-int?) (:port opts))]}
  (inc (:port opts)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/title {})
(a/title {:title nil})
(a/title {:title \"ready\"})
(a/title {:title 42})
(a/port {:port 3})
(a/port {:port 0})
(a/port {})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2322"] ["client.clj" 7 "TSP2322"] ["client.clj" 8 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest alternative-preconditions-join-types-of-the-same-map-field
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn title [opts]
  {:pre [(map? opts) (or (nil? (:label opts)) (string? (:label opts)))]}
  (or (:label opts) \"untitled\"))
(defn token [opts]
  {:pre [(map? opts) (or (keyword? (:label opts)) (string? (get opts :label)))]}
  (name (:label opts)))
(defn by-label-or-id [opts]
  {:pre [(map? opts) (or (string? (:label opts)) (int? (:id opts)))]}
  :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/title {})
(a/title {:label nil})
(a/title {:label \"ready\"})
(a/title {:label 42})
(a/token {:label :ready})
(a/token {:label \"ready\"})
(a/token {})
(a/token {:label 42})
(a/by-label-or-id {:label 42 :id 42})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2322"] ["client.clj" 8 "TSP2741"] ["client.clj" 9 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nilable-field-preconditions-preserve-optional-and-required-keys
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::text (s/nilable string?))
(defn missing [opts] {:pre [(map? opts) (nil? (:label opts))]} :ok)
(defn nullable [opts]
  {:pre [(map? opts) (s/valid? ::text (get opts :label))]}
  (or (:label opts) \"missing\"))
(defn supplied [opts] {:pre [(nil? (get opts :label)) (contains? opts :label) (map? opts)]} :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/missing {})
(a/missing {:label nil})
(a/missing {:label \"bad\"})
(a/nullable {})
(a/nullable {:label nil})
(a/nullable {:label \"ready\"})
(a/nullable {:label 42})
(a/supplied {:label nil})
(a/supplied {})
(a/supplied {:label 42})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2322"] ["client.clj" 8 "TSP2322"]
            ["client.clj" 10 "TSP2741"] ["client.clj" 11 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest direct-field-preconditions-export-known-map-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(defn suffix [route]
  {:pre [(map? route) (string? (:label route))]}
  (subs (:label route) 1))
(defn checked [route]
  {:pre [(map? route) (s/valid? ::label (get route :label))]}
  (subs (:label route) 1))
(defn lookup [value]
  {:pre [(string? (:label value))]}
  (:label value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/suffix {:label \"ready\"})
(a/suffix {:label 42})
(a/suffix {})
(a/checked {:label \"ready\"})
(a/checked {:label 42})
(a/lookup (reify clojure.lang.ILookup
            (valAt [_ _] \"ready\")
            (valAt [_ _ _] \"ready\")))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"] ["client.clj" 6 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest projected-preconditions-refine-map-fields-and-inferred-returns
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::segment (s/nilable string?))
(s/def ::route (s/keys :opt-un [::segment]))
(s/fdef segment :args (s/cat :route ::route))
(defn segment [route]
  {:pre [(string? (:segment route))]}
  (:segment route))
(s/fdef suffix :args (s/cat :route ::route) :ret string?)
(defn suffix [route]
  {:pre [(string? (get route :segment))]}
  (subs (:segment route) 1))
(s/fdef bad :args (s/cat :route ::route) :ret number?)
(defn bad [route]
  {:pre [(string? (:segment route))]}
  (inc (:segment route)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/segment {:segment \"ready\"}) 1)
(a/suffix {:segment \"ready\"})
(a/suffix {:segment 42})
(a/suffix {})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 15 "TSP2345"] ["client.clj" 4 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest separate-vector-size-preconditions-intersect-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn size-of [xs]
  {:pre [(vector? xs) (<= 2 (count xs)) (<= (count xs) 4)]}
  (count xs))
(defn impossible [xs]
  {:pre [(vector? xs) (<= 2 (count xs)) (zero? (count xs))]}
  :unreachable)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/size-of [1 2]))
(a/size-of [1])
(a/size-of [1 2 3 4 5])
(a/impossible [1 2])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 6 "TSP114-01"] ["client.clj" 3 "TSP330-01"]
            ["client.clj" 4 "TSP330-01"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest string-size-preconditions-use-utf16-in-bodies-and-callers
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn label [value]
  {:pre [(string? value) (<= 2 (count value) 4)]}
  (count value))
(defn none [value]
  {:pre [(string? value) (zero? (count value)) (pos? (count value))]}
  :impossible)
(s/fdef nonempty-count :args (s/cat :value string?) :ret pos-int?)
(defn nonempty-count [value]
  {:pre [(string? value) (pos? (count value))]}
  (count value))
(defn any-count [value]
  {:pre [(pos? (count value))]}
  (count value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label \"😀\")
(a/label \"a\")
(a/label \"abcde\")
(a/label [:one :two])
(a/none \"x\")
(a/nonempty-count \"😀\")
(a/any-count [:one])
(a/any-count \"x\")")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 6 "TSP114-01"]
            ["api.clj" 13 "TSP210-01"] ["api.clj" 14 "TSP210-01"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "[:string {:min 1}]" (main/type-at result "api.clj" 11 10)))))

(deftest vector-size-preconditions-check-cross-namespace-arguments
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn size-of [xs]
  {:pre [(vector? xs) (<= 2 (count xs) 4)]}
  (count xs))
(defn unchecked [^clojure.lang.Counted xs]
  {:pre [(<= 2 (count xs) 4)]}
  (count xs))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/size-of [1 2]))
(a/size-of [1])
(a/size-of [1 2 3 4 5])
(a/size-of {:x 1 :y 2})
(a/unchecked {:x 1 :y 2})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest every-preconditions-refine-vector-elements-before-the-body
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/tuple (s/nilable string?) (s/nilable string?)))
(s/fdef normalized :args (s/cat :items ::pair))
(defn normalized [items]
  {:pre [(every? string? items)]}
  (nth items 0))
(s/fdef strip :args (s/cat :items ::pair) :ret string?)
(defn strip [items]
  {:pre [(every? string? items)]}
  (subs (nth items 0) 1))
(s/fdef invalid :args (s/cat :items ::pair) :ret number?)
(defn invalid [items]
  {:pre [(every? string? items)]}
  (inc (nth items 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/normalized [\"ready\" \"done\"]) 1)
(a/strip [\"ready\" \"done\"])
(a/strip [\"ready\" 42])
(a/strip [nil \"done\"])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 14 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest inferred-spec-results-use-recognized-preconditions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef present :args (s/cat :x (s/nilable string?)))
(defn present [x] {:pre [(some? x)]} x)
(s/fdef first-present :args (s/cat :x (s/nilable string?)))
(defn first-present [x] {:pre [(string? x)]} (identity x))
(s/fdef maybe :args (s/cat :x (s/nilable string?)))
(defn maybe [x] x)
(s/fdef shadowed :args (s/cat :f any? :x (s/nilable string?)))
(defn shadowed [some? x] {:pre [(some? x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (a/present \"valid\"))
(str/upper-case (a/first-present \"valid\"))
(str/upper-case (a/maybe \"ambiguous\"))
(inc (a/present \"bad\"))
(str/upper-case (a/shadowed (fn [_] true) nil))")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2531"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest opaque-argument-regex-keeps-the-recognized-result-spec
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef available :args (s/cat :values (s/* int?) :label string?) :ret string?)
(defn available [& parts] (str (last parts)))
(s/fdef wrong :args (s/cat :values (s/* int?) :label string?) :ret string?)
(defn wrong [& parts] 42)
(s/fdef external :args (s/cat :values (s/* int?) :label string?) :ret int?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (a/available 1 2 \"ok\"))
(inc (a/external 1 2 \"ok\"))
(str/trim (a/external \"ok\"))")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 2 "TSP9002"] ["api.clj" 4 "TSP9002"] ["api.clj" 5 "TSP2322"]
            ["api.clj" 6 "TSP9002"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= #{'api/available 'api/wrong 'api/external} (set (keys (get-in r [:env :opaque-fdefs])))))))

(deftest collection-spec-options-keep-checking-the-project
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::row (s/keys {:req-un [::id]}))
(s/def ::broken-keys (s/keys :req-un ::id))
(s/def ::broken-map (s/map-of int?))
(s/def ::broken-coll (s/coll-of int? :kind))
(s/fdef lookup :args (s/cat :row ::row) :ret int?)
(defn lookup [row] (get row :id 0))
(s/fdef build :args (s/keys* {:req-un [::id]}) :ret int?)
(defn build [& {:keys [id]}] id)
(s/fdef bad-build :args (s/keys* :req-un ::id) :ret int?)
(s/fdef sizes :args (s/cat :rows (s/map-of string? int?) :ns (s/coll-of int? {:kind vector?})) :ret int?)
(defn sizes [rows ns] (+ (count rows) (count ns)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/lookup {:id 1})
(a/lookup {:id \"wrong\"})
(a/lookup {})
(a/build :id 2)
(a/build :id \"wrong\")
(a/sizes {\"n\" 1} [2])
(a/sizes {\"n\" \"wrong\"} [2])
(a/sizes {\"n\" 1} [\"wrong\"])")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 4 "TSP9002"] ["api.clj" 5 "TSP9002"] ["api.clj" 6 "TSP9002"]
            ["api.clj" 11 "TSP9002"] ["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"]
            ["client.clj" 6 "TSP2322"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest unsupported-regexes-are-reported
  (let [r (checked "(sp/fdef nonterminal :args (sp/cat :xs (sp/+ int?) :last string?) :ret any?)
(sp/fdef repeated-alt :args (sp/+ (sp/alt :one int? :other string?)) :ret any?)
(sp/fdef malformed :args (sp/alt :missing) :ret any?)")]
    (is (= ["TSP9002" "TSP9002" "TSP9002"] (diagnostic-codes r))
        (pr-str (:diagnostics r)))))

(deftest generating-a-regex-does-not-change-its-arity
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/with-gen (s/cat :label string? :count (s/? int?))
                       #(throw (ex-info \"generator not invoked\" {}))))
(defn render ([label] label) ([label n] (str label n)))
(s/fdef format-data :args (s/cat :label string? :tail (s/with-gen (s/+ int?) identity)))
(defn format-data [label & data] (str label (count data)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render \"a\")
(a/render \"a\" 2)
(a/render \"a\" \"2\")
(a/render)
(a/format-data \"a\" 1 2)
(a/format-data \"a\" \"1\")
(a/format-data \"a\")
(apply a/format-data \"a\" [1 2])
(apply a/format-data \"a\" [\"wrong\"])")
        r (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2554"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest whole-argument-spec-wrappers-preserve-regex-arities
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/spec (s/cat :text string? :count (s/? int?)) {:gen (constantly nil)}) :ret string?)
(defn render ([text] text) ([text n] (str text n)))
(s/fdef preserve :args (s/nonconforming (s/cat :x int?)) :ret int?)
(defn preserve [x] x)
(s/fdef inner :args (s/cat :x (s/spec (s/cat :text string? :count int?))) :ret int?)
(defn inner [x] (count x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render \"valid\")
(a/render \"valid\" 3)
(a/render \"wrong\" \"3\")
(a/render)
(a/preserve 3)
(a/preserve \"wrong\")
(a/inner [\"valid\" 3])
(a/inner \"not a packed value\" 3)")
        r (check/check-files [api client] {})]
    (is (= [["api.clj" 7 "TSP210-01"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= #{:sequence-kind} (get-in r [:diagnostics 0 :reasons])))))

(deftest packed-spec-regexes-check-one-sequential-argument
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::request (s/spec (s/cat :label string? :count int?)))
(s/def ::optional (s/nonconforming (s/cat :count (s/? int?))))")
        api (parse/parse-string "api.clj" "(ns api (:require [domain :as d] [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef render :args (s/cat :request ::d/request) :ret string?)
(defn render [[label n]] (str (str/trim label) (inc n)))
(s/fdef optional :args (s/cat :value ::d/optional) :ret int?)
(defn optional [value] (if-let [[n] (seq value)] n 0))
(s/fdef unpack :args (s/cat :request (s/spec (s/cat :label string? :count int?))) :ret int?)
(defn unpack [request] (nth request 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render [\"ok\" 1])
(a/render '(\"ok\" 1))
(a/render [\"bad\" \"1\"])
(a/render '(\"short\"))
(a/render \"ab\")
(a/render nil)
(a/render #{\"ok\" 1})
(a/render [\"ok\" 1] :extra)
(a/optional [])
(a/optional nil)
(a/optional (list 1))
(a/optional [\"bad\"])
(a/unpack [\"ok\" 1])
(a/unpack [\"ok\" :bad])")
        issues (:diagnostics (check/check-files [client api domain] {}))]
    (is (= [[4 "TSP2345"] [5 "TSP330-01"] [6 "TSP2345"] [7 "TSP2345"]
            [8 "TSP2345"] [9 "TSP2554"] [13 "TSP2345"] [15 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))
    (is (= "expected sequence length 2, got 1" (:message (second issues)))))
  (let [spec (s/spec (s/cat :label string? :count int?))
        custom (reify clojure.lang.Sequential
                 clojure.lang.Seqable
                 (seq [_] (seq ["ok" 1])))]
    (is (= [true true false false true]
           (mapv #(s/valid? spec %) [["ok" 1] (list "ok" 1) ["ok"] "ok" custom])))
    (is (= 1 (nth custom 1)))
    (is (thrown? UnsupportedOperationException (count custom)))))
(deftest preconditions-refine-keyword-argument-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn title [prefix & {:keys [label] :or {label \"untitled\"}}]
  {:pre [(string? prefix) (string? label)]}
  (str prefix label))
(defn required-title [& {:keys [label]}]
  {:pre [(string? label)]}
  (subs label 1))
(defn describe [& {:keys [label] :as opts}]
  (get opts :label))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/title \"prefix:\")
(a/title \"prefix:\" :label \"ready\")
(a/title \"prefix:\" {:label \"ready\"})
(a/title \"prefix:\" :label 9)
(a/title \"prefix:\" {:label nil})
(a/required-title :label \"ready\")
(a/required-title {:label \"ready\"})
(a/required-title :label false)
(a/required-title)
(a/title \"prefix:\" :label 9 {:label \"ready\"})
(a/title \"prefix:\" :label \"ready\" {:label 9})
(a/required-title :label \"ready\" nil)
(a/required-title nil)
(defn forward [opts] (a/describe opts))
(forward {:label \"ready\"})
(forward nil)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2322"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2741"]
            ["client.clj" 12 "TSP2322"] ["client.clj" 14 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest jvm-value-preconditions-narrow-bodies-and-cross-namespace-arguments
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn size [x] {:pre [(bytes? x)]} (alength x))
(defn upper [x] {:pre [(char? x)]} (Character/isUpperCase x))
(defn class-name [x] {:pre [(class? x)]} (Class/.getName x))")
        shadow (parse/parse-string "shadow.clj" "(ns shadow (:refer-clojure :exclude [char?]))
(defn char? [x] (string? x))
(defn label [x] {:pre [(char? x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [shadow :as shadow]))
(a/size (byte-array 3))
(a/size (int-array 3))
(a/upper \\A)
(a/upper \"A\")
(a/class-name String)
(a/class-name \"java.lang.String\")
(shadow/label \"plain\")")
        issues (:diagnostics (check/check-files [client shadow api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest whole-argument-spec-alternatives-keep-their-positional-boundaries
  (let [source (parse/parse-string "insert.clj" "(ns insert (:require [clojure.spec.alpha :as s]))
(s/fdef insert!
  :args (s/or :columns-and-rows
              (s/and (s/cat :table keyword?
                            :columns (s/coll-of keyword? :kind sequential?)
                            :rows (s/coll-of (s/coll-of any? :kind sequential?) :kind sequential?))
                     #(apply = (count (:columns %)) (map count (:rows %))))
              :maps (s/cat :table keyword? :rows (s/coll-of map? :kind sequential?))))
(defn insert! [& args] nil)
(insert! :people [:id] [[1]])
(insert! :people [{:id 1}])
(insert! 123 [:id] [[1]])
(insert! :people [:id] [:not-a-row])
(insert! :people [:id :name] [[1]])
(let [p (partial insert! :people [:id :name])]
  (p [[1]])
  (p [[1 \"Lee\"]]))
(insert! :people [] [])
(insert! :people [:id :name] [[1 \"Lee\"] [2]])
(apply insert! [:people [:id] [[1 \"unexpected\"]]])")
        result (check/check-files [source] {:levels '{TSP112-01 :warning}})]
    (is (= [[4 "TSP112-01"] [12 "TSP2345"] [13 "TSP2345"] [14 "TSP330-01"]
            [16 "TSP330-01"] [19 "TSP330-01"] [20 "TSP330-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest collection-argument-errors-isolate-element-contracts
  (let [source "(sp/def ::names (sp/coll-of string? :kind sequential?))
(sp/fdef names :args (sp/cat :xs ::names))
(defn names [xs] xs)
(names [\"ok\" nil])
(names [\"ok\" nil 12])
(names #{\"ok\" nil})
(sp/fdef read-names :args (sp/cat) :ret (sp/coll-of (sp/nilable string?) :kind vector?))
(defn read-names [] [])
(names (read-names))
(let [xs (read-names)] (names xs))
(sp/fdef pair :args (sp/cat :xs (sp/coll-of string? :kind vector? :count 2)))
(defn pair [xs] xs)
(pair [nil])
(names [\"ok\"])"
        ds (:diagnostics (checked source))
        rows (into {} (map (juxt (comp :row :pos) identity)) ds)]
    (is (= [5 6 7 10 11 14] (sort (keys rows))) (pr-str ds))
    (is (= [#{:nullable-element} #{:collection-element} nil #{:nullable-element} #{:nullable-element} nil]
           (mapv #(get-in rows [% :reasons]) [5 6 7 10 11 14])))
    (is (= "TSP330-01" (:code (rows 14))))
    (is (some #(= 14 (get-in % [:pos :col])) (:related (rows 5))))
    (is (some #(= 18 (get-in % [:pos :col])) (:related (rows 6))))
    (is (some #(= 9 (get-in % [:pos :row])) (:related (rows 10))))
    (is (some #(str/includes? (:message %) "element may be nil") (:related (rows 11))))))

(deftest collection-argument-errors-point-to-nested-fields
  (let [ds (:diagnostics (checked "(sp/def ::id int?)
(sp/def ::user (sp/keys :req-un [::id]))
(sp/fdef store :args (sp/cat :users (sp/coll-of ::user :kind vector?)))
(defn store [users] users)
(store [{:id 1} {:id \"bad\"}])"))
        note (first (:related (first ds)))]
    (is (= ["TSP2345"] (mapv :code ds)) (pr-str ds))
    (is (= #{:collection-element} (:reasons (first ds))))
    (is (= 22 (get-in note [:pos :col])) (pr-str note))
    (is (str/includes? (str (:message note)) "element 1 at [:id]"))))

(deftest collection-argument-errors-distinguish-optional-keys-from-absent-values
  (let [ds (:diagnostics (checked "(sp/def ::id int?)
(sp/fdef store :args (sp/cat :users (sp/coll-of (sp/keys :req-un [::id]))))
(defn store [users] users)
(sp/fdef save :args (sp/cat :users (sp/coll-of (sp/keys :opt-un [::id]))))
(defn save [users] (store users))"))]
    (is (= ["TSP2345"] (mapv :code ds)))
    (is (= "collection element does not guarantee required path [:id]"
           (get-in ds [0 :related 0 :message])))))

(deftest collection-argument-errors-follow-fields-inside-nilable-elements
  (let [ds (:diagnostics (checked "(sp/def ::id int?)
(sp/def ::user (sp/keys :req-un [::id]))
(sp/def ::entry (sp/nilable ::user))
(sp/fdef store :args (sp/cat :users (sp/coll-of ::entry :kind vector?)))
(defn store [users] users)
(store [nil {:id \"bad\"}])
(store [nil {:id 42}])"))
        note (get-in ds [0 :related 0])]
    (is (= ["TSP2345"] (mapv :code ds)) (pr-str ds))
    (is (= #{:collection-element} (:reasons (first ds))))
    (is (= [7 18] ((juxt :row :col) (:pos note))) (pr-str note))
    (is (str/includes? (str (:message note)) "element 1 at [:id]"))))
