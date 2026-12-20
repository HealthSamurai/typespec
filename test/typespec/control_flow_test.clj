(ns typespec.control-flow-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.edits :as edits]
            [typespec.main :as main]
            [typespec.parse :as parse]))

(defn- checked [source & [opts]]
  (check/check-files [(parse/parse-string "flow.clj" source)] (or opts {})))

(defn- issues [result]
  (mapv (juxt (comp :row :pos) (comp :col :pos) :code :severity) (:diagnostics result)))

(defn- effect-summary [result function]
  (->> (get-in result [:effects :functions])
       (some #(when (= (str "flow/" function) (:function %)) %))
       :arities first))

(defn- effect-diagnostics [result]
  (filterv #(re-matches #"TSP450-\d+" (:code %)) (:diagnostics result)))

(deftest threading-requires-an-initial-expression
  (doseq [head '[-> ->> some-> some->>]]
    (let [result (checked (str "(ns flow)\n(" head " nil)\n(" head " false)\n(" head ")\n"
                               "(let [" head " (fn [] 1)] (inc (" head ")))"))]
      (is (= [[4 1 "TSP2554" :error]] (issues result)) (pr-str (:diagnostics result)))
      (is (= "nil?" (main/type-at result "flow.clj" 2 1)))
      (is (= "false" (main/type-at result "flow.clj" 3 1))))))

(deftest as-thread-rebinds-patterns-and-stops-at-nonreturning-steps
  (let [result (checked "(ns flow)
(as-> [1] [x] (inc x))
(as-> [\"wrong\"] [x] (inc x))
(as-> {:n \"wrong\"} {:keys [n]} (inc n))
(as-> 1 x (throw (Exception.)) (inc \"dead\"))
(as-> (throw (Exception.)) x (inc \"dead\"))
(as-> [1] [x] [(str x)] (inc x))
(as-> 1)
(inc (as-> 1 x))
(inc (as-> \"wrong\" x))
(as-> {:n 1} {:keys [n]} (inc n))")]
    (is (= [[3 26 "TSP2345" :error] [4 37 "TSP2345" :error]
            [7 30 "TSP2345" :error] [8 1 "TSP2554" :error]
            [10 6 "TSP2345" :error]]
           (issues result)) (pr-str (:diagnostics result)))))

(deftest truthy-unknown-values-refine-truth-guarded-function-results
  (let [result (checked "(ns prefixes)
(defn prefix [x] (when x (subs x 0 (min 2 (count x)))))
(defn same [x] (when x (subs (prefix x) 0)))
(defn non-nil [x] (when (some? x) (subs (prefix x) 0)))
(defn rebound [x] (when x (let [x false] (subs (prefix x) 0))))
(defn aliased [x] (when x (let [alias x] (subs (prefix alias) 0))))
(defn maybe [x switch] (when x (subs (prefix (when switch x)) 0)))
(defn both [x y switch] (when (and x y) (subs (prefix (if switch x y)) 0)))")
        diagnostics (:diagnostics result)]
    (is (= [4 5 7] (into [] (comp (filter #(= "TSP2531" (:code %))) (map (comp :row :pos))) diagnostics))
        (pr-str diagnostics))))

(deftest pure-contracts-distinguish-state-io-unknown-and-throwing
  (let [result (checked
                "(ns flow)
(defn square {:t/pure true :t/sig '[int? :-> int?]} [x] (* x x))
(defn divide {:t/pure true :t/sig '[int? int? :-> number?]} [x y] (/ x y))
(defn state {:t/pure true :t/sig '[(t/atom int?) :-> int?]} [cell] @cell)
(defn modify {:t/pure true :t/sig '[(t/atom int?) :-> int?]} [cell] (reset! cell 1))
(defn report [text] (println text) nil)
(defn report-caller {:t/pure true} [] (report \"visible\"))
(defn dynamic-call {:t/pure true} [callback] (callback 1))
(defn ignored-branch {:t/pure true} [] (if false (println \"unreachable\") 1))
(defn repeats {:t/pure true} [] (repeats))
(defn malformed {:t/pure :yes} [] 1)
(defn clock {:t/pure true} [] (System/nanoTime))")
        diagnostics (effect-diagnostics result)]
    (is (= [[4 "TSP450-02" #{:read-state}]
            [5 "TSP450-02" #{:write-state}]
            [7 "TSP450-02" #{:io}]
            [8 "TSP450-03" #{:unknown-effect}]
            [11 "TSP450-01" nil]
            [12 "TSP450-02" #{:nondeterministic}]]
           (mapv (juxt (comp :row :pos) :code :reasons) diagnostics))
        (pr-str diagnostics))
    (is (= ["call to flow/report" "println"] (mapv :message (:related (nth diagnostics 2)))))
    (is (true? (:may-throw (effect-summary result "divide"))))
    (is (= [] (:effects (effect-summary result "repeats"))))))

(deftest effects-follow-lazy-realization-delays-escaping-functions-and-futures
  (let [result (checked
                "(ns flow)
(defn prepared [] (delay (println \"later\") 42))
(defn lazy-output [] (map println [1 2]))
(defn eager-output [] (mapv println [1 2]))
(defn delayed-second [] (map inc (map (fn [x] (println x) x) [1 2])))
(defn ignore-lazy {:t/pure true} [] (let [xs (lazy-output)] 1))
(defn force-delay {:t/pure true} [] (force (prepared)))
(defn force-twice [] (let [d (prepared)] (force d) (force d)))
(defn discard-closure {:t/pure true} [] (let [d (delay (fn [] (println \"later\")))] (force d) 1))
(defn take-closure {:t/pure true} [] (first [(delay (println \"kept\"))]))
(defn async {:t/pure true} [] (future (println \"async\")))")
        diagnostics (effect-diagnostics result)
        summary #(select-keys (effect-summary result %) [:effects :latent-effects])]
    (is (= [[7 "TSP450-02" #{:io}]
            [10 "TSP450-02" #{:io}]
            [11 "TSP450-02" #{:async :io}]]
           (mapv (juxt (comp :row :pos) :code :reasons) diagnostics))
        (pr-str (:diagnostics result)))
    (is (= {:effects [] :latent-effects [:io]} (summary "prepared") (summary "lazy-output") (summary "delayed-second")))
    (is (= {:effects [:io] :latent-effects []} (summary "eager-output") (summary "force-twice")))
    (is (= {:effects [] :latent-effects []} (summary "discard-closure") (summary "ignore-lazy")))))

(deftest higher-order-call-effects-instantiate-at-each-call
  (let [result (checked
                "(ns flow)
(defn twice [f x] (f x) (f x))
(defn quiet {:t/pure true} [] (twice inc 1))
(defn loud {:t/pure true} [] (twice println \"one\"))
(defn pure-mapping {:t/pure true} [] (first (map #(inc %) [1 2])))
(defn transducer [] (map println))
(defn chained [] (sequence (transducer) [1 2]))
(defn immutable-data {:t/pure true} [] (let [x (map println [1])] (force x) 0))")
        diagnostics (effect-diagnostics result)]
    (is (= [[4 "TSP450-02" #{:io}]]
           (mapv (juxt (comp :row :pos) :code :reasons) diagnostics))
        (pr-str (:diagnostics result)))
    (is (= #{:invoke :call-result} (set (map :operation (:requirements (effect-summary result "twice"))))))
    (is (= [] (:effects (effect-summary result "quiet"))))
    (is (= [:io] (:latent-effects (effect-summary result "transducer"))
           (:latent-effects (effect-summary result "chained"))))))

(deftest effect-analysis-considers-the-arity-and-returned-latent-value
  (let [result (checked
                "(ns flow)
(defn reducer ([] (println \"empty\") 0) ([x _] x))
(defn empty-reduce {:t/pure true} [] (reduce reducer []))
(defn seeded {:t/pure true} [] (reduce reducer 1 []))
(defn lookup {:t/pure true} [] (:item {:item (delay (println \"returned\"))}))
(defn default-value {:t/pure true} [] (nth [1] 2 (delay (println \"late\"))))
(defn unannounced {:t/pure true} [] (doall (map println [])))
(defn remainder {:t/pure true} [] (doall (map println [] (map println [1 2]))))")
        diagnostics (effect-diagnostics result)]
    (is (= [[3 "TSP450-02" #{:io}]
            [5 "TSP450-02" #{:io}]
            [6 "TSP450-02" #{:io}]
            [8 "TSP450-02" #{:io}]]
           (mapv (juxt (comp :row :pos) :code :reasons) diagnostics))
        (pr-str diagnostics))
    (is (= [] (:effects (effect-summary result "seeded")) (:effects (effect-summary result "unannounced"))))
    (is (= [:io] (:latent-effects (effect-summary result "lookup"))))))

(deftest external-effect-contracts-retain-their-trust-source
  (let [file (parse/parse-string "flow.clj"
                               "(ns flow (:require [vendor :as v]))
                                (defn use-config {:t/pure true} [] (v/load-config))
                                (defn config-reader {:t/pure true} [] v/load-config)")
        entry {:source :extern :file "external.edn"
               :type {:t :fn :arities [{:params [] :ret {:t :prim :name :string}}]}}
        opts {:extern-contracts {:vars {'vendor/load-config entry}}}
        unchecked (check/check-files [file] opts)
        trusted (check/check-files [file] (assoc opts :trusted-effects {'vendor/load-config {:now #{}}}))
        invalid (check/check-files [file] (assoc opts :trusted-effects {'flow/use-config {:now #{}}}))]
    (is (= ["TSP450-03" "TSP450-03"] (mapv :code (effect-diagnostics unchecked))))
    (is (empty? (effect-diagnostics trusted)) (pr-str (:diagnostics trusted)))
    (is (= ["vendor/load-config"] (:trusted-sources (effect-summary trusted "use-config"))))
    (is (= ["vendor/load-config"] (:trusted-sources (effect-summary trusted "config-reader"))))
    (is (= ["vendor/load-config"] (get-in trusted [:effects :trusted-externs])))
    (is (some #(= "TSP450-01" (:code %)) (effect-diagnostics invalid)))))

(deftest effects-cross-returned-closures-and-transducer-setup
  (let [result (checked
                "(ns flow)
(defn wrap [f] (fn [x] (f x)))
(defn hidden-io {:t/pure true} [] ((wrap println) \"visible\"))
(defn quiet {:t/pure true} [] ((wrap inc) 1))
(defn make-xf [f] (map f))
(defn finish ([] (println \"init\") 0) ([x] x) ([x y] (+ x y)))
(defn setup {:t/pure true} [] (transduce (make-xf inc) finish [1 2]))
(defn from-collection {:t/pure true} [] (apply (fn [x y] x) {:key 1}))")]
    (is (= [[3 "TSP450-02" #{:io}] [7 "TSP450-02" #{:io}] [8 "TSP450-03" #{:unknown-effect}]]
           (mapv (juxt (comp :row :pos) :code :reasons) (effect-diagnostics result)))
        (pr-str (effect-diagnostics result)))
    (is (= [] (:requirements (effect-summary result "quiet"))))
    (is (= [:io] (:effects (effect-summary result "hidden-io"))))))

(deftest transducer-effects-follow-clojure-sequence-and-empty-input
  (let [result (checked
                "(ns flow)
(defn line [x] (println x) x)
(defn discard {:t/pure true} [] (sequence (map line) [1 2]) 0)
(defn singleton [] (sequence (map line) [1]))
(defn empty-sequence {:t/pure true} [] (sequence (map line) []))
(defn finish ([] 0) ([x] x) ([x y] (+ x y)))
(defn empty-transduce {:t/pure true} [] (transduce (map line) finish []))")
        summary #(select-keys (effect-summary result %) [:effects :latent-effects])]
    (is (= [[3 "TSP450-02" #{:io}]]
           (mapv (juxt (comp :row :pos) :code :reasons) (effect-diagnostics result)))
        (pr-str (effect-diagnostics result)))
    (is (= {:effects [:io] :latent-effects []} (summary "singleton")))
    (is (= {:effects [] :latent-effects []} (summary "empty-sequence") (summary "empty-transduce")))))

(deftest effects-include-agent-callbacks-and-empty-apply-tails
  (let [result (checked
                "(ns flow)
(defn report [x] (println x) x)
(defn send-report {:t/pure true} [worker] (send worker report))
(defn send-report-off [worker] (send-off worker report))
(defn apply-report {:t/pure true} [] (apply report \"ready\" nil))")
        issues (effect-diagnostics result)]
    (is (= [[3 "TSP450-02" #{:async :io}] [5 "TSP450-02" #{:io}]]
           (mapv (juxt (comp :row :pos) :code :reasons) issues))
        (pr-str issues))
    (is (= [:async :io] (:effects (effect-summary result "send-report-off"))))))

(deftest fold-effects-follow-accumulator-between-steps
  (let [result (checked
                "(ns flow)
(defn step [f x] (f x) println)
(defn drive
  ([] inc)
  ([f] 0)
  ([f x] (step f x)))
(defn one {:t/pure true} [] (reduce step inc [1]) 0)
(defn two {:t/pure true} [] (reduce step inc [1 2]) 0)
(defn three {:t/pure true} [] (transduce (map inc) drive [1 2]) 0)
(defn unknown {:t/pure true} [xs] (reduce step inc xs) 0)")
        diagnostics (effect-diagnostics result)]
    (is (= [[8 "TSP450-02" #{:io}] [9 "TSP450-02" #{:io}]]
           (mapv (juxt (comp :row :pos) :code :reasons) (take 2 diagnostics)))
        (pr-str diagnostics))
    (is (= 10 (get-in (last diagnostics) [:pos :row])))
    (is (some #{:io :unknown} (:effects (effect-summary result "unknown"))))))

(definterface CloseWithArgument
  (close [argument]))

(deftest never-return-cannot-be-established-by-an-unchecked-value-or-call
  (let [source "(ns flow)
(defn assumed {:t/sig '[any? :-> t/never]} [value] value)
(defn incomplete {:t/sig '[t/unknown :-> t/never]} [value] value)
(defn circular {:t/sig '[:-> t/never]} [] (circular))
(defn stop {:t/sig '[string? :-> t/never]} [value]
  (if (string? value) (throw (Exception.)) value))
(assumed 1)
(incomplete nil)
(stop \"known\")
(stop #_(t/any) 1)
(stop 1)
(apply stop [#_(t/any) 1])
(do #_(t/cast t/never) 1 2)
(do #_(t/any) (throw (Exception.)) 2)
(defn invoke-unknown {:t/sig '[t/unknown :-> any?]} [f] (f))
(defn invoke-guarded {:t/sig '[t/unknown :-> any?]} [f] (when (ifn? f) (f)))
(defn lookup {:t/sig '[t/unknown :-> some?]} [x]
  (if (some? x) (:key x) (throw (Exception.))))"
        result (checked source)
        ds (:diagnostics result)]
    (is (= [[2 "TSP2322"] [3 "TSP210-01"] [4 "TSP210-01"] [11 "TSP2345"]
            [13 "TSP2322"] [15 "TSP210-01"] [18 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["t/unknown" "t/unknown" "t/never" "t/unknown" "t/unknown" "t/unknown" "2" "t/never"]
           (mapv #(main/type-at result "flow.clj" % 1) (range 7 15))))))

(deftest membership-in-a-closed-map-refines-a-computed-key
  (let [options (parse/parse-string "options.clj" "(ns options)
(def labels {:active \"Active\" :pending \"Pending\"})
(def nullable {:empty nil :known \"Known\"})")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [options :as o]))
(s/fdef label :args (s/cat :action keyword?) :ret string?)
(defn label [action]
  (if (contains? o/labels action) (subs (o/labels action) 1) \"unknown\"))
(s/fdef invalid :args (s/cat :action keyword?) :ret string?)
(defn invalid [action]
  (if (contains? o/nullable action) (subs (o/nullable action) 1) \"missing\"))
(s/fdef narrowed :args (s/cat :action #{:active :else}) :ret keyword?)
(defn narrowed [action]
  (if (contains? o/labels action) :found (if (= action :active) 42 :else)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label :active)
(a/label \"active\")
(a/narrowed :else)")
        issues (:diagnostics (check/check-files [client options api] {}))]
    (is (= [["api.clj" 7 "TSP2531"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest finite-set-membership-refines-including-nil-and-false
  (let [options (parse/parse-string "options.clj" "(ns options)
(def startup '#{launch workflow/resume})
(def mutable #{:ready})
(defn replace! [] (alter-var-root #'mutable (constantly #{:later})))
(defn startup-mode? [mode] (contains? startup mode))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [options :as o]))
(s/def ::state #(contains? #{:ready false nil} %))
(s/fdef handle :args (s/cat :state ::state) :ret keyword?)
(defn handle [state] (if state :ready :empty))
(s/fdef pick :args (s/cat :state (s/nilable (s/or :kw keyword? :flag boolean?))) :ret keyword?)
(defn pick [state] (if (contains? #{:ready false nil} state) (handle state) :fallback))
(s/fdef startup :args (s/cat :mode o/startup) :ret symbol?)
(defn startup [mode] mode)
(s/fdef command :args (s/cat :mode symbol?) :ret symbol?)
(defn command [mode] (if (contains? o/startup mode) (startup mode) 'missing))
(s/fdef named :args (s/cat :mode symbol?) :ret symbol?)
(defn named [mode] (if (o/startup-mode? mode) (startup mode) 'missing))
(s/fdef control :args (s/cat :state keyword?) :ret keyword?)
(defn control [state] (if (contains? o/mutable state) (handle state) :fallback))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/pick false)
(a/pick nil)
(a/pick 42)
(a/command 'workflow/resume)
(a/named 'launch)")
        issues (:diagnostics (check/check-files [client options api] {}))]
    (is (= [["api.clj" 14 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest every-predicate-refines-stable-map-key-and-value-views
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/map-of keyword? (s/nilable string?)))
(s/fdef render :args (s/cat :labels ::labels) :ret vector?)
(defn render [labels]
  (if (every? string? (vals labels)) (mapv #(subs % 1) (vals labels)) []))
(s/def ::options (s/map-of (s/or :key keyword? :text string?) int?))
(s/fdef namespaces :args (s/cat :options ::options) :ret vector?)
(defn namespaces [options]
  {:pre [(every? keyword? (keys options))]}
  (mapv namespace (keys options)))
(s/fdef shadowed :args (s/cat :labels ::labels) :ret vector?)
(defn shadowed [labels]
  (let [vals (fn [_] [\"ready\"])]
    (if (every? string? (vals labels)) (mapv #(subs % 1) (clojure.core/vals labels)) [])))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render {:status \"ready\"})
(a/render {:status nil})
(a/render {:status 42})
(a/namespaces {:service/status 1})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 14 "TSP2531"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest every-predicate-refines-required-and-optional-spec-fields
  (let [rules (parse/parse-string "rules.clj" "(ns rules)
(defn text-entry? [[_ value]] (string? value))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [rules :as r]))
(s/def ::label (s/nilable string?))
(s/def ::retries int?)
(s/def ::deployment (s/keys :req-un [::label] :opt-un [::retries]))
(s/fdef render :args (s/cat :deployment ::deployment) :ret string?)
(defn render [deployment]
  (if (every? r/text-entry? deployment)
    (str (subs (:label deployment) 1) (subs (get deployment :retries \"unset\") 0))
    \"invalid\"))
(s/def ::strict-label string?)
(s/def ::open (s/keys :req-un [::strict-label]))
(s/fdef catch-extra :args (s/cat :deployment ::open) :ret string?)
(defn catch-extra [deployment]
  (if (every? r/text-entry? deployment) \"ok\" (subs 42 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render {:label \"ready\"})
(a/render {:label nil})
(a/render {:label \"ready\" :retries \"1\"})")
        issues (:diagnostics (check/check-files [client rules api] {}))]
    (is (= [["api.clj" 14 "TSP2345"] ["client.clj" 4 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest every-predicate-refines-elements-of-a-typed-map
  (let [rules (parse/parse-string "rules.clj" "(ns rules)
(defn text-entry? [[_ value]] (string? value))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [rules :as r]))
(s/def ::labels (s/map-of keyword? (s/nilable string?)))
(s/fdef render :args (s/cat :labels ::labels) :ret vector?)
(defn render [labels]
  (if (every? r/text-entry? labels)
    (mapv (fn [[_ value]] (subs value 1)) labels) []))
(s/fdef required :args (s/cat :labels ::labels) :ret vector?)
(defn required [labels]
  {:pre [(every? r/text-entry? labels)]}
  (mapv #(subs % 1) (vals labels)))
(s/fdef bad :args (s/cat :labels ::labels) :ret vector?)
(defn bad [labels]
  (if (every? r/text-entry? labels)
    (mapv inc (vals labels))
    (mapv #(subs % 1) (vals labels))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render {:status \"ready\"})
(a/render {:status nil})
(a/render {:status 42})")
        issues (:diagnostics (check/check-files [client rules api] {}))]
    (is (= [["api.clj" 14 "TSP2345"] ["api.clj" 15 "TSP2531"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest every-predicate-refines-vector-elements-and-tuple-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::text (s/nilable string?))
(s/fdef strip :args (s/cat :items (s/coll-of ::text :kind vector?)) :ret vector?)
(defn strip [items]
  (if (every? string? items) (mapv #(subs % 1) items) []))
(s/fdef first-text :args (s/cat :items (s/tuple ::text ::text)) :ret string?)
(defn first-text [items]
  (let [only-text? (every? string? items)]
    (if only-text? (subs (nth items 0) 1) \"\")))
(s/fdef bad :args (s/cat :items (s/tuple ::text ::text)) :ret string?)
(defn bad [items]
  (if (every? string? items) (str (inc (nth items 0))) (subs (nth items 0) 1)))
(s/fdef empty-only :args (s/cat :items (s/coll-of int? :kind vector?)) :ret keyword?)
(defn empty-only [items]
  (if (not-every? string? items) :nonempty (if (= 0 (count items)) :empty 42)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/strip [\"ready\" \"done\"])
(a/strip [\"ready\" nil])
(a/strip [\"ready\" 9])
(a/first-text [\"\" nil])
(a/empty-only [])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 12 "TSP2345"] ["api.clj" 12 "TSP2531"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest sequential-marker-survives-repeated-tests-and-spec-validation
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(defn direct [x] (when (sequential? x) (if (sequential? x) 0 (inc \"bad\"))))
(defn via-class [x] (when (instance? clojure.lang.Sequential x) (if (sequential? x) 0 (inc \"bad\"))))
(defn via-spec [x] (when (s/valid? sequential? x) (if (sequential? x) 0 (inc \"bad\"))))
(defn validate [x] (when (sequential? x) (if (s/valid? sequential? x) 0 (inc \"bad\"))))
(defn conform [x] (when (sequential? x) (if (s/invalid? (s/conform sequential? x)) (inc \"bad\") 0)))
(defn size [x] (when (s/valid? sequential? x) (count x)))
(defn may-lack-count [x] (when (sequential? x) (if (counted? x) 0 (inc \"reachable\"))))
(defn may-lack-seq [x] (when (sequential? x) (if (seqable? x) 0 (inc \"reachable\"))))"
                   {:strict-nil true})]
    (is (= [[7 "TSP210-01"] [8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest sequential-guards-preserve-tuple-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::column (s/or :keyword keyword? :symbol symbol? :aliased (s/tuple any? keyword?)))
(s/fdef alias :args (s/cat :input ::column) :ret (s/or :keyword keyword? :symbol symbol?))
(defn alias [input] (if (sequential? input) (second input) input))
(s/fdef saved :args (s/cat :input ::column) :ret (s/or :keyword keyword? :symbol symbol?))
(defn saved [input] (let [row? (sequential? input)] (if row? (second input) input)))
(s/fdef broken :args (s/cat :input ::column) :ret string?)
(defn broken [input] (if (sequential? input) (subs (second input) 0) \"empty\"))
(defn length-if-sequential [value] (if (sequential? value) (count value) 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/alias :north)
(a/alias 'north)
(a/saved [:column :north])
(a/alias [:column \"north\"])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["api.clj" 9 "TSP210-01"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest when-first-checks-the-element-even-when-it-is-falsy
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::entry (s/tuple string? int?))
(s/fdef head-label :args (s/cat :entries (s/coll-of ::entry :kind vector?)) :ret (s/nilable string?))
(defn head-label [entries]
  (when-first [[label count] entries] (str (subs label 0) (inc count))))
(s/fdef bad-head :args (s/cat :entries (s/coll-of ::entry :kind vector?)) :ret (s/nilable string?))
(defn bad-head [entries]
  (when-first [[label count] entries] (subs count 0)))
(defn nil-head [] (when-first [value [nil]] (if (nil? value) :found :unreachable)))
(defn false-head [] (when-first [value [false]] (if value :unreachable 9)))
(defn empty-head [] (when-first [value []] (subs value 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (or (a/head-label [[\"value\" 1]]) \"none\") 0)
(inc (a/nil-head))
(inc (a/false-head))
(if (nil? (a/empty-head)) :empty (subs 9 0))
(when-first [value] value)
(when-first [value 42] value)")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 8 "TSP2345"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 6 "TSP2554"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= [nil nil [:found nil] [:found false] [:found 10]]
         (mapv (fn [items] (when-first [item items] [:found item])) [nil [] [nil] [false] [10]]))))

(deftest while-checks-its-guarded-body-and-normal-return
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef guarded :args (s/cat :text (s/nilable string?)) :ret nil?)
(defn guarded [text]
  (while (some? text) (subs text 0) (throw (Exception.))))
(s/fdef bad-body :args (s/cat :text (s/nilable string?)) :ret nil?)
(defn bad-body [text]
  (while (some? text) (inc text) (throw (Exception.))))
(defn skipped [] (while false (inc \"unreachable\")))
(defn endless [] (while true))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(if (nil? (a/skipped)) :ok (inc \"unreachable\"))
(subs (a/skipped) 0)
(while)
(a/endless)")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 7 "TSP2345"] ["client.clj" 3 "TSP2531"] ["client.clj" 4 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/never" (main/type-at result "client.clj" 5 1))))
  (let [remaining (atom 3)]
    (is (nil? (while (pos? @remaining) (swap! remaining dec))))
    (is (zero? @remaining)))
  (is (nil? (while false (throw (Exception.))))))

(deftest delay-results-survive-deref-and-force-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn number-delay [] (delay 3))
(defn text-delay [] (delay \"value\"))
(defn broken [] (delay (inc \"invalid\")))
(defn failed [] (delay (throw (Exception. \"failed\"))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc @(a/number-delay))
(subs (force (a/text-delay)) 0)
(subs (force (a/number-delay)) 0)
(deref (a/number-delay) 1 :fallback)
(force :untouched)
(force nil)
(a/failed)
(force (a/failed))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 4 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= [":untouched" "nil?" "clojure.lang.Delay" "t/never"]
           (mapv #(main/type-at result "client.clj" % 1) [6 7 8 9]))))
  (is (= "value" (force (delay "value"))))
  (is (thrown? ClassCastException (deref (delay 3) 1 :fallback))))

(deftest guards-refine-repeated-deref-of-a-known-delay
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn optional-text {:t/sig '[:-> (s/nilable string?)]} [] (when (zero? (System/nanoTime)) \"text\"))
(s/def ::label string?)
(defn optional-row {:t/sig '[:-> (s/nilable (s/keys :req-un [::label]))]} []
  (when (zero? (System/nanoTime)) {:label \"text\"}))
(defn cell {:t/sig '[:-> (t/atom (s/nilable string?))]} [] (atom nil))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(let [d (delay (a/optional-text))]
  (when (some? @d) (subs @d 0)))
(let [box {:deferred (delay (a/optional-text))} d (:deferred box)]
  (when (some? @(get box :deferred)) (subs (deref d) 0)))
(let [d (delay (a/optional-row))]
  (if-some [{:keys [label]} @d] (subs (:label @d) 0) \"\"))
(let [d (delay (a/optional-text)) old @d]
  (when old (subs @d 0)))
(let [d (delay (a/optional-text)) saved d]
  (let [d (delay (a/optional-text))]
    (when (some? @saved) (subs @d 0))))
(let [cell (a/cell)]
  (when (some? @cell) (subs @cell 0)))
(let [d (delay (a/optional-text)) deref (constantly \"guard\")]
  (when (some? (deref d)) (subs @d 0)))")
        result (check/check-files [client api] {})
        rebound (checked "(ns flow)
(defn saved [] (delay \"text\"))
(with-redefs [deref (constantly nil)] @(saved))
@(saved)")]
    (is (= [["client.clj" 12 "TSP2531"] ["client.clj" 14 "TSP2531"] ["client.clj" 16 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/unknown" (main/type-at rebound "flow.clj" 4 1))))
  (let [calls (atom 0)
        d (delay (swap! calls inc) {:label "text"})]
    (is (some? @d))
    (is (= "text" (:label (deref d))))
    (is (= 1 @calls))))

(deftest future-results-survive-dereferencing-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn work [] (future (inc 2)))
(defn text [] (future \"value\"))
(defn failed [] (future (throw (Exception. \"failed\"))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc @(a/work))
(subs @(a/text) 0)
(subs @(a/work) 0)
(inc (deref (a/work) 0 :timeout))
(a/failed)
@(a/failed)
(deref (a/failed) 0 :timeout)
(deref (a/work) 0 (throw (Exception.)))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["java.util.concurrent.Future" "t/never" ":timeout" "t/never"]
           (mapv #(main/type-at result "client.clj" % 1) [6 7 8 9])))))

(deftest deliver-checks-callable-targets-and-preserves-promise-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn delivered [] (deliver :name {:name \"value\"}))
(s/fdef saved :args (s/cat) :ret clojure.lang.IPending)
(defn saved [] (deliver (promise) 3))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/delivered) 0)
(inc (a/delivered))
(realized? (a/saved))
(deliver 42 :wrong)
(deliver inc)
(deliver (fn [] :wrong) 42)
(let [p (promise)] (deliver p 3))")
        result (check/check-files [client api] {})]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable clojure.lang.IBlockingDeref)" (main/type-at result "client.clj" 8 1))))
  (let [p (promise)]
    (is (identical? p (deliver p :first)))
    (is (nil? (deliver p :second)))
    (is (= :first @p)))
  (is (= "value" (deliver :name {:name "value"}))))

(deftest promise-preserves-its-jvm-interfaces-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn pending [] (promise))
(s/fdef bounded :args (s/cat) :ret clojure.lang.IBlockingDeref)
(defn bounded [] (promise))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(realized? (a/pending))
(deref (a/bounded) 0 :fallback)
(future-cancel (a/pending))
(promise :extra)")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "boolean?" (main/type-at result "client.clj" 2 1))))
  (let [p (promise)]
    (is (false? (realized? p)))
    (is (= :fallback (deref p 0 :fallback)))
    (is (thrown? ClassCastException (future-cancel p)))))

(deftest vswap-checks-the-callback-and-preserves-the-written-value
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn updated [] (vswap! (volatile! 3) (constantly \"updated\")))
(defn bad-arity [] (vswap! (volatile! 3) inc 1))
(defn bad-receiver [] (vswap! (atom 3) identity))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/updated) 0)
(inc (a/updated))
(vswap! (volatile! nil) (fn [_ n] (inc n)) 3)
(vswap! (volatile! nil) (fn [_ n] (subs n 0)) 3)
(vswap! (volatile! nil) 42)
(vswap! (volatile! nil))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 3 "TSP2554"] ["api.clj" 4 "TSP2345"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [v (volatile! nil)]
    (is (= "updated" (vswap! v (constantly "updated")) @v))
    (is (= 4 (vswap! v (fn [_ n] (inc n)) 3) @v))))

(deftest volatile-writes-check-the-receiver-and-preserve-the-value
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef state :args (s/cat) :ret volatile?)
(defn state [] (volatile! nil))
(defn save [] (vreset! (state) \"value\"))
(defn guarded [state] (when (volatile? state) (vreset! state :yes)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/save) 0)
(inc (a/save))
(vreset! (atom nil) \"wrong\")
(vreset! (a/state))
(volatile!)
(vreset! (a/state) nil)
(a/guarded :nothing)")
        result (check/check-files [client api] {})]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2554"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "nil?" (main/type-at result "client.clj" 7 1))))
  (let [state (volatile! nil)]
    (is (= "value" (vreset! state "value") @state))
    (is (nil? (vreset! state nil))))
  (is (thrown? ClassCastException (vreset! (atom nil) :wrong))))

(deftest proxy-retains-the-jvm-marker-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn runnable [] (proxy [Runnable] [] (run [] nil)))
(defn object-proxy [] (proxy [Object] []))
(defn ordinary [] (reify Runnable (run [_] nil)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef accepts :args (s/cat :p clojure.lang.IProxy) :ret keyword?)
(defn accepts [_] :ok)
(accepts (a/runnable))
(accepts (a/object-proxy))
(accepts (a/ordinary))
(s/fdef needs-runnable :args (s/cat :p Runnable) :ret keyword?)
(defn needs-runnable [_] :ok)
(needs-runnable (a/runnable))
(needs-runnable (a/object-proxy))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest proxy-checks-whether-the-superclass-allows-inheritance
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn number-proxy []
  (proxy [Number] []
    (intValue [] 1)
    (longValue [] 1)
    (floatValue [] 1.0)
    (doubleValue [] 1.0)))
(defn impossible [] (proxy [String] []))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (.intValue ^Number (a/number-proxy)))
(subs (.intValue ^Number (a/number-proxy)) 0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "proxy cannot extend final class java.lang.String" (:message (first issues))))))

(deftest proxy-checks-superclass-constructors-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn stream [] (proxy [java.io.ByteArrayOutputStream] [8]))
(defn filter-stream []
  (proxy [java.io.FilterInputStream] [(java.io.ByteArrayInputStream. (byte-array [65]))]))
(defn runnable [] (proxy [java.lang.Runnable] [] (run [] nil)))
(defn bad-type [] (proxy [java.io.ByteArrayOutputStream] [\"bad\"]))
(defn bad-arity [] (proxy [java.io.ByteArrayOutputStream] [1 2]))
(defn bad-interface [] (proxy [java.lang.Runnable] [1] (run [] nil)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (.size ^java.io.ByteArrayOutputStream (a/stream)))
(inc (.read ^java.io.FilterInputStream (a/filter-stream)))
(.run ^Runnable (a/runnable))
(subs (.size ^java.io.ByteArrayOutputStream (a/stream)) 0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 6 "TSP2345"] ["api.clj" 7 "TSP2554"]
            ["api.clj" 8 "TSP2554"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest proxy-with-multiple-parents-keeps-their-contracts
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn stream []
  (proxy [java.io.ByteArrayOutputStream Runnable] [8] (run [] nil)))
(defn handler []
  (proxy [Runnable java.lang.AutoCloseable] [] (run [] nil) (close [] nil)))
(defn invalid []
  (proxy [java.io.ByteArrayOutputStream Runnable] [\"bad\"] (run [] nil)))
(defn lookup []
  (proxy [java.util.HashMap java.util.function.Supplier] []
    (get ([] \"ready\") ([key] (proxy-super get key)))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef consume :args (s/cat :x Runnable) :ret keyword?)
(defn consume [_] :ok)
(s/fdef closeable :args (s/cat :x java.lang.AutoCloseable) :ret keyword?)
(defn closeable [_] :ok)
(consume (a/stream))
(closeable (a/handler))
(.run ^Runnable (a/stream))
(.close (a/handler))
(inc (.size ^java.io.ByteArrayOutputStream (a/stream)))
(inc (.run ^Runnable (a/stream)))
(.get (a/lookup))
(.get (a/lookup) :missing)
(.get (a/lookup) :one :two)
(.get ^java.util.function.Supplier (a/lookup))
(.get ^java.util.HashMap (a/lookup))
(.get ^java.util.function.Supplier (a/lookup) :missing)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 7 "TSP2345"] ["client.clj" 9 "TSP7023"] ["client.clj" 11 "TSP2531"]
            ["client.clj" 12 "TSP7023"] ["client.clj" 13 "TSP7023"] ["client.clj" 14 "TSP2554"]
            ["client.clj" 14 "TSP7023"] ["client.clj" 16 "TSP7023"] ["client.clj" 17 "TSP7023"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "Add hint ^java.lang.AutoCloseable" (-> issues second :fixes first :title)))
    (is (every? #(empty? (:fixes %)) (drop 2 issues)))))

(deftest proxy-preserves-a-single-jvm-parent-type
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn stream [] (proxy [java.io.ByteArrayOutputStream] []))
(defn fail [] (proxy [java.io.ByteArrayOutputStream] [(inc \"invalid\")]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.size ^java.io.ByteArrayOutputStream (a/stream))
(subs (.size ^java.io.ByteArrayOutputStream (a/stream)) 0)
(doto (proxy [java.io.ByteArrayOutputStream] []) (.noSuchMethod))
(doto (proxy [java.io.ByteArrayOutputStream] []) (.write 65))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 3 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2339"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "java.io.ByteArrayOutputStream" (main/type-at result "client.clj" 5 1))))
  (is (= [65] (vec (.toByteArray (doto (proxy [java.io.ByteArrayOutputStream] []) (.write 65)))))))

(deftest var-predicate-constrains-specs-and-guarded-branches
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(def ^:dynamic *state* :root)
(s/def ::variable var?)
(s/fdef as-var :args (s/cat :x ::variable) :ret clojure.lang.Var)
(defn as-var [x] x)
(defn guarded [x] (when (clojure.core/var? x) (as-var x)))
(defn shadowed [var? x] (when (var? x) (as-var x)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/as-var #'a/*state*)
(a/as-var :not-a-var)
(a/guarded :not-a-var)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 7 "TSP210-01" :warning] ["client.clj" 3 "TSP2345" :error]]
           (mapv (juxt :file (comp :row :pos) :code :severity) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (var? #'*print-length*))
  (is (false? (var? '*print-length*))))

(deftest doto-checks-methods-and-functions-on-the-original-receiver
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef append-text :args (s/cat :text string? :suffix string?) :ret string?)
(defn append-text [text suffix] (.concat ^String text suffix))
(defn builder [] (doto (StringBuilder.) (.append \"value\")))
(defn broken [] (doto (StringBuilder.) (.setLength \"invalid\")))
(defn attribute [^org.w3c.dom.Node node]
  (doto ^org.w3c.dom.Element node (.setAttribute \"x\" \"value\")))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.length ^StringBuilder (a/builder))
(doto \"value\" (a/append-text \"!\") identity)
(doto \"value\" (a/append-text 42))
(doto (StringBuilder.) (.noSuchMethod 1))
(doto)
(doto (throw (Exception.)) (.unreachable))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 5 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2339"] ["client.clj" 6 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"value\"" "t/never"] (mapv #(main/type-at result "client.clj" % 1) [3 7]))))
  (is (= "value!" (str (doto (StringBuilder.) (.append "value") (.append "!")))))
  (is (thrown? ClassCastException (doto (StringBuilder.) (.setLength "invalid")))))

(deftest delay-predicate-constrains-specs-and-guarded-branches
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::deferred delay?)
(s/fdef status :args (s/cat :d ::deferred) :ret boolean?)
(defn status [d] (realized? d))
(defn guarded [d] (when (clojure.core/delay? d) (realized? d)))
(defn shadowed [delay? d] (when (delay? d) (realized? d)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/status (delay 3))
(a/status (future 3))
(a/status \"invalid\")
(a/guarded \"allowed\")")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 6 "TSP210-01" :warning]
            ["client.clj" 3 "TSP2345" :error] ["client.clj" 4 "TSP2345" :error]]
           (mapv (juxt :file (comp :row :pos) :code :severity) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (delay? (delay 3)))
  (is (false? (delay? "value"))))

(deftest realized-checks-the-pending-interface
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn deferred [] (delay 3))
(defn pending [] (future 3))
(defn started [] (future-call (constantly :value)))
(defn delayed? [] (realized? (deferred)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(realized? (a/pending))
(realized? (a/started))
(mapv realized? [(a/pending) (a/deferred)])
(inc (a/delayed?))
(realized? 42)
(realized? (java.util.concurrent.CompletableFuture.))
(realized?)")
        result (check/check-files [client api] {})]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["boolean?" "boolean?"] (mapv #(main/type-at result "client.clj" % 1) [2 3]))))
  (let [d (delay 3)
        f (future 3)]
    (is (false? (realized? d)))
    (is (= 3 @d @f))
    (is (realized? d))
    (is (realized? f)))
  (is (thrown? ClassCastException (realized? (java.util.concurrent.CompletableFuture.)))))

(deftest with-bindings-star-checks-and-returns-the-callback-call
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef length :args (s/cat :text string?) :ret int?)
(defn length [text] (.length ^String text))
(defn good [] (with-bindings* {} length \"value\"))
(defn wrong [] (with-bindings* {} length 3))
(defn arity [] (with-bindings* {} length))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/good))
(subs (a/good) 0)
(with-bindings* nil (fn [] :invalid))
(with-bindings* {:wrong 1} (fn [] :invalid))
(with-bindings* {} :lookup {:lookup :value})
(with-bindings* {} (fn [x] (inc x)) 3)
(with-bindings* {} 42)
(with-bindings* {})")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 5 "TSP2345"] ["api.clj" 6 "TSP2554"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= [":value" "4"] (mapv #(main/type-at result "client.clj" % 1) [6 7]))))
  (is (= :value (with-bindings* {} :lookup {:lookup :value})))
  (is (= 1 (with-bindings* {#'*print-length* 1} (fn [] *print-length*)))))

(deftest thread-binding-operations-expose-their-jvm-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef bindings :args (s/cat) :ret (s/map-of clojure.lang.Var any?))
(defn bindings [] (get-thread-bindings))
(defn entered [] (push-thread-bindings (bindings)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/entered)
(pop-thread-bindings)
(push-thread-bindings [])
(push-thread-bindings 10)
(pop-thread-bindings :extra)
(get-thread-bindings :extra)")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2554"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["nil?" "nil?" "nil?"] (mapv #(main/type-at result "client.clj" % 1) [2 3 4]))))
  (let [snapshot (get-thread-bindings)]
    (is (every? var? (keys snapshot)))
    (let [result (push-thread-bindings snapshot)]
      (try
        (is (nil? result))
        (finally (is (nil? (pop-thread-bindings))))))))

(deftest with-bindings-checks-the-body-and-exports-its-result
  (let [api (parse/parse-string "api.clj" "(ns api)
(def ^:dynamic *state* :root)
(defn value [] (with-bindings {#'*state* :temporary} 3))
(defn broken [] (with-bindings {} (inc \"invalid\")))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/value))
(subs (a/value) 0)
(with-bindings 10 :wrong)
(with-bindings nil :wrong)
(with-bindings {:not-a-var :value} :wrong)
(with-bindings)
(with-bindings [] :empty)
(with-bindings {})")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 4 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= [":empty" "nil?"] (mapv #(main/type-at result "client.clj" % 1) [8 9]))))
  (is (= 1 (with-bindings {#'*print-length* 1} *print-length*)))
  (is (= :empty (with-bindings [] :empty)))
  (is (thrown? ClassCastException (with-bindings {:not-a-var :value} :wrong))))

(deftest java-future-get-preserves-the-computed-value
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn pending [] (future 3))
(defn failed [] (future-call (fn [] (throw (IllegalStateException.)))))
(defn nullable [] (future nil))")
        client (parse/parse-string "client.clj" "(ns client
  (:require [api :as a])
  (:import [java.util.concurrent Future TimeUnit]))
(inc (.get ^Future (a/pending)))
(subs (.get ^Future (a/pending)) 0)
(inc (.get ^Future (a/pending) 1 TimeUnit/SECONDS))
(subs (.get ^Future (a/pending) 1 TimeUnit/SECONDS) 0)
(.get ^Future (a/failed))
(.get ^Future (a/nullable))
(.get ^Future (a/pending) 1 :wrong-unit)")
        result (check/check-files [client api] {})]
    (is (= [[5 "TSP2345"] [7 "TSP2345"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["t/never" "nil?"] (mapv #(main/type-at result "client.clj" % 1) [8 9]))))
  (let [^java.util.concurrent.Future ready (future 3)]
    (is (= 3 (.get ready)))
    (is (= 3 (.get ready 1 java.util.concurrent.TimeUnit/SECONDS)))))

(deftest bound-fn-star-preserves-a-wrapped-contract
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef get-name :args (s/cat :text string?) :ret string?)
(defn get-name [text] (subs text 0))
(defn callback [] (bound-fn* get-name))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs ((a/callback) \"valid\") 0)
((a/callback) 42)
((a/callback))
((a/callback) \"too\" \"many\")
(inc ((a/callback) \"valid\"))
(bound-fn* 42)
(bound-fn*)
(bound-fn* :name)")
        result (check/check-files [client api] {})]
    (is (= [[3 "TSP2345"] [4 "TSP2554"] [5 "TSP2554"]
            [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= "value" ((bound-fn* subs) "value" 0)))
  (is (= "value" ((bound-fn* :name) {:name "value"}))))

(deftest bound-fn-checks-the-function-body-and-exported-arities
  (let [api (parse/parse-string "api.clj" "(ns api)
(def ^:dynamic *message* \"root\")
(defn callback [] (binding [*message* \"value\"] (bound-fn [^String x] (str *message* (.substring x 0)))))
(defn invalid [] (bound-fn [] (inc \"invalid\")))
(defn multiple [] (bound-fn ([] 3) ([x] (str x))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs ((a/callback) \"ok\") 0)
((a/callback) 12)
((a/callback))
(inc ((a/multiple)))
(subs ((a/multiple) :ok) 0)
(inc ((a/multiple) :bad))
(subs (first (map (bound-fn [x] (inc x)) [1])) 0)
(inc (first (map (bound-fn [x] (inc x)) [1])))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 4 "TSP2345"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2554"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [callback (binding [*print-length* 1] (bound-fn ([] *print-length*) ([x] (pr-str x))))]
    (is (= 1 (callback)))
    (is (= "[1 ...]" (callback [1 2])))))

(deftest future-predicate-constrains-specs-and-guarded-branches
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::job future?)
(s/fdef cancel :args (s/cat :job ::job) :ret boolean?)
(defn cancel [job] (future-cancel job))
(defn guarded [job] (when (clojure.core/future? job) (future-cancel job)))
(defn shadowed [future? job] (when (future? job) (future-cancel job)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/cancel (future 1))
(a/cancel (java.util.concurrent.CompletableFuture/completedFuture :value))
(a/cancel \"invalid\")
(a/guarded \"valid even without a job\")
(a/cancel (delay 1))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 6 "TSP210-01" :warning]
            ["client.clj" 4 "TSP2345" :error] ["client.clj" 6 "TSP2345" :error]]
           (mapv (juxt :file (comp :row :pos) :code :severity) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest future-status-and-cancellation-check-the-jvm-interface
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef result :args (s/cat) :ret java.util.concurrent.Future)
(defn result [] (future 3))
(defn completed [] (java.util.concurrent.CompletableFuture/completedFuture :value))
(defn cancel-result [] (future-cancel (result)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(future-done? (a/completed))
(future-cancelled? (a/result))
(a/cancel-result)
(inc (a/cancel-result))
(future-cancel 42)
(future-cancelled? nil)
(future-done?)")
        result (check/check-files [client api] {})]
    (is (= [[5 "TSP2345" :error] [6 "TSP2345" :error] [7 "TSP2345" :error] [8 "TSP2554" :error]]
           (mapv (juxt (comp :row :pos) :code :severity) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["boolean?" "boolean?" "boolean?"]
           (mapv #(main/type-at result "client.clj" % 1) [2 3 4]))))
  (let [pending (java.util.concurrent.CompletableFuture.)]
    (is (not (future-done? pending)))
    (is (future-cancel pending))
    (is (future-done? pending))
    (is (future-cancelled? pending))))

(deftest deref-checks-proven-incompatible-receivers
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef pending :args (s/cat) :ret java.util.concurrent.Future)
(defn pending [] (future 3))
(s/fdef label :args (s/cat) :ret string?)
(defn label [] \"value\")")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
@(a/pending)
(deref (a/pending) 0 :timeout)
@(a/label)
@nil
@[1 2]
@(atom 7)
@(delay 8)
@(reduced 9)
(deref (reify clojure.lang.IBlockingDeref (deref [_ _ _] :value)) 0 :timeout)")
        result (check/check-files [client api] {})]
    (is (= [[4 "TSP2345" :error] [5 "TSP2345" :error] [6 "TSP2345" :error]]
           (mapv (juxt (comp :row :pos) :code :severity) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["int?" "8" "9"] (mapv #(main/type-at result "client.clj" % 1) [7 8 9]))))
  (is (= :value (deref (reify clojure.lang.IBlockingDeref (deref [_ _ _] :value)) 0 :timeout)))
  (is (thrown? ClassCastException @[1 2]))
  (is (thrown? NullPointerException @nil)))

(deftest timed-deref-checks-numeric-milliseconds-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef pending :args (s/cat) :ret java.util.concurrent.Future)
(defn pending [] (future 3))
(s/fdef deadline :args (s/cat :enabled? boolean?) :ret (s/nilable number?))
(defn deadline [enabled?] (when enabled? 5))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(deref (a/pending) 1.5 :timeout)
(deref (a/pending) 1/2 :timeout)
(deref (a/pending) \"invalid\" :timeout)
(deref (a/pending) nil :timeout)
(deref (a/pending) (a/deadline false) :timeout)
(deref (a/pending) (throw (Exception.)) :timeout)")
        result (check/check-files [client api] {})]
    (is (= [[4 "TSP2345" :error] [5 "TSP2345" :error] [6 "TSP2531" :error]]
           (mapv (juxt (comp :row :pos) :code :severity) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/never" (main/type-at result "client.clj" 7 1))))
  (let [ready (java.util.concurrent.CompletableFuture/completedFuture 3)]
    (is (= 3 (deref ready 1.5 :timeout)))
    (is (thrown? ClassCastException (deref ready "invalid" :timeout)))))

(deftest pcalls-and-pvalues-preserve-result-order-and-check-each-position
  (doseq [expr ["(pcalls (constantly 1) (fn [] \"x\"))"
                "(clojure.core/pvalues 1 \"x\")"]]
    (let [result (checked (str "(ns flow)\n"
                               "(inc (first " expr "))\n"
                               "(subs (second " expr ") 0)\n"
                               "(inc (second " expr "))\n"
                               "(subs (first " expr ") 0)\n"
                               "(nth " expr " 2)"))]
      (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP330-02"]]
             (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
          (pr-str (:diagnostics result)))))
  (is (= [1 "x"] (vec (pcalls (constantly 1) (fn [] "x"))) (vec (pvalues 1 "x")))))

(deftest pcalls-checks-zero-argument-calls-while-pvalues-delays-expressions
  (doseq [head '[pcalls future-call]]
    (let [result (checked (str "(ns flow)\n(" head " (fn [] 1))\n(" head " (fn [x] x))"))]
      (is (= [[3 "TSP2554"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
          (pr-str (:diagnostics result)))))
  (let [result (checked "(ns flow)
(pcalls inc)
(clojure.core/pcalls 42)
(pcalls :lookup)
(pvalues (inc \"x\"))
(nth (pcalls) 0)
(nth (pvalues) 0)
(let [pcalls identity pvalues identity] (inc (pcalls (pvalues 1))))
(pcalls (throw (Exception.)))
(pcalls (fn [] (throw (Exception.))))
(pvalues (throw (Exception.)))")]
    (is (= [[2 "TSP2554"] [3 "TSP2345"] [4 "TSP2554"] [5 "TSP2345"]
            [6 "TSP330-02"] [7 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/never" (main/type-at result "flow.clj" 9 1)))
    (doseq [line [10 11]]
      (is (not= "t/never" (main/type-at result "flow.clj" line 1))))))

(deftest future-call-runs-a-zero-argument-callback-and-preserves-its-result
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn calculate [] 3)
(defn pending [] (future-call calculate))
(defn failed [] (future-call (fn [] (throw (Exception.)))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc @(a/pending))
(subs @(a/pending) 0)
(subs @(clojure.core/future-call #(str :value)) 0)
(future-call inc)
(future-call 42)
(future-call :lookup)
(future-call)
(future-call (throw (Exception.)))
(a/failed)
@(a/failed)")
        result (check/check-files [client api] {})]
    (is (= [[3 "TSP2345" :error] [5 "TSP2554" :error] [6 "TSP2345" :error]
            [7 "TSP2554" :error] [8 "TSP2554" :error]]
           (mapv (juxt (comp :row :pos) :code :severity) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["t/never" "java.util.concurrent.Future" "t/never"]
           (mapv #(main/type-at result "client.clj" % 1) [9 10 11]))))
  (is (= 3 @(future-call (constantly 3))))
  (is (instance? clojure.lang.ArityException
                 (try @(future-call inc)
                      (catch java.util.concurrent.ExecutionException cause (.getCause cause))))))

(deftest locking-checks-monitors-and-preserves-the-body-result
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn ready [] (locking (Object.) 2))
(defn wrong-body [] (locking (Object.) (inc \"invalid\")))
(defn wrong-lock [] (locking nil (inc \"unreachable\")))
(s/fdef maybe :args (s/cat :lock (s/nilable string?)) :ret string?)
(defn maybe [lock] (locking lock (subs lock 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/ready))
(subs (a/ready) 0)
(locking)
(locking false :value)
(a/wrong-lock)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 3 "TSP2345"] ["api.clj" 4 "TSP2345"] ["api.clj" 6 "TSP2531"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= [":value" "t/never"] (mapv #(main/type-at result "client.clj" % 1) [5 6]))))
  (let [monitor (Object.)]
    (is (locking monitor (Thread/holdsLock monitor)))
    (is (not (Thread/holdsLock monitor))))
  (is (thrown? NullPointerException (locking nil :ignored))))

(deftest stream-wrappers-check-bodies-and-export-their-result-types
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn render [^String message] (with-out-str (println message)))
(defn compute [] (with-in-str \"input\" (inc 2)))
(defn bad-output [] (with-out-str (inc \"invalid\")))
(defn bad-input [] (with-in-str 42 :ignored))
(defn halt [] (with-out-str (throw (Exception.))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/render \"value\") 0)
(inc (a/compute))
(inc (a/render \"value\"))
(with-in-str)
(with-out-str)
(a/halt)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 4 "TSP2345"] ["api.clj" 5 "TSP2345"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"\"" "t/never"] (mapv #(main/type-at result "client.clj" % 1) [6 7]))))
  (is (= "value\n" (with-out-str (println "value"))))
  (is (= 3 (with-in-str "input" (inc 2))))
  (is (thrown? ClassCastException (with-in-str 42 :ignored))))

(deftest exception-accessors-expose-nullable-result-types-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef message :args (s/cat :value any?) :ret (s/nilable string?))
(defn message [value] (ex-message value))
(s/fdef cause :args (s/cat :value any?) :ret (s/nilable java.lang.Throwable))
(defn cause [value] (ex-cause value))
(defn details [value] (ex-data value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(when-some [text (a/message nil)] (subs text 0))
(assoc (a/details (ex-info \"message\" {:key 1})) :other 2)
(inc (a/details nil))
(ex-message)
(ex-data :keyword)")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "nil?" (main/type-at result "client.clj" 6 1))))
  (let [cause (Exception. "cause")
        e (ex-info "message" {:key 1} cause)]
    (is (= [{:key 1} "message" cause] ((juxt ex-data ex-message ex-cause) e))))
  (is (= [nil nil nil] ((juxt ex-data ex-message ex-cause) :keyword))))

(deftest exception-info-uses-nullable-inputs-and-a-concrete-result
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef failure :args (s/cat :data (s/nilable map?)) :ret clojure.lang.ExceptionInfo)
(defn failure [data] (ex-info \"failed\" data))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/failure nil)
(ex-info nil nil nil)
(throw (ex-info \"wrapped\" {} (a/failure {:x 1})))
(ex-info \"invalid data\" 42)
(ex-info \"invalid cause\" {} :cause)
(ex-info :message {})")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "clojure.lang.ExceptionInfo" (main/type-at result "client.clj" 3 1))))
  (is (= {} (ex-data (ex-info "failed" nil))))
  (is (nil? (ex-message (ex-info nil nil nil))))
  (is (thrown? ClassCastException (ex-info "wrong cause" {} :cause))))

(deftest exception-info-keeps-data-message-and-cause-through-accessors
  (let [result (checked "(ns flow)
(ex-message (ex-info \"failed\" {:code :invalid}))
(:code (ex-data (ex-info \"failed\" {:code :invalid})))
(ex-cause (ex-info \"failed\" {:code :invalid}))
(count (ex-data (ex-info nil nil)))
(ex-message (ex-cause (ex-info \"wrapper\" {} (ex-info \"cause\" {}))))
(.getMessage (clojure.lang.ExceptionInfo. \"native\" {:code :native}))
(:code (.getData (ex-info \"failed\" {:code :invalid})))
(let [^Throwable ex (ex-info \"hinted\" {})] (.getLocalizedMessage ex))
(defn exception ^Throwable [] (ex-info \"returned\" {}))
(.getMessage (exception))"
                        {:strict-nil true})
        diagnostics (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (empty? diagnostics) (pr-str diagnostics))
    (is (= ["\"failed\"" ":invalid" "nil?" "0" "\"cause\"" "\"native\"" ":invalid" "\"hinted\"" "\"returned\""]
           (mapv #(main/type-at result "flow.clj" % 1) [2 3 4 5 6 7 8 9 11]))))
  (let [e (ex-info "failed" nil)]
    (is (= ["failed" {} nil] ((juxt ex-message ex-data ex-cause) e)))
    (is (thrown? IllegalStateException (.initCause e (Exception. "late"))))))

(deftest java-throwable-constructors-and-init-cause-preserve-stable-fields
  (let [result (checked "(ns flow)
(.getMessage (RuntimeException. \"detail\"))
(ex-message (IllegalArgumentException.))
(ex-cause (IllegalStateException. \"detail\" nil))
(ex-message (.getCause (Exception. \"outer\" (RuntimeException. \"inner\"))))
(ex-message (ex-cause (.initCause (RuntimeException. \"outer\") (Exception. \"inner\"))))
(let [ex (RuntimeException. \"outer\")]
  (.initCause ex (Exception. \"inner\"))
  (ex-cause ex))
(.initCause (RuntimeException. \"outer\" nil) (Exception. \"inner\"))
(.initCause (ex-info \"fixed\" {}) nil)
(let [ex (if (rand-nth [true false]) (RuntimeException. \"explicit\" nil) (RuntimeException. \"mutable\"))]
  (ex-cause ex))"
                        {:strict-nil true})
        diagnostics (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["\"detail\"" "nil?" "nil?" "\"inner\"" "\"inner\""
            "(s/nilable java.lang.Throwable)" "(s/nilable java.lang.Throwable)"]
           (mapv #(main/type-at result "flow.clj" % 1) [2 3 4 5 6 7 12])))
    (is (= [[10 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics)) (pr-str diagnostics)))
  (let [cause (Exception. "inner"), ex (RuntimeException. "outer")]
    (is (identical? ex (.initCause ex cause)))
    (is (identical? cause (ex-cause ex)))
    (is (thrown? IllegalStateException (.initCause ex nil)))))

(deftest catch-binding-preserves-data-on-a-direct-local-throw
  (let [result (checked "(ns flow)
(let [failure (ex-info \"failed\" {:code :invalid})]
  (try (throw failure)
       (catch IllegalArgumentException _ :other)
       (catch Exception caught (:code (ex-data caught)))))
(let [failure (when (rand-nth [true false]) (ex-info \"failed\" {:code :invalid}))]
  (try (throw failure)
       (catch NullPointerException _ :missing)
       (catch clojure.lang.ExceptionInfo caught (:code (ex-data caught)))))
(let [^Throwable failure (ex-info \"failed\" {:code :invalid})]
  (try (throw failure)
       (catch Throwable caught (ex-message caught))))"
                        {:strict-nil true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= [":invalid" "#{:missing :invalid}" "\"failed\""]
           (mapv #(main/type-at result "flow.clj" % 1) [2 6 10]))))
  (is (= :invalid
         (let [failure (ex-info "failed" {:code :invalid})]
           (try (throw failure) (catch Exception caught (:code (ex-data caught))))))))

(deftest catch-binding-uses-the-remaining-exception-class
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::info (partial instance? clojure.lang.ExceptionInfo))
(s/def ::other (partial instance? IllegalArgumentException))
(s/fdef data-of :args (s/cat :e ::info) :ret map?)
(defn data-of [^clojure.lang.ExceptionInfo e] (.getData e))
(s/fdef data :args (s/cat :ex ::info) :ret map?)
(defn data [ex] (try (throw ex) (catch Exception caught (data-of caught))))
(s/fdef after-nil :args (s/cat :ex (s/nilable ::info)) :ret map?)
(defn after-nil [ex] (try (throw ex) (catch NullPointerException _ {}) (catch Exception caught (.getData caught))))
(s/fdef both :args (s/cat :ex (s/or :info ::info :other ::other)))
(defn both [ex] (try (throw ex) (catch Exception caught (data-of caught))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(count (a/data (ex-info \"test\" {:a 1})))
(count (a/after-nil nil))
(a/both (IllegalArgumentException.))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 9 "TSP7023"] ["api.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest direct-throw-uses-only-compatible-catch-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::problem (partial instance? IllegalArgumentException))
(s/fdef handle :args (s/cat :problem ::problem) :ret int?)
(defn handle [problem]
  (try (throw problem)
       (catch NullPointerException _ \"impossible\")
       (catch IllegalArgumentException _ 7)))
(s/fdef nullable :args (s/cat :problem (s/nilable ::problem)))
(defn nullable [problem]
  (try (throw problem)
       (catch NullPointerException _ \"nil\")
       (catch IllegalArgumentException _ 7)))
(defn null-only []
  (try (throw nil)
       (catch IllegalArgumentException _ \"impossible\")
       (catch NullPointerException _ 8)))
(s/fdef hinted :ret int?)
(defn hinted [^IllegalArgumentException problem]
  (try (throw problem)
       (catch NullPointerException _ \"still possible\")
       (catch IllegalArgumentException _ 7)))
(s/fdef covered :args (s/cat :problem ::problem))
(defn covered [problem]
  (try (throw problem)
       (catch IllegalArgumentException _ 9)
       (catch RuntimeException _ \"unreachable\")))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/handle (NumberFormatException.)))
(inc (a/nullable nil))
(inc (a/null-only))
(inc (a/covered (NumberFormatException.)))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 19 "TSP2322"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= "nil" (try (throw nil)
                    (catch IllegalArgumentException _ :unreachable)
                    (catch NullPointerException _ "nil")))))

(deftest shadowed-catches-do-not-contribute-return-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef parse-port :args (s/cat :text string?) :ret int?)
(defn parse-port [text]
  (try (Integer/parseInt text)
       (catch RuntimeException _ 0)
       (catch NumberFormatException _ \"unreachable\")))
(s/fdef parse-visible :args (s/cat :text string?))
(defn parse-visible [text]
  (try (Integer/parseInt text)
       (catch RuntimeException _ 0)
       (catch NumberFormatException _ \"unreachable\")))
(s/fdef parse-first :args (s/cat :text string?))
(defn parse-first [text]
  (try (Integer/parseInt text)
       (catch NumberFormatException _ \"invalid\")
       (catch RuntimeException _ 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/parse-port \"bad\"))
(inc (a/parse-visible \"bad\"))
(inc (a/parse-first \"bad\"))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= 0 (try (Integer/parseInt "bad")
                (catch RuntimeException _ 0)
                (catch NumberFormatException _ "unreachable"))))
  (is (= "invalid" (try (Integer/parseInt "bad")
                        (catch NumberFormatException _ "invalid")
                        (catch RuntimeException _ 0)))))

(deftest throw-checks-the-operand-and-arity
  (let [source "(ns flow)
(throw (ex-info \"stop\" {}))
(throw nil)
(throw \"bad\")
(throw)
(throw (Exception.) :extra)
(defn- propagate [x] (throw x))"
        result (checked source)]
    (is (= [[4 8 "TSP2345" :error] [5 1 "TSP2554" :error]
            [6 1 "TSP2554" :error] [7 29 "TSP210-01" :warning]]
           (issues result)) (pr-str (:diagnostics result)))
    (is (= ["t/never" "t/never" "t/never"]
           (mapv #(main/type-at result "flow.clj" % 1) [2 3 4])))
    (is (= #{:unknown} (get-in result [:diagnostics 3 :reasons])))
    (is (= [7 29 "TSP210-01" :error] (last (issues (checked source {:strict true})))))))

(deftest generic-calls-propagate-an-aborting-argument
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn label {:t/sig '(t/all [a] [a :-> string?])} [input] \"value\")
(defn pair-label {:t/sig '(t/all [a] [a int? :-> string?])} [input n] \"pair\")")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef fail-first :args (s/cat) :ret int?)
(defn fail-first []
  (if (a/label (throw (Exception. \"stop\"))) :wrong 1))
(s/fdef fail-last :args (s/cat) :ret int?)
(defn fail-last []
  (if (a/pair-label :input (throw (Exception. \"stop\"))) :wrong 1))
(subs (a/label :input) 0)
(inc (a/label :input))
(a/pair-label :input \"bad\")")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["t/never" "t/never"] (mapv #(main/type-at result "client.clj" % 3) [4 7])))))

(deftest local-callback-calls-propagate-aborting-arguments
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef answer :args (s/cat :input int?) :ret string?)
(defn answer [input] (str input))
(s/fdef halt :args (s/cat) :ret int?)
(defn halt []
  (let [f (fn [x] \"return\")]
    (if (f (throw (Exception. \"arg stopped\"))) :wrong 1)))
(s/fdef worked :args (s/cat :input int?) :ret string?)
(defn worked [input]
  (let [f (fn [x] (answer x))]
    (f input)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/halt))
(subs (a/worked 1) 0)
(a/worked \"bad\")")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/never" (main/type-at result "api.clj" 6 3)))))

(deftest ordinary-calls-propagate-failure-to-evaluate-eager-forms
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef accept :args (s/cat :value int?) :ret int?)
(defn accept [value] value)
(s/fdef run-callback :args (s/cat :f any?) :ret int?)
(defn run-callback [f]
  (if (f (throw (Exception. \"stop\"))) :wrong 1))
(s/fdef run-checked :args (s/cat) :ret int?)
(defn run-checked []
  (if (accept (throw (Exception. \"stop\"))) :wrong 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef stop-on-arg :args (s/cat) :ret int?)
(defn stop-on-arg []
  (if (a/accept (throw (Exception. \"stop\"))) :wrong 1))
(inc (a/run-callback identity))
(inc (a/run-checked))
(inc (stop-on-arg))
(inc (a/accept 42))
(a/accept \"wrong\")
(s/fdef stop-on-function :args (s/cat) :ret int?)
(defn stop-on-function []
  (if ((throw (Exception. \"stop\")) 42) :wrong 1))")
        result (check/check-files [client api] {})
        diagnostics (:diagnostics result)]
    (is (= [["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= ["t/never" "t/never"] (mapv #(main/type-at result "api.clj" % 3) [6 9])))
    (is (= ["t/never" "t/never"] (mapv #(main/type-at result "client.clj" % 3) [4 12])))))

(deftest java-calls-propagate-aborting-receivers-and-arguments
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util.concurrent.atomic AtomicLong]))
(s/fdef stop-method :args (s/cat) :ret int?)
(defn stop-method []
  (if (.charAt \"text\" (throw (Exception. \"method arg stopped\"))) :wrong 1))
(s/fdef stop-static :args (s/cat) :ret int?)
(defn stop-static []
  (if (Integer/parseInt (throw (Exception. \"static arg stopped\"))) :wrong 1))
(s/fdef stop-new :args (s/cat) :ret int?)
(defn stop-new []
  (if (AtomicLong. (throw (Exception. \"constructor arg stopped\"))) :wrong 1))
(s/fdef stop-receiver :args (s/cat) :ret int?)
(defn stop-receiver []
  (if (.length (throw (Exception. \"receiver stopped\"))) :wrong 1))
(s/fdef stop-qualified :args (s/cat) :ret int?)
(defn stop-qualified []
  (if (String/.length (throw (Exception. \"qualified receiver stopped\"))) :wrong 1))
(defn size ^long [^String text] (.length text))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/stop-method))
(inc (a/stop-static))
(inc (a/stop-new))
(inc (a/stop-receiver))
(inc (a/stop-qualified))
(inc (a/size \"ok\"))
(a/size 42)")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= (repeat 5 "t/never")
           (mapv #(main/type-at result "api.clj" % 3) [5 8 11 14 17])))))

(deftest keyword-calls-check-arity-and-evaluate-the-default-eagerly
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::value int?)
(s/fdef read-value :args (s/cat :input (s/keys :req-un [::value])) :ret int?)
(defn read-value [{:keys [value] :as input}]
  (:value input value))
(s/fdef halt-on-default :args (s/cat) :ret int?)
(defn halt-on-default []
  (if (:value {:value 5} (throw (Exception. \"default evaluated\"))) :wrong 1))
(s/fdef halt-on-target :args (s/cat) :ret int?)
(defn halt-on-target []
  (if (:value (throw (Exception. \"target evaluated\"))) :wrong 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/read-value {:value 4}))
(inc (a/halt-on-default))
(inc (a/halt-on-target))
(a/read-value {:value \"bad\"})
(:value)
(:value {:value 4} 2 :extra)")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 5 "TSP2322"] ["client.clj" 6 "TSP2554"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["::value" "t/never" "t/never"]
           (mapv #(main/type-at result "api.clj" % 3) [5 8 11])))))

(deftest type-hints-preserve-expressions-without-a-normal-result
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef stop-hinted-receiver :args (s/cat) :ret int?)
(defn stop-hinted-receiver []
  (if (.length ^String (throw (Exception. \"receiver stopped\"))) :wrong 1))
(s/fdef stop-hinted-result :args (s/cat) :ret int?)
(defn stop-hinted-result [] ^String (throw (Exception. \"result stopped\")))
(s/fdef text :args (s/cat :value string?) :ret int?)
(defn text [value] (.length ^String value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/stop-hinted-receiver))
(inc (a/stop-hinted-result))
(inc (a/text \"ok\"))
(a/text 42)")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= (repeat 2 "t/never")
           (mapv (fn [[row col]] (main/type-at result "api.clj" row col))
                 [[4 3] [6 37]])))))

(deftest collection-literals-propagate-aborting-elements
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/fdef stop-vector :args (s/cat) :ret int?)
(defn stop-vector []
  (if [1 (throw (Exception. \"vector item stopped\"))] :wrong 1))
(s/fdef stop-set :args (s/cat) :ret int?)
(defn stop-set []
  (if #{1 (throw (Exception. \"set item stopped\"))} :wrong 1))
(s/fdef stop-map :args (s/cat) :ret int?)
(defn stop-map []
  (if {::n (throw (Exception. \"map value stopped\"))} :wrong 1))
(s/fdef pair :args (s/cat :x int?) :ret (s/tuple int? string?))
(defn pair [x] [x \"ok\"])
(s/fdef input :args (s/cat) :ret (s/keys :req [::n]))
(defn input [] {::n 1})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/stop-vector))
(inc (a/stop-set))
(inc (a/stop-map))
(inc (first (a/pair 2)))
(inc (:api/n (a/input)))
(a/pair \"bad\")
(inc (second (a/pair 2)))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= (repeat 3 "t/never")
           (mapv #(main/type-at result "api.clj" % 3) [5 8 11])))))

(deftest let-propagates-aborting-initializers-through-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef stop-first :args (s/cat) :ret int?)
(defn stop-first []
  (let [x (throw (Exception. \"first initializer stopped\"))
        y \"later\"]
    :wrong))
(s/fdef stop-destructuring :args (s/cat) :ret int?)
(defn stop-destructuring []
  (let [[x y] (throw (Exception. \"destructuring stopped\"))]
    :wrong))
(s/fdef stop-hinted :args (s/cat) :ret int?)
(defn stop-hinted []
  (let [^String x ^String (throw (Exception. \"hinted initializer stopped\"))]
    :wrong))
(s/fdef pair :args (s/cat :input (s/tuple int? string?)) :ret int?)
(defn pair [input] (let [[n label] input] (+ n (count label))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/stop-first))
(inc (a/stop-destructuring))
(inc (a/stop-hinted))
(inc (a/pair [2 \"ok\"]))
(a/pair [\"bad\" \"ok\"])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= (repeat 3 "t/never")
           (mapv #(main/type-at result "api.clj" % 3) [4 9 13])))))

(deftest java-field-reads-propagate-aborting-receivers
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef halt-short :args (s/cat) :ret int?)
(defn halt-short []
  (if (.-x (throw (Exception. \"short receiver stopped\"))) :wrong 1))
(s/fdef halt-long :args (s/cat) :ret int?)
(defn halt-long []
  (if (. (throw (Exception. \"long receiver stopped\")) -x) :wrong 1))
(defn x ^long [^java.awt.Point point] (.-x point))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/halt-short))
(inc (a/halt-long))
(inc (a/x (java.awt.Point. 2 3)))
(a/x \"bad\")")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["t/never" "t/never"]
           (mapv #(main/type-at result "api.clj" % 3) [4 7])))))

(deftest loop-propagates-aborting-initializers
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef halt :args (s/cat) :ret string?)
(defn halt []
  (loop [value (throw (Exception. \"loop initializer stopped\"))
         later 1]
    42))
(s/fdef halve :args (s/cat :input (s/tuple int? string?)) :ret string?)
(defn halve [input]
  (loop [[n label] input]
    (if (pos? n)
      (recur [(quot n 2) label])
      label)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/halt) 0)
(subs (a/halve [4 \"ready\"]) 0)
(a/halve [\"bad\" \"ready\"])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/never" (main/type-at result "api.clj" 4 3)))))

(deftest dynamic-binding-forms-propagate-aborting-initializers
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(def ^:dynamic *label* \"value\")
(def plain \"value\")
(s/fdef halt-binding :args (s/cat) :ret int?)
(defn halt-binding []
  (binding [*label* (throw (Exception. \"binding stopped\"))] :wrong))
(s/fdef halt-redefs :args (s/cat) :ret int?)
(defn halt-redefs []
  (with-redefs [plain (throw (Exception. \"redefs stopped\"))] :wrong))
(s/fdef halt-local :args (s/cat) :ret int?)
(defn halt-local []
  (with-local-vars [local (throw (Exception. \"local stopped\"))] :wrong))
(s/fdef label-of :args (s/cat :input string?) :ret string?)
(defn label-of [input] (binding [*label* input] (str *label*)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/halt-binding))
(inc (a/halt-redefs))
(inc (a/halt-local))
(subs (a/label-of \"ok\") 0)
(a/label-of 42)")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= (repeat 3 "t/never")
           (mapv #(main/type-at result "api.clj" % 3) [6 9 12])))))

(deftest nil-predicates-check-their-single-eager-argument
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef run :args (s/cat) :ret int?)
(defn run [] (if (nil? (throw (Exception. \"stop\"))) :impossible 1))
(s/fdef halt :args (s/cat) :ret int?)
(defn halt [] (if (some? (throw (Exception. \"stop\"))) 1 :impossible))
(s/fdef takes-bool :args (s/cat :v boolean?) :ret boolean?)
(defn takes-bool [v] v)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/takes-bool (nil? nil))
(a/takes-bool (some? false))
(inc (a/run))
(inc (a/halt))
(nil?)
(some?)
(nil? nil (subs 42 0))
(some? false (subs 42 0))
(inc (some? false))")
        result (check/check-files [api client] {})]
    (is (= [[6 "TSP2554"] [7 "TSP2554"] [8 "TSP2554"] [8 "TSP2345"]
            [9 "TSP2554"] [9 "TSP2345"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (every? #(= "client.clj" (:file %)) (:diagnostics result)))
    (is (= ["t/never" "t/never"]
           (mapv (fn [[row col]] (main/type-at result "api.clj" row col)) [[3 14] [5 15]])))))

(deftest assertions-check-the-condition-and-reachable-message
  (let [source "(ns flow (:require [clojure.spec.alpha :as s]))
(assert (string? (subs 42 0)))
(clojure.core/assert nil (subs 42 0))
(assert :success (subs 42 0))
(assert false {:message \"any value may be rendered\"})
(s/fdef report :args (s/cat :text (s/nilable string?)) :ret nil?)
(defn report [text] (assert (nil? text) (subs text 0)))
(s/fdef require-text :args (s/cat :text (s/nilable string?)) :ret string?)
(defn require-text [text] (assert (string? text)) text)
(assert)
(assert true \"msg\" :extra)"
        result (checked source)]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [9 "TSP2322"] [10 "TSP2554"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result))) (pr-str (:diagnostics result)))
    (is (= "nil?" (main/type-at result "flow.clj" 5 1)))
    (is (= (:diagnostics result) (binding [*assert* false] (:diagnostics (checked source)))))))

(deftest configured-assertions-model-the-selected-compilation-mode
  (let [source "(ns flow)
(defn suffix {:t/sig '[(s/nilable string?) :-> string?]} [text]
  (assert (string? text))
  (subs text 0))
(do (assert false) :unreachable)
(assert (subs 42 0))
(assert)"
        enabled (checked source {:assert-mode :enabled})
        disabled (checked source {:assert-mode :disabled ::check/coverage true})
        default (checked source)]
    (is (= [[6 "TSP2345"] [7 "TSP2554"]] (mapv (juxt first #(nth % 2)) (issues enabled)))
        (pr-str (:diagnostics enabled)))
    (is (= [[4 "TSP2531"] [7 "TSP2554"]] (mapv (juxt first #(nth % 2)) (issues disabled)))
        (pr-str (:diagnostics disabled)))
    (is (= ["t/never" ":unreachable" ":unreachable"]
           (mapv #(main/type-at % "flow.clj" 5 1) [enabled disabled default])))
    (is (= :disabled (get-in disabled [:coverage :options :assert-mode])))
    (is (empty? (get-in disabled [:coverage :gaps])) (pr-str (get-in disabled [:coverage :gaps]))))
  (is (thrown? AssertionError (binding [*assert* true] (eval '(do (assert false) :unreachable)))))
  (is (= :unreachable (binding [*assert* false] (eval '(do (assert false) :unreachable))))))

(deftest try-checks-clause-form-and-recur-boundaries
  (let [source "(ns flow)
(try 1 (catch String ex :bad))
(try 1 (catch Exception [] :bad))
(try 1 (finally nil) (catch Exception ex :bad))
(try 1 (catch Exception ex :ok) 2)
(try 1 (catch unavailable.Missing ex :unknown))
(loop [n 0] (try (recur 1) (finally nil)))
(try (loop [n 0] (if (zero? n) (recur 1) n)))
(loop [n 0] (if (zero? n) (recur) n))
(defn cross [n] (try (recur n)))
(defn wrong [n] (recur n n))
(try (try 1 (finally (throw (Exception.)))) (catch Exception ex :caught))
(try 1 (catch Throwable ex :first) (catch Exception ex :second))"
        result (checked source {:strict true :levels {'TSP420-04 :warning}})
        relevant (filter #(contains? #{"TSP420-02" "TSP420-03" "TSP420-04" "TSP2554"} (:code %)) (:diagnostics result))]
    (is (= [[2 "TSP420-02"] [3 "TSP420-02"] [4 "TSP420-02"] [5 "TSP420-02"] [6 "TSP420-03"]
            [7 "TSP420-02"] [9 "TSP2554"] [10 "TSP420-02"] [11 "TSP2554"] [13 "TSP420-04"]]
           (mapv (juxt (comp :row :pos) :code) relevant)) (pr-str relevant))
    (is (= ":caught" (main/type-at result "flow.clj" 12 1)))
    (is (= [13 15] ((juxt :row :col) (get-in (last relevant) [:related 0 :pos])))))
  (let [report (:coverage (checked "(ns flow) (try (throw nil) (catch Exception e (str e)) (finally nil))"
                                   {::check/coverage true}))]
    (is (:complete report) (pr-str (:gaps report))))
  (is (empty? (:diagnostics (checked "(ns flow (:require [unavailable.lib :as lib]))
(defn f [x] (lib/foreign-loop [] (recur)))"))))
  (is (thrown? clojure.lang.Compiler$CompilerException (eval '(loop [n 0] (try (recur 1))))))
  (is (= 1 (eval '(try (loop [n 0] (if (zero? n) (recur 1) n)))))))

(deftest assertion-checking-respects-source-bindings
  (let [result (checked "(ns flow (:refer-clojure :exclude [assert]))
(defn assert [] :ordinary)
(assert)
(let [assert (fn [_] :local)] (assert 42))
(clojure.core/assert true)")]
    (is (empty? (:diagnostics result)))
    (is (= ["simple-keyword?" ":local" "nil?"]
           (mapv #(main/type-at result "flow.clj" % 1) [3 4 5])))))

(deftest finally-affects-normal-continuation
  (let [result (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(do (throw (Exception. \"stop\")) 42)
(try 42 (finally :cleanup))
(try 42 (finally (throw (Exception. \"cleanup\"))))
(try (throw (Exception. \"body\")) (catch Exception e nil) (finally :cleanup))
(try (do (throw (Exception.)) 42) (catch Exception e :caught))
(try 42 (catch Exception e :caught) (finally (throw (Exception.)) :dead))
(try 42 (finally (assert false)))
(try 42 (finally (throw (Exception.)) (inc \"bad\")))
(s/fdef abort :args (s/cat) :ret string?)
(defn abort [] (try 42 (finally (throw (Exception. \"cleanup\")))))")]
    (is (= ["t/never" "42" "t/never" "nil?" ":caught" "t/never" "42" "t/never"]
           (mapv #(main/type-at result "flow.clj" % 1) (range 2 10))))
    (is (= [[9 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest conditional-exits-narrow-the-rest-of-the-body
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::path (s/nilable string?))
(s/def ::request (s/keys :opt-un [::path]))
(s/fdef suffix :args (s/cat :request ::request) :ret string?)
(defn suffix [{:keys [path] :as request}]
  (when-not (some? path) (throw (IllegalArgumentException. \"Missing path\")))
  (str (subs path 1) (subs (:path request) 1)))
(s/fdef ensure-text :args (s/cat :input (s/or :text string? :code int?)) :ret string?)
(defn ensure-text [input]
  (if (string? input) nil (throw (IllegalArgumentException. \"Need text\")))
  (subs input 1))
(s/fdef speculative :args (s/cat :input ::path :flag boolean?) :ret string?)
(defn speculative [input flag]
  (if flag (when-not (string? input) (throw (IllegalArgumentException.))) nil)
  (subs input 1))
(s/fdef assertion-only :args (s/cat :input ::path) :ret string?)
(defn assertion-only [input]
  (assert (string? input))
  (subs input 1))
(s/fdef recovered :args (s/cat :input ::path) :ret string?)
(defn recovered [input]
  (when (nil? input) (try (throw (Exception.)) (catch Exception _ nil)))
  (subs input 1))
(s/fdef inverted :args (s/cat :input ::path) :ret string?)
(defn inverted [input]
  (if-not (string? input) (throw (IllegalArgumentException.)) nil)
  (subs input 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/suffix {:path \"abc\"})
(a/ensure-text \"abc\")
(a/ensure-text true)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 15 "TSP2531"] ["api.clj" 19 "TSP2531"]
            ["api.clj" 23 "TSP2531"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [suffix (fn [{:keys [path] :as request}]
                 (when-not (some? path) (throw (IllegalArgumentException.)))
                 (str (subs path 1) (subs (:path request) 1)))]
    (is (= "bcbc" (suffix {:path "abc"})))
    (is (thrown? IllegalArgumentException (suffix {})))))

(deftest checked-calls-refine-their-arguments-after-normal-return
  (let [rules (parse/parse-string "rules.clj" "(ns rules)
(defn checked-index [query]
  (when-not (vector? (:stages query)) (throw (IllegalArgumentException.)))
  0)
(defn checked-name [label query]
  (when (nil? (get query :name)) (throw (IllegalArgumentException.)))
  label)
(defn merely-tests [query]
  (when-not (vector? (:stages query)) :missing)
  0)
(defn recovers [query]
  (when-not (vector? (:stages query))
    (try (throw (IllegalArgumentException.)) (catch IllegalArgumentException _ 0)))
  0)
(defn shadowed-check [vector? query]
  (when-not (vector? (:stages query)) (throw (IllegalArgumentException.)))
  0)
(defn check-text [text]
  (if (string? text) nil (throw (IllegalArgumentException.))))
(defn replaced [query]
  (when-not (vector? (:stages query)) (throw (IllegalArgumentException.)))
  0)
(defn install-other-check! []
  (alter-var-root #'replaced (constantly (constantly 0))))")
        use-site (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [rules :as r]))
(s/def ::stages vector?)
(s/def ::name string?)
(s/def ::query (s/keys :opt-un [::stages ::name]))
(defn read-stages {:t/sig '[::query :-> vector?]} [query]
  (r/checked-index query)
  (:stages query))
(defn read-name {:t/sig '[::query :-> string?]} [query]
  (do (r/checked-name :ready query))
  (:name query))
(defn unchecked {:t/sig '[::query :-> vector?]} [query]
  (r/merely-tests query)
  (:stages query))
(defn recovered {:t/sig '[::query :-> vector?]} [query]
  (r/recovers query)
  (:stages query))
(defn shadowed {:t/sig '[::query :-> vector?]} [query]
  (r/shadowed-check (constantly true) query)
  (:stages query))
(defn caught-by-caller {:t/sig '[::query :-> vector?]} [query]
  (try (r/checked-index query) (catch IllegalArgumentException _ 0))
  (:stages query))
(defn read-in-let {:t/sig '[::query :-> vector?]} [query]
  (let [_ (r/checked-index query)
        stages (:stages query)]
    stages))
(defn replaced-check {:t/sig '[::query :-> vector?]} [query]
  (r/replaced query)
  (:stages query))
(defn checked-text {:t/sig '[(s/nilable string?) :-> string?]} [text]
  (r/check-text text)
  text)")
        result (check/check-files [use-site rules] {:strict-nil true})
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [["client.clj" 13 "TSP2322"] ["client.clj" 16 "TSP2322"]
            ["client.clj" 19 "TSP2322"] ["client.clj" 22 "TSP2322"]
            ["client.clj" 29 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) errors))
        (pr-str errors))))

(deftest checked-collection-length-survives-a-normal-return
  (let [rules (parse/parse-string "length-checks.clj" "(ns length-checks)
(defn require-pair {:t/sig '[vector? :-> nil?]} [values]
  (when (< (count values) 2) (throw (IllegalArgumentException.))))
(defn require-short {:t/sig '[vector? :-> nil?]} [values]
  (when (<= 4 (count values)) (throw (IllegalArgumentException.))))
(defn require-text {:t/sig '[map? :-> nil?]} [{:keys [text]}]
  (when-not (= 3 (count text)) (throw (IllegalArgumentException.))))
(defn reject-singleton {:t/sig '[vector? :-> nil?]} [values]
  (when (= (count values) 1) (throw (IllegalArgumentException.))))
(defn clear-list [^java.util.List values]
  (when (> 2 (count values)) (throw (IllegalArgumentException.)))
  (.clear values))")
        client (parse/parse-string "length-client.clj" "(ns length-client (:require [length-checks :as checks] [clojure.spec.alpha :as s]))
(s/def ::text string?)
(defn second-value {:t/sig '[(s/coll-of string? :kind vector?) :-> string?]} [values]
  (checks/require-pair values)
  (second values))
(defn short-size {:t/sig '[vector? :-> (s/int-in 0 4)]} [values]
  (checks/require-short values)
  (count values))
(defn text-size {:t/sig '[(s/keys :req-un [::text]) :-> #{3}]} [request]
  (checks/require-text request)
  (count (:text request)))
(defn nonsingleton-size {:t/sig '[(s/coll-of string? :kind vector? :min-count 1 :max-count 2) :-> #{2}]} [values]
  (checks/reject-singleton values)
  (count values))
(defn caught {:t/sig '[(s/coll-of string? :kind vector?) :-> string?]} [values]
  (try (checks/require-pair values) (catch IllegalArgumentException _ nil))
  (second values))
(defn cleared [^java.util.List values]
  (checks/clear-list values)
  (count values))")
        result (check/check-files [client rules] {:strict-nil true})
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [["length-client.clj" 17 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) errors))
        (pr-str errors))
    (is (= "int?" (main/type-at result "length-client.clj" 20 3)))))

(deftest checked-length-constraints-respect-rebound-comparisons
  (let [rules (parse/parse-string "rules.clj" "(ns rules)
(defn same-size {:t/sig '[vector? :-> nil?]} [values]
  (when (not= (count values) 2) (throw (IllegalArgumentException.))))
(defn enough {:t/sig '[vector? :-> nil?]} [values]
  (if-not (>= (count values) 2) (throw (IllegalArgumentException.)) nil))
(defn nested-size {:t/sig '[map? :-> nil?]} [request]
  (when-not (= 2 (count (get-in request [:values]))) (throw (IllegalArgumentException.))))")
        client (parse/parse-string "result.clj" "(ns result (:require [rules :as r] [clojure.spec.alpha :as s]))
(defn exact {:t/sig '[vector? :-> #{2}]} [values]
  (r/same-size values)
  (count values))
(defn second-value {:t/sig '[(s/coll-of string? :kind vector?) :-> string?]} [values]
  (r/enough values)
  (second values))
(s/def ::values vector?)
(defn nested {:t/sig '[(s/keys :req-un [::values]) :-> #{2}]} [request]
  (r/nested-size request)
  (count (:values request)))")
        override (parse/parse-string "override.clj" "(ns override (:require [result :as r]))
(with-redefs [clojure.core/not= (constantly false)] (r/exact []))
(with-redefs [clojure.core/not (constantly false)] (r/second-value []))")
        getter (parse/parse-string "getter.clj" "(ns getter (:require [result :as r]))
(with-redefs [clojure.core/get-in (constantly [1 2])] (r/nested {:values []}))")
        errors (fn [files]
                 (->> (:diagnostics (check/check-files files {:strict-nil true}))
                      (filter #(= :error (:severity %)))
                      (mapv (juxt :file (comp :row :pos) :code))))]
    (is (empty? (errors [rules client])))
    (is (= [["result.clj" 4 "TSP2322"] ["result.clj" 7 "TSP2322"]]
           (errors [rules client override])))
    (is (= [["result.clj" 11 "TSP2322"]]
           (errors [rules client getter])))))

(deftest numeric-sign-tests-refine-only-proved-fixed-integers
  (let [result (checked "(ns flow)
(defn canonical-index {:t/sig '[(s/nilable vector?) int? :-> nat-int?]} [stages stage-number]
  (let [index (if (neg? stage-number) (+ (count stages) stage-number) stage-number)]
    (when (or (>= index (count stages)) (neg? index))
      (throw (IllegalArgumentException.)))
    index))
(defn positive-index {:t/sig '[int? :-> pos-int?]} [index]
  (if (pos? index) index 1))
(defn negative-index {:t/sig '[int? :-> neg-int?]} [index]
  (if (neg? index) index -1))
(defn broad-number {:t/sig '[number? :-> int?]} [value]
  (if (neg? value) value 0))
(defn preserve-box {:t/sig '[int? :-> string?]} [value]
  (let [index (int value)]
    (if (pos? index)
      (if (instance? Integer index) \"integer\" (inc \"unreachable\"))
      \"non-positive\")))")]
    (is (= [[12 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest bounded-integer-steps-preserve-range-through-normal-calls
  (let [result (checked "(ns flow)
(defn previous {:t/sig '[int? :-> (s/nilable nat-int?)]} [index]
  (when (pos? index) (dec index)))
(defn through-apply {:t/sig '[(s/int-in 0 3) :-> (s/int-in 1 4)]} [index]
  (apply inc [index]))
(defn through-alias {:t/sig '[(s/int-in 2 5) :-> (s/int-in 1 4)]} [index]
  (let [previous dec] (previous index)))
(defn misses-zero {:t/sig '[(s/int-in 1 4) :-> (s/int-in 1 3)]} [index]
  (dec index))
(defn can-overflow
  {:t/sig '[(s/int-in 9223372036854775806 9223372036854775808N)
            :-> (s/int-in 9223372036854775807 9223372036854775808N)]}
  [index]
  (inc index))
(defn rendered {:t/sig '[(s/int-in 0 3) :-> string?]} [index]
  ((comp str inc) index))
(defn through-partial {:t/sig '[(s/int-in 2 5) :-> (s/int-in 1 4)]} [index]
  ((partial dec index)))")]
    (is (= [[9 "TSP2322"] [14 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= Long/MAX_VALUE (inc (dec Long/MAX_VALUE))))
  (is (thrown? ArithmeticException (binding [*unchecked-math* false]
                                     (eval '(inc 9223372036854775807)))))
  (is (= Long/MIN_VALUE (binding [*unchecked-math* true]
                          (eval '(inc 9223372036854775807))))))

(deftest fixed-integer-ordering-checks-the-whole-comparison-chain
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(defn touch {:t/sig '[(s/int-in 1 3) (s/int-in 2 4) :-> #{true}]} [a b]
  (<= a b))
(defn ascending {:t/sig '[(s/int-in 5 7) (s/int-in 0 10) (s/int-in 0 3) :-> #{:ok}]} [a b c]
  (if (< a b c) (inc \"unreachable\") :ok))
(defn descending {:t/sig '[(s/int-in 0 3) (s/int-in 0 10) (s/int-in 5 7) :-> #{false}]} [a b c]
  (> a b c))
(defn still-possible {:t/sig '[(s/int-in 1 3) (s/int-in 2 4) :-> boolean?]} [a b]
  (< a b))
(defn aliased {:t/sig '[(s/int-in 3 5) :-> #{true}]} [a]
  ((partial >= 7) a 0))")
        rebound (checked "(ns flow)
(with-redefs-fn {#'< (fn [& _] false)} (fn [] nil))
(< 1 2)")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= "boolean?" (main/type-at r "flow.clj" 9 3)))
    (is (= "boolean?" (main/type-at rebound "flow.clj" 3 1))))
  (is (= [true false true] [(<= 2 2 3) (< 2 2 3) (> 9 4 0)])))

(deftest numeric-comparisons-only-require-reached-operands
  (let [r (checked "(ns flow)
(< nil)
(<= :x)
(> [])
(>= false)
(== :x)
(== 1 1.0)
(< 2 1 nil)
(let [same ==] (same 1 2 :bad))
(apply >= [1 2 :bad])
((partial < 2) 1 :bad)
((partial == 1 2) nil)
((complement ==) 1 2 :bad)
(== 1M 1/3)" {:strict-nil true})]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["true" "true" "true" "true" "true" "true"
            "false" "false" "false" "false" "false" "true" "boolean?"]
           (mapv #(main/type-at r "flow.clj" % 1) (range 2 15)))))
  (let [r (checked "(ns flow)
(==)
(== 1 :bad)
(< 1 2 nil)
(< 2 1 (inc :bad))
((partial == 1 1) :bad)
(apply >= [3 2 :bad])" {:strict-nil true})]
    (is (= [[2 1 "TSP2554"] [3 7 "TSP2345"] [4 8 "TSP2345"]
            [5 13 "TSP2345"] [6 19 "TSP2345"] [7 16 "TSP2345"]]
           (mapv #(subvec % 0 3) (issues r))))))

(deftest numeric-equality-intersects-ranges-only-for-stable-comparisons
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(defn disjoint {:t/sig '[(s/int-in 0 2) (s/int-in 0 8) (s/int-in 4 7) :-> #{false}]} [a b c]
  (== a b c :bad))
(defn possible {:t/sig '[(s/int-in 0 3) (s/int-in 2 4) :-> boolean?]} [a b]
  (== a b))")
        rebound (checked "(ns flow)
(with-redefs-fn {#'== (fn [& _] true)} (fn [] nil))
(== 1 2)")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= "false" (main/type-at r "flow.clj" 3 3)))
    (is (= "boolean?" (main/type-at r "flow.clj" 5 3)))
    (is (= "boolean?" (main/type-at rebound "flow.clj" 3 1)))))

(deftest numeric-comparisons-evaluate-even-uncompared-arguments
  (let [r (checked "(ns flow)
(defn unary [x] (< x))
(defn skipped [x] (== 1 2 x))
(defn eager [] (> 1 2 (println :x)))" {:effects true})]
    (is (false? (:may-throw (effect-summary r "unary"))))
    (is (empty? (:requirements (effect-summary r "unary"))))
    (is (empty? (:requirements (effect-summary r "skipped"))))
    (is (= [:io] (:effects (effect-summary r "eager"))))))

(deftest empty-predicate-infers-known-results-for-supported-sources
  (let [result (checked "(ns flow)
(empty? nil)
(empty? {})
(empty? {:entry nil})
(empty? [])
(empty? [nil])
(empty? #{})
(empty? #{:entry})
(empty? \"\")
(empty? \"🦊\")
(empty? (long-array 0))
(empty? (object-array 2))
(empty? (take 0 [1]))
(empty? (take 1 [1 2]))
(if (empty? []) :empty (subs 42 0))
(empty? (java.util.ArrayList.))
(let [empty? (fn [_] :shadowed)] (empty? []))
(defn empty-vector? {:t/sig '[(s/coll-of any? :kind vector? :max-count 0) :-> #{true}]} [xs]
  (empty? xs))
(defn nonempty-map? {:t/sig '[(s/map-of keyword? any? :min-count 1) :-> #{false}]} [m]
  (empty? m))
(defn maybe-empty? {:t/sig '[(s/nilable (s/tuple string?)) :-> boolean?]} [xs]
  (empty? xs))")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["true" "true" "false" "true" "false" "true" "false" "true" "false"
            "true" "false" "true" "false" ":empty" "boolean?" ":shadowed"]
           (mapv #(main/type-at result "flow.clj" % 1) (range 2 18))))
    (is (= "boolean?" (main/type-at result "flow.clj" 23 3))))
  (is (= [true false true false] (mapv empty? [nil [nil] (long-array 0) (object-array 1)]))))

(deftest empty-predicate-result-respects-runtime-root-overrides
  (doseq [override ["(with-redefs [empty? (constantly false)] nil)"
                    "(with-redefs [seq (constantly '(:value))] nil)"
                    "(with-redefs-fn {#'count (constantly 0)} (fn [] nil))"
                    "(alter-var-root #'counted? (constantly (constantly false)))"]]
    (let [result (checked (str "(ns flow)\n" override "\n(empty? \"\")\n(empty? [1])"))]
      (is (= ["boolean?" "boolean?"]
             (mapv #(main/type-at result "flow.clj" % 1) [3 4])) override))))

(deftest count-comparisons-with-bounded-locals-refine-collection-length
  (let [result (checked "(ns flow)
(defn nonempty-before-end {:t/sig '[(s/coll-of string? :kind vector?) nat-int? :-> (s/nilable (s/coll-of string? :kind vector? :min-count 1))]} [values index]
  (when (< index (count values)) values))
(defn enough-values {:t/sig '[(s/coll-of string? :kind vector?) (s/int-in 1 4) :-> (s/nilable (s/coll-of string? :kind vector? :min-count 1))]} [values minimum]
  (when-not (< (count values) minimum) values))
(defn short-enough {:t/sig '[(s/coll-of string? :kind vector?) (s/int-in 1 4) :-> (s/nilable (s/coll-of string? :kind vector? :max-count 3))]} [values maximum]
  (when (<= (count values) maximum) values))
(defn may-be-empty {:t/sig '[(s/coll-of string? :kind vector?) (s/int-in -1 2) :-> (s/nilable (s/coll-of string? :kind vector? :min-count 1))]} [values index]
  (when (< index (count values)) values))")]
    (is (= [[9 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest checked-calls-refine-destructured-arguments
  (let [result (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(s/def ::stages vector?)
(s/def ::options (s/keys :opt-un [::stages]))
(s/def ::query (s/keys :opt-un [::options] :opt [::stages]))
(defn check-stages [{:keys [flow/stages] :as query}]
  (when-not (vector? stages) (throw (IllegalArgumentException.))))
(defn check-options [{:keys [options]}]
  (let [stages (:stages options)]
    (when-not (vector? stages) (throw (IllegalArgumentException.)))))
(defn check-default [{:keys [options] :or {options {:stages []}}}]
  (let [stages (:stages options)]
    (when-not (vector? stages) (throw (IllegalArgumentException.)))))
(defn shadowed [{:keys [options]}]
  (let [options {:stages []}]
    (when-not (vector? (:stages options)) (throw (IllegalArgumentException.)))))
(defn stages {:t/sig '[::query :-> vector?]} [query]
  (check-stages query)
  (::stages query))
(defn option-stages {:t/sig '[::query :-> vector?]} [query]
  (check-options query)
  (get-in query [:options :stages]))
(defn default-stages {:t/sig '[::query :-> vector?]} [query]
  (check-default query)
  (get-in query [:options :stages]))
(defn shadowed-stages {:t/sig '[::query :-> vector?]} [query]
  (shadowed query)
  (get-in query [:options :stages]))")
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [[24 "TSP2322"] [27 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str errors))))

(deftest do-exports-narrowing-from-its-normally-completing-body
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::path (s/nilable string?))
(s/def ::request (s/keys :opt-un [::path]))
(s/fdef suffix :args (s/cat :req ::request) :ret string?)
(defn suffix [{:keys [path] :as request}]
  (do
    (do (when-not (string? path) (throw (IllegalArgumentException.))))
    :validated)
  (str (subs path 1) (subs (:path request) 1)))
(s/fdef shadowed :args (s/cat :path ::path :other ::path) :ret string?)
(defn shadowed [path other]
  (do (let [path other]
        (when-not (string? path) (throw (IllegalArgumentException.)))
        path))
  (subs path 1))
(s/fdef conditional :args (s/cat :path ::path :guard? boolean?) :ret string?)
(defn conditional [path guard?]
  (if guard? (do (when-not (string? path) (throw (IllegalArgumentException.)))) nil)
  (subs path 1))
(s/fdef bind-path :args (s/cat :path ::path) :ret string?)
(defn bind-path [path]
  (do (if-some [bound path] bound (throw (IllegalArgumentException.))))
  (subs path 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/suffix {:path \"abc\"})
(a/suffix {:path 1})
(a/bind-path \"abc\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 15 "TSP2531"] ["api.clj" 19 "TSP2531"] ["client.clj" 3 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest conditional-bindings-retain-input-facts-without-leaking-locals
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::maybe (s/nilable string?))
(s/def ::path ::maybe)
(s/def ::row (s/keys :opt-un [::path]))
(s/fdef require-path :args (s/cat :req ::row) :ret string?)
(defn require-path [{:keys [path] :as request}]
  (if-let [present path] present (throw (IllegalArgumentException.)))
  (str (subs path 1) (subs (:path request) 1)))
(s/fdef require-some :args (s/cat :value ::maybe) :ret string?)
(defn require-some [value]
  (if-some [present value] present (throw (IllegalArgumentException.)))
  (subs value 1))
(s/fdef empty-required :args (s/cat :value (s/nilable (s/or :boolean boolean? :text string?))) :ret nil?)
(defn empty-required [value]
  (when-some [value value] (throw (IllegalArgumentException.)))
  value)
(s/fdef still-optional :args (s/cat :value ::maybe :other ::maybe) :ret string?)
(defn still-optional [value other]
  (if-some [value other] value (throw (IllegalArgumentException.)))
  (subs value 1))
(s/fdef still-false :args (s/cat :value (s/nilable boolean?)) :ret nil?)
(defn still-false [value]
  (when-let [value value] (throw (IllegalArgumentException.)))
  value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/require-path {:path \"abc\"})
(a/require-some \"abc\")
(a/require-some 1)
(a/empty-required nil)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 20 "TSP2531"] ["api.clj" 24 "TSP2322"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (re-find #"false" (get-in result [:diagnostics 1 :message]))))
  (let [require-some (fn [value] (if-some [present value] present (throw (IllegalArgumentException.))))
        require-falsy (fn [value] (when-let [value value] (throw (IllegalArgumentException.))) value)]
    (is (false? (require-some false)))
    (is (false? (require-falsy false)))
    (is (thrown? IllegalArgumentException (require-some nil)))))

(deftest aborting-recur-operands-do-not-widen-loop-locals
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef choose :args (s/cat :stop? boolean?) :ret string?)
(defn choose [stop?]
  (loop [label \"ready\" n 0]
    (if stop?
      (recur 42 (throw (Exception. \"recur stopped\")))
      label)))
(s/fdef normal :args (s/cat :input (s/tuple int? string?)) :ret string?)
(defn normal [[n label]]
  (loop [n n label label]
    (if (pos? n) (recur (quot n 2) label) label)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/choose false) 0)
(subs (a/normal [4 \"ready\"]) 0)
(a/choose \"bad\")")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "string?" (main/type-at result "api.clj" 4 3)))))

(deftest dead-recur-does-not-widen-live-loop-locals
  (let [result (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(s/fdef run :args (s/cat :stop? boolean?) :ret string?)
(defn run [stop?]
  (loop [x \"text\"]
    (if stop?
      (do (throw (Exception.)) (recur 42))
      x)))")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))))

(deftest with-open-checks-implicit-close-at-the-initializer
  (let [result (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(s/fdef consume :args (s/cat :r (partial instance? java.io.Reader)) :ret int?)
(defn consume [r] 0)
(with-open [] :empty)
(clojure.core/with-open [reader (java.io.StringReader. \"\")]
  (consume reader))
(with-open [r (javax.naming.InitialContext.)] :legacy)
(with-open [r (Object.)] :missing-method)
(with-open [r nil] :absent-resource)
(with-open [r []] :collection)
(s/fdef maybe-open :args (s/cat :r (s/nilable (partial instance? java.io.Reader))) :ret string?)
(defn maybe-open [r] (with-open [^java.io.Reader x r] \"ok\"))
(with-open [r] :bad-bindings)
(with-open [[r] (Object.)] :bad-binding-name)
(with-open [r (throw (Exception.)) ignored (Object.)] :unreachable)
(s/fdef choose :args (s/cat :r (s/or :reader (partial instance? java.io.Reader)
                                  :legacy (partial instance? javax.naming.Context))) :ret string?)
(defn choose [r] (with-open [x r] \"ok\"))")]
    (is (= [[8 15 "TSP2339" :error] [9 15 "TSP2531" :error] [10 15 "TSP2339" :error]
            [12 52 "TSP2531" :error] [13 12 "TSP2345" :error] [14 12 "TSP2345" :error]]
           (issues result))
        (pr-str (:diagnostics result)))
    (is (= [":empty" "int?" ":legacy" "t/never"]
           (mapv #(main/type-at result "flow.clj" % 1) [4 5 7 15])))))

(deftest with-open-requires-a-zero-argument-close-method
  (let [thread (Thread/currentThread)
        prior (.getContextClassLoader thread)]
    (try
      (.setContextClassLoader thread (.getClassLoader CloseWithArgument))
      (let [result (checked "(ns flow (:import [typespec.control_flow_test CloseWithArgument]))
(defn- use-resource [^CloseWithArgument r]
  (with-open [x r] :done))")]
        (is (= [[3 17 "TSP2554" :error]] (issues result)) (pr-str (:diagnostics result))))
      (finally
        (.setContextClassLoader thread prior)))))

(deftest with-open-reports-opaque-and-platform-resources-in-strict-modes
  (let [source "(ns flow)
(defn- with-resource [r] (with-open [x r] :done))
(defn- with-reader [^java.io.Reader r] (with-open [x r] :done))"]
    (is (empty? (issues (checked source))))
    (is (= [[2 40 "TSP210-01" :error]] (issues (checked source {:strict true}))))
    (is (= [[3 54 "TSP2531" :error]] (issues (checked source {:strict-nil true}))))))

(deftest jvm-control-flow-on-clojure-1-12-4
  (is (thrown? NullPointerException (throw nil)))
  (is (thrown? ClassCastException (throw "bad")))
  (is (= :value (try :value (finally :cleanup))))
  (is (thrown-with-msg? IllegalStateException #"cleanup"
                        (try :value (finally (throw (IllegalStateException. "cleanup"))))))
  (is (nil? (binding [*assert* false] (eval '(assert false (subs 42 0))))))
  (is (thrown? ClassCastException
               (binding [*assert* true] (eval '(assert false (subs 42 0)))))))


(deftest growing-fixed-integer-loop-slots-preserve-types
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)

(defn indented? {:t/sig '[string? :-> any?]} [^String line]
  (loop [idx (long 0), col (long 0)]
    (if (>= idx (.length line))
      false
      (let [c (.charAt line idx)]
        (cond
          (= c \\space) (recur (inc idx) (inc col))
          (= c \\tab) (recur (inc idx) (long (+ col (- 4 (mod col 4)))))
          :else (>= col 4))))))

(defn uses-count {:t/sig '[string? :-> any?]} [^String line]
  (loop [idx (long 0)]
    (if (>= idx (.length line))
      (subs :bad idx)
      (recur (inc idx)))))

(defn changes-value {:t/sig '[string? boolean? :-> any?]} [^String line use-bad?]
  (loop [idx (long 0), label \"value\"]
    (if (>= idx (.length line))
      (subs label idx)
      (recur (inc idx) (if use-bad? :bad label)))))

(defn retains-label {:t/sig '[string? :-> any?]} [^String line]
  (loop [idx (long 0), label \"value\"]
    (if (>= idx (.length line))
      (subs label idx)
      (recur (inc idx) label))))

(defn may-be-bigint []
  (loop [value (identity (long 9223372036854775804))]
    (if (> value 9223372036854775810N)
      (bit-and value 1)
      (recur (inc' value)))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[16 "TSP2345"] [22 "TSP2345"] [34 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (re-find #"BigInt" (:message (last issues))))))))


(deftest loop-budget-preserves-rechecked-locals
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)

(defn safe-locals [finish?]
  (loop [tree {:value 0} label \"ready\"]
    (if finish?
      (subs label 0)
      (recur {:prev tree :value 1} label))))

(defn wrong-locals [finish?]
  (loop [tree {:value 0} label :ready]
    (if finish?
      (subs label 0)
      (recur {:prev tree :value 1} label))))

(defn delayed-change [finish?]
  (loop [tree {:value 0} label \"ready\"]
    (if finish?
      (subs label 0)
      (recur {:prev tree :value 1}
             (if (some? (get-in tree [:prev :prev :prev :prev :prev :prev :prev :prev :prev :prev]))
               :wrong
               label)))))


(defn keeps-origin [finish? arg]
  (loop [tree {:value 0} label arg]
    (if finish?
      [(subs label 0) (inc (:value tree))]
      (recur {:prev tree :value 1} label))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[12 "TSP2345" nil]
                [18 "TSP210-01" :loop-analysis-budget]
                [28 "TSP210-01" :untyped-parameter]
                [28 "TSP210-01" :loop-analysis-budget]]
               (mapv (juxt (comp :row :pos) :code (comp :reason :unknown-origin)) issues))
            (pr-str issues))))))

(deftest core-predicates-return-booleans-through-aliases-and-apply
  (let [predicates '[any? associative? bytes? char? chunked-seq? coll? decimal? double? float?
                     fn? ifn? indexed? inst? integer? list? map-entry? nat-int? neg-int? pos-int?
                     ratio? rational? reader-conditional? record? seq? seqable? sequential? set?
                     sorted? special-symbol? tagged-literal? uri? uuid? NaN? infinite?]
        calls (for [pred predicates
                    :let [arg (when (#{'NaN? 'infinite?} pred) 1.0)]
                    call [(list pred arg) (list 'let ['p pred] (list 'p arg)) (list 'apply pred [arg])]]
                call)
        source (fn [consumer]
                 (str "(ns predicates)\n(defn accept {:t/sig '[boolean? :-> boolean?]} [x] x)\n"
                      (apply str (map #(str (pr-str (list consumer %)) "\n") calls))))]
    (doseq [opts [{} {:strict-nil true}]]
      (is (empty? (:diagnostics (checked (source 'accept) opts))))
      (let [ds (:diagnostics (checked (source 'inc) opts))]
        (is (= (range 3 (+ 3 (count calls))) (map (comp :row :pos) ds)))
        (is (every? #(= "TSP2345" (:code %)) ds))))
    (is (= ["TSP2554" "TSP2554" "TSP2345" "TSP2345"]
           (mapv :code (:diagnostics (checked "(set?) (seq? 1 2) (NaN? :bad) (infinite? :bad)
(let [set? inc] (inc (set? 1)))")))))))

(deftest core-wrappers-establish-their-own-recur-boundaries
  (doseq [head ["with-open [r (java.io.StringReader. \"\")]" "binding []"
                "binding [*print-length* 5]" "with-local-vars [x 1]"
                "locking (Object.)" "with-in-str \"\"" "time" "with-out-str"]]
    (let [r (checked (str "(ns flow)\n(defn ok [x] (" head " (loop [i x] (recur i))))"
                          "\n(defn bad [x] (" head " (recur x)))"))]
      (is (= [[3 "TSP420-02"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) head)))
  (doseq [head ["with-bindings {}" "with-redefs [inc dec]" "lazy-seq" "lazy-cat" "delay" "future"]]
    (let [r (checked (str "(ns flow)\n(defn ok [x] (try (" head " (recur)) (finally nil)))"
                          "\n(defn bad [x] (" head " (recur x)))"))]
      (is (= [[3 "TSP2554"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) head)))
  (is (= [[3 29 "TSP2554" :error]]
         (issues (checked "(ns flow)
(defn ok [x] (with-open [] (recur x)))
(defn bad [x] (with-open [] (recur)))")))))

(deftest recur-needs-the-last-expression-of-a-tail-branch
  (doseq [[ok bad] [["(do 1 (recur a))" "(do (recur a) 1)"]
                    ["(let [n a] (recur n))" "(let [n (recur a)] n)"]
                    ["(loop [n a] (recur n))" "(loop [n (recur a)] n)"]
                    ["(if a (recur a) nil)" "(if (recur a) a nil)"]
                    ["(when a (recur a))" "(when a (recur a) 1)"]
                    ["(if-let [x a] (recur x) nil)" "(if-let [x (recur a)] x nil)"]
                    ["(when-some [x a] (recur x))" "(when-some [x (recur a)] x)"]
                    ["(cond a (recur a))" "(cond (recur a) a)"]
                    ["(and a (recur a))" "(and (recur a) a)"]
                    ["(or a (recur a))" "(or (recur a) a)"]
                    ["(recur (fn [x] (recur x)))" "(recur (recur a))"]]]
    (let [r (checked (str "(ns flow)\n(defn ok [a] " ok ")\n(defn bad [a] " bad ")"))]
      (is (= [[3 "TSP420-02" "recur is not in tail position"]]
             (mapv (juxt (comp :row :pos) :code :message) (:diagnostics r))) (str ok " / " bad))))
  (is (empty? (:diagnostics
               (checked "(ns flow)
(defn step [a]
  (when-not a (throw (Exception.)))
  (do (if a 1 2) (recur a)))")))))

(deftest stream-wrappers-cannot-return-after-a-certain-resource-failure
  (let [result (checked "(ns flow)
(inc (with-open [r nil] \"bad\"))
(inc (with-open [r (java.io.StringReader. \"\")] \"bad\"))
(with-open [r nil s nil] (inc \"bad\"))
(inc (with-in-str nil \"bad\"))
(inc (with-in-str 42 \"bad\"))
(inc (with-in-str \"\" \"bad\"))
(inc (with-open [r (if (pos? (rand)) nil (java.io.StringReader. \"\"))] \"bad\"))
(inc (with-in-str (if (pos? (rand)) nil \"\") \"bad\"))")]
    (is (= [[2 20 "TSP2531" :error] [3 6 "TSP2345" :error]
            [4 15 "TSP2531" :error] [4 21 "TSP2531" :error] [4 31 "TSP2345" :error]
            [5 19 "TSP2345" :error] [6 19 "TSP2345" :error] [7 6 "TSP2345" :error]
            [8 6 "TSP2345" :error] [8 20 "TSP2531" :error]
            [9 6 "TSP2345" :error] [9 19 "TSP2531" :error]]
           (issues result)))
    (is (= ["t/never" "t/never" "t/never"] (mapv #(main/type-at result "flow.clj" % 6) [2 5 6]))))
  (let [reached (atom [])]
    (is (thrown? NullPointerException (with-open [r nil] (swap! reached conj :close))))
    (is (thrown? NullPointerException (with-in-str nil (swap! reached conj :open))))
    (is (= [:close] @reached))))

(deftest lazy-cat-realizes-only-the-needed-prefix
  (let [result (checked "(ns flow)
(defn prepared [] (lazy-cat [1] (do (println :later) [2])))
(defn discard {:t/pure true} [] (let [xs (prepared)] 1))
(defn early {:t/pure true} [] (first (prepared)))
(defn later {:t/pure true} [] (second (prepared)))
(defn all [] (count (prepared)))
(defn skipped-empty [] (first (lazy-cat (do (println :first) []) [1])))
(defn eager [] (first (concat [1] (do (println :now) [2]))))
(defn kept [] (first (lazy-cat [(delay (println :kept))] [1])))
(defn dropped [] (second (lazy-cat [(delay (println :kept))] [1])))
(defn initial [] (empty? (lazy-cat [1] (do (println :later) [2]))))")
        summary #(select-keys (effect-summary result %) [:effects :latent-effects])]
    (is (= [[5 "TSP450-02" #{:io}]]
           (mapv (juxt (comp :row :pos) :code :reasons) (effect-diagnostics result))))
    (is (= {:effects [] :latent-effects []}
           (summary "discard") (summary "early") (summary "dropped") (summary "initial")))
    (is (= {:effects [:io] :latent-effects []}
           (summary "later") (summary "all") (summary "skipped-empty") (summary "eager")))
    (is (= {:effects [] :latent-effects [:io]} (summary "prepared") (summary "kept"))))
  (let [calls (atom [])
        xs (lazy-cat [1] (do (swap! calls conj :later) [2]))]
    (is (= 1 (first xs)))
    (is (empty? @calls))
    (is (= 2 (second xs)))
    (is (= [:later] @calls))))

(deftest effects-use-the-remaining-positions-after-rest-and-next
  (doseq [op ["rest" "next"]]
    (let [r (checked (str "(ns flow)\n"
                          "(defn empty-tail [] (first (lazy-cat (" op " [1]) (do (println :used) [2]))))\n"
                          "(defn nonempty-tail [] (first (lazy-cat (" op " [1 2]) (do (println :unused) [3]))))\n"
                          "(defn kept [] (first (" op " [1 (delay (println :later))])))")
                     {:effects true})
          summary #(select-keys (effect-summary r %) [:effects :latent-effects])]
      (is (= {:effects [:io] :latent-effects []} (summary "empty-tail")) op)
      (is (= {:effects [] :latent-effects []} (summary "nonempty-tail")) op)
      (is (= {:effects [] :latent-effects [:io]} (summary "kept")) op))))

(deftest lazy-cat-realization-uses-argument-lengths-at-call-sites
  (let [r (checked "(ns flow)
(defn prefix [xs] (lazy-cat xs (do (println :later) [2])))
(defn short [] (first (prefix [1])))
(defn empty-prefix [] (first (prefix [])))
(defn nil-prefix [] (first (prefix nil)))
(defn earlier-index [] (nth (prefix [1]) 0))
(defn later-index [] (nth (prefix [1]) 1))" {:effects true})
        effects #(:effects (effect-summary r %))]
    (is (= [] (effects "short") (effects "earlier-index")))
    (is (= [:io] (effects "empty-prefix") (effects "nil-prefix") (effects "later-index")))))

(deftest transactions-and-io-check-only-executable-forms
  (let [r (checked "(ns flow)
(dosync)
(sync (inc :ignored) :ok)
(io! \"message\")
(io! \"message\" 3)
(dosync (io! (inc :unreachable)))
((dosync (fn [] (io! 1))))
(dosync (inc :bad))
(sync nil (inc :bad))
(io! \"message\" (inc :bad))
(sync)
(loop [i 0] (dosync (recur i)))
(loop [i 0] (io! (recur i)))")]
    (is (= ["nil?" ":ok" "nil?" "3" "t/never" "1"]
           (mapv #(main/type-at r "flow.clj" % 1) (range 2 8))))
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"] [12 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= :ok (sync (inc :ignored) :ok)))
  (is (nil? (io! "message")))
  (is (thrown? IllegalStateException (dosync (io! (inc :unreachable)))))
  (is (= 1 ((dosync (fn [] (io! 1)))))))

(deftest with-precision-checks-options-and-preserves-the-last-type
  (let [r (checked "(ns flow)
(with-precision 4)
(with-precision 4 :rounding UP 1 :ok)
(with-precision \"precision=3 roundingMode=UP\" :value)
(with-precision 3 :rounding java.math.RoundingMode/HALF_UP 2)
(with-precision :bad 1)
(with-precision 4 :rounding BAD 1)
(with-precision 4 :rounding)
(with-precision)
(with-precision 4 :rounding HALF_UP (inc :bad))
(loop [i 0] (with-precision 2 (recur i)))")]
    (is (= ["nil?" ":ok" ":value" "2"]
           (mapv #(main/type-at r "flow.clj" % 1) (range 2 6))))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"] [9 "TSP2554"]
            [10 "TSP2345"] [11 "TSP420-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))))

(deftest transaction-and-precision-effects-follow-evaluation-order
  (let [r (checked "(ns flow)
(defn tx [] (sync (println 1) 2))
(defn fail [] (dosync (io! (println :bad))))
(defn ok [] (io! \"msg\" (println :ok)))
(defn precise [] (with-precision 2 :rounding UP (println 3)))" {:effects true})]
    (is (empty? (:diagnostics r)))
    (is (= [:read-state] (:effects (effect-summary r "tx")) (:effects (effect-summary r "fail"))))
    (is (:may-throw (effect-summary r "fail")))
    (is (= [:io] (:effects (effect-summary r "ok"))))
    (is (= [:io :write-state] (:effects (effect-summary r "precise"))))))

(deftest atom-creation-executes-only-the-effective-validator
  (let [r (checked "(ns flow)
(defn io {:t/pure true} [] (atom 1 :validator (fn [x] (println x) true)))
(defn off {:t/pure true} [] (atom 1 :validator (fn [x] (println x) true) :validator false))
(defn via {:t/pure true} [] (apply atom [1 :validator (fn [x] (println x) true)]))")]
    (is (= [[2 #{:io :allocate-state}] [3 #{:allocate-state}] [4 #{:io :allocate-state}]]
           (mapv (juxt (comp :row :pos) :reasons) (effect-diagnostics r))))))

(deftest validator-access-effects-include-validation
  (let [r (checked "(ns flow)
(defn read-v {:t/pure true} [a] (get-validator a))
(defn clear-v {:t/pure true} [a] (set-validator! a nil))
(defn update-v {:t/pure true} [a] (apply set-validator! [a (fn [x] (println x) true)]))")]
    (is (= [[2 #{:read-state}] [3 #{:write-state}] [4 #{:io :write-state}]]
           (mapv (juxt (comp :row :pos) :reasons) (effect-diagnostics r))))))

(deftest primitive-array-stores-report-writes
  (let [r (checked "(ns flow)
(defn set-b {:t/pure true} [a] (aset-boolean a 0 true))
(defn set-f {:t/pure true} [a] (apply aset-float [a 0 1]))")]
    (is (= [[2 #{:write-state}] [3 #{:write-state}]]
           (mapv (juxt (comp :row :pos) :reasons) (effect-diagnostics r))))))

(deftest random-sampling-draws-on-realization
  (let [r (checked "(ns flow)
(defn draw {:t/pure true} [] (apply rand-nth [[1 2]]))
(defn ignored {:t/pure true} [] (random-sample 0.5 [1]) :done)
(defn empty-input {:t/pure true} [] (first (random-sample 0.5 [])))
(defn read-one {:t/pure true} [] (first (apply random-sample [0.5 [1]])))
(defn return-sample {:t/pure true} [] (random-sample 0.5 [1]))
(defn force-input {:t/pure true} [] (rand-nth (map println [1])))")]
    (is (= [[2 #{:nondeterministic}] [5 #{:nondeterministic}]
            [6 #{:nondeterministic}] [7 #{:io :nondeterministic}]]
           (mapv (juxt (comp :row :pos) :reasons) (effect-diagnostics r))))))

(deftest transient-effects-distinguish-allocation-from-updates
  (let [r (checked "(ns flow)
(defn start {:t/pure true} [] (transient []))
(defn empty-builder {:t/pure true} [] (conj!))
(defn same {:t/pure true} [] (disj! (conj! :ok)))
(defn drop-last! {:t/pure true} [v] (apply pop! [v]))
(defn finish {:t/pure true} [] (persistent! (dissoc! (transient {}) :a)))")]
    (is (= [[2 #{:allocate-state}] [3 #{:allocate-state}] [5 #{:write-state}]
            [6 #{:allocate-state :write-state}]]
           (mapv (juxt (comp :row :pos) :reasons) (effect-diagnostics r))))))

(deftest unchecked-numeric-operations-preserve-argument-effects
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(defn calc {:t/pure true :t/sig '[(s/int-in 1 10) :-> (s/int-in 2 20)]} [x] (unchecked-multiply-int x 2))
(defn convert {:t/pure true :t/sig '[java.lang.Character :-> int?]} [x] (unchecked-int x))
(defn code {:t/pure true} [] (unchecked-int (unchecked-char 65)))
(defn noisy {:t/pure true} [] (unchecked-int (do (println 3) 5)))")]
    (is (= [[5 "TSP450-02"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))))

(deftest numeric-predicates-prune-impossible-branches
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(if (zero? (- 2 2)) 1 (inc :bad))
(if (pos? (- 2 2)) (inc :bad) 1)
(if (neg? (- 1 2)) 1 (inc :bad))
(if (ratio? (/ 1 2)) 1 (inc :bad))
(if (integer? 1) 1 (inc :bad))
(apply pos? [2])
(let [p zero?] (p 0))
((comp zero? -) 2 2)
((comp integer? /) 4 2)
((comp even? +) 1 3)
(neg-int? -1)
(pos-int? 1N)
(nat-int? 0)
(double? (float 1.5))
(float? (double 1.5))"
                   {:strict-nil true})]
    (is (= []
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["1" "1" "1" "1" "1" "true" "true" "true" "true" "true" "true" "false" "true" "false" "true"]
           (mapv #(main/type-at r "flow.clj" % 1) (range 2 17))))))

(deftest numeric-aliases-narrow-both-branches
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(defn f {:t/sig '[(t/or string? int?) :-> int?]} [x] (let [p number?] (if (p x) (inc x) (count x))))
(defn g {:t/sig '[(t/or string? integer?) :-> integer?]} [x] (let [p integer?] (if (p x) (inc x) (count x))))
(defn h {:t/sig '[(t/or string? double?) :-> number?]} [x] (let [p float?] (if (p x) (inc x) (count x))))
(defn r {:t/sig '[(t/or string? ratio?) :-> number?]} [x] (let [p ratio?] (if (p x) (numerator x) (count x))))
(defn z {:t/sig '[(s/int-in -2 3) :-> any?]} [x] (if (zero? (inc x)) (inc :bad) (dec x)))
(defn ok {:t/sig '[(s/int-in 1 4) :-> int?]} [x] (if (pos? x) (inc x) (inc :bad)))
(defn possible {:t/sig '[float? :-> any?]} [x] (if (double? x) :yes (inc :bad)))"
                   {:strict-nil true})]
    (is (= [[6 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest rebound-predicates-preserve-reachable-branches
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(with-redefs-fn {#'int? (constantly false) #'number? (constantly false)} (fn [] nil))
(if (int? 1) :x (inc :bad))
(let [p number?] (if (p 1) :x (inc :bad)))"
                   {:strict-nil true})]
    (is (= [[3 "TSP2345"] [4 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest floating-contracts-and-predicate-compositions
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(defn expect-double {:t/sig '[double? :-> double?]} [x] x)
(defn expect-floating {:t/sig '[float? :-> float?]} [x] x)
(expect-double (float 1))
(expect-floating (float 1))
(expect-double (double 1))
(expect-floating (double 1))
(expect-floating 1)
(expect-floating (apply float [1]))
(float? (expect-floating 2.0))
(double? (expect-floating 2.0))
(double? (expect-double 2.0))
(quot 1 (float 0))
(apply / [1 (double 0)])
(/ 1 (double 0))
(comp first number?)
((comp first number?) 1)
((comp inc number?) 1)"
                   {:strict-nil true})]
    (is (= [[4 "TSP2345"] [8 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"] [16 "TSP2345"] [17 "TSP2345"] [18 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "boolean?" "true" "t/never" "t/never" "double?"]
           (mapv #(main/type-at r "flow.clj" % 1) (range 10 16))))))

(deftest floating-point-joins-preserve-uncertainty
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(let [f (rand)] (zero? (if (pos? f) (double 0) (double 1))))
(let [f (rand)] (double? (if (pos? f) (aget (float-array 1) 0) (double 1))))
(defn d {:t/sig '[double? :-> double?]} [x] x)
(d (aget (float-array 2) 0))
(defn boxed {:t/sig '[java.lang.Float :-> boolean?]} [x] (double? x))
(boxed (float 1))
(boxed (double 1))
(float? (aget (float-array 1) 0))
(let [f (rand)] (pos? (if (pos? f) (float -1) (float 1))))
(neg? (float -1.5))
(zero? (double 0))
(pos? (inc 1.5))
(pos? ##NaN)"
                   {:strict-nil true})]
    (is (= [[5 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "boolean?" "true" "true" "true" "false"]
           (mapv #(main/type-at r "flow.clj" % 1) (range 9 15))))))

(deftest exact-numeric-contracts-have-disjoint-representations
  (let [r (checked "(ns flow)
(defn i {:t/sig '[integer? :-> integer?]} [x]
  (if (or (ratio? x) (decimal? x)) (inc :bad) x))
(defn d {:t/sig '[decimal? :-> decimal?]} [x]
  (if (or (integer? x) (ratio? x)) (inc :bad) x))
(defn q {:t/sig '[ratio? :-> ratio?]} [x]
  (if (or (integer? x) (decimal? x)) (inc :bad) x))
(defn mixed {:t/sig '[rational? :-> any?]} [x]
  (if (integer? x) (inc :yes) (inc :no)))"
                   {:strict-nil true})]
    (is (= [[9 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest truth-and-scalar-predicates-through-composition
  (let [r (checked "(ns flow)
(not true)
(not nil)
(boolean :hi)
(let [n not] (n false))
(apply boolean [nil])
((comp not number?) 1)
((comp boolean zero?) 0)
((comp not not) nil)
(let [p (comp not zero?)] (if (p 0) (inc :bad) 2))
(let [p (comp not number?)] (if (p :example) 2 (inc :bad)))
(if ((comp not string?) 1) 1 (inc :bad))
((partial keyword? :k))
(apply symbol? ['s])
(let [p boolean?] (p false))"
                   {:strict-nil true})]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["false" "true" "true" "true" "false" "false" "true" "false"
            "2" "2" "1" "true" "true" "true"]
           (mapv #(main/type-at r "flow.clj" % 1) (range 2 16))))))

(deftest truth-predicates-keep-false-in-non-nil-contracts
  (let [r (checked "(ns flow (:require [clojure.spec.alpha :as s]))
(defn s {:t/sig '[(t/or string? int?) :-> int?]} [x] (let [p string?] (if (p x) (count x) (inc x))))
(defn f {:t/sig '[(s/nilable int?) :-> int?]} [x] (let [p not] (if (p x) 0 (inc x))))
(defn b {:t/sig '[boolean? :-> any?]} [x] (if (not x) (inc :yes) (inc :no)))
(defn any {:t/sig '[some? :-> any?]} [x] (if (boolean x) (inc :yes) (inc :no)))
(if (boolean (float 1)) 1 (inc :bad))
(if (string? (float 1)) (inc :bad) 1)"
                   {:strict-nil true})]
    (is (= [[4 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest predicate-composition-tracks-boolean-conversions-and-negation
  (let [r (checked "(ns flow)
(defn a {:t/sig '[(t/or string? int?) :-> int?]} [x] (let [p (comp not string?)] (if (p x) (inc x) (count x))))
(defn b {:t/sig '[(t/or string? int?) :-> int?]} [x] (let [p (comp boolean string?)] (if (p x) (count x) (inc x))))
(defn c {:t/sig '[(t/or string? int?) :-> int?]} [x] (let [p (comp not number?)] (if (p x) (count x) (inc x))))
(defn d {:t/sig '[(t/or string? int?) :-> int?]} [x] (let [p (complement number?)] (if (p x) (count x) (inc x))))
(def p (comp not string?))
(defn s {:t/sig '[(t/or string? int?) :-> int?]} [x] (if (p x) (inc x) (count x)))
(defn n {:t/sig '[(t/or string? int?) :-> int?]} [x] (if ((comp not string?) x) (inc x) (count x)))
(defn k {:t/sig '[(t/or string? int?) :-> int?]} [x] (if ((comp not boolean not string?) x) (count x) (inc x)))"
                   {:strict-nil true})]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest composition-cannot-reuse-an-inverted-or-discarded-predicate
  (let [r (checked "(ns flow)
(defn g {:t/sig '[(t/or string? int?) :-> any?]} [x] (let [p (comp not (complement string?))] (if (p x) (inc x) 0)))
(defn h {:t/sig '[(t/or string? int?) :-> any?]} [x] (let [p (comp not (every-pred string?))] (if (p x) (count x) 0)))
(defn k {:t/sig '[(t/or string? int?) :-> any?]} [x] (let [p (comp (constantly true) (complement string?))] (if (p x) (inc x) 0)))"
                   {:strict-nil true})]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest nonfinite-predicates-use-double-conversion-and-keep-uncertain-branches
  (let [r (checked "(ns flow)
(NaN? ##NaN)
(infinite? ##-Inf)
(apply NaN? [(float ##NaN)])
((partial infinite? (unchecked-float 1e40)))
(let [p infinite?] (p 1E400M))
((comp not infinite?) 42)
(if (NaN? (inc ##NaN)) 1 (inc :bad))
(if (infinite? 1/2) (inc :bad) 2)
(let [x (if (pos? (rand)) (double ##Inf) (double 2))] (infinite? x))
(let [x (if (pos? (rand)) (float ##NaN) (float 2))] (NaN? x))
(defn finite {:t/sig '[int? :-> any?]} [x] (if (infinite? x) (inc :bad) x))
(defn possible {:t/sig '[double? :-> any?]} [x] (if (NaN? x) (inc :bad) x))
(NaN? :bad)
(infinite? nil)"
                   {:strict-nil true})]
    (is (= [[13 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "true" "true" "true" "true" "true" "1" "2" "boolean?" "boolean?"]
           (mapv #(main/type-at r "flow.clj" % 1) (range 2 12))))
    (is (infinite? 1E400M))
    (is (infinite? (unchecked-float 1e40)))))

(deftest strict-tests-refine-both-branches
  (let [result (checked "(ns flow (:require [clojure.string :as str]))
(defn timeout [^String s]
  (let [n (parse-long s)]
    (if (zero? n) (inc n) (min 10 n))
    (when (pos? n) (inc n))
    (when-not (neg? n) (dec n))
    (if (int? n) n (inc n))))
(defn external [k]
  (let [s (namespace k)]
    (and (not (str/starts-with? s \"app\")) (symbol s))
    (if (str/ends-with? s \"x\") (subs s 1) (subs s 0))
    (when (str/includes? s \"x\") (subs s (str/index-of s \"x\")))
    (if (str/index-of s \"x\") (subs s 0) (subs s 1))))
(defn shadowed [^String text]
  (let [n (parse-long text) zero? (constantly false)]
    (if (zero? n) 1 (inc n))))
(defn caught [^String text]
  (let [n (parse-long text)]
    (if (try (zero? n) (catch Exception _ false)) 1 (inc n))))
(defn bounded [^String text k]
  (let [needle (namespace k) start (parse-long text)]
    (if (str/last-index-of text needle start) (inc start) (subs needle 0))
    (when (str/blank? needle) (subs needle 1))))")
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [4 5 6 7 10 11 12 13 16 19 19 22 22 23] (mapv (comp :row :pos) errors)) (pr-str errors))
    (is (every? #(= "TSP2531" (:code %)) errors) (pr-str errors))))

(deftest excluded-case-labels-restrict-returned-functions
  (let [result (checked "(ns flow)
(defn unary [x] x)
(defn binary [x y] [x y])
(defn pick [op] (case op \"one\" unary \"two\" binary))
(defn fallback [op] (case op \"one\" unary \"two\" binary binary))
(defn choose [op] (case op :two binary unary))
(defn guarded [op] (if (= op \"two\") nil ((pick op) 1)))
(defn reversed [op] (when (not= :two op) ((choose op) 1)))
(defn different [op other] (when-not (= op \"two\") ((pick other) 1)))
(defn rebound [op other] (when-not (= op \"two\") (let [op other] ((pick op) 1))))
(defn default-call [op] (when-not (= op \"two\") ((fallback op) 1)))
(defn wrong [op] (when-not (= op \"two\") ((pick op) 1 2)))
(defn after [op] (when-not (= op \"two\") nil) ((pick op) 1))")
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [9 10 11 12 13] (mapv (comp :row :pos) errors)) (pr-str errors))
    (is (every? #(= "TSP2554" (:code %)) errors) (pr-str errors))))

(deftest sequence-tests-only-return-on-seqable-alternatives
  (let [result (checked "(ns flow)
(defn data [flag] (if flag [1] true))
(defn by-empty [flag] (let [v (data flag)] (if (empty? v) 0 (count v))))
(defn by-seq [flag] (let [v (data flag)] (if (seq v) (count v) 0)))
(defn by-not-empty [flag] (let [v (data flag)] (when (not-empty v) (count v))))
(defn caught [flag] (let [v (data flag)]
  (try (empty? v) (catch Exception _ nil))
  (count v)))")
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [3 4 5 7 8] (mapv (comp :row :pos) errors)) (pr-str errors))
    (is (thrown? IllegalArgumentException (empty? true)))))

(deftest nullable-java-result-through-conditional-bindings
  (let [result (checked "(ns flow (:require [clojure.string :as str]) (:import java.sql.SQLException))
(defn state [^SQLException e]
  (loop [ex e]
    (if-let [s (.getSQLState ex)]
      s
      (when-let [next-ex (.getNextException ex)]
        (recur next-ex)))))
(defn unsafe [e] (str/starts-with? (state e) \"23\"))
(defn guarded [e] (when-let [s (state e)] (str/starts-with? s \"23\")))")
        nullable (filter #(= "TSP2531" (:code %)) (:diagnostics result))]
    (is (= [8] (mapv (comp :row :pos) nullable)) (pr-str (:diagnostics result)))))

(deftest bare-predicate-assertions-do-not-check-the-message
  (let [source "(ns flow (:require [clojure.test :as t]))
(defn check-value [x]
  (assert boolean? x)
  (clojure.core/assert clojure.core/string? x)
  (assert (boolean? x) \"must be boolean\")
  (let [boolean? x] (assert boolean? \"required\"))
  (let [assert (fn [a b] a)] (assert string? x))
  (assert some?)
  (t/is int? x)
  (t/is (int? x) \"must be integer\")
  (t/is false \"ordinary test failure\")
  (with-redefs [map? false] (assert map? x)))
(defn misplaced [x] {:pre [string? x] :post [int?]} x)
(defn shadow [string?] {:pre [string?]} string?)
(defn good [x] {:pre [(string? x)] :post [(string? %)]} x)"
        flagged (fn [opts] (filterv #(= "TSP8002" (:code %)) (:diagnostics (checked source opts))))
        issues (flagged {})]
    (is (= [3 4 8 9 13 13] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [9] (mapv (comp :row :pos) (flagged {:assert-mode :disabled}))))
    (is (= :test (:source-kind (nth issues 3 nil))))
    (is (= 11 (get-in issues [0 :pos :col])))
    (is (re-find #"message" (or (:message (first issues)) "")))
    (is (= [] (flagged {:levels {'TSP8002 :off}}))))
  (is (nil? (assert boolean? nil)))
  (is (thrown? AssertionError (assert (boolean? nil)))))

(deftest bare-predicate-edit-preserves-comments-and-requires-review
  (let [source "(ns flow)\n(defn validate [x] (assert boolean? ; check flag\n  x))"
        issue (first (:diagnostics (checked source)))
        fix (first (:fixes issue))]
    (is (= "review" (:risk fix)))
    (is (nil? (edits/safe-fix issue)))
    (when fix
      (let [fixed (edits/apply-edits source (:edits fix))]
        (is (= "(ns flow)\n(defn validate [x] (assert (boolean? ; check flag\n  x)))" fixed))
        (is (empty? (:diagnostics (checked fixed))))))
    (is (nil? (:fixes (first (:diagnostics (checked "(ns flow) (assert string? \"message\")"))))))))

(deftest conditional-forms-reject-malformed-argument-lists
  (let [result (checked "(ns flow)
(if true)
(if false :a :b :extra)
(if-not true)
(cond true :ok :else)
(when)
(when-not)
(case)
(if-let [x 1] x :else :extra)
(if-some [x] x)
(when-let [x 1 y 2] x)
(when-some x x)
(if-let [x 1] x)
(if-some [x false] x :else)
(cond)
(when true)
(when-let [x 1])
(case :x :default)
(let [cond identity] (cond 1))
(let [when (fn [] nil)] (when))")
        issues (:diagnostics result)]
    (is (= (vec (range 2 13)) (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= "TSP2554" (:code %)) issues) (pr-str issues))))

(deftest binding-requires-a-dynamic-source-var
  (let [api (parse/parse-string "api.clj" "(ns api)
(def setting 1)
(def ^:dynamic *mode* :normal)
(defn read-mode [] *mode*)
(defn flexible {:dynamic true} [] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(binding [a/setting 2] :bad)
(binding [a/read-mode (fn [] :test)] :bad)
(binding [a/*mode* :test] :ok)
(binding [a/flexible (fn [] :test)] :ok)
(with-redefs [a/setting 3] :ok)
(with-local-vars [setting 42] :ok)
(let [binding (fn [_ x] x)] (binding [a/setting 1] :ok))
(binding [*out* *err*] :ok)")
        issues (filterv #(= "TSP420-06" (:code %)) (:diagnostics (check/check-files [client api] {})))]
    (is (= [2 3] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [2 4] (mapv #(get-in % [:related 0 :pos :row]) issues)))
    (is (every? #(= "api.clj" (get-in % [:related 0 :file])) issues))))

(deftest dynamic-binding-map-targets-and-explicit-dynamic-vars
  (let [result (checked "(ns flow)
(def setting 1)
(def ^:dynamic *flag* false)
(def converted 1)
(.setDynamic #'converted)
(with-bindings {#'setting 2} :bad)
(with-bindings* {(var setting) 2} (fn [] :bad))
(with-bindings {#'*flag* true} :ok)
(binding [converted 2] :ok)
(with-redefs-fn {#'setting 2} (fn [] :ok))
(defn shadow [setting] (binding [setting 3] :bad))")
        issues (filterv #(= "TSP420-06" (:code %)) (:diagnostics result))]
    (is (= [6 7 11] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [2 2 2] (mapv #(get-in % [:related 0 :pos :row]) issues)))))

(deftest local-vars-shadow-outer-bindings-in-initializers-and-body
  (let [result (checked "(ns flow)
(let [x 1]
  (with-local-vars [x 2 y (inc x)]
    (inc x)
    (var-get x)
    (var-set y 4)
    @x)
  (inc x))
(with-local-vars [a 1 b 2] (inc b))
(let [x :outer] (with-local-vars [x 1] (var-get x)))")
        issues (filterv #(= :error (:severity %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (every? #(re-find #"clojure.lang.Var" (:message %)) issues)))
  (is (= [true 2 4] (with-local-vars [x 2] [(var? x) (var-get x) (var-set x 4)]))))

(deftest binding-forms-check-pairs-before-dropping-incomplete-entries
  (let [r (checked "(ns flow)
(let [x 1 y] x)
(loop [x] 1)
(let (x 1) x)
(binding [*print-length*] 1)
(with-local-vars [x] x)
(loop () :ok)
(let [] :ok)
(binding [] :ok)
(loop [] :ok)
(let [binding identity] (binding [1]))
(defn invalid [x] (binding [*print-length* (recur x)] 1))")]
    (is (= [[2 "TSP113-01"] [3 "TSP113-01"] [4 "TSP113-01"]
            [5 "TSP113-01"] [6 "TSP113-01"] [7 "TSP113-01"] [12 "TSP420-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest binding-uses-pinned-dynamic-status-for-standard-vars
  (let [r (checked "(ns flow (:require [clojure.string :as s] [unknown.external :as x]))
(binding [inc dec] 1)
(binding [s/join str] 2)
(with-bindings {#'clojure.core/count identity} 3)
(binding [*out* *err* *print-length* 3] 4)
(binding [x/custom true] 5)
(with-redefs [inc dec] 6)")
        issues (filterv #(= "TSP420-06" (:code %)) (:diagnostics r))]
    (is (= [2 3 4] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(nil? (:related %)) issues))))

(deftest expected-non-dynamic-bindings-stay-local-to-the-tested-call
  (let [r (checked "(ns flow (:require [clojure.test :as t]))
(def value 1)
(t/deftest failures
  (t/is (thrown? IllegalStateException (binding [value 2] :bad)))
  (t/is (thrown? IllegalStateException (with-bindings {#'value 2} :bad)))
  (t/is (thrown? IllegalArgumentException (binding [value 2] :bad)))
  (t/is (thrown? IllegalStateException (fn [] (binding [value 2] :bad))))
  (try (binding [value 2] :bad) (catch IllegalStateException e :ok))
  (try (binding [value 2] :bad) (catch IllegalStateException e (throw e)))
  (binding [value 2] :bad))
(try (binding [value 2] :bad) (catch IllegalStateException e :ok))")
        issues (filterv #(= "TSP420-06" (:code %)) (:diagnostics r))]
    (is (= [6 7 9 10 11] (mapv (comp :row :pos) issues)) (pr-str issues))))

(deftest set-rejects-immutable-locals-and-final-type-fields
  (let [r (checked "(ns flow)
(defn change [x] (set! x 2))
(let [x 1] (set! x 2))
(loop [x 1] (set! x 2))
(def ^:dynamic *flag* false)
(binding [*flag* false] (set! *flag* true))
(deftype Mutable [^:unsynchronized-mutable n ^:volatile-mutable v]
  Object
  (toString [_]
    (set! n 2)
    (set! v 3)
    (let [n 1] (set! n 2))
    (str n v)))
(deftype Fixed [n]
  Object
  (toString [_] (set! n 3) (str n)))")
        issues (filterv #(= :error (:severity %)) (:diagnostics r))]
    (is (= [2 3 4 12 16] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= "TSP2345" (:code %)) issues))
    (is (re-find #"immutable local" (or (:message (first issues)) "")))
    (is (re-find #"final.*field" (or (:message (last issues)) "")))))

(deftest writes-to-non-dynamic-vars
  (let [r (checked "(ns flow (:require [clojure.test :as t]))
(def value 1)
(set! value 2)
(var-set #'value 2)
(let [value 0] (var-set (var value) 2))
(var-set #'clojure.core/inc identity)
(set! *warn-on-reflection* true)
(def ^:dynamic *flag* false)
(binding [*flag* true] (var-set #'*flag* false))
(with-local-vars [v 1] (var-set v 2))
(with-redefs [value 2] value)
(t/deftest expected
  (t/is (thrown? IllegalStateException (set! value 2)))
  (try (var-set #'value 3) (catch IllegalStateException e :ok))
  (t/is (thrown? IllegalArgumentException (var-set #'value 2))))")
        issues (filterv #(= :error (:severity %)) (:diagnostics r))]
    (is (= [3 4 5 6 15] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= "TSP420-06" (:code %)) issues))
    (is (= 2 (get-in issues [0 :related 0 :pos :row])))))

(deftest unary-comparisons-in-assertions
  (let [source "(ns flow (:require [clojure.test :as t]))
(defn checks [x y]
  (assert (= x) y)
  (t/is (clojure.core/not= x))
  (assert (<= x))
  (assert (= x y))
  (let [= (fn [a] a)] (assert (= x)))
  (with-redefs [< (fn [a] a)] (assert (< x)))
  (= x))
(defn guarded [x] {:pre [(== x)] :post [(> %)]} x)"
        flagged (fn [opts] (filterv #(= "TSP8002" (:code %)) (:diagnostics (checked source opts))))
        issues (flagged {})]
    (is (= [3 4 5 10 10] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [4] (mapv (comp :row :pos) (flagged {:assert-mode :disabled}))))
    (is (re-find #"message" (or (:message (first issues)) "")))
    (is (re-find #"false" (or (:message (second issues)) ""))))
  (is (every? true? (map #(% 3) [= == < > <= >=])))
  (is (false? (not= 3))))

(deftest exception-message-fallback-requires-review
  (let [source "(ns flow (:require [clojure.string :as str]))
(defn throttle? [^Throwable e] (str/starts-with? (ex-message e) \"Too many attempts!\"))"
        issues (fn [source] (filterv #(= "TSP2531" (:code %)) (:diagnostics (checked source))))
        issue (first (issues source))
        fix (first (:fixes issue))]
    (is (= #{:exception-message} (:reasons issue)) (pr-str issue))
    (is (= "review" (:risk fix)))
    (is (nil? (edits/safe-fix issue)))
    (when fix
      (let [fixed (edits/apply-edits source (:edits fix))]
        (is (.contains ^String fixed "(clojure.core/or (ex-message e) \"\")"))
        (is (empty? (issues fixed)))))
    (let [ds (issues "(ns flow)
(defn saved [^Throwable e] (let [s (ex-message e)] (subs s 1)))
(defn shadow [x] (let [ex-message (fn [_] (when x \"x\"))] (subs (ex-message x) 0)))
(defn safe [^Throwable e] (some-> (ex-message e) (subs 0)))")]
      (is (= [#{:exception-message} nil] (mapv :reasons ds)) (pr-str ds))
      (is (not-any? :fixes ds))))
  (is (thrown? NullPointerException (clojure.string/starts-with? (ex-message (ex-info nil {})) "Too many attempts!"))))

(deftest stored-nil-edit-uses-only-the-current-literal-default
  (let [source "(ns flow)
(let [{:keys [n] :or {n 3}} {:n nil}] (inc n))
(let [{:keys [n] :or {n (rand-int 5)}} {:n nil}] (inc n))
(let [{:keys [n] :or {n 3}} {:n nil} n nil] (inc n))
(let [{:keys [n] :or {n true}} {:n nil}] (inc n))
(let [{:keys [n] :or {n 3}} {:n nil} m n] (inc m))"
        issues (fn [s] (filterv #(= "TSP2531" (:code %)) (:diagnostics (checked s))))
        ds (issues source)
        fix (get-in ds [0 :fixes 0])]
    (is (= [2 3 4 5 6] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= "review" (:risk fix)))
    (is (not-any? :fixes (rest ds)))
    (when fix
      (let [fixed (edits/apply-edits source (:edits fix))]
        (is (.contains ^String fixed "(inc (if (clojure.core/nil? n) 3 n))"))
        (is (= [3 4 5 6] (mapv (comp :row :pos) (issues fixed))))))))

(deftest keyword-nil-reasons-distinguish-untyped-inputs-from-known-values
  (let [r (checked "(ns flow (:require [external.lib :as ext]))
(defn direct [x] (name (keyword x)))
(defn saved [x] (let [k (keyword x)] (name k)))
(defn missing [] (name (keyword (ext/load-name))))
(defn explicit {:t/sig '[(s/nilable string?) :-> any?]} [x] (name (keyword x)))
(defn bad [] (name (keyword 12)))
(defn shadow [x] (let [keyword (fn [_] (when x :ok))] (name (keyword x))))
(defn safe [x] (when (string? x) (name (keyword x))))")
        ds (filterv #(= "TSP2531" (:code %)) (:diagnostics r))]
    (is (= [2 3 4 5 6 7] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= [#{:untyped-parameter} #{:untyped-parameter} #{:missing-extern}
            #{:keyword-conversion} #{:keyword-conversion} nil]
           (mapv :reasons ds)))
    (is (= [2 3 4] (mapv #(get-in % [:related 0 :pos :row]) (take 3 ds))))
    (is (= 15 (get-in ds [0 :related 0 :pos :col])))))

(deftest intentional-parser-errors-require-a-matching-exception
  (let [r (checked "(ns flow (:require [clojure.test :as t]))
(t/deftest parser-inputs
  (t/is (thrown? IllegalArgumentException (parse-long 42)))
  (t/is (thrown? IllegalArgumentException (parse-boolean :true)))
  (t/is (thrown? ClassCastException (parse-uuid false)))
  (t/is (thrown? RuntimeException (parse-double nil)))
  (t/is (thrown? IllegalArgumentException (parse-uuid 7)))
  (t/is (thrown? ClassCastException (parse-uuid nil)))
  (t/is (thrown? ClassCastException (parse-long false)))
  (try (parse-long nil) (catch IllegalArgumentException e :ok))
  (try (parse-uuid 1) (catch ClassCastException e :ok))
  (try (parse-double 42) (catch IllegalArgumentException e (throw e)))
  (try (parse-long nil) (catch Exception e :ignored))
  (t/is (thrown? IllegalArgumentException (fn [] (parse-boolean :bad)))))
(try (parse-long nil) (catch IllegalArgumentException e :ok))
(parse-uuid 42)")
        ds (filterv #(= :error (:severity %)) (:diagnostics r))]
    (is (= [7 8 9 12 13 14 15 16] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (re-find #"parse-uuid throws ClassCastException" (or (:message (first ds)) ""))))
  (is (thrown? ClassCastException (parse-uuid 7)))
  (is (thrown? IllegalArgumentException (parse-long false))))

(deftest nullable-parser-edits-preserve-comments-and-evaluate-input-once
  (let [source "(ns flow (:require [clojure.string :as str]))
(defn card [s] (parse-long ; extract once
                 (second (str/split s #\":\"))))"
        issues (fn [s] (filterv #(= "TSP2531" (:code %)) (:diagnostics (checked s))))
        issue (first (issues source))
        fix (first (:fixes issue))]
    (is (= "review" (:risk fix)) (pr-str issue))
    (is (nil? (edits/safe-fix issue)))
    (when fix
      (let [fixed (edits/apply-edits source (:edits fix))]
        (is (= "(ns flow (:require [clojure.string :as str]))
(defn card [s] (clojure.core/some-> ; extract once
                 (second (str/split s #\":\")) parse-long))" fixed))
        (is (empty? (issues fixed)))))
    (let [ds (issues "(ns flow)
(defn read-it {:t/sig '[(s/nilable string?) :-> any?]} [x]
  (clojure.core/parse-boolean x)
  (parse-double (subs x 0))
  (-> x parse-long))")]
      (is (= [3 4 5] (mapv (comp :row :pos) ds)) (pr-str ds))
      (is (= [true false false] (mapv (comp boolean seq :fixes) ds))))))
