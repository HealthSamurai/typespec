(ns typespec.checked-guards-test
  (:require [clojure.test :refer [deftest is testing]]
            [typespec.check :as check]
            [typespec.check.return-waits :as return-waits]
            [typespec.guards :as guards]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t])
  (:import [java.util IdentityHashMap]
           [java.util.concurrent CompletableFuture CountDownLatch TimeUnit]
           [java.util.concurrent.atomic AtomicReference]))

(defn- check-source [source]
  (check/check-files
   [(parse/parse-string "guards.clj"
                        (str "(ns guards (:require [clojure.spec.alpha :as s] [clojure.string :as str]))\n" source))]
   {:strict-nil true}))

(defn- codes [result] (mapv :code (:diagnostics result)))

(deftest boolean-preserves-truthiness-refinements
  (let [result (check-source "(defn direct {:t/sig '[(s/nilable string?) :-> string?]} [value]
  (if (boolean value) (subs value 0) \"\"))
(defn saved {:t/sig '[(s/nilable string?) :-> string?]} [value]
  (let [present? (boolean value)]
    (if present? (subs value 0) \"\")))
(defn stage {:t/sig '[(s/coll-of int? :kind set?) :-> any?]} [numbers]
  (let [present? (boolean (seq numbers))]
    (when present? (apply max numbers))))")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result))))
  (let [result (check-source "(with-redefs-fn {#'boolean (constantly true)} (fn [] nil))
(defn unsafe {:t/sig '[(s/nilable string?) :-> string?]} [value]
  (let [present? (boolean value)]
    (if present? (subs value 0) \"\")))")]
    (is (= ["TSP2531"] (codes result)) (pr-str (:diagnostics result))))
  (let [result (check-source "(defn boxed {:t/sig '[java.lang.Boolean (s/nilable string?) :-> string?]} [value text]
  (if (boolean value) \"\" (if value (subs text 0) \"\")))")
        boxed (Boolean. false)]
    (is (if boxed true false))
    (is (false? (boolean boxed)))
    (is (= ["TSP2531"] (codes result)) (pr-str (:diagnostics result)))))

(deftest literal-guard-atoms-agree-with-the-general-plan
  (doseq [plan [[:predicate 'clojure.core/string?] [:predicate 'clojure.core/int?]
                [:nil true] [:nil false]]
          value [nil false 0 1N "text" :word]]
    (let [type (if (nil? value) t/nil-t (t/lit value))]
      (is (= (guards/split {} [:or [plan]] type) (guards/split {} plan type))))))

(deftest equality-rejects-no-values-in-an-exact-integer-range
  (let [last-long (bigint Long/MAX_VALUE)
        singleton (t/fixed-int-range last-long (inc' last-long))
        interval (t/fixed-int-range (dec' last-long) (inc' last-long))]
    (is (= [Long/MAX_VALUE t/never]
           ((juxt (comp :val first) second) (guards/split {} [:equal last-long] singleton))))
    (is (= interval (second (guards/split {} [:equal last-long] interval))))
    (is (= [t/never singleton] (guards/split {} [:equal (inc' last-long)] singleton)))))

(deftest guard-compilation-bounds-the-complete-body
  (let [compiler {:resolve-head #(when (= :list (:op %)) (:val (first (:children %))))
                  :macro? (constantly false)}
        arg 'value
        goal (first (:forms (parse/parse-string "guard.clj" "(clojure.core/string? value)")))
        dynamic (first (:forms (parse/parse-string "guard.clj" "(do (clojure.core/with-redefs [] nil))")))
        pure {:op :nil}
        limit (conj (vec (repeat 253 pure)) goal)
        over-limit (conj (vec (repeat 254 pure)) goal)
        compile #(guards/compile-body compiler [arg] %)
        project #(guards/compile-projections compiler [arg 'other] %)]
    (is (= [:predicate 'clojure.core/string?] (compile limit)))
    (is (= [[:predicate 'clojure.core/string?] [:opaque]] (project limit)))
    (is (nil? (compile over-limit)))
    (is (nil? (project over-limit)))
    (is (nil? (compile [dynamic goal])))
    (is (nil? (project [dynamic goal])))))

(deftest guard-plan-budget-applies-after-compilation
  (let [compiler {:resolve-head #(when (= :list (:op %)) (:val (first (:children %))))
                  :macro? (constantly false)}
        compile (fn [extra]
                  (let [body (:forms (parse/parse-string
                                      "guard.clj"
                                      (str "(clojure.core/and (clojure.core/not (clojure.core/not false))"
                                           (apply str (repeat (+ 82 extra) " false")) ")")))]
                    (guards/compile-body compiler '[value] body)))]
    (is (= 256 (count (tree-seq vector? seq (compile 0)))))
    (is (nil? (compile 1)))))

(deftest membership-on-an-opaque-projection-keeps-both-branches
  (let [result (check-source "(defn read-setting [setting]
  (if (contains? #{:ready :waiting} (:state setting))
    (subs 42 0)
    (inc \"wrong\")))
(def labels {:ready \"Ready\"})
(defn read-label [setting]
  (if (contains? labels (:state setting))
    (subs 42 0)
    (inc \"wrong\")))")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest map-membership-guards-refine-their-argument-across-files
  (let [options (parse/parse-string "options.clj" "(ns options)
(def labels {:ready \"Ready\" :waiting \"Waiting\"})
(def mutable {:ready \"Ready\"})
(defn replace! [] (alter-var-root #'mutable (constantly {:later \"Later\"})))
(defn known-label? [state] (contains? labels state))
(defn unproved? [state] (contains? mutable state))
(defn contains-ready? [state] (contains? {:ready \"Ready\"} state))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [options :as o]))
(s/fdef label :args (s/cat :state keyword?) :ret string?)
(defn label [state]
  (if (o/known-label? state) (subs (o/labels state) 1) \"missing\"))
(s/fdef only-ready :args (s/cat :state #{:ready}) :ret keyword?)
(defn only-ready [state] state)
(s/fdef pass :args (s/cat :state keyword?) :ret keyword?)
(defn pass [state]
  (if (o/contains-ready? state) (only-ready state) :missing))
(s/fdef unproved :args (s/cat :state keyword?) :ret keyword?)
(defn unproved [state]
  (if (o/unproved? state) (only-ready state) :missing))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label :ready)
(a/label \"ready\")
(a/pass :ready)")
        issues (:diagnostics (check/check-files [client options api] {}))]
    (is (= [["api.clj" 12 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest guards-can-refine-destructured-tuple-positions-across-files
  (let [rules (parse/parse-string "rules.clj" "(ns rules)
(defn text-row? [[_ text]] (string? text))
(defn numbered-text? [[position text]] (and (number? position) (string? text)))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [rules :as r]))
(s/def ::row (s/tuple (s/or :index int? :name string?) (s/nilable string?)))
(s/fdef item :args (s/cat :row ::row) :ret string?)
(defn item [row] (if (r/text-row? row) (subs (nth row 1) 1) \"\"))
(s/fdef labels :args (s/cat :rows (s/coll-of ::row :kind vector?)) :ret vector?)
(defn labels [rows] (mapv (fn [[_ text]] (subs text 1)) (filter r/text-row? rows)))
(s/fdef numbered :args (s/cat :row ::row) :ret string?)
(defn numbered [row]
  (if (r/numbered-text? row) (str (inc (nth row 0)) (subs (nth row 1) 1)) \"\"))
(s/fdef bad :args (s/cat :row ::row) :ret number?)
(defn bad [row] (if (r/text-row? row) (inc (nth row 1)) 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/item [1 \"ready\"])
(a/item [1 nil])
(a/item [1 42])
(a/labels [[\"x\" nil] [2 \"done\"]])")
        issues (:diagnostics (check/check-files [client rules api] {}))]
    (is (= [["api.clj" 11 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest fixed-arity-guards-refine-arguments-independently-across-files
  (let [rules (parse/parse-string "rules.clj" "(ns rules (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::entry (s/keys :req-un [::label]))
(s/fdef usable? :args (s/cat :enabled boolean? :entry (s/nilable ::entry)) :ret any?)
(defn usable? [enabled entry] (and enabled entry (not= (:label entry) \"\")))
(defn loose? [enabled entry] (or enabled entry))
(defn both? [left right] (and (string? left) (string? right)))
(defn shadowed? [string? right] (string? right))
(defn ^:dynamic unstable? [enabled entry] (and enabled entry))")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [rules :as r]))
(s/fdef good :args (s/cat :enabled boolean? :entry (s/nilable ::r/entry)) :ret string?)
(defn good [enabled entry] (let [ok? (r/usable? enabled entry)] (if ok? (subs (:label entry) 0) \"\")))
(s/fdef unsound :args (s/cat :enabled boolean? :entry (s/nilable ::r/entry)) :ret string?)
(defn unsound [enabled entry] (if (r/loose? enabled entry) (subs (:label entry) 0) \"\"))
(s/fdef pair :args (s/cat :left (s/nilable string?) :right (s/nilable string?)) :ret string?)
(defn pair [left right] (if (r/both? left right) (str (subs left 0) (subs right 0)) \"\"))
(s/fdef negative :args (s/cat :left (s/nilable string?) :right (s/nilable string?)) :ret string?)
(defn negative [left right] (if (r/both? left right) \"\" (subs right 0)))
(s/fdef shadows :args (s/cat :test any? :right (s/nilable string?)) :ret string?)
(defn shadows [test right] (if (r/shadowed? test right) (subs right 0) \"\"))
(s/fdef mutable :args (s/cat :enabled boolean? :entry (s/nilable ::r/entry)) :ret string?)
(defn mutable [enabled entry] (if (r/unstable? enabled entry) (subs (:label entry) 0) \"\"))")
        result (check/check-files [client rules] {:strict-nil true})
        issues (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [["client.clj" 5 "TSP2531"] ["client.clj" 9 "TSP2531"]
            ["client.clj" 11 "TSP2531"] ["client.clj" 13 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest leading-guard-argument-survives-an-error-in-the-tail
  (let [rules (parse/parse-string "rules.clj" "(ns rules (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::rank int?)
(s/def ::entry (s/keys :req-un [::label] :opt-un [::rank]))
(s/fdef usable? :args (s/cat :enabled boolean? :entry (s/nilable ::entry)) :ret any?)
(defn usable? [enabled entry] (and entry enabled (pos? (:rank entry))))
(s/fdef invalid? :args (s/cat :enabled boolean? :entry (s/nilable ::entry)) :ret any?)
(defn invalid? [enabled entry] (or entry (and enabled (pos? (:rank entry)))))")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [rules :as r]))
(s/fdef label :args (s/cat :enabled boolean? :entry (s/nilable ::r/entry)) :ret string?)
(defn label [enabled entry] (let [usability (r/usable? enabled entry)] (if usability (subs (:label entry) 0) \"\")))
(s/fdef on-failure :args (s/cat :enabled boolean? :entry (s/nilable ::r/entry)) :ret string?)
(defn on-failure [enabled entry] (if (r/usable? enabled entry) \"\" (subs (:label entry) 0)))
(s/fdef no-prefix :args (s/cat :enabled boolean? :entry (s/nilable ::r/entry)) :ret string?)
(defn no-prefix [enabled entry] (if (r/invalid? enabled entry) (subs (:label entry) 0) \"\"))")
        result (check/check-files [rules client] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 5 "TSP2531"] ["client.clj" 7 "TSP2531"]
            ["rules.clj" 6 "TSP2531"] ["rules.clj" 8 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest scalar-and-collection-predicates-preserve-filtered-tuple-fields
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::entry (s/tuple string? int?))
(s/def ::item (s/or :entry ::entry :label string? :flag boolean?))
(s/def ::items (s/coll-of ::item :kind vector?))
(s/fdef retries :args (s/cat :items ::items) :ret (s/coll-of number? :kind vector?))
(defn retries [items] (mapv (fn [[_ retry-count]] (inc retry-count)) (filter vector? items)))
(s/fdef bad :args (s/cat :items ::items) :ret any?)
(defn bad [items] (mapv (fn [[_ retry-count]] (subs retry-count 1)) (filter vector? items)))
(s/fdef no-maps :args (s/cat :items (s/coll-of string? :kind vector?)) :ret (s/coll-of map? :kind seq? :min-count 1))
(defn no-maps [items] (filter map? items))
(s/fdef no-labels :args (s/cat :items (s/coll-of ::entry :kind vector?)) :ret (s/coll-of string? :kind seq? :min-count 1))
(defn no-labels [items] (filter string? items))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/retries [[\"retry\" 2] \"other\" false])
(a/retries [[\"retry\" \"2\"]])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["api.clj" 10 "TSP330-01"] ["api.clj" 12 "TSP330-01"]
            ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= (repeat 2 "expected collection length at least 1, got 0")
           (map :message (take 2 (rest issues))))))
  (doseq [kind [:int :number]]
    (let [input (t/prim kind)]
      (is (= [(t/prim :vector) input]
             (guards/split {} [:predicate 'clojure.core/vector?] input))))))

(deftest non-nil-guards-preserve-evidence-for-unknown-values
  (let [api (parse/parse-string
             "present.clj"
             "(ns present (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/cat :x some?) :ret string?)
(defn render [x] (str x))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [present :as p]))
(defn filtered [xs] (mapv p/render (remove nil? xs)))
(defn direct [x] (when (some? x) (p/render x)))
(defn inverse [x] (if (nil? x) \"nil\" (p/render x)))
(defn impossible [x] (when (some? x) (when (nil? x) (inc \"unreachable\"))))
(defn keep-false [x] (when (some? x) (if x :yes (inc \"wrong\"))))
(defn unknown-string [x] (when (some? x) (subs x 0)))
(p/render nil)")
        r (check/check-files [api client] {:strict-nil true})
        ds (:diagnostics r)]
    (is (= [[6 "TSP2345"] [7 "TSP210-01"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= "(s/coll-of some? :kind seq?)"
           (main/type-at r "client.clj" 2 36)))))

(deftest set-guards-preserve-element-types-in-branches-and-transducers
  (let [predicates (parse/parse-string "predicates.clj"
                     "(ns predicates) (defn type-set? [value] (set? value))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [predicates :as p]))
(s/def ::types (s/or :unknown #{::unknown} :known (s/coll-of keyword? :kind set? :min-count 1)))
(s/def ::inputs (s/coll-of ::types :kind vector?))
(s/fdef label :args (s/cat :value ::types) :ret string?)
(defn label [value] (if (set? value) (name (first value)) (name value)))
(s/fdef labels :args (s/cat :values ::inputs) :ret (s/coll-of keyword? :kind set?))
(defn labels [values] (into #{} (comp (filter p/type-set?) (map first)) values))
(s/fdef wrong :args (s/cat :value ::types) :ret any?)
(defn wrong [value] (when (set? value) (inc (first value))))
(s/fdef shadowed :args (s/cat :value ::types) :ret any?)
(defn shadowed [value] (let [set? (constantly true)] (when (set? value) (first value))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label :api/unknown)
(a/label #{:label})
(a/label #{1})
(a/labels [:api/unknown #{:label}])
(a/labels [:api/unknown #{1}])")
        issues (:diagnostics (check/check-files [client api predicates] {}))]
    (is (= [["api.clj" 9 "TSP2345"] ["api.clj" 11 "TSP2345"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "keyword? is not assignable to number?" (:message (first issues))))))

(deftest checked-guard-excludes-collections-for-fixed-integer-contracts
  (let [helper (parse/parse-string "helper.clj"
                 "(ns helper)
(defn inline? [expression] (and (vector? expression) (= (first expression) :inline)))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [helper :as h]))
(s/fdef adjust :args (s/cat :offset int?) :ret number?)
(defn adjust [offset] (if (h/inline? offset) (inc \"unreachable\") (inc offset)))
(s/fdef bounded :args (s/cat :offset (s/int-in 0 7)) :ret number?)
(defn bounded [offset] (if (h/inline? offset) (inc \"unreachable\") (inc offset)))
(s/fdef wide :args (s/cat :offset (s/or :fixed int? :inline vector?)) :ret number?)
(defn wide [offset] (if (h/inline? offset) (inc \"reachable\") 0))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/adjust 2)
(a/bounded 3)
(a/wide [:inline 0])
(a/adjust 2N)")
        issues (:diagnostics (check/check-files [client api helper] {}))]
    (is (= [["api.clj" 7 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest sign-guards-split-bounded-fixed-integers-across-namespaces
  (let [predicates (parse/parse-string "predicates.clj"
                     "(ns predicates) (defn id? [x] (pos-int? x))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [predicates :as p]))
(s/def ::positive (s/int-in 1 9223372036854775808N))
(s/def ::small (s/int-in -2 10))
(s/def ::natural (s/int-in 0 10))
(s/def ::negative (s/int-in -2 0))
(s/fdef read-id :args (s/cat :x ::positive) :ret string?)
(defn read-id [x] (str x))
(s/fdef display :args (s/cat :x (s/or :text string? :id ::positive)) :ret string?)
(defn display [x] (if (pos-int? x) (read-id x) (subs x 0)))
(s/fdef from-wrapper :args (s/cat :x (s/or :text string? :id ::positive)) :ret string?)
(defn from-wrapper [x] (if (p/id? x) (read-id x) (subs x 0)))
(s/fdef nonnegative :args (s/cat :v ::natural) :ret string?)
(defn nonnegative [v] (str v))
(s/fdef negative :args (s/cat :v ::negative) :ret string?)
(defn negative [v] (str v))
(s/fdef classify :args (s/cat :v ::small) :ret string?)
(defn classify [v] (if (nat-int? v) (nonnegative v) (negative v)))
(s/fdef reject-negative :args (s/cat :v ::small) :ret any?)
(defn reject-negative [v] (if (neg-int? v) (nonnegative v) (nonnegative v)))
(when (pos-int? 2N) (inc \"unreachable\"))
(s/fdef shadowed :args (s/cat :v ::small) :ret any?)
(defn shadowed [v] (let [pos-int? (constantly true)] (when (pos-int? v) (read-id v))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/display 7)
(a/display \"name\")
(a/display 0)
(a/from-wrapper 2)
(a/from-wrapper \"name\")
(a/classify -2)
(a/classify 0)
(a/classify 12)")
        issues (:diagnostics (check/check-files [client api predicates] {}))]
    (is (= [["api.clj" 19 "TSP2345"] ["api.clj" 22 "TSP2345"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"\(s/int-in -2 0\)" (:message (first issues))))))

(deftest ordering-two-fixed-integer-locals-refines-both-branches
  (let [file (parse/parse-string "local_order.clj" "(ns local-order (:require [clojure.spec.alpha :as s]))
(s/def ::size (s/int-in 1 20))
(s/def ::smaller (s/int-in 1 19))
(s/def ::at-least-three (s/int-in 3 20))
(defn checked {:t/sig '[::size :-> int?]} [i] i)
(defn too-small {:t/sig '[::smaller :-> int?]} [i] i)
(defn checked-lower {:t/sig '[::at-least-three :-> int?]} [n] n)
(defn forward {:t/sig '[::size int? :-> any?]} [n i]
  (when (and (<= 0 i) (< i n)) (checked (inc i))))
(defn reverse {:t/sig '[::size int? :-> any?]} [n i]
  (when (<= 0 i) (if (<= n i) nil (checked (inc i)))))
(defn lower {:t/sig '[::size int? :-> any?]} [n i]
  (when (and (<= 3 i) (<= i n)) (checked-lower n)))
(defn invalid {:t/sig '[::size int? :-> any?]} [n i]
  (when (and (<= 0 i) (< i n)) (too-small (inc i))))
(defn unbounded {:t/sig '[::size int? :-> any?]} [n i]
  (when (and (<= 0 i) (< n i)) (checked (inc i))))
(defn shadowed {:t/sig '[::size int? :-> any?]} [n i]
  (let [< (constantly true)] (when (and (<= 0 i) (< i n)) (checked (inc i)))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[15 "TSP2345"] [17 "TSP210-01"] [19 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (is (= [18 19] (mapv inc (filter #(< % 19) [17 18 19])))))

(deftest exact-number-guards-refine-external-callers-and-filters
  (let [weights (parse/parse-string "weights.clj" "(ns weights (:require [clojure.spec.alpha :as s]))
(defn decimal-value? [v] (decimal? v))
(defn ratio-value? [v] (ratio? v))
(defn rational-value? {:t/guard '{:type rational? :mode :checked :two-sided true}} [v] (rational? v))
(s/fdef scale :args (s/cat :value decimal?) :ret int?)
(defn scale [^java.math.BigDecimal value] (.scale value))
(s/fdef as-ratio :args (s/cat :value ratio?) :ret ratio?)
(defn as-ratio [value] value)
(s/fdef as-rational :args (s/cat :value rational?) :ret rational?)
(defn as-rational [value] value)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [clojure.spec.alpha :as s] [weights :as w]))
(s/fdef scale :args (s/cat :v number?))
(defn scale [v] (let [decimal (w/decimal-value? v)] (when decimal (w/scale v))))
(s/fdef ratio :args (s/cat :v number?))
(defn ratio [v] (when (w/ratio-value? v) (w/as-ratio v)))
(s/fdef rational :args (s/cat :v number?))
(defn rational [v] (when (w/rational-value? v) (w/as-rational v)))
(s/fdef wrong :args (s/cat :v number?))
(defn wrong [v] (when (w/decimal-value? v) (w/as-ratio v)))
(s/fdef decimals :args (s/cat :vs (s/coll-of number? :kind vector?))
                 :ret (s/coll-of decimal? :kind seq?))
(defn decimals [vs] (filter w/decimal-value? vs))")
        issues (:diagnostics (check/check-files [client weights] {}))]
    (is (= [["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest zero-guards-preserve-representation-and-complement
  (let [helper (parse/parse-string "predicates.clj"
                 "(ns predicates)
(defn zero-index? {:t/sig '[number? :-> boolean?]} [value] (zero? value))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [predicates :as p]))
(s/def ::small (s/int-in -2 3))
(s/def ::zero (s/int-in 0 1))
(s/def ::nonzero (s/or :negative (s/int-in -2 0) :positive (s/int-in 1 3)))
(s/fdef zero-label :args (s/cat :value ::zero) :ret string?)
(defn zero-label [value] (str value))
(s/fdef other-label :args (s/cat :value ::nonzero) :ret string?)
(defn other-label [value] (str value))
(s/fdef render :args (s/cat :value ::small) :ret string?)
(defn render [value] (if (zero? value) (zero-label value) (other-label value)))
(s/fdef render-wrapper :args (s/cat :value ::small) :ret string?)
(defn render-wrapper [value] (if (p/zero-index? value) (zero-label value) (other-label value)))
(s/fdef wrong :args (s/cat :value ::small) :ret any?)
(defn wrong [value] (when (zero? value) (other-label value)))
(when-not (zero? -0.0) (inc \"unreachable\"))
(let [value 0N] (when-not (zero? value) (inc \"unreachable\")))
(let [value -0.0] (when (zero? value) (zero-label value)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render 0)
(a/render 2)
(a/render -2)
(a/render 9)
(a/render-wrapper 1)
(a/render-wrapper \"bad\")")
        issues (:diagnostics (check/check-files [client api helper] {}))]
    (is (= [["api.clj" 14 "TSP2345"] ["api.clj" 17 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest collection-guards-export-length-facts-across-files
  (let [helper (parse/parse-string "helper.clj"
                 "(ns helper (:require [clojure.spec.alpha :as s]))
(s/def ::items (s/nilable (s/coll-of string? :kind vector?)))
(s/fdef no-items? :args (s/cat :items ::items) :ret boolean?)
(defn no-items? [items] (= 0 (count items)))
(s/fdef one? :args (s/cat :items ::items) :ret boolean?)
(defn one? [items] (= (count items) 1))
(defn core-empty? [items] (empty? items))
(defn present [items] (not-empty items))
(s/fdef zero-items? :args (s/cat :items ::items) :ret boolean?)
(defn zero-items? [items] (zero? (count items)))
(defn shadowed [items] (let [count (constantly 0)] (= 0 (count items))))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [helper :as h] [clojure.spec.alpha :as s]))
(s/def ::items (s/nilable (s/coll-of string? :kind vector?)))
(s/fdef render :args (s/cat :items ::items) :ret string?)
(defn render [items] (if (h/no-items? items) \"empty\" (subs (nth items 0) 0)))
(s/fdef render-second :args (s/cat :items ::items) :ret string?)
(defn render-second [items] (if (h/core-empty? items) \"empty\" (subs (nth items 0) 0)))
(s/fdef first-item :args (s/cat :items ::items) :ret (s/nilable string?))
(defn first-item [items] (when (h/present items) (subs (nth items 0) 0)))
(s/fdef after-zero :args (s/cat :items ::items) :ret (s/nilable string?))
(defn after-zero [items] (when-not (h/zero-items? items) (subs (nth items 0) 0)))
(s/fdef invalid :args (s/cat :items ::items) :ret any?)
(defn invalid [items] (when (h/one? items) (nth items 1)))
(s/fdef shadowed-call :args (s/cat :items (s/tuple string?)) :ret any?)
(defn shadowed-call [items] (when (h/shadowed items) (inc \"reachable\")))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render nil)
(a/render [\"item\"])
(a/render-second [\"item\"])
(a/render [7])")
        issues (:diagnostics (check/check-files [client api helper] {}))]
    (is (= [["api.clj" 12 "TSP330-02"] ["api.clj" 14 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest checked-guards-accept-any-slots-in-declared-inputs
  (let [helper (parse/parse-string "helper.clj"
                 "(ns helper (:require [clojure.spec.alpha :as s]))
(s/def ::items (s/nilable (s/coll-of any? :kind vector?)))
(s/fdef empty-items? :args (s/cat :items ::items) :ret boolean?)
(defn empty-items? [items] (zero? (count items)))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [helper :as h] [clojure.spec.alpha :as s]))
(s/def ::items (s/nilable (s/coll-of string? :kind vector?)))
(s/fdef label :args (s/cat :items ::items) :ret string?)
(defn label [items] (if (h/empty-items? items) \"empty\" (subs (nth items 0) 0)))
(s/fdef bad-index :args (s/cat :items ::items) :ret any?)
(defn bad-index [items] (when (h/empty-items? items) (nth items 0)))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/label nil)
(a/label [\"text\"])
(a/label [7])")
        issues (:diagnostics (check/check-files [client api helper] {}))]
    (is (= [["api.clj" 6 "TSP330-02"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [strings (t/tuple [(t/prim :string)])
        any-items (t/tuple [t/any])]
    (is (guards/proves? {} strings any-items))
    (is (not (guards/proves? {} any-items strings)))))

(deftest checked-list-emptiness-fast-path-preserves-shape-and-length
  (let [helper (parse/parse-string "helper.clj"
                 "(ns helper (:import [java.util List]))
(defn empty-items? [items]
  (if (instance? List items) (.isEmpty ^List items) (= 0 (count items))))
(defn keep-items [items] (when-not (empty-items? items) items))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [helper :as h] [clojure.spec.alpha :as s]))
(s/def ::labels (s/coll-of string? :kind vector?))
(s/fdef label :args (s/cat :items ::labels) :ret string?)
(defn label [items] (if (h/empty-items? items) \"empty\" (subs (first items) 0)))
(s/fdef keep-label :args (s/cat :items ::labels) :ret string?)
(defn keep-label [items] (if (h/keep-items items) (subs (first items) 0) \"empty\"))
(s/fdef bad :args (s/cat :items ::labels) :ret any?)
(defn bad [items] (when (h/empty-items? items) (nth items 0)))
(s/fdef without-empty :args (s/cat :items (s/map-of keyword? string?)) :ret (s/nilable (s/map-of keyword? string?)))
(defn without-empty [items] (when-not (h/empty-items? items) items))")
        issues (:diagnostics (check/check-files [api helper] {:strict-nil true}))]
    (is (= [["api.clj" 8 "TSP330-02"] ["helper.clj" 3 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) (remove #(= "TSP7023" (:code %)) issues)))
        (pr-str issues))))

(deftest class-guards-preserve-known-collection-elements-and-length
  (let [helper (parse/parse-string "helper.clj"
                 "(ns helper (:import [java.util List]))
(defn java-list? [value] (instance? List value))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [helper :as h] [clojure.spec.alpha :as s]))
(s/fdef labels :args (s/cat :items (s/coll-of string? :kind vector?)) :ret (s/coll-of string? :kind vector?))
(defn labels [items] (if (h/java-list? items) (mapv #(subs % 0) items) []))
(s/fdef wrong :args (s/cat :items (s/coll-of int? :kind vector?)) :ret any?)
(defn wrong [items] (when (h/java-list? items) (mapv #(subs % 0) items)))
(s/fdef bad-index :args (s/cat :items (s/tuple string?)) :ret any?)
(defn bad-index [items] (when (h/java-list? items) (nth items 1)))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/labels [\"ok\"])
(a/labels [7])")
        issues (:diagnostics (check/check-files [client api helper] {}))]
    (is (= [["api.clj" 5 "TSP2345"] ["api.clj" 7 "TSP330-02"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest checked-class-guards-respect-boxes-and-existing-input-shapes
  (let [helper (parse/parse-string "helper.clj"
                                  "(ns helper (:import [java.util List]))
(defn java-list? [value] (instance? List value))
(defn integer-box? [value] (instance? Integer value))")
        api (parse/parse-string "api.clj"
                               "(ns api (:require [helper :as h] [clojure.spec.alpha :as s]))
(s/fdef retain :args (s/cat :m (s/map-of keyword? string?)) :ret (s/map-of keyword? string?))
(defn retain [m] (if (h/java-list? m) m m))
(s/fdef keep-label :args (s/cat :v string?) :ret string?)
(defn keep-label [v] (if (h/java-list? v) 42 (subs v 0)))
(let [n 1] (if (h/integer-box? n) :integer :long))
(let [n (count [:item])] (if (h/integer-box? n) :integer :long))")
        result (check/check-files [api helper] {:strict-nil true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= [":long" ":integer"] (mapv #(main/type-at result "api.clj" % 1) [6 7])))))

(deftest keyword-tag-guards-narrow-spec-maps-in-transducers
  (let [helper (parse/parse-string "helper.clj"
                 "(ns helper)
(defn label? [token] (= (:kind token) :label))
(defn not-label? [token] (not= :label (get token :kind)))
(defn shadowed? [token] (let [get (constantly :label)] (= :label (get token :kind))))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [helper :as h] [clojure.spec.alpha :as s]))
(s/def :label/kind #{:label})
(s/def :counter/kind #{:counter})
(s/def ::k string?)
(s/def ::amount int?)
(s/def ::label (s/keys :req-un [:label/kind ::k]))
(s/def ::counter (s/keys :req-un [:counter/kind ::amount]))
(s/def ::token (s/or :word string? :label ::label :counter ::counter))
(s/def ::tokens (s/coll-of ::token :kind vector?))
(s/fdef labels :args (s/cat :tokens ::tokens) :ret (s/coll-of string? :kind set?))
(defn labels [tokens] (into #{} (comp (filter h/label?) (map :k)) tokens))
(s/fdef invalid :args (s/cat :tokens ::tokens) :ret (s/coll-of int? :kind set?))
(defn invalid [tokens] (into #{} (comp (remove h/not-label?) (map :k)) tokens))
(s/fdef inline :args (s/cat :tokens ::tokens) :ret (s/coll-of string? :kind vector?))
(defn inline [tokens] (mapv :k (filter #(= (get % :kind) :label) tokens)))
(s/fdef incomplete :args (s/cat :tokens ::tokens) :ret any?)
(defn incomplete [tokens] (mapv :k (filter h/shadowed? tokens)))
(s/fdef optional :args (s/cat :token (s/keys :opt-un [:label/kind])) :ret keyword?)
(defn optional [token] (if (h/label? token) (:kind token) :other))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/labels [\"word\" {:kind :label :k \"value\"} {:kind :counter :amount 1}])
(a/labels [{:kind :label :k 7}])
(a/optional {})")
        issues (:diagnostics (check/check-files [client api helper] {:strict-nil true}))]
    (is (= [["api.clj" 13 "TSP2322"] ["api.clj" 17 "TSP2339"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest inline-keyword-tag-tests-allow-nil-for-non-map-inputs
  (let [result (check-source
                "(s/def ::kind #{:label})
(s/def ::text string?)
(s/def ::token (s/or :text string? :label (s/keys :req-un [::kind ::text])))
(s/def ::tokens (s/coll-of ::token :kind vector?))
(s/fdef labels :args (s/cat :tokens ::tokens) :ret (s/coll-of string? :kind vector?))
(defn labels [tokens] (mapv :text (filter #(= (:kind %) :label) tokens)))
(s/fdef label :args (s/cat :token ::token) :ret string?)
(defn label [token] (if (not= :label (:kind token)) \"not a label\" (subs (:text token) 0)))
(s/fdef invalid :args (s/cat :token ::token) :ret any?)
(defn invalid [token] (when (= :label (:kind token)) (inc (:text token))))
(s/fdef shadowed :args (s/cat :token ::token) :ret any?)
(defn shadowed [token] (let [= (constantly true)] (when (= (:kind token) :label) (subs (:text token) 0))))
(s/fdef misuse :args (s/cat :token string?) :ret any?)
(defn misuse [token] (:kind token))
(= (:label #{:label}) :label)")
        issues (:diagnostics result)]
    (is (= [[11 "TSP2345"] [13 "TSP2531"] [15 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest truthy-and-falsy-returns-are-proved-independently
  (let [result (check-source
                "(defn nonblank? [x] (and (string? x) (not (str/blank? x))))
                 (defn normalize {:t/sig '[t/unknown :-> string?]} [x]
                   (if (nonblank? x) (str/trim x) \"default\"))
                 (defn recover {:t/sig '[string? :-> string?]} [x]
                   (if (nonblank? x) x (str/trim x)))
                 (defn not-string? [x] (not (string? x)))
                 (defn read-string {:t/sig '[(s/nilable string?) :-> string?]} [x]
                   (if (not-string? x) \"default\" (str/trim x)))
                 (defn returns-string [x]
                   (let [same x matches? (string? same)]
                     (if matches? same false)))
                 (defn read-result {:t/sig '[t/unknown :-> string?]} [x]
                   (let [matches? (returns-string x)]
                     (if matches? (str/trim x) \"default\")))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))
    (is (= :checked (get-in result [:env :guards 'guards/nonblank? :mode])))
    (is (= "string?" (main/type-at result "guards.clj" 6 52)) (pr-str (:types result))))
  (let [result (check-source
                "(defn string-or-keyword? [x] (or (string? x) (keyword? x)))
                 (defn read-value [x] (when (string-or-keyword? x) (str/trim x)))")]
    (is (= ["TSP2345"] (codes result)) (pr-str (:diagnostics result)))))

(deftest narrowing-of-elements-follows-the-filtered-path
  (let [result (check-source
                "(defn present? [x] (some? x))
                 (defn nonblank? [x] (and (string? x) (not (str/blank? x))))
                 (defn ok? [x] (= x :ok))
                 (defn wants-oks {:t/sig '[(s/coll-of #{:ok}) :-> int?]} [xs] (count xs))
                 (mapv inc (filter some? [1 nil 2]))
                 (mapv inc (filterv #(some? %) [nil 2]))
                 (mapv inc (take-while present? [1 nil 2]))
                 (mapv inc (remove nil? [1 nil 2]))
                 (let [present #(some? %)] (mapv inc (filter present [nil 1])))
                 (wants-oks (filter ok? [:ok :other]))
                 (mapv inc (remove nonblank? [\"\" \"a\" 1]))")]
    (is (= ["TSP2345"] (codes result)) (pr-str (:diagnostics result)))
    (is (= 12 (get-in result [:diagnostics 0 :pos :row]))))
  (let [result (check-source
                "(defn reads-false {:t/sig '[(s/coll-of #{false}) :-> int?]} [xs] (count xs))
                 (reads-false (filter some? (filter #(= % false) [false nil])))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))))

(deftest explicit-contracts-and-trust
  (let [result (check-source
                "(s/def ::label string?)
                 (s/def ::entry (s/keys :req-un [::label]))
                 (s/def ::nonblank (s/and string? (complement str/blank?)))
                 (defn checked? {:t/guard '{:type string? :mode :checked :two-sided true}}
                   [x] (string? x))
                 (defn bad-shape? {:t/guard '{:type ::entry :mode :checked}}
                   [x] (map? x))
                 (defn bad-negative? {:t/guard '{:type string? :mode :checked :two-sided true}}
                   [x] (s/valid? ::nonblank x))
                 (defn trusted? {:t/guard '::entry} [x] (map? x))
                 (defn laundering? {:t/guard '{:type ::entry :mode :checked}}
                   [x] (trusted? x))
                 (defn read-entry [x] (when (trusted? x) (str/trim (:label x))))
                 (defn read-string [x] (when (checked? x) (str/trim x)))")
        [shape negative laundering] (:diagnostics result)]
    (is (= ["TSP250-01" "TSP250-02" "TSP250-01"] (codes result)) (pr-str (:diagnostics result)))
    (is (= [#{:truthy} #{:falsy} #{:truthy}] (mapv :reasons [shape negative laundering])))
    (is (= "guards.clj" (:file shape)))
    (is (= 7 (get-in shape [:pos :row])))
    (is (= ["truthy"] (:reasons (main/diag->json shape))))
    (is (= {:cast 0 :any 0 :ignore 0 :guard 1} (:trust result)))))

(deftest checked-guard-bodies-require-checked-facts
  (let [result (check-source
                "(defn assumed? {:t/guard 'string?} [x] (string? x))
                 (defn verified? [x] (string? x))
                 (defn with-assumption? {:t/sig '[(t/or int? string?) :-> boolean?]
                                         :t/guard '{:type string? :mode :checked}}
                   [x]
                   (when (assumed? x) (str/trim x))
                   (string? x))
                 (defn with-evidence? {:t/sig '[(t/or int? string?) :-> boolean?]
                                       :t/guard '{:type string? :mode :checked}}
                   [x]
                   (when (verified? x) (str/trim x))
                   (string? x))")]
    (is (= ["TSP250-03"] (codes result)) (pr-str (:diagnostics result)))
    (is (= #{:body-errors} (get-in result [:diagnostics 0 :reasons])))
    (is (= :checked (get-in result [:env :guards 'guards/with-evidence? :mode])))))

(deftest unsupported-bodies-cannot-make-checked-claims
  (let [result (check-source
                "(defmacro always [& _] true)
                 (defn recursive? {:t/guard '{:type string? :mode :checked}}
                   [x] (or (string? x) (recursive? x)))
                 (defn cast? {:t/guard '{:type string? :mode :checked}}
                   [x] #_(t/cast boolean?) (string? x))
                 (defn any? {:t/guard '{:type string? :mode :checked}}
                   [x] #_(t/any \"fixture\") (string? x))
                 (defn opaque? {:t/guard '{:type string? :mode :checked}}
                   [x] (always (string? x)))
                 (defn bad-type? {:t/guard '{:type string? :mode :checked}}
                   [x] (and (string? x) (inc x)))")
        claims (filter #(= "TSP250-03" (:code %)) (:diagnostics result))]
    (is (= [#{:recursive} #{:unsupported-body} #{:unsupported-body}
            #{:unsupported-body} #{:body-errors}] (mapv :reasons claims))
        (pr-str (:diagnostics result)))
    (is (= {:cast 1 :any 1 :ignore 0} (:trust result)))))

(deftest locals-retain-identity
  (let [result (check-source
                "(defn snapshot {:t/sig '[:-> t/unknown]} [] (throw (Exception.)))
                 (defn string-value? [x] (string? x))
                 (defn shadow-argument? [x] (let [x \"a\"] (string? x)))
                 (defn shadow-predicate? [x] (let [string? (fn [_] true)] (string? x)))
                 (let [x (snapshot)] (when (string-value? x) (str/trim x)))
                 (when (string-value? (snapshot)) (str/trim (snapshot)))
                 (let [x (snapshot)] (when (shadow-argument? x) (str/trim x)))
                 (let [x (snapshot)] (when (shadow-predicate? x) (str/trim x)))
                 (let [x (snapshot) string-value? (fn [_] true)]
                   (when (string-value? x) (str/trim x)))
                 (with-redefs [string-value? (fn [_] true)]
                   (let [x (snapshot)] (when (string-value? x) (str/trim x))))")]
    (is (= (repeat 5 "TSP210-01") (codes result)) (pr-str (:diagnostics result)))
    (is (= [7 8 9 11 13] (mapv #(get-in % [:pos :row]) (:diagnostics result))))))

(deftest facts-require-stable-definitions-and-snapshots
  (let [result (check-source
                "(defn string-value? [x] (string? x))
                 (defn recover [a] (let [x @a] (when (string-value? x) (str/trim x))))
                 (defn unstable [a] (when (string-value? @a) (str/trim @a)))
                 (defn replacement? {:t/guard '{:type string? :mode :checked}}
                   [x] (string? x))
                 (def replacement? (fn [_] true))")]
    (is (= ["TSP210-01" "TSP250-03"] (codes result)) (pr-str (:diagnostics result)))
    (is (= [4 5] (mapv #(get-in % [:pos :row]) (:diagnostics result))))
    (is (= #{:unstable-var} (get-in result [:diagnostics 1 :reasons])))))

(deftest two-sided-proof-is-relative-to-the-parameter-domain
  (let [result (check-source
                "(defn ok? {:t/sig '[#{:ok} :-> boolean?]
                            :t/guard '{:type keyword? :mode :checked :two-sided true}}
                   [x] (= x :ok))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))
    (is (= :checked (get-in result [:env :guards 'guards/ok? :mode])))))

(deftest facts-follow-namespace-aliases-and-are-recomputed
  (let [consumer (parse/parse-string "reader.clj"
                                    "(ns reader (:require [guard-lib :as g] [clojure.string :as str]))
                                     (defn label [x] (when (g/entry? x) (str/trim (:label x))))")
        library (fn [body]
                  (parse/parse-string "guard_lib.clj"
                                      (str "(ns guard-lib (:require [clojure.spec.alpha :as s]))
                                            (s/def ::label string?)
                                            (s/def ::entry (s/keys :req-un [::label]))
                                            (s/fdef entry? :args (s/cat :x any?) :ret boolean?)
                                            (s/fdef check-entry? :args (s/cat :x any?) :ret boolean?)
                                            (declare check-entry?)
                                            (defn entry? [x] (check-entry? x))
                                            (defn check-entry? [x] " body ")")))]
    (testing "The declaration order and the source file order can differ from dependency order"
      (let [result (check/check-files [consumer (library "(s/valid? ::entry x)")] {:strict-nil true})]
        (is (empty? (codes result)) (pr-str (:diagnostics result)))))
    (testing "Changing the helper does not retain an old spec fact"
      (let [result (check/check-files [(library "(map? x)") consumer] {:strict-nil true})]
        (is (some #(= "reader.clj" (:file %)) (:diagnostics result)))))))

(deftest ordered-full-check-preserves-recursion-and-guard-diagnostics
  (let [files (into [(parse/parse-string "a.clj" "(ns a {:typespec/strict :local} (:require b))
(defn left [x] (if x (b/right x) 1))
(defn good? {:t/guard '{:type string? :mode :checked}} [x] (string? x))
(defn bad? {:t/guard '{:type string? :mode :checked}} [x] (keyword? x))
(defn accepted [] 1)
(defn rejected [] \"one\")
(inc (accepted))
(inc (rejected))")
                     (parse/parse-string "b.clj" "(ns b (:require a))
(defn right [x] (if x (a/left nil) 2))
(defn label [] \"ok\")
(defn label [] 3)")]
                    (for [i (range 32)]
                      (parse/parse-string (str i ".clj")
                                          (str "(ns use" i " (:require a b))"
                                               ;; Four candidates per file activate parallel guard proofs.
                                               "(defn p0? [x] (a/good? x))"
                                               "(defn p1? [x] (p0? x))"
                                               "(defn p2? [x] (string? x))"
                                               "(defn p3? [x] (p2? x))"
                                               "(a/left true) (inc (b/label))"))))
        report #(select-keys (check/check-files files %) [:diagnostics :trust :strict-namespaces])]
    (doseq [strict-nil [false true]
            :let [opts {::check/diagnostics-only true :strict-nil strict-nil}
                  sequential (report opts)
                  rejected (filter #(= "TSP250-01" (:code %)) (:diagnostics sequential))
                  argument-errors (filter #(and (= "a.clj" (:file %)) (= "TSP2345" (:code %)))
                                          (:diagnostics sequential))]]
      (is (= [4] (mapv (comp :row :pos) rejected)))
      (is (= [8] (mapv (comp :row :pos) argument-errors)))
      (is (= sequential (report (assoc opts ::check/parallel-bodies true)))))))

(deftest inferred-return-reuse-preserves-ignore-observations
  (let [observations (atom [{:reason :existing-ignore}])]
    (with-bindings {#'check/*ignores* observations}
      (let [original @observations
            before (#'check/observed-inference-state)]
        (is (#'check/same-inference-state? before))
        (swap! observations with-meta {:updated true})
        (is (= original @observations))
        (is (not (#'check/same-inference-state? before)))))))

(deftest publishing-a-return-preserves-recursive-and-probe-writes
  (let [provisional t/unknown
        result (with-meta (t/prim :string) {::t/assumption :cast})
        child [:infer 'b/g t/nil-t provisional [] true]
        trace [[:infer 'a/f result provisional [[:read 'a/f provisional] child] true]]
        replay #'check/replay-return-events]
    (is (= {'a/f result 'b/g t/nil-t} (replay {} trace)))
    ;; An earlier hit skips the nested write, as in sequential inference.
    (is (= {'a/f result} (replay {'a/f result} trace)))
    (is (nil? (replay {'a/f (t/prim :string)} trace)))
    (is (nil? (replay {'a/f result} [(assoc (first trace) 5 false)])))
    (is (= {} (replay {} [[:fork trace]])))))

(deftest sequential-retry-publishes-only-completed-returns
  (let [before {'lib/f (t/prim :string)}
        published (atom before)
        events [[:read 'lib/f (t/prim :keyword)]]
        worker (CompletableFuture/completedFuture [[{:file {:ns 'lib}} nil events [] nil]])
        retries (volatile! 0)]
    (with-redefs [check/infer
                  (fn [_ _]
                    (#'check/inferred-var-result
                     'lib/recursive t/unknown
                     (fn []
                       (is (= t/unknown (get @check/*rets* 'lib/recursive)))
                       (is (= before @published))
                       (t/prim :string))))]
      (binding [check/*rets* published]
        (#'check/publish-chunk! worker retries)))
    (is (= 1 @retries))
    (is (= (assoc before 'lib/recursive (t/prim :string)) @published))))

(deftest nested-return-memo-validates-guard-lookups-on-misses-and-hits
  (let [inner (volatile! nil)
        outer (volatile! nil)
        next-outer (volatile! nil)
        computes (atom 0)
        proved {'lib/ready? {:mode :checked}}
        no-proof {}
        resolve-inner (fn [ctx]
                        (swap! computes inc)
                        (t/prim (if (guards/summary (:env ctx) 'lib/ready?) :string :keyword)))
        run (fn [entry summaries]
              (binding [check/*rets* (atom {})]
                (#'check/memoized-return entry
                                         {:env {:guards summaries} :opts {::check/parallel-bodies true}}
                                         #(#'check/memoized-return inner % resolve-inner))))]
    (is (= (t/prim :string) (run outer proved)))
    (is (= (t/prim :string) (run next-outer proved)))
    (is (= 1 @computes))
    (is (= (t/prim :keyword) (run next-outer no-proof)))
    (is (= 2 @computes))
    (is (= (t/prim :keyword) (run outer no-proof)))
    (is (= 2 @computes))))

(deftest nested-return-inference-preserves-call-diagnostics
  (let [program (fn [result]
                  (parse/parse-string "nested.clj"
                                      (str "(ns nested)
(defn leaf [] " result ")
(defn inner [] (leaf))
(defn middle [] (inner))
(defn outer [] (middle))
(inc (outer))")))]
    (doseq [strict-nil [false true]
            :let [opts {::check/parallel-bodies true ::check/diagnostics-only true :strict-nil strict-nil}]]
      (is (= [] (codes (check/check-files [(program "1")] opts))))
      (is (= ["TSP2345"] (codes (check/check-files [(program "\"one\"")] opts)))))))

(deftest return-trace-replay-compares-order-metadata-and-jvm-types
  (let [slot (fn [row] (t/with-unknown-source t/unknown {:reason :untyped-parameter
                                                       :file "library.clj" :pos {:row row :col 16}}))
        result (fn [row] (array-map :left [(slot row) (t/lit 0)] :right t/nil-t))
        current {'library/result (result 2)}
        replay (fn [state recorded] (#'check/replay-return-events state [[:read 'library/result recorded]]))]
    (is (= current (replay current (result 2))))
    (is (nil? (replay current (result 3))))
    (is (nil? (replay current (array-map :right t/nil-t :left [(slot 2) (t/lit 0)]))))
    (is (nil? (replay {'library/result [(long 0)]} [(int 0)])))
    (is (nil? (replay {'library/result [(long 0) (long 1)]} [(long 0)])))))

(deftest nested-return-memo-validates-only-observed-display-namespaces
  (let [inner (volatile! nil)
        first-outer (volatile! nil)
        second-outer (volatile! nil)
        computes (atom 0)
        compute (fn [_]
                  (swap! computes inc)
                  (t/lit (t/show (t/ref-t :display-owner/item))))
        run (fn [entry source-ns]
              (binding [check/*rets* (atom {}) t/*cur-ns* source-ns]
                (#'check/memoized-return entry
                                         {:opts {::check/parallel-bodies true}}
                                         #(#'check/memoized-return inner % compute))))]
    (is (= (t/lit ":display-owner/item") (run first-outer 'first-consumer)))
    (is (= (t/lit ":display-owner/item") (run second-outer 'second-consumer)))
    (is (= 1 @computes))
    (is (= (t/lit "::item") (run second-outer 'display-owner)))
    (is (= 2 @computes))
    (is (= (t/lit ":display-owner/item") (run first-outer 'third-consumer)))
    (is (= 2 @computes))))

(deftest nested-returns-carry-namespaced-contracts-to-the-caller
  (let [reader (parse/parse-string "consumer.clj" "(ns display-consumer (:require [display-owner :as owner]))
(defn middle [] (owner/leaf))
(inc (middle))")
        fillers (mapv #(parse/parse-string (str % ".clj") (str "(ns display-filler" % ")")) (range 32))
        program (fn [result]
                  (let [library (parse/parse-string
                                 "library.clj"
                                 (str "(ns display-owner (:require [clojure.spec.alpha :as s]))
(s/def ::value string?)
(s/fdef accept :args (s/cat :fields (s/keys :req [::value])) :ret int?)
(defn accept [fields] (count (::value fields)))
(defn leaf [] (accept {::value \"ready\"}) " result ")"))]
                    (check/check-files (into [library reader] fillers)
                                       {::check/parallel-bodies true ::check/diagnostics-only true
                                        :strict-nil true})))]
    (is (empty? (:diagnostics (program "1"))))
    (is (= [["consumer.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics (program "\"one\"")))))))

(deftest waiting-for-a-return-keeps-each-workers-dependencies
  (doseq [second-name [:int :string]]
    (let [entered (CountDownLatch. 1)
          waiting (CountDownLatch. 1)
          release (CountDownLatch. 1)
          waits (IdentityHashMap.)
          pending (AtomicReference.)
          entry (volatile! nil)
          computes (atom 0)
          ctx {:env {} :opts {::check/parallel-bodies true}}
          register (deref #'return-waits/begin-return-wait!)
          compute (fn [_]
                    (when (= 1 (swap! computes inc))
                      (.countDown entered)
                      (.await release 5 TimeUnit/SECONDS))
                    (#'check/inferred-var-result 'lib/input t/unknown (constantly t/unknown)))
          run (fn [name]
                (with-bindings {#'check/*return-waits* waits
                                #'check/*rets* (atom {'lib/input (t/prim name)})}
                  (#'check/memoized-return entry ctx compute pending)))]
      (with-redefs [return-waits/begin-return-wait!
                    (fn [graph current owner]
                      (let [started? (register graph current owner)]
                        (when started? (.countDown waiting))
                        started?))]
        (let [owner (future (run :int))]
          (try
            (is (.await entered 5 TimeUnit/SECONDS))
            (let [contender (future (run second-name))]
              (is (.await waiting 5 TimeUnit/SECONDS))
              (.countDown release)
              (is (= (t/prim :int) (deref owner 5000 :timeout)))
              (is (= (t/prim second-name) (deref contender 5000 :timeout)))
              (is (= (if (= :int second-name) 1 2) @computes)))
            (finally (.countDown release))))))))

(deftest return-waits-reject-a-cycle
  (let [waits (IdentityHashMap.)
        a (Object.)
        b (Object.)
        c (Object.)
        wait! #'return-waits/begin-return-wait!]
    (is (wait! waits a b))
    (is (wait! waits b c))
    (is (false? (wait! waits c a)))
    (is (false? (wait! waits c c)))
    (is (= 2 (.size waits)))))

(deftest concurrent-long-return-inference-preserves-argument-errors
  (let [consumer (parse/parse-string "a.clj" "(ns a (:require [lib :as l]))
(inc (l/value))")
        reader (parse/parse-string "b.clj" "(ns b (:require [lib :as l]))
(str (l/value))")
        fillers (mapv #(parse/parse-string (str % ".clj") (str "(ns concurrent-return-filler" % ")")) (range 32))
        check (fn [value]
                (let [source (str "(ns lib)\n(defn value []\n" (apply str (repeat 17 "  nil\n")) value ")")
                      library (parse/parse-string "lib.clj" source)]
                  (:diagnostics (check/check-files (into [consumer reader library] fillers)
                                                   {::check/parallel-bodies true ::check/diagnostics-only true}))))]
    (is (empty? (check "1")))
    (is (= [["a.clj" 2 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (check "\"one\""))))))

(deftest each-nil-mode-allocates-its-plan-table-on-first-use
  (let [env {:vars {'lib/used {} 'lib/unused {}}}
        plans {false (#'check/function-plans env {})
               true (#'check/function-plans (assoc env :strict-nil true) {})}
        lookup #(check/var-type {:env (assoc env ::check/function-type-plans plans :strict-nil %)} 'lib/used)]
    (with-redefs-fn
      {#'check/shared-function-plan (fn [env _ _ _] (t/prim (if (:strict-nil env) :string :int)))}
      (fn []
        (is (not-any? realized? (vals plans)))
        (is (= (t/prim :int) (lookup false)))
        (is (realized? (plans false)))
        (is (not (realized? (plans true))))
        (is (not (realized? (get @(plans false) 'lib/unused))))
        (is (= (t/prim :string) (lookup true)))
        (is (= (t/prim :int) (lookup false)))))))

(deftest shared-plans-keep-concurrent-call-sites-separate
  (let [lib (parse/parse-string "lib.clj" "(ns lib) (defn pick [r] (or (:v r) 1))")
        clients (mapv (fn [i]
                        (parse/parse-string (str "app" i ".clj")
                                            (str "(ns app" i " (:require [lib :as l]))\n"
                                                 "(inc (l/pick {:v false}))\n"
                                                 "(inc (l/pick {:v :bad}))"))) (range 48))
        files (conj clients lib)]
    (doseq [strict? [true false]]
      (let [opts {::check/diagnostics-only true :strict-nil strict?}
            report (fn [config] (:diagnostics (check/check-files files config)))
            expected (report opts)]
        (is (= 48 (count expected)))
        (is (every? #(and (= "TSP2345" (:code %)) (= 3 (get-in % [:pos :row]))) expected))
        (is (= expected (report (assoc opts ::check/parallel-bodies true))))))))
