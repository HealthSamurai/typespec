(ns typespec.atom-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(defn- checked [source]
  (check/check-files [(parse/parse-string "state.clj"
                       (str "(ns state (:require [clojure.spec.alpha :as s]))\n" source))] {}))

(defn- locations [result]
  (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))

(deftest first-class-deref-checks-reference-contents-and-timeouts
  (let [file (parse/parse-string "cell_reads.clj" "(ns cell-reads (:require [clojure.spec.alpha :as s] [vendor.state :as ext]))
(defn direct {:t/sig '[(t/atom int?) :-> int?]} [cell] (inc @cell))
(defn alias {:t/sig '[(t/atom int?) :-> int?]} [cell]
  (let [read-value deref] (inc (read-value cell))))
(defn composed {:t/sig '[(t/volatile int?) :-> int?]} [cell]
  ((comp inc deref) cell))
(defn mapped {:t/sig '[(s/coll-of (t/atom int?) :kind vector?) :-> any?]} [cells]
  (mapv inc (mapv deref cells)))
(defn wrong {:t/sig '[(t/atom string?) :-> any?]} [cell]
  (let [read-value deref] (inc (read-value cell))))
(defn opaque []
  (let [read-value deref] (inc (read-value (ext/val)))))
(defn wrong-target []
  (let [read-value deref] (read-value :keyword)))
(defn timed []
  (let [read-value deref] (inc (read-value (future 5) 100 0))))
(defn invalid-timeout-value []
  (let [read-value deref] (inc (read-value (future 5) 100 :timeout))))
(defn invalid-arity []
  (let [read-value deref] (read-value (atom 1) 100 0)))")]
    (doseq [strict-nil [false true]]
      (let [result (check/check-files [file] {:strict-nil strict-nil})
            issues (:diagnostics result)]
        (is (= [[10 "TSP2345"] [12 "TSP210-01"] [14 "TSP2345"] [18 "TSP2345"] [20 "TSP2554"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= [:missing-extern "vendor.state/val"]
               ((juxt :reason :symbol) (:unknown-origin (second issues))))))))
  (is (= 2 ((comp inc deref) (volatile! 1))))
  (is (= [1 2] (mapv deref [(atom 1) (atom 2)]))))

(deftest typed-volatiles-check-writes-and-retain-invariant-content-through-aliases
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn counter {:t/sig '[:-> (t/volatile int?)]} [] (volatile! 0))
(defn label {:t/sig '[:-> (t/volatile (s/nilable string?))]} [] (volatile! nil))
(defn numbers {:t/sig '[(t/volatile number?) :-> any?]} [cell] @(identity cell))
(defn bad-init {:t/sig '[:-> (t/volatile string?)]} [] (volatile! 42))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc @(a/counter))
(vreset! (a/counter) 3)
(vreset! (a/counter) \"wrong\")
(vswap! (a/counter) (fn [n] (inc n)))
(vswap! (a/counter) (fn [n] (str n)))
(a/numbers (a/counter))
(let [^clojure.lang.Volatile alias (a/counter)] (vreset! alias \"wrong\"))
(let [cell (a/label) saved @cell]
  (when (string? saved)
    (vreset! cell nil)
    (subs saved 0)
    (subs @cell 0)))
(deref (a/counter) 100 0)
(reset! (a/counter) 1)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 5 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"] ["client.clj" 13 "TSP2531"]
            ["client.clj" 14 "TSP2554"] ["client.clj" 15 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))
    (is (= "(t/volatile int?)" (main/type-at result "client.clj" 2 7)))))

(deftest protocol-reify-initializer-keeps-mutable-content-open
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display (render [this]))
(s/fdef render :args (s/cat :this any?) :ret string?)
(defn initial [] (reify Display (render [_] \"initial\")))
(deftype Alternative [] Display (render [_] \"replacement\"))
(defonce state (atom (initial)))
(s/fdef exact-cell :args (s/cat) :ret (t/atom clojure.lang.IObj))
(defn exact-cell [] (atom (initial)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(reset! a/state (a/->Alternative))
(reset! (a/exact-cell) (a/->Alternative))
(reset! (a/exact-cell) (a/initial))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 2 "TSP210-01"] ["client.clj" 3 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))
    (is (= #{:atom-content} (:reasons (first (:diagnostics result)))))))

(deftest nil-initializers-leave-lazy-cache-content-open
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defonce cached-var (atom nil))
(defn initialize [] (reset! cached-var (requiring-resolve 'clojure.core/map)))
(s/fdef fixed :args (s/cat) :ret (t/atom nil?))
(defn fixed [] (atom nil))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(bound? (a/initialize))
(reset! (a/fixed) 3)
(inc @(atom nil))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 3 "TSP210-01"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 4 "TSP2531"]]
           (locations result))
        (pr-str (:diagnostics result)))
    (is (= #{:atom-content} (:reasons (first (:diagnostics result))))))
  (let [store (atom nil)]
    (is (nil? @store))
    (is (identical? #'map (reset! store #'map)))
    (is (identical? #'map @store))))

(deftest remove-watch-preserves-the-reference-type
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef cell :args (s/cat) :ret (t/atom int?))
(defn cell [] (atom 0))
(defn cleaned [] (remove-watch (cell) :watch))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc @(a/cleaned))
(subs @(a/cleaned) 0)
(remove-watch 42 :invalid)
(remove-watch (a/cell))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]]
           (locations result))
        (pr-str (:diagnostics result))))
  (let [cell (atom 0) calls (atom 0)]
    (add-watch cell :watch (fn [& _] (swap! calls inc)))
    (is (identical? cell (remove-watch cell :watch)))
    (reset! cell 1)
    (is (zero? @calls))))

(deftest add-watch-checks-callbacks-using-atom-content
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef measured :args (s/cat) :ret (t/atom int?))
(defn measured [] (atom 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(add-watch (a/measured) :valid (fn [_ _ old new] (+ old new)))
(add-watch (a/measured) :bad (fn [_ _ old new] (subs new 0)))
(add-watch (a/measured) :arity (fn [_] :value))
(add-watch 42 :reference (constantly nil))
(add-watch (a/measured) :disabled nil)
(inc @(add-watch (a/measured) :valid (constantly nil)))
(defn unknown-cell [initial]
  (add-watch (atom initial) :watch (fn [_ _ _ _] nil)))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2554"] ["client.clj" 5 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result))))
  (let [cell (atom 0)
        observed (atom nil)]
    (is (identical? cell (add-watch cell :disabled nil)))
    (is (identical? cell (add-watch cell :watch (fn [k ref old new] (reset! observed [k ref old new])))))
    (reset! cell 3)
    (is (= [:watch cell 0 3] @observed))))

(deftest atom-constructor-uses-supplied-content-type
  (let [result (checked "(s/def ::cache (s/map-of keyword? string?))
(s/fdef make-cache :args (s/cat) :ret (t/atom ::cache))
(defn make-cache [] (atom {}))
(s/fdef bad-cache :args (s/cat) :ret (t/atom ::cache))
(defn bad-cache [] (atom {:title 42}))
(s/fdef read-count :args (s/cat :cell (t/atom number?)) :ret number?)
(defn read-count [cell] @cell)
(read-count (atom 1))
(let [cell (atom 1)] (read-count cell))")]
    (is (= [["state.clj" 6 "TSP2345"] ["state.clj" 10 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result))))
  (let [errors (atom [])
        ctx {:fail #(swap! errors conj %)}
        ty (t/parse-type ctx '(t/atom (s/nilable int?)))
        integer (t/parse-type ctx '(t/atom int?))
        number (t/parse-type ctx '(t/atom number?))]
    (is (= "(t/atom (s/nilable int?))" (t/show ty)))
    (is (= [:proved :mismatch :mismatch]
           (mapv (comp :status #(apply t/contract-sub-result %))
                 [[integer integer] [integer number] [number integer]])))
    (t/parse-type ctx '(t/atom int? string?))
    (is (= ['(t/atom int? string?)] @errors))))

(deftest atom-references-retain-invariant-types-across-namespaces
  (let [provider (parse/parse-string "cache.clj"
                   "(ns cache (:require [clojure.spec.alpha :as s]))
(defonce store (atom {}))
(s/def ::content (s/map-of keyword? string?))
(s/fdef make-typed :args (s/cat) :ret (t/atom ::content))
(defn make-typed [] (atom {}))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [cache :as c] [clojure.spec.alpha :as s]))
(s/fdef put :args (s/cat :cell (t/atom (s/map-of keyword? string?))) :ret map?)
(defn put [cell] (swap! cell assoc :name \"value\"))
(put (c/make-typed))
(put c/store)
(swap! c/store assoc :name \"value\")
(let [alias c/store] (swap! alias (fn [_] 42)))
(deref c/store)
@c/store")
        result (check/check-files [client provider] {})]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))
    (is (= ["map?" "map?"] (mapv #(main/type-at result "client.clj" % 1) [8 9])))
    (is (= (:diagnostics result) (:diagnostics (check/check-files [provider client] {}))))))

(deftest atom-writes-check-aliases-and-update-functions
  (let [r (checked "(let [cell (atom 0), alias cell]
  (reset! alias 3)
  (reset! alias \"wrong\")
  (swap! cell inc)
  (swap! cell (fn [n x] (+ n x)) 2)
  (swap! cell (fn [_] \"wrong\"))
  (swap! cell (fn [n] n) 1))
(s/fdef update-cache :args (s/cat :cell (t/atom (s/map-of keyword? string?))) :ret any?)
(defn update-cache [cell] (swap! cell assoc :name 42))
(s/fdef update-inline :args (s/cat :cell (t/atom (s/map-of keyword? string?))) :ret any?)
(defn update-inline [cell] (swap! cell (fn [m] (assoc m :name 42))))
(let [cell (atom [1])] (swap! cell assoc 0 \"wrong\"))
(let [swap! str] (swap! (atom 0) \"local\"))")]
    (is (= [["state.clj" 4 "TSP2345"] ["state.clj" 7 "TSP2345"]
            ["state.clj" 8 "TSP2554"] ["state.clj" 10 "TSP2345"]
            ["state.clj" 12 "TSP2345"] ["state.clj" 13 "TSP2345"]]
           (locations r))
        (pr-str (:diagnostics r)))))

(deftest dereference-narrowing-applies-to-a-snapshot
  (let [r (checked "(s/def ::content (s/or :text string? :count int?))
(s/fdef snapshot :args (s/cat :cell (t/atom ::content)) :ret string?)
(defn snapshot [cell]
  (let [old @cell]
    (if (string? old) (do (reset! cell 42) (subs old 1)) \"\")))
(s/fdef reread :args (s/cat :cell (t/atom ::content)) :ret string?)
(defn reread [cell]
  (if (string? @cell) (subs @cell 1) \"\"))
(s/fdef update-cell :args (s/cat :cell (t/atom ::content)) :ret any?)
(defn update-cell [cell] (swap! cell inc))
(s/fdef maybe-atom :args (s/cat :cell (s/nilable (t/atom int?))) :ret any?)
(defn maybe-atom [cell] @cell)")]
    (is (= [["state.clj" 9 "TSP2345"] ["state.clj" 11 "TSP2345"] ["state.clj" 13 "TSP2531"]]
           (locations r))
        (pr-str (:diagnostics r)))))

(deftest atom-value-pairs-and-compare-and-set-use-the-write-contract
  (let [r (checked "(s/fdef replace-count :args (s/cat :cell (t/atom int?)) :ret (s/tuple int? #{7}))
(defn replace-count [cell] (reset-vals! cell 7))
(s/fdef increment-count :args (s/cat :cell (t/atom int?)) :ret (s/tuple int? int?))
(defn increment-count [cell] (swap-vals! cell + 7))
(s/fdef compare-count :args (s/cat :cell (t/atom int?)) :ret boolean?)
(defn compare-count [cell] (compare-and-set! cell :different 7))
(let [cell (atom 0), alias cell]
  (reset-vals! alias \"bad\")
  (swap-vals! alias (fn [_] \"bad\"))
  (compare-and-set! alias 0 \"bad\"))
(swap-vals! (atom 1) (fn [n] n) 1)
(compare-and-set! (atom 1) 1)
(reset-vals! 42 {})
(let [compare-and-set! str] (compare-and-set! \"custom\"))
(s/fdef abort-update :args (s/cat :cell (t/atom int?)) :ret string?)
(defn abort-update [cell] (swap-vals! cell (fn [_] (throw (Exception.)))))")]
    (is (= [["state.clj" 9 "TSP2345"] ["state.clj" 10 "TSP2345"] ["state.clj" 11 "TSP2345"]
            ["state.clj" 12 "TSP2554"] ["state.clj" 13 "TSP2554"] ["state.clj" 14 "TSP2345"]]
           (locations r))
        (pr-str (:diagnostics r)))))

(deftest inferred-record-cell-content-preserves-the-record-class
  (let [result (checked "(defrecord Cursor [^long index])
(defn advance [^Cursor cursor ^long n] (Cursor. (+ (.-index cursor) n)))
(let [state (atom (Cursor. 0))]
  (swap! state advance 1)
  (swap! state assoc :index 2)
  (advance @state 3)
  (reset! state {:index 4}))
(swap! (atom {:index 0}) advance 1)")]
    (is (= [["state.clj" 8 "TSP2345"] ["state.clj" 9 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))))
