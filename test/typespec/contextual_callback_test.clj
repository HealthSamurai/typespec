(ns typespec.contextual-callback-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(def ^:private spec-source
  "(ns callbacks (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/def ::on-name (s/fspec :args (s/cat :name string?) :ret string?))
(s/fdef use-name :args (s/cat :f ::on-name) :ret string?)
(defn use-name [f] (f \"Ada\"))\n")

(defn- check-source
  ([source] (check-source source {}))
  ([source opts]
   (check/check-files [(parse/parse-string "callbacks.clj" (str spec-source source))] opts)))

(defn- codes [result] (mapv :code (:diagnostics result)))

(deftest successful-vector-reads-prove-the-same-position-only
  (let [source "(defn invoke {:t/sig '[(s/coll-of (s/nilable fn?) :kind vector?) :-> any?]} [xs]
  (when (nth xs 0) ((xs 0) 1))
  (when (xs 0) ((nth xs 0 nil) 1))
  (when (some? (get-in xs [0])) ((first xs) 1))
  (when (first xs) ((get-in xs [0]) 1))
  (when (xs 1) ((first xs) 1))
  (when (get-in xs [0] true) ((first xs) 1))
  (when (some? (nth xs 0 identity)) ((xs 0) 1)))"
        issues (:diagnostics (check-source source))]
    (is (= [[10 "TSP2531"] [11 "TSP2531"] [12 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nullable-vector-read-evidence-is-specific-to-binding-and-index
  (let [source "(defn run-at {:t/sig '[(s/coll-of (s/nilable fn?) :kind vector?)
                                 (s/coll-of (s/nilable fn?) :kind vector?) boolean? :-> any?]} [xs ys flag]
  (when (some? (first xs)) ((nth xs 0 nil) 1))
  (when (second xs) ((get xs 1) 1))
  (when-let [f (get xs 0)] ((first xs) 1))
  (when (some? (nth xs 1 nil)) ((second xs) 1))
  (when (first xs) ((second xs) 1))
  (when (first xs) ((first ys) 1))
  (when (first xs) (let [xs ys] ((first xs) 1)))
  (when (or (first xs) flag) ((first xs) 1))
  (when (some? (nth xs 0 identity)) ((first xs) 1))
  (let [first (constantly identity)] (when (first xs) ((nth xs 0 nil) 1))))"
        issues (:diagnostics (check-source source))]
    (is (= (mapv #(vector % "TSP2531") (range 11 17))
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nullable-callables-without-arity-information
  (doseq [predicate ["fn?" "ifn?"]]
    (let [source (str "(defn invoke-one {:t/sig '[(s/nilable " predicate ") :-> any?]} [f]
  (when (some? f) (f {}))
  (f {}))")
          issues (:diagnostics (check-source source))]
      (is (= [["TSP2531" "f may be nil" 4]]
             (mapv (juxt :code :message (comp :col :pos)) issues))
          (pr-str [predicate issues])))))

(deftest nonempty-validator-sequence-can-still-have-a-nil-element
  (doseq [element ["fn?" "(s/nilable fn?)"]
          guard ["(nil? (seq validators))" "(not (some? (not-empty validators)))" "(empty? validators)"]]
    (let [source (str "(defn validate {:t/sig '[(s/coll-of " element " :kind vector?) :-> any?]} [xs]
  (loop [validators xs]
    (cond " guard " true
          ((nth validators 0 nil) 1) (recur (rest validators))
          :else false)))")
          issues (:diagnostics (check-source source))]
      (is (= (if (= element "fn?") [] [["TSP2531" "(nth validators 0 nil) may be nil"]])
             (mapv (juxt :code :message) issues))
          (pr-str [element guard issues]))))
  (is (= ["TSP2531"]
         (codes (check-source "(defn test-empty {:t/sig '[(s/coll-of fn? :kind vector?) :-> any?]} [xs]
  (when (some? (empty? xs)) ((nth xs 0 nil) 1)))"))))
  (is (= ["TSP2531"]
         (codes (check-source "(defn shadowed {:t/sig '[(s/coll-of fn? :kind vector?) :-> any?]} [xs]
  (let [seq (constantly true)]
    (when (some? (seq xs)) ((nth xs 0 nil) 1))))"))))
  (is (thrown? NullPointerException ((nth [nil] 0 nil) 1))))

(deftest loop-widening-preserves-guarded-nonempty-tails
  (let [result (check-source "
(defn present {:t/sig '[number? :-> string?]} [n]
  (loop [n n [[unit divisor] & more] [[:a 1] [:b 2] [:c 3] [:d 4] [:e 5] [:f 6] [:g 7] [:h 8] [:i 9]]]
    (if (and (> n divisor) (seq more))
      (recur (/ n divisor) more)
      (name unit))))
(defn absent {:t/sig '[number? :-> string?]} [n]
  (loop [n n [[unit divisor] & more] [[:a 1] [:b 2] [:c 3] [:d 4] [:e 5] [:f 6] [:g 7] [:h 8] [:i 9]]]
    (if (> n divisor)
      (recur (/ n divisor) more)
      (name unit))))" {:strict-nil true})]
    (is (= [[13 "TSP2531" [0 1]] [14 "TSP2531" [0 1]] [15 "TSP2531" [0 0]]]
           (mapv (juxt (comp :row :pos) :code :binding-path) (:diagnostics result))))))

(deftest growing-conj-accumulators-preserve-element-types
  (let [source (fn [item callback]
                 (str "
(defn path {:t/sig '[int? :-> (s/coll-of int?)]} [x]
  (loop [i x path '(1)] (if (pos? i) (recur (dec i) (conj path " item ")) path)))
(defn mixed {:t/sig '[(s/coll-of int?) :-> (s/coll-of int?)]} [xs]
  (reduce (fn [acc x] (if (odd? x) (conj acc " item ") (concat acc [x]))) [] xs))
(defn optional {:t/sig '[(s/coll-of int?) :-> any?]} [xs]
  (reduce (fn [[acc] x] [(when (odd? x) (conj acc x))]) [[]] xs))
(defn split {:t/sig '[(s/coll-of int?) :-> any?]} [xs]
  (let [m (reduce (fn [acc x] (if (odd? x) (update acc :a conj x) (update acc :b conj (str x))))
                  {:a [] :b []} xs)]
    (mapv inc (:a m))
    (mapv " callback " (:b m))))"))]
    (doseq [strict-nil [false true]]
      (let [opts {:strict-nil strict-nil}
            ok (check-source (source "x" "str") opts)
            bad (check-source (source "(str x)" "inc") opts)]
        (is (empty? (:diagnostics ok)))
        (is (= [[7 "TSP2322"] [9 "TSP2322"] [16 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) (:diagnostics bad))))
        (is (= "inc takes number?, but gets string?" (-> bad :diagnostics last :message)))))))

(deftest conj-visits-every-item-and-respects-each-branch-insertion-order
  (let [ok (check-source "
(defn both [x] (let [c conj] (inc (first (c (if x #{1} #{2}) 3)))))
(defn list-first [x] (let [c conj] (inc (first (c (if x '(\"x\") [2]) 1)))))
(defn vector-first [x] (let [c conj] (inc (first (c (if x [2] '(\"x\")) 1)))))
(let [c conj] (inc (first (c '(\"x\") \"s\" 1))))
(let [c conj] (subs (second (c '(\"x\") 1)) 0))
(defn open [x] (conj x (inc 1)))")
        bad (check-source "
(defn mixed [x] (let [c conj] (inc (first (c (if x #{1} #{\"x\"}) 3)))))
(defn reverse-mixed [x] (let [c conj] (inc (first (c (if x #{\"x\"} #{1}) 3)))))
(defn list-first [x] (let [c conj] (inc (first (c (if x '(\"x\") [2]) \"s\")))))
(defn vector-first [x] (let [c conj] (inc (first (c (if x [2] '(\"x\")) \"s\")))))
(let [c conj] (inc (first (c '(\"x\") 1 \"s\"))))
(let [c conj] (inc (second (c '(\"x\") 1))))
(defn open [x] (conj x (inc \"s\")))")]
    (is (empty? (:diagnostics ok)))
    (is (= (range 6 13) (mapv (comp :row :pos) (:diagnostics bad))))
    (is (= (repeat 7 "TSP2345") (codes bad)))))

(deftest map-writers-preserve-keys-and-positions-as-function-values
  (doseq [strict-nil [false true]]
    (let [opts {:strict-nil strict-nil}
          ok (check-source "
(let [a assoc] (inc (:k (a {} :k 1))))
(let [a assoc] (inc (:a (a nil :k \"x\" :a 2))))
(let [a assoc] (inc (second (a [\"s\" \"x\"] 1 3))))
(inc (:k ((partial assoc {} :k) 1)))
(let [a assoc-in] (inc (get-in (a {} [:a :k] 2) [:a :k])))
(inc (get-in ((partial assoc-in {} [:a :k]) 2) [:a :k]))
(inc (:k (:m (update {:m {}} :m assoc :k 2))))
(let [a assoc-in] (inc (get-in (a {:v [\"s\"]} [:v 0] 2) [:v 0])))
(let [assoc str] (subs (assoc \"x\" 2) 0))
(let [h hash-map] (inc (:k (h :k \"old\" :k 1))))
(inc (:k ((partial hash-map :k) 1)))
(let [a assoc] (inc (:k (apply a {} [:k 2]))))
(let [h array-map] (inc (:k (h :k 1))))" opts)
          bad (check-source "
(let [a assoc] (inc (:k (a {} :k \"x\"))))
(let [a assoc] (inc (:a (a nil :k 1 :a \"x\"))))
(let [a assoc] (inc (second (a [1 1] 1 \"x\"))))
(inc (:k ((partial assoc {} :k) \"s\")))
(let [a assoc-in] (inc (get-in (a {} [:a :k] \"x\") [:a :k])))
(inc (get-in ((partial assoc-in {} [:a :k]) \"x\") [:a :k]))
(inc (:k (:m (update {:m {}} :m assoc :k \"x\"))))
(let [a assoc-in] (inc (get-in (a {:v [1]} [:v 0] \"x\") [:v 0])))
(let [a assoc] (a {} :bad))
(let [a assoc] (a {} :bad 3 :extra))
(let [a assoc] (a 4 :a 1))
(let [a assoc-in] (a {} 4 2))
(let [a assoc-in] (a {} [:a]))
(let [h hash-map] (inc (:k (h :k 1 :k \"new\"))))
(inc (:k ((partial hash-map :k) \"bad\")))
(let [a assoc] (inc (:k (apply a {} [:k \"bad\"]))))
(let [h array-map] (inc (:k (h :k \"bad\"))))
(let [h hash-map] (h :k))" opts)]
      (is (empty? (:diagnostics ok)))
      (is (= (range 6 24) (map (comp :row :pos) (:diagnostics bad))))
      (is (= (concat (repeat 8 "TSP2345") ["TSP2554" "TSP2554" "TSP2345" "TSP2345" "TSP2554"]
                     (repeat 4 "TSP2345") ["TSP2554"])
             (codes bad))))))

(deftest indirect-collection-errors-point-to-the-supplied-arguments
  (let [bad (check-source "
(s/def ::id int?)
(let [f assoc] (f {} ::id \"bad\"))
(let [f assoc-in] (f {} [:sub ::id] \"bad\"))
(let [f hash-map] (f ::id \"bad\"))
(let [f array-map] (f ::id \"bad\"))
((partial assoc {} ::id) \"bad\")
((partial assoc-in {} [:sub ::id]) \"bad\")
((partial hash-map ::id) \"bad\")
(let [f assoc] (f 3 :a 1))
(let [f assoc-in] (f {} 3 2))
(let [f assoc] (apply f {} [::id \"bad\"]))
(let [f conj] (f 3 :a))
(let [f conj] (f {} [:a 1 2]))
(let [f dissoc] (f 3 :a))")
        ok (check-source "
(s/def ::id int?)
(let [f assoc] (f {} ::id 2))
(let [f assoc-in] (f {} [:sub ::id] 2))
(let [f hash-map] (f ::id 2))
(let [f array-map] (f ::id 2))
((partial assoc {} ::id) 2)
((partial assoc-in {} [:sub ::id]) 2)
((partial hash-map ::id) 2)
(let [f assoc] (f {} :a 1))
(let [f assoc-in] (f {} [:k] 2))
(let [f assoc] (apply f {} [::id 2]))
(let [f conj] (f [] :a))
(let [f conj] (f {} [:a 1]))
(let [f dissoc] (f {} :a))")]
    (is (empty? (:diagnostics ok)))
    (is (= (map vector (range 7 20) [27 37 27 28 26 36 26 19 25 34 18 21 20])
           (map (juxt (comp :row :pos) (comp :col :pos)) (:diagnostics bad))))))

(deftest indirect-map-writes-check-key-contracts-and-ignore-representative-spread-parity
  (let [r (check-source "
(s/def ::k int?)
(let [h hash-map] (h ::k 1))
(let [h hash-map] (h ::k \"bad\"))
(let [h assoc] (h {} ::k \"bad\"))
(let [h assoc-in] (h {} [:a ::k] \"bad\"))
(let [h assoc] (inc (:k (reduce-kv h {} {:k \"bad\"}))))
(let [h assoc] (inc (:k (reduce-kv h {} {:k 1}))))
(inc (:k ((comp identity assoc) {} :k \"bad\")))
(inc (:k ((comp identity hash-map) :k \"bad\")))
(inc (:k ((partial (partial assoc {}) :k) \"bad\")))
(inc (:k ((partial (partial assoc {}) :k) 2)))
(defn open {:t/sig '[(s/coll-of int? :kind vector?) :-> any?]} [xs]
  (let [a assoc h hash-map]
    (apply a {} :k 1 xs)
    (apply h :k 1 xs)))")]
    (is (= (concat (repeat 3 "TSP2322") (repeat 4 "TSP2345")) (codes r)))
    (is (= [8 9 10 11 13 14 15] (map (comp :row :pos) (:diagnostics r))))))

(deftest conj-preserves-collection-shapes-as-a-function-value
  (doseq [strict-nil [false true]]
    (let [opts {:strict-nil strict-nil}
          ok (check-source "
(def values (atom #{}))
(swap! values conj :a)
(let [c conj] (inc (second (c [\"a\"] 2))))
(let [c conj] (inc (c 4)))
(inc (first ((partial conj []) 1)))
(inc (second (:k (update {:k [\"s\"]} :k conj 2))))
(inc (first (:k (update {} :k conj 2))))
(let [c conj] (inc (:k (c {} [:k 3]))))
(let [conj str] (subs (conj 1 2) 0))
(defn add {:t/sig '[(t/atom (s/coll-of int? :kind vector?)) :-> any?]} [xs] (swap! xs conj 1))
(let [c conj] (inc (first (c nil \"s\" 3))))
(let [c conj] (inc (second (c (c) \"s\" 3))))" opts)
          bad (check-source "
(let [c conj] (inc (second (c [:a] \"x\"))))
(let [c conj] (c 4 :x))
(inc (first ((partial conj []) \"x\")))
(inc (second (:k (update {:k [1]} :k conj \"x\"))))
(inc (first (:k (update {} :k conj \"x\"))))
(let [c conj] (inc (:k (c {} [:k \"s\"]))))
(let [c conj] (c {} [:k :a :v]))
(conj 42 :x)
(defn add {:t/sig '[(t/atom (s/coll-of int? :kind vector?)) :-> any?]} [xs] (swap! xs conj :wrong))
(let [c conj] (inc (first (c nil 3 \"s\"))))
(let [c conj] (inc (second (c (c) 3 \"s\"))))
(conj 2 (inc \"s\"))" opts)]
      (is (empty? (:diagnostics ok)))
      (is (= (conj (vec (range 6 18)) 17) (mapv (comp :row :pos) (:diagnostics bad))))
      (is (= (repeat 13 "TSP2345") (codes bad))))))

(deftest comp-uses-vector-positions-and-map-defaults
  (let [ok (check-source "
(defn colors [] [\"red\" \"blue\"])
(defn pick [xs] (map (comp (colors) #(mod % 2) hash) xs))
(inc ((comp identity [1 \"s\"]) 0))
(subs ((comp [\"a\" 42] (constantly 0)) :ignored) 0)
(inc ((comp inc {:a 1}) :a))
(inc ((comp inc {:a \"x\"}) :b 2))
(subs ((comp {:a \"x\"} (constantly :a)) 1) 0)")
        bad (check-source "
(inc ((comp identity [1 \"s\"]) 1))
(inc ((comp [\"a\" 42] (constantly 0)) :ignored))
((comp identity [1 \"s\"]) 2)
((comp identity [1 \"s\"]) :bad)
((comp identity [1 \"s\"]) 1 :extra)
((comp inc {:a \"x\"}) :a)
(inc ((comp identity {:a 1}) :b \"x\"))
(inc ((comp {:a \"x\"} (constantly :a)) 1))
(defrecord Row [k])
((comp inc (->Row 2)) :k)")]
    (is (empty? (codes ok)) (pr-str (:diagnostics ok)))
    (is (= ["TSP2345" "TSP2345" "TSP330-02" "TSP2345" "TSP2554"
            "TSP2345" "TSP2345" "TSP2345" "TSP2345"] (codes bad))
        (pr-str (:diagnostics bad)))
    (is (= "s" ((comp identity [1 "s"]) 1)))
    (is (= 3 ((comp inc {:a "x"}) :b 2)))))

(deftest comp-reports-an-unchecked-vector-index-once
  (let [result (check-source "
(defn untyped [x] x)
(defn intermediate [x] ((comp [1 2] untyped) x))
(defn initial [x] ((comp inc [1 2]) x))")]
    (is (= ["TSP210-01" "TSP210-01"] (codes result)) (pr-str (:diagnostics result)))))

(deftest every-lookup-requires-the-same-map-and-key-collection
  (let [source (parse/parse-string "lookup.clj" "(ns lookup (:require [clojure.spec.alpha :as s]))
(defn takes {:t/sig '[(s/coll-of int? :kind vector?) :-> int?]} [xs] (count xs))
(defn good {:t/sig '[(s/map-of keyword? (s/nilable int?)) (s/coll-of keyword? :kind vector?) :-> any?]} [m ks]
  (when (every? m ks)
    (takes (mapv (comp identity m) ks))
    (takes (mapv m ks)))
  (when-not (not-every? m ks) (takes (mapv m ks))))
(defn unsure {:t/sig '[(s/map-of keyword? int?) t/unknown :-> any?]} [m ks]
  (when (every? m ks)
    (takes (mapv (comp identity m) ks))))
(defn bad {:t/sig '[(s/map-of keyword? int?) (s/coll-of keyword? :kind vector?) :-> any?]} [m ks]
  (takes (mapv (comp identity m) ks))
  (when (every? m ks)
    (let [m {:x 1}] (takes (mapv (comp identity m) ks)))
    (let [ks [:missing]] (takes (mapv (comp identity m) ks))))
  (when-not (every? m ks)
    (takes (mapv (comp identity m) ks)))
  (when (or (every? m ks) (seq ks)) (takes (mapv m ks))))
(defn direct {:t/sig '[(s/map-of keyword? string?) t/unknown :-> any?]} [m ks]
  (when (every? m ks)
    (takes (mapv m ks))))")
        result (check/check-files [source] {})]
    (is (= [[10 "TSP210-01"] [12 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"]
            [17 "TSP2345"] [18 "TSP2345"] [21 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "ks" (get-in result [:diagnostics 0 :unknown-origin :symbol])))))

(deftest partial-captures-lookup-arguments-and-leaves-an-optional-default
  (let [ok (check-source "
(inc ((partial [1 \"x\"] 0)))
(subs ((partial [1 \"x\"] 1)) 0)
(inc ((partial {:a 1} :a)))
(inc ((partial {:a \"x\"} :b) 2))
(inc ((partial :key {:key 1})))
(inc ((partial :key {} 1)))
(inc ((partial #{1 2} 1)))
(let [m {:a 1} p (partial m :a)] (inc (p \"x\")))
(let [k :a f (partial k {:a 1})] (inc (f)))")
        bad (check-source "
(inc ((partial [1 \"x\"] 1)))
((partial [1 \"x\"] 2))
((partial [1 \"x\"] :bad))
((partial [1 \"x\"] 0) 1)
(inc ((partial {:a \"x\"} :a)))
(inc ((partial {:a \"x\"} :b) \"x\"))
(inc ((partial :key {:key \"x\"})))
(inc ((partial :key {} \"x\")))
(inc ((partial #{\"x\"} \"x\")))
((partial #{1 2} 1) 2)
((partial {:a 1} :a 1 2))")]
    (is (empty? (codes ok)) (pr-str (:diagnostics ok)))
    (is (= ["TSP2345" "TSP330-02" "TSP2345" "TSP2554" "TSP2345" "TSP2345"
            "TSP2345" "TSP2345" "TSP2345" "TSP2554" "TSP2554"] (codes bad))
        (pr-str (:diagnostics bad)))
    (is (= 2 ((partial {:a "x"} :b) 2)))
    (is (nil? ((partial :a {:a nil}) 2)))
    (is (thrown? IndexOutOfBoundsException ((partial [1 "x"] 2))))))

(deftest partial-lookup-defaults-apply-only-to-absent-keys
  (let [result (check-source "
(let [m {:a nil :b false}
      get-a (partial m :a)
      get-b (partial :b m)
      get-c (partial :c m)
      fallback (partial get-c 42)]
  (inc (fallback))
  (inc (get-b 1))
  (inc (get-a 1))
  (subs (fallback) 0))
(let [get-value (partial :v {:v 10})] (inc (apply get-value [])))
((partial {:x 1} :x) 1 2)
(let [get-value (partial :v {:v nil})] (inc (get-value 42)))" {:strict-nil true})]
    (is (= ["TSP2345" "TSP2531" "TSP2345" "TSP2554" "TSP2531"] (codes result))
        (pr-str (:diagnostics result)))))

(deftest map-uses-a-callbacks-return-only-spec
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defmulti render class)
(defmethod render java.lang.Long [x] (str x))
(s/fdef render :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (first (mapv a/render [1 2])))
(inc (first (mapv a/render [1 2])))
(str/upper-case (first (map a/render [1 2])))
(let [f a/render] (inc (first (map f [1 2]))))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest tuple-filter-predicates-refine-accepted-positions
  (let [file (parse/parse-string "pairs.clj" "(ns pairs (:require [clojure.spec.alpha :as s]))
(s/def ::pairs (s/coll-of (s/tuple (s/nilable string?) (s/nilable int?)) :kind vector?))
(defn selected {:t/sig '[::pairs :-> any?]} [pairs]
  (mapv (fn [[text n]] (subs text n))
        (filter (fn [[text n]] (and (some? text) (some? n))) pairs)))
(defn rejected {:t/sig '[::pairs :-> any?]} [pairs]
  (mapv (fn [[text n]] (subs text n))
        (remove (fn [[text n]] (and (some? text) (some? n))) pairs)))
(defn guarded-wrong-type {:t/sig '[::pairs :-> any?]} [pairs]
  (mapv (fn [[text n]] (subs n text))
        (filter (fn [[text n]] (and (some? text) (some? n))) pairs)))
(defn checked-prefix {:t/sig '[::pairs (t/fn [string? :-> boolean?]) :-> any?]} [pairs pred]
  (mapv (fn [[text _]] (subs text 0))
        (filter (fn [[text n]] (and (some? text) (pred text))) pairs)))
(defn unresolved-rejection {:t/sig '[::pairs (t/fn [string? :-> boolean?]) :-> any?]} [pairs pred]
  (mapv (fn [[text _]] (subs text 0))
        (remove (fn [[text n]] (and (some? text) (pred text))) pairs)))
(defn aliased-predicate {:t/sig '[::pairs :-> any?]} [pairs]
  (let [present? (fn [[text n]] (and (some? text) (some? n)))]
    (mapv (fn [[text n]] (subs text n)) (filter present? pairs))))
(defn transduced {:t/sig '[::pairs :-> any?]} [pairs]
  (into []
        (comp (filter (fn [[text n]] (and (some? text) (some? n))))
              (map (fn [[text n]] (subs text n))))
        pairs))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2531"] [7 "TSP2531"] [10 "TSP2345"] [10 "TSP2345"] [16 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [items [["str" 1] [nil 1] ["text" nil]]
        present? (fn [[text n]] (and (some? text) (some? n)))]
    (is (= ["tr"] (mapv (fn [[text n]] (subs text n)) (filter present? items))))
    (is (= [[nil 1] ["text" nil]] (vec (remove present? items))))))

(deftest into-contextualizes-direct-map-and-filter-transducers
  (let [forms ["(into [] (map str) [1 2])"
               "(into [:seed] (clojure.core/map #(str/upper-case %)) [\"abc\"])"
               "(into #{} (filter string?) [\"abc\" 42])"
               "(into [] (filter #(when (string? %) %)) [\"abc\" 42])"
               "(into [] (filter (fn [_] false)) [1 2])"
               "(into [] (map :name) [])"
               "(into [] (map (fn [{:keys [name]}] (str name))) nil)"]
        result (check-source (str/join "\n" forms))
        start (inc (count (str/split-lines spec-source)))]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of string? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of (t/or keyword? string?) :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of string? :kind set? :max-count 2)"
            "(s/coll-of string? :kind vector? :max-count 2)"
            "(s/coll-of t/never :kind vector?)"
            "(s/coll-of t/never :kind vector?)"
            "(s/coll-of t/never :kind vector?)"]
           (mapv #(main/type-at result "callbacks.clj" % 1) (range start (+ start (count forms))))))))

(deftest transduce-checks-initialization-stepping-and-completion
  (let [rf (parse/parse-string "rf.clj" "(ns rf)
(defn aggregate
  {:t/sig '(t/fn ([:-> int?] [int? :-> string?] [int? int? :-> int?]))}
  ([] 10)
  ([x] (str x))
  ([x y] (+ x y)))
(defn step-only {:t/sig '[int? int? :-> int?]} [x y] (+ x y))
(defn no-init {:t/sig '(t/fn ([int? :-> string?] [int? int? :-> int?]))}
  ([x] (str x))
  ([x y] (+ x y)))")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [rf :as r]))
(s/fdef sum-lines :args (s/cat :xs (s/coll-of string? :kind vector?)) :ret string?)
(defn sum-lines [xs] (transduce (map count) r/aggregate xs))
(subs (transduce (map count) r/no-init 0 []) 0)
(inc (transduce (map count) r/aggregate [\"ab\" \"c\"]))
(transduce (map str) r/aggregate 0 [1])
(transduce (map count) r/step-only 0 [])
(transduce (map count) r/no-init [])
(transduce (map inc) r/aggregate)
(transduce (map inc) r/aggregate 0 :bad)
(subs (transduce (comp (map count) (filter pos?))
                 (fn ([] 10) ([a] (str (inc a))) ([a x] (+ a x))) [\"abc\" \"\"]) 0)
(subs (transduce identity (fn ([] 0) ([a] (str (inc a))) ([a x] (reduced (+ a x)))) [1 2 3]) 0)
(subs (transduce (map (fn [[_ value]] (count value))) r/aggregate {:a \"good\"}) 0)
(subs (transduce (take 0) r/no-init 0 [\"never passed to step\"]) 0)")
        diagnostics (:diagnostics (check/check-files [client rf] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2554"] ["client.clj" 8 "TSP2554"]
            ["client.clj" 9 "TSP2554"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [rf (fn ([] 10) ([acc] (str acc)) ([acc x] (+ acc x)))
        early (fn ([] 0) ([acc] (str acc)) ([acc x] (reduced (+ acc x))))]
    (is (= "13" (transduce (map count) rf ["ab" "c"])))
    (is (= "0" (transduce (map count) rf 0 [])))
    (is (= "1" (transduce identity early [1 2 3])))
    (is (thrown? clojure.lang.ArityException (transduce (map count) (fn [a x] (+ a x)) 0 [])))))

(deftest completing-checks-only-the-selected-reducer-phase
  (let [rf (parse/parse-string "rf.clj" "(ns rf (:require [clojure.spec.alpha :as s]))
(defn plus {:t/sig '(t/fn ([:-> int?] [int? int? :-> int?]))}
  ([] 0)
  ([x y] (+ x y)))
(s/fdef two-only :args (s/cat :x int? :y int?) :ret int?)
(defn two-only [x y] (+ x y))
(s/fdef finish :args (s/cat :n int?) :ret string?)
(defn finish [n] (str n))
(s/fdef trim :args (s/cat :text string?) :ret string?)
(defn trim [text] (subs text 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [rf :as r]))
(s/fdef label :args (s/cat :xs (s/coll-of int? :kind vector?)) :ret string?)
(defn label [xs] (transduce (map inc) (completing r/plus r/finish) xs))
(subs ((completing r/plus r/finish) 1) 0)
(subs (transduce identity (completing r/plus r/finish) 0 []) 0)
(inc (transduce (filter pos?) (completing r/two-only) 0 [1 2]))
(inc (transduce (map inc) (completing r/plus r/finish) [1 2]))
(transduce identity (completing r/two-only) [1])
(transduce (map str) (completing r/plus r/finish) 0 [1])
(transduce (map inc) (completing r/plus r/trim) 0 [1])
((completing r/plus r/finish) 1 2 3)
(completing)
(transduce identity (completing 1) 0 [1])
(transduce identity (completing r/two-only 1) 0 [])
(transduce identity (completing nil) :safe [])
(subs (transduce (map count) (completing (fn [a x] (+ a x)) str) 0 [\"abc\"]) 0)
(inc (first (transduce (map count) (completing conj) [] [\"abc\"])))")
        diagnostics (:diagnostics (check/check-files [client rf] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2554"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"]
            ["client.clj" 11 "TSP2554"] ["client.clj" 12 "TSP2554"]
            ["client.clj" 13 "TSP2345"] ["client.clj" 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= "5" (transduce (map inc) (completing + str) [1 2])))
  (is (= 5 (transduce (map inc) (completing (fn [a x] (+ a x))) 0 [1 2])))
  (is (= :safe (transduce identity (completing nil) :safe [])))
  (is (thrown? clojure.lang.ArityException (transduce identity (completing (fn [a x] (+ a x))) [1]))))

(deftest transduce-map-predicate-proves-the-step-key-has-a-truthy-value
  (let [source "(ns filtered (:require [clojure.spec.alpha :as s]))
(s/def ::names (s/map-of keyword? (t/or string? nil? false?)))
(s/def ::keys (s/coll-of keyword? :kind vector?))
(defn selected {:t/sig '[::names ::keys :-> string?]} [labels keys]
  (transduce (filter labels) (completing (fn [acc k] (str acc (subs (get labels k :fallback) 0)))) \"\" keys))
(defn unfiltered {:t/sig '[::names ::keys :-> string?]} [labels keys]
  (transduce (filter keyword?) (completing (fn [acc k] (str acc (subs (get labels k) 0)))) \"\" keys))
(defn different-map {:t/sig '[::names ::names ::keys :-> string?]} [labels other keys]
  (transduce (filter labels) (completing (fn [acc k] (str acc (subs (get other k) 0)))) \"\" keys))
(defn transformed {:t/sig '[::names ::keys :-> string?]} [labels keys]
  (transduce (comp (filter labels) (map (constantly :other)))
             (completing (fn [acc k] (str acc (subs (get labels k) 0)))) \"\" keys))
(defn rebound {:t/sig '[::names ::keys :-> string?]} [labels keys]
  (transduce (filter labels)
             (completing (fn [acc k] (let [k :other] (str acc (subs (get labels k) 0))))) \"\" keys))
(defn recurs {:t/sig '[::names ::keys :-> string?]} [labels keys]
  (transduce (filter labels) (completing (fn [acc k] (if (= k :other) (str acc (subs (get labels k) 0))
                                                       (recur acc :other)))) \"\" keys))"
        file (parse/parse-string "filtered.clj" source)]
    (doseq [opts [{} {:strict-nil true}]]
      (let [issues (:diagnostics (check/check-files [file] opts))]
        (is (= [[7 "TSP2345"] [9 "TSP2345"] [12 "TSP2345"] [15 "TSP2345"] [17 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [labels {:good "good" :missing nil :disabled false}
        step (completing (fn [acc k] (str acc (subs (get labels k :fallback) 0))))]
    (is (= "good" (transduce (filter labels) step "" [:disabled :absent :missing :good])))
    (is (thrown? ClassCastException (transduce (filter keyword?) step "" [:disabled])))))

(deftest transduce-keeps-ordered-inputs-through-completion
  (let [source "(ns positional)
(transduce identity (completing (fn [acc x] (if (string? x) (inc acc) (count acc)))
                                (fn [n] (str (inc n)))) \"abc\" [0 \"finish\"])
(transduce (comp (drop 1) (take 2))
           (completing (fn [acc x] (if (string? x) (inc acc) (count acc))))
           \"abc\" [:skip 0 \"finish\" :skip])
(transduce identity (completing (fn [_ x] (if (string? x) (reduced {:done :early}) (inc x))) :done)
           :seed [\"done\" :bad])
(transduce (take 0) (completing (fn [_ x] (inc x)) (fn [state] (:status state)))
           {:status :seed} [:bad])
(transduce identity (completing (fn [acc x] (if (string? x) (inc acc) \"bad\"))) 0 [1 \"finish\"])
(nth (transduce (dedupe) (completing (fn [acc x] (conj acc x))) [] [1 1]) 1 :missing)
(transduce identity (completing (fn [_ x] (inc x)) (throw (Exception.))) 0 [:bad])"
        result (check/check-files [(parse/parse-string "positional.clj" source)] {:strict true})]
    (is (= [[11 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"5\"" "4" ":early" ":seed" "t/never"]
           (mapv #(main/type-at result "positional.clj" % 1) [2 4 7 9 13])))
    (is (re-find #":missing" (main/type-at result "positional.clj" 12 1))))
  (doseq [operator '[clojure.core/transduce clojure.core/completing clojure.core/identity]]
    (let [source (str "(ns rebound)\n"
                      "(with-redefs [" operator " (fn [& _] :replacement)]\n"
                      "  (transduce identity (completing (fn [acc x] x)) :seed [1 2]))")
          result (check/check-files [(parse/parse-string "rebound.clj" source)] {})]
      (is (= "t/unknown" (main/type-at result "rebound.clj" 2 1)) (str operator))))
  (is (= "5"
         (transduce identity (completing (fn [acc x] (if (string? x) (inc acc) (count acc)))
                                           (fn [n] (str (inc n)))) "abc" [0 "finish"])))
  (is (= :early
         (transduce identity (completing (fn [_ x] (if (string? x) (reduced {:done :early}) (inc x))) :done)
                    :seed ["done" :bad]))))

(deftest transduce-checks-alternative-streams-in-order
  (let [source "(ns alternative-streams (:require [clojure.spec.alpha :as s]))
(defn last-kept {:t/sig '[boolean? :-> #{:tail}]} [p]
  (transduce (keep-indexed (fn [i x] (if (zero? i) (when p x) x)))
             (completing (fn [_ x] (case x :optional :skipped :tail :tail)))
             :seed [:optional :tail]))
(defn stop-early {:t/sig '[boolean? :-> #{:done}]} [p]
  (transduce (keep-indexed (fn [i x] (if (zero? i) (when p x) x)))
             (completing (fn [_ x] (if (number? x) (reduced :done) (subs x 0))))
             :seed [0 1 :unvisited]))
(defn completed {:t/sig '[boolean? :-> #{:seed :done}]} [p]
  (transduce (keep (fn [x] (when p x)))
             (completing (fn [_ x] {:state x}) (fn [acc] (:state acc)))
             {:state :seed} [:done]))
(defn sliced {:t/sig '[(s/int-in 0 3) :-> #{:seed :a :b}]} [n]
  (transduce (take n) (completing (fn [_ x] x)) :seed [:a :b]))
(defn visited {:t/sig '[boolean? :-> any?]} [p]
  (transduce (keep-indexed (fn [i x] (if (zero? i) (when p x) x)))
             (completing (fn [_ x] (if (number? x) (reduced :done) (subs x 0))))
             :seed [0 :visited]))"
        result (check/check-files [(parse/parse-string "alternative-streams.clj" source)] {:strict-nil true})]
    (is (= [[18 "TSP2345" ":visited is not assignable to string?"]]
           (mapv (juxt (comp :row :pos) :code :message) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [:done :done]
         (mapv (fn [p]
                 (transduce (keep-indexed (fn [i x] (if (zero? i) (when p x) x)))
                            (completing (fn [_ x] (if (number? x) (reduced :done) (subs x 0))))
                            :seed [0 1 :unvisited]))
               [false true]))))

(deftest transduce-preserves-vector-positions-with-named-reducers
  (let [source "(ns named-vector-reducers (:require [clojure.spec.alpha :as s]))
(defn explicit {:t/sig '[:-> (s/tuple #{:seed} #{:a} #{:b})]} []
  (transduce (take 2) (completing conj) [:seed] [:a :b :c]))
(defn implicit {:t/sig '[:-> #{:b}]} []
  (last (transduce (take 2) (completing conj) [:a :b :c])))
(defn flatten {:t/sig '[:-> (s/tuple #{:a} #{:b} #{:c})]} []
  (transduce identity (completing into) [nil [:a :b] [] [:c]]))
(defn group-and-flatten {:t/sig '[:-> (s/tuple #{:seed} #{:a} #{:b} #{:c})]} []
  (transduce (partition-all 2) (completing into) [:seed] [:a :b :c]))
(defn variants {:t/sig '[boolean? :-> #{:tail}]} [p]
  (last (transduce (keep (fn [x] (if (= x :maybe) (when p x) x)))
                   (completing conj) [] [:head :maybe :tail])))
(defn finished {:t/sig '[boolean? :-> #{2 3}]} [p]
  (transduce (keep-indexed (fn [i x] (if (zero? i) (when p x) x)))
             (completing into (fn [xs] (count xs))) [[:optional] [:head :tail]]))
(defn empty-result {:t/sig '[:-> #{0}]} []
  (count (transduce (take 0) (completing into) [:unused])))
(transduce identity (completing into) [[:ok] :bad])"
        result (check/check-files [(parse/parse-string "named-vector-reducers.clj" source)] {:strict-nil true})]
    (is (= [[18 "TSP2345" "into cannot sequence :bad"]]
           (mapv (juxt (comp :row :pos) :code :message) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [:a :b :c] (transduce identity (completing into) [nil [:a :b] [] [:c]])))
  (let [source (parse/parse-string "rebound-vector-reducer.clj"
                                  "(ns rebound-vector-reducer)
(with-redefs [clojure.core/conj (fn ([] []) ([_ _] [:replacement]))]
  (transduce (take 1) (completing conj) [:original]))")
        result (check/check-files [source] {})]
    (is (= "t/unknown" (main/type-at result "rebound-vector-reducer.clj" 3 3)))))

(deftest transduce-retains-positional-source-alternatives
  (let [source "(ns alternative-sources (:require [clojure.spec.alpha :as s]))
(defn last-item {:t/sig '[boolean? :-> #{:a :c}]} [p]
  (last (transduce identity (completing conj) (if p [:a] [:b :c]))))
(defn maybe-empty {:t/sig '[boolean? :-> #{:seed :item}]} [p]
  (last (transduce identity (completing conj) [:seed] (if p nil [:item]))))
(defn stopped {:t/sig '[boolean? :-> #{:done}]} [p]
  (transduce identity (completing (fn [_ x] (if (number? x) (reduced :done) (subs x 0))))
             :seed (if p [0 :unvisited] [1 :also-unvisited])))
(defn flattened {:t/sig '[boolean? :-> #{:tail}]} [p]
  (last (transduce (drop 1) (completing into) (if p [[:skip] [:tail]] [[:skip] [:maybe] [:tail]]))))
(defn typed {:t/sig '[(t/or (s/tuple #{:a}) (s/tuple #{:b} #{:c})) :-> #{:a :c}]} [items]
  (last (transduce identity (completing conj) items)))
(defn mixed {:t/sig '[boolean? :-> #{2 3}]} [p]
  (transduce identity (completing conj (fn [acc] (count acc))) (if p [:a 3] '(:b 4 5))))
(defn collapsed {:t/sig '[boolean? :-> (s/tuple #{:tail})]} [p]
  (transduce (drop 1) (completing conj) (if p [:a :tail] [:b :tail])))
(defn emptied {:t/sig '[boolean? :-> #{:seed}]} [p]
  (last (transduce (take 0) (completing into) [:seed] (if p [:a] [:b :c]))))"
        result (check/check-files [(parse/parse-string "alternative-sources.clj" source)] {:strict-nil true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result))))
  (let [source (parse/parse-string "alternative-invalid.clj" "(ns alternative-invalid)
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (transduce identity (completing into) (if p [[:a]] [:bad])))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= ["into cannot sequence :bad"] (mapv :message (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest transduce-keeps-positions-for-exact-offsets-and-strides
  (let [source "(ns offsets (:require [clojure.spec.alpha :as s]))
(transduce (take 1.5) (completing (fn [_ x] x)) :empty [:first :second :third])
(transduce (drop 3/2) (completing (fn [_ x] (inc x))) :empty [:skip \"skip\" 10])
(transduce (take-nth -2) (completing (fn [_ x] (inc x))) :empty [1 :skip 2 :skip])
(transduce (comp (take-nth 2) (map-indexed (fn [i _] i)))
           (completing (fn [_ i] i)) :empty [:a :b :c :d :e])
(let [n 1.5] (transduce (take n) (completing (fn [_ x] x)) :empty [:a :b :c]))
(defn tail {:t/sig '[(s/int-in 2 3) :-> int?]} [n]
  (transduce (drop n) (completing (fn [_ x] (inc x))) 0 [:skip \"skip\" 10]))"
        result (check/check-files [(parse/parse-string "offsets.clj" source)] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= [":second" "11" "3" "2" ":b"]
           (mapv #(main/type-at result "offsets.clj" % 1) [2 3 4 5 7]))))
  (is (= [[:first :second] [:third] [:first :third]]
         (mapv #(into [] % [:first :second :third]) [(take 1.5) (drop 3/2) (take-nth -2)]))))

(deftest transduce-preserves-partition-positions-through-completion
  (let [source "(ns grouped)
(transduce (partition-all 2)
           (completing (fn [acc [item]] (if (keyword? item) (inc acc) (count acc))))
           \"seed\" [1 :inside :tail])
(let [groups (partitionv-all 2)]
  (transduce (comp (drop 1) groups (map first))
             (completing (fn [_ x] x)) :empty [:skip :first 1 \"last\"]))
(transduce (partition-all 0)
           (completing (fn [_ group] (second group))) :empty [nil false])
(transduce (partition-all 2)
           (completing (fn [_ group] (count group))) 0 [1 2 3])
(transduce (partition-all 2)
           (completing (fn [_ group] (count group))) (reduced 0) [1 2])
(transduce (comp (partition-all 2) (take 1))
           (completing (fn [_ group] (reduced {:status (second group)})) :status)
           :empty [1 :done :unreached])
(transduce (comp (partition-all 2) (map second)) + 0 [1 2 3 4])"
        result (check/check-files [(parse/parse-string "grouped.clj" source)] {:strict true :strict-nil true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["5" "\"last\"" "false" "1" "(s/int-in 1 3)" ":done"]
           (mapv #(main/type-at result "grouped.clj" % 1) [2 5 8 10 12 14]))))
  (is (= 5 (transduce (partition-all 2)
                      (completing (fn [acc [item]] (if (keyword? item) (inc acc) (count acc))))
                      "seed" [1 :inside :tail])))
  (is (= [[:first 1] ["last"]]
         (transduce (comp (drop 1) (partitionv-all 2)) (completing conj) [] [:skip :first 1 "last"])))
  (is (= 1 (transduce (partition-all 2) (completing (fn [_ group] (count group))) (reduced 0) [1 2]))))

(deftest transduce-preserves-flattened-positions-and-early-termination
  (let [source "(ns flattened)
(transduce cat
           (completing (fn [acc x] (if (string? x) (count acc) (+ acc x))))
           \"seed\" [[\"first\" 2] nil '(3)])
(transduce (comp (partitionv-all 2) cat (drop 1))
           (completing (fn [_ x] x)) :empty [:skip 1 \"last\"])
(transduce (mapcat (fn [x] (when (string? x) [x])))
           (completing (fn [_ x] x)) :empty [1 \"a\" nil \"b\"])
(transduce cat (completing (fn [_ x] (if (string? x) (reduced x) (inc x))))
           :empty [[\"stop\" :unvisited] [:also-unvisited]])"
        result (check/check-files [(parse/parse-string "flattened.clj" source)] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["9" "\"last\"" "\"b\"" "\"stop\""]
           (mapv #(main/type-at result "flattened.clj" % 1) [2 5 7 9]))))
  (is (= 9 (transduce cat
                      (completing (fn [acc x] (if (string? x) (count acc) (+ acc x))))
                      "seed" [["first" 2] nil '(3)])))
  (is (= "stop" (transduce cat (completing (fn [_ x] (if (string? x) (reduced x) (inc x))))
                           :empty [["stop" :unvisited] [:also-unvisited]])))
  (let [source (parse/parse-string "rebound-cat.clj" "(ns rebound-cat)
(with-redefs [clojure.core/reduce (fn [& _] :replaced)] nil)
(transduce cat (completing (fn [_ x] x)) :seed [[1 2]])
(transduce (mapcat identity) (completing (fn [_ x] x)) :seed [[1 2]])")
        result (check/check-files [source] {})]
    (is (= ["t/unknown" "t/unknown"]
           (mapv #(main/type-at result "rebound-cat.clj" % 1) [3 4])))))

(deftest transduce-keeps-positions-through-duplicate-removal-and-interpose
  (let [source "(ns selected)
(transduce (distinct) (completing (fn [_ x] x)) :empty [:a :b :a])
(transduce (dedupe) (completing (fn [_ x] x)) :empty [:a :b :b :a])
(transduce (dedupe) (completing (fn [_ x] x)) :empty [:clojure.core/none :clojure.core/none])
(transduce (comp (interpose :separator) (drop 1) (take 1))
           (completing (fn [_ x] x)) :empty [:a :b :c])
(transduce (interpose :stop)
           (completing (fn [_ x] (if (= x :stop) (reduced x) (inc x))))
           nil [1 \"unvisited\"])
(transduce (comp (distinct) (interpose nil) (drop 1) (take 1))
           (completing (fn [_ x] x)) :empty [false false :tail])"
        result (check/check-files [(parse/parse-string "selected.clj" source)] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= [":b" ":a" ":empty" ":separator" ":stop" "nil?"]
           (mapv #(main/type-at result "selected.clj" % 1) [2 3 4 5 7 10]))))
  (is (= :stop (transduce (interpose :stop)
                          (completing (fn [_ x] (if (= x :stop) (reduced x) (inc x))))
                          nil [1 "unvisited"])))
  (let [source (parse/parse-string "rebound-stream.clj" "(ns rebound-stream)
(with-redefs [clojure.core/vreset! (fn [_ value] value)
              clojure.core/contains? (constantly true)] nil)
(transduce (interpose :separator) (completing (fn [_ x] x)) :seed [:a :b])
(transduce (dedupe) (completing (fn [_ x] x)) :seed [:a :a :b])
(transduce (distinct) (completing (fn [_ x] x)) :seed [:a :a :b])")
        result (check/check-files [source] {})]
    (is (= ["t/unknown" "t/unknown" "t/unknown"]
           (mapv #(main/type-at result "rebound-stream.clj" % 1) [4 5 6])))))

(deftest duplicate-removing-transducers-prove-exact-counts
  (let [result (check-source "(count (into [] (distinct) [1 1N 1.0]))
(count (into [] (distinct) [:a :b :a :b]))
(count (sequence (dedupe) [nil nil false false nil]))
(count (into [] (dedupe) [:clojure.core/none :clojure.core/none false :clojure.core/none :clojure.core/none]))
(count (into [] (dedupe) [:clojure.core/none :clojure.core/none]))")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["2" "2" "3" "2" "0"]
           (mapv #(main/type-at result "callbacks.clj" % 1) (range 5 10)))))
  (is (= [1 1.0] (into [] (distinct) [1 1N 1.0])))
  (is (= [nil false nil] (vec (sequence (dedupe) [nil nil false false nil]))))
  (is (= [] (into (reduced []) (dedupe) [:clojure.core/none :next]))))

(deftest transducer-consumers-retain-known-result-positions
  (let [result (check-source "(nth (into [0] cat [[:key] [\"ready\"]]) 2)
(second (sequence (interpose :separator) [42 \"last\"]))
(let [[_ label] (sequence cat [[:key] [\"ready\"]])] (str/upper-case label))
(defn row {:t/sig '[:-> (s/tuple keyword? string?)]} [] (into [] cat [[:key] [\"ready\"]]))
(first (into nil cat [[1] [2]]))
(nth (into [] (comp (take 2) (random-sample 1)) [false \"keep\" :skip]) 1)
(first (sequence (drop 1) [:skip false]))
(second (sequence (take-nth 2) [0 :skip :keep]))
(nth (into [] identity [:a \"last\"]) 1)
(nth (into [] (take 2) [1 \"ready\" :skip]) 2 :absent)"
                             {:strict-nil true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["\"ready\"" ":separator" "2" "\"keep\"" "false" ":keep" "\"last\"" ":absent"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 9 10 11 12 13 14]))))
  (is (= [0 :key "ready"] (into [0] cat [[:key] ["ready"]])))
  (is (= '(2 1) (into nil cat [[1] [2]])))
  (is (= :separator (second (sequence (interpose :separator) [42 "last"])))))

(deftest into-applies-known-map-entries-in-output-order
  (let [result (check-source "(:label (into {:label 7 :unchanged true} cat [[[:label 42] [:label \"last\"]]]))
(:unchanged (into {:label 7 :unchanged true} cat [[[:label \"last\"]]]))
(:a (into {} cat [[[:a 1] nil] [[:b true]]]))
(:b (into {} (take 2) [[:a 1] [:b false] [:b :skip]]))
(into {} (take 1) [[:bad]])"
                             {:strict-nil true})]
    (is (= [[9 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"last\"" "true" "1" "false"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7 8]))))
  (is (= {:label "last" :unchanged true}
         (into {:label 7 :unchanged true} cat [[[:label 42] [:label "last"]]])))
  (is (= {:a 1 :b true} (into {} cat [[[:a 1] nil] [[:b true]]]))))

(deftest transduce-preserves-mapped-positions-and-stage-order
  (let [source "(ns mapped)
(transduce (map count)
           (completing (fn [acc n] (if (= n 1) (count acc) (+ acc n))))
           \"seed\" [\"x\" \"long\"])
(transduce (comp (drop 1) (map count) (take 2))
           (completing (fn [acc n] (if (= n 1) (count acc) (+ acc n))))
           \"seed\" [:skip \"x\" \"long\" \"ignored\"])
(transduce (comp (drop 1) (map-indexed (fn [i _] i)))
           (completing (fn [_ i] i)) nil [:skip :keep])
(transduce (comp (map-indexed (fn [i _] i)) (drop 1))
           (completing (fn [_ i] i)) nil [:skip :keep])
(transduce (map count)
           (completing (fn [acc n] (if (= n 1) \"bad\" (+ acc n)))) 0 [\"x\" \"long\"])
(transduce (map-indexed (fn [i _] (instance? Long i)))
           (completing (fn [_ value] value)) false [:a :b])"
        result (check/check-files [(parse/parse-string "mapped.clj" source)] {:strict true})]
    (is (= [[13 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["8" "8" "0" "1" "true"]
           (mapv #(main/type-at result "mapped.clj" % 1) [2 5 8 10 14]))))
  (let [source (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs [clojure.core/volatile! (fn [_] (clojure.lang.Volatile. 41))] nil)
(transduce (map-indexed (fn [i _] i)) (completing (fn [_ i] i)) nil [:a :b])")
        result (check/check-files [source] {})]
    (is (= "t/unknown" (main/type-at result "rebound.clj" 3 1))))
  (is (= 8 (transduce (map count)
                      (completing (fn [acc n] (if (= n 1) (count acc) (+ acc n))))
                      "seed" ["x" "long"])))
  (is (= [0 1]
         (mapv (fn [xf]
                 (transduce xf (completing (fn [_ i] i)) nil [:skip :keep]))
               [(comp (drop 1) (map-indexed (fn [i _] i)))
                (comp (map-indexed (fn [i _] i)) (drop 1))])))
  (is (true? (transduce (map-indexed (fn [i _] (instance? Long i)))
                        (completing (fn [_ value] value)) false [:a :b]))))

(deftest transduce-preserves-filtered-positions-and-stage-order
  (let [source "(ns filtered)
(transduce (comp (filter string?) (map count))
           (completing (fn [acc n] (if (= n 1) (count acc) (+ acc n))))
           \"seed\" [0 \"x\" :skip \"long\"])
(transduce (comp (remove keyword?) (map-indexed (fn [i _] i)))
           (completing (fn [_ i] i)) nil [:skip 10 :skip 20])
(transduce (comp (map-indexed (fn [i item] [i item])) (filter second))
           (completing (fn [_ [i _]] i)) nil [false true nil true])
(transduce (comp (filter string?) (remove nil?) (map count))
           (completing (fn [_ _] :unreachable) :mark) {:mark :seed} [1 2])
(defn uncertain {:t/sig '[[int? :-> boolean?] :-> (t/or keyword? int?)]} [pred]
  (transduce (filter pred) (completing (fn [_ item] item)) :seed [1 2]))
(transduce (filter (fn [item] (let [_ item] (number? item))))
           (completing (fn [_ item] item)) :seed [1 :skip 2])
(transduce (filter (fn [item] (let [_ #_(t/cast int?) item] (number? item))))
           (completing (fn [_ item] item)) :seed [1 :skip 2])"
        result (check/check-files [(parse/parse-string "filtered.clj" source)] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["8" "1" "3" ":seed" "2" "(t/or :seed int? keyword?)"]
           (mapv #(main/type-at result "filtered.clj" % 1) [2 5 7 9 13 15])))
    (is (= "(t/or :seed int?)" (main/type-at result "filtered.clj" 12 3)))
    (is (= 1 (get-in result [:trust :cast]))))
  (is (= 1 (transduce (comp (remove keyword?) (map-indexed (fn [i _] i)))
                      (completing (fn [_ i] i)) nil [:skip 10 :skip 20])))
  (is (= 3 (transduce (comp (map-indexed (fn [i item] [i item])) (filter second))
                      (completing (fn [_ [i _]] i)) nil [false true nil true]))))

(deftest transduce-checks-indexed-callbacks-with-matching-items
  (let [source "(ns indexed)
(transduce (map-indexed (fn [i x] (if (zero? i) (count x) (inc x))))
           (completing (fn [_ x] x)) :empty [\"name\" 42])
(transduce (keep-indexed (fn [i x] (when (zero? i) (count x))))
           (completing (fn [_ x] x)) :empty [\"name\" 42])
(transduce (comp (drop 1) (map-indexed (fn [i x] (if (zero? i) (count x) (inc x)))))
           (completing (fn [_ x] x)) :empty [:skip \"name\" 42])
(transduce (map-indexed (fn [i x] (if (zero? i) (count x) (inc x))))
           (completing (fn [_ x] x)) :empty [\"name\" :bad])
(defn maybe-keep {:t/sig '[[int? :-> boolean?] :-> (t/or #{:empty} int?)]} [pred]
  (transduce (keep-indexed (fn [i x] (when (and (zero? i) (pred i)) (count x))))
             (completing (fn [_ x] x)) :empty [\"name\" 42]))"
        result (check/check-files [(parse/parse-string "indexed.clj" source)] {:strict true})]
    (is (= [[8 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["43" "4" "43"] (mapv #(main/type-at result "indexed.clj" % 1) [2 4 6]))))
  (is (= [4 43] (transduce (map-indexed (fn [i x] (if (zero? i) (count x) (inc x))))
                          (completing conj) [] ["name" 42])))
  (is (= [4] (transduce (keep-indexed (fn [i x] (when (zero? i) (count x))))
                       (completing conj) [] ["name" 42]))))

(deftest transduce-preserves-predicate-prefix-boundaries
  (let [source "(ns prefix)
(defn uncertain? {:t/sig '[:-> boolean?]} [] (pos? (System/nanoTime)))
(transduce (comp (take-while (fn [x] (if (keyword? x) (uncertain?) (number? x))))
                 (map-indexed (fn [i _] i)))
           (completing (fn [_ i] i)) :empty [10 20 \"stop\" :later 30])
(transduce (comp (drop-while (fn [x] (if (keyword? x) (uncertain?) (number? x))))
                 (map-indexed (fn [i _] i)))
           (completing (fn [_ i] i)) :empty [10 20 \"stop\" :later 30])
(transduce (take-while number?) (completing (fn [_ x] x)) :empty [10 20])
(transduce (comp (drop-while number?) (take-while string?))
           (completing (fn [_ x] x) :mark) {:mark :empty} [10 20])
(transduce (take-while (fn [x] (if (keyword? x) (uncertain?) (number? x))))
           (completing (fn [_ _] :step)) :empty [:unknown 30])
(transduce (comp (drop-while number?) (take 2))
           (completing (fn [_ x] (count x))) :empty [10 \"first\" 30])"
        result (check/check-files [(parse/parse-string "prefix.clj" source)] {:strict true})]
    (is (= [[15 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["1" "2" "20" ":empty" "#{:empty :step}"]
           (mapv #(main/type-at result "prefix.clj" % 1) [3 6 9 10 12]))))
  (let [calls (atom [])
        pred (fn [x] (swap! calls conj x) (number? x))
        step (completing (fn [acc x] (conj acc x)))
        items [10 20 "stop" :later 30]]
    (is (= [10 20] (transduce (take-while pred) step [] items)))
    (is (= [10 20 "stop"] @calls))
    (reset! calls [])
    (is (= ["stop" :later 30] (transduce (drop-while pred) step [] items)))
    (is (= [10 20 "stop"] @calls)))
  (let [source (parse/parse-string "wrapped-prefix.clj" "(ns wrapped-prefix)
(transduce (drop-while number?) (completing (fn [_ _] :step)) (reduced :empty) [10 :rest])")
        result (check/check-files [source] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= "#{:step :empty}" (main/type-at result "wrapped-prefix.clj" 2 1)))
    (is (= :empty (transduce (drop-while number?) (completing (fn [_ _] :step)) (reduced :empty)
                             [10 :rest]))))
  (let [source (parse/parse-string "rebound-prefix.clj" "(ns rebound-prefix)
(with-redefs [clojure.core/vreset! (fn [_ value] value)
              clojure.core/reduced (fn [_] :replacement)] nil)
(transduce (drop-while number?) (completing (fn [_ x] x)) nil [:first 10])
(transduce (take-while number?) (completing (fn [_ x] x)) nil [10 :last])")
        result (check/check-files [source] {})]
    (is (= ["t/unknown" "t/unknown"]
           (mapv #(main/type-at result "rebound-prefix.clj" % 1) [4 5])))))

(deftest transduce-checks-prefix-predicates-only-on-visited-items
  (let [source "(ns visited-prefix)
(defn uncertain? {:t/sig '[:-> boolean?]} [] (pos? (System/nanoTime)))
(transduce (take-while (fn [x] (count x) (not= x \"\")))
           (completing (fn [_ x] x)) :empty [\"go\" \"\" 42])
(transduce (drop-while (fn [x] (count x) (not= x \"\")))
           (completing (fn [_ x] x)) :empty [\"go\" \"\" 42])
(transduce (take-while (fn [x] (count x) (not= x 42)))
           (completing (fn [_ x] x)) :empty [\"go\" 42 \"unvisited\"])
(transduce (drop-while (fn [x] (count x) (uncertain?)))
           (completing (fn [_ x] x)) :empty [\"go\" 42])
(transduce (filter (fn [x] (count x) (not= x \"\")))
           (completing (fn [_ x] x)) :empty [\"go\" \"\" 42])"
        result (check/check-files [(parse/parse-string "visited-prefix.clj" source)] {:strict true})]
    (is (= [[7 "TSP2345"] [9 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"go\"" "42"]
           (mapv #(main/type-at result "visited-prefix.clj" % 1) [3 5])))))

(deftest transduce-preserves-positions-through-keep
  (let [source "(ns kept (:require [clojure.spec.alpha :as s]))
(transduce (keep (fn [x] (when (string? x) (count x))))
           (completing (fn [acc n] (if (= n 1) (count acc) (+ acc n))))
           \"seed\" [false \"x\" nil \"long\"])
(transduce (keep-indexed (fn [i x] (when (and (instance? Long i) (string? x)) i)))
           (completing (fn [_ i] i)) :empty [0 \"x\" nil \"y\"])
(transduce (comp (keep identity) (map-indexed (fn [i _] i)))
           (completing (fn [_ i] i)) :empty [nil false nil :last])
(transduce (comp (keep (fn [_] nil)) (keep-indexed (fn [i _] i)))
           (completing (fn [_ i] i) :mark) {:mark :empty} [false nil])
(defn uncertain {:t/sig '[[int? :-> (s/nilable int?)] :-> (t/or keyword? int?)]} [f]
  (transduce (keep f) (completing (fn [_ x] x)) :empty [1 2]))
(transduce (keep (fn [x] (let [_ #_(t/cast int?) x] (when (int? x) x))))
           (completing (fn [_ x] x)) :empty [1 :skip 2])"
        result (check/check-files [(parse/parse-string "kept.clj" source)] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["8" "3" "1" ":empty" "(t/or :empty int?)"]
           (mapv #(main/type-at result "kept.clj" % 1) [2 5 7 9 13])))
    (is (= "(t/or :empty int?)" (main/type-at result "kept.clj" 12 3)))
    (is (= 1 (get-in result [:trust :cast]))))
  (let [source (parse/parse-string "rebound-keep.clj" "(ns rebound-keep)
(with-redefs [clojure.core/volatile! (fn [_] (clojure.lang.Volatile. 41))] nil)
(transduce (keep-indexed (fn [i _] i)) (completing (fn [_ i] i)) nil [:a :b])")
        result (check/check-files [source] {})]
    (is (= "t/unknown" (main/type-at result "rebound-keep.clj" 3 1))))
  (is (= [1 3]
         (transduce (keep-indexed (fn [i x] (when (and (instance? Long i) (string? x)) i)))
                    (completing conj) [] [0 "x" nil "y"])))
  (is (= [false :last]
         (transduce (keep identity) (completing conj) [] [nil false nil :last]))))

(deftest local-transducers-preserve-lexical-callbacks-through-aliases
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::name string?)
(s/def ::row (s/keys :opt-un [::name]))
(s/fdef get-name :args (s/cat :row ::row) :ret (s/nilable string?))
(defn get-name [row] (:name row))")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as a]))
(s/fdef lengths :args (s/cat :xs (s/coll-of ::a/row :kind vector?)) :ret (s/coll-of int? :kind vector?))
(defn lengths [xs]
  (let [xf (comp (keep a/get-name) (map count)), alias xf]
    (into [] alias xs)))
(s/fdef total :args (s/cat :xs (s/coll-of ::a/row :kind vector?)) :ret int?)
(defn total [xs]
  (let [names (keep a/get-name), lengths (comp names (map count))]
    (transduce lengths + xs)))
(let [f inc, xf (map f), f str] (inc (first (into [] xf [42]))))
(let [xf (map inc)] (let [xf (map str)] (subs (first (into [] xf [42])) 0)))
(let [xf (map (fn [x] (inc x)))] (into [] xf [42]))
(let [xf (comp (keep a/get-name) (map inc))] (into [] xf [{:name \"bad\"}]))
(let [xf (map inc)] (let [xf (fn [rf] rf)] (into [] xf [\"opaque\"])))
(let [unused (partition-all :bad)] :ready)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 13 "TSP2345"] ["client.clj" 14 "TSP210-01"] ["client.clj" 15 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [names (keep :name) xf (comp names (map count)) alias xf
        rows [{} {:name "ab"} {:name "c"}]]
    (is (= [2 1] (into [] alias rows)))
    (is (= 3 (transduce alias + rows))))
  (is (thrown? ClassCastException
               (let [xf (comp (keep :name) (map inc))]
                 (into [] xf [{:name "bad"}])))))

(deftest into-map-transducers-check-entry-shapes-and-value-types
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/coll-of (s/tuple keyword? string?) :kind vector?))
(s/fdef indexed :args (s/cat :rows ::rows) :ret (s/map-of keyword? string?))
(defn indexed [rows] (into {} (map (fn [[key value]] [key (subs value 0)])) rows))
(s/fdef mismatched :args (s/cat :rows ::rows) :ret (s/map-of keyword? string?))
(defn mismatched [rows] (into {} (map (fn [[key value]] [key (count value)])) rows))
(s/fdef malformed :args (s/cat :rows ::rows) :ret any?)
(defn malformed [rows] (into {} (map (fn [[key _]] [key])) rows))
(s/fdef scalar :args (s/cat :rows ::rows) :ret any?)
(defn scalar [rows] (into {:existing \"value\"} (map first) rows))
(defn skipped [] (into {} (map (fn [_] :invalid)) []))
(defn empty-entry [] (into {} (map (constantly \"\")) [1]))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(subs (get (a/indexed [[:a \"valid\"]]) :a \"\") 0)
(a/indexed [[:a 1]])
(a/malformed [[:a \"valid\"]])
(a/scalar [[:a \"valid\"]])
(a/skipped)
(a/empty-entry)
(inc (get (into {} (map (fn [[k v]] [k v])) [[:a \"value\"]]) :a 0))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 6 "TSP2322"] ["api.clj" 8 "TSP2345"] ["api.clj" 10 "TSP2345"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest into-transducers-preserve-map-source-key-and-value-types
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/map-of keyword? string?))
(s/fdef names :args (s/cat :labels ::labels) :ret (s/coll-of string? :kind vector?))
(defn names [labels] (into [] (map (fn [[_ value]] (subs value 0))) labels))
(s/fdef invalid :args (s/cat :labels ::labels) :ret any?)
(defn invalid [labels] (into [] (map (fn [[_ value]] (inc value))) labels))
(s/fdef pairs :args (s/cat :labels ::labels) :ret ::labels)
(defn pairs [labels] (into {} (map (fn [entry] [(key entry) (subs (val entry) 0)])) labels))
(defn literal [] (into [] (map (fn [[_ value]] (subs value 0))) {:label \"literal\"}))
(defn empty-source [] (into [] (map (fn [[_ value]] (inc value))) {}))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/names {:label \"valid\"})
(a/names {:label 42})
(a/pairs {:label \"valid\"})
(a/pairs {:label 42})
(a/literal)
(a/empty-source)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest into-reports-incorrect-callbacks-and-keeps-opaque-transducers-incomplete
  (let [result (check-source "(into [] (map inc) [\"bad\"])
(into [] (filter (fn [x y] true)) [1])
(into [] (map #(inc %)) [\"bad\"])
(into [] (map str) 42)
(into [] (fn [rf] rf) [1])
(let [map (fn [f] identity)] (into [] (map inc) [1]))")]
    (is (= ["TSP2345" "TSP2554" "TSP2345" "TSP2345" "TSP210-01" "TSP210-01"]
           (codes result)) (pr-str (:diagnostics result)))
    (is (= "(s/coll-of t/unknown :kind vector?)" (main/type-at result "callbacks.clj" 10 1)))
    (is (every? #(= #{:unsupported-function} (:reasons %)) (take-last 2 (:diagnostics result)))))
  (let [r (check-source "(into [] (fn [rf] rf) [1])" {:strict true})]
    (is (= [["TSP210-01" :error]] (mapv (juxt :code :severity) (:diagnostics r)))))
  (let [r (check-source "(into [] (map (fn [n] (str #_(t/any \"fixture\") n))) [1])")]
    (is (= {:cast 0 :ignore 0 :any 1} (:trust r)))))

(deftest higher-order-calls-reject-noncallable-scalars-when-invoked
  (let [r (check-source "(into [] (partition-by 42) [1])
(into [] (map \"bad\") [1])
(into [] (filter nil) [1])
(mapv false [1])
(into [:seed] (partition-by nil) [])
(into [:seed] (comp (take 0) (partition-by \"unused\")) [1])
(mapv false [])
(into [] (partition-by {1 nil 2 false}) [1 1 2])
(into [] (partition-by :kind) [{:kind :a} {:kind :b}])
(into [] (partition-by #{1}) [1 2])
(into [] (partition-by 'kind) [{:kind :a} {:kind :b}])")
        ds (:diagnostics r)]
    (is (= [[5 "TSP2345" "callback expects a callable value, got 42"]
            [6 "TSP2345" "callback expects a callable value, got \"bad\""]
            [7 "TSP2345" "callback expects a callable value, got nil?"]
            [8 "TSP2345" "callback expects a callable value, got false"]]
           (mapv (juxt (comp :row :pos) :code :message) ds))
        (pr-str ds))))

(deftest higher-order-calls-check-scalar-results-from-another-namespace
  (let [api (parse/parse-string
             "buckets.clj"
             "(ns buckets (:require [clojure.spec.alpha :as s]))
(s/fdef bucket :args (s/cat) :ret int?)
(defn bucket [] 42)
(s/fdef label :args (s/cat) :ret (s/or :text string? :flag boolean?))
(defn label [] false)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [buckets :as b]))
(into [] (partition-by (b/bucket)) [1])
(mapv (b/label) [:a])
(into [:seed] (partition-by (b/bucket)) [])")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 2 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest into-contextualizes-a-transducer-from-the-source-spec
  (let [result (check-source "(s/def ::entry (s/keys :req-un [::name]))
(s/def ::name string?)
(s/fdef names :args (s/cat :xs (s/coll-of ::entry)) :ret (s/coll-of string? :kind vector?))
(defn names [xs]
  (into [] (map (fn [{:keys [name]}] (str/upper-case name))) xs))
(s/fdef invalid-names :args (s/cat :xs (s/coll-of ::entry)) :ret vector?)
(defn invalid-names [xs]
  (into [] (map (fn [{:keys [name]}] (inc name))) xs))")]
    (is (= ["TSP2345"] (codes result)) (pr-str (:diagnostics result)))
    (is (= "(s/coll-of string? :kind vector?)" (main/type-at result "callbacks.clj" 9 3)))))

(deftest first-class-mapv-checks-the-callback-and-input-collections
  (let [file (parse/parse-string "vector_mappings.clj" "(ns vector-mappings (:require [clojure.spec.alpha :as s]))
(s/def ::ints (s/coll-of int? :kind vector? :min-count 1))
(defn via-partial {:t/sig '[::ints :-> int?]} [values]
  (let [increment (partial mapv inc)] (inc (first (increment values)))))
(defn via-alias []
  (let [convert mapv] (subs (first (convert name [:hello])) 1)))
(defn several-inputs []
  (let [convert mapv] (inc (first (convert + [1 2] [4])))))
(defn wrong-element []
  (let [increment (partial mapv inc)] (first (increment [\"text\"]))))
(defn wrong-source []
  (let [convert mapv] (convert inc 1)))
(defn empty []
  (let [convert mapv] (count (convert inc []))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[10 "TSP2345"] [12 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [file (parse/parse-string "mapv_rebound.clj" "(ns mapv-rebound)
(with-redefs [clojure.core/apply (constantly [:bad])]
  (let [convert mapv]
    (inc (first (convert + [1] [2] [3] [4])))))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[4 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= [2 3] ((partial mapv inc) [1 2])))
  (is (= [5] (mapv + [1 2] [4]))))

(deftest inline-partial-mapv-checks-callbacks-against-the-updated-value
  (let [file (parse/parse-string "inline_mapv.clj" "(ns inline-mapv (:require [clojure.spec.alpha :as s]))
(s/def ::ints (s/coll-of int? :kind vector? :min-count 1))
(s/def ::strings (s/coll-of string? :kind vector? :min-count 1))
(defn valid {:t/sig '[::ints :-> int?]} [xs]
  (-> {:items xs} (update :items (partial mapv #(inc %))) :items first inc))
(defn invalid {:t/sig '[::strings :-> any?]} [xs]
  (update {:items xs} :items (partial mapv #(inc %))))
(defn zipped []
  (-> {:nested {:items [1 2]}}
      (update-in [:nested :items] (partial mapv #(+ %1 %2)) [3 4])
      :nested :items first inc))
(defn shadowed [partial]
  (update {:items [1]} :items (partial mapv #(inc %))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2345"] [13 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [file (parse/parse-string "rebound_partial.clj" "(ns rebound-partial)
(with-redefs [clojure.core/partial (fn [_ f] (fn [_] [(f 1)]))]
  (update {:items [\"text\"]} :items (partial mapv #(inc %))))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[3 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= {:items [2 3]} (update {:items [1 2]} :items (partial mapv #(inc %)))))
  (is (= {:nested {:items [4 6]}}
         (update-in {:nested {:items [1 2]}} [:nested :items] (partial mapv #(+ %1 %2)) [3 4]))))

(deftest local-partial-mapv-checks-its-callback-at-each-known-invocation
  (let [file (parse/parse-string "local_partial.clj" "(ns local-partial (:require [clojure.spec.alpha :as s]))
(s/def ::numbers (s/coll-of int? :kind vector? :min-count 1))
(s/def ::strings (s/coll-of string? :kind vector? :min-count 1))
(defn valid {:t/sig '[::numbers :-> int?]} [xs]
  (let [increment (partial mapv #(inc %)) alias increment]
    (inc (first (alias xs)))))
(defn valid-direct {:t/sig '[::numbers :-> int?]} [xs]
  (inc (first ((partial mapv #(inc %)) xs))))
(defn invalid {:t/sig '[::strings :-> any?]} [xs]
  (let [increment (partial mapv #(inc %))]
    (first (increment xs))))
(defn mixed []
  (let [increment (partial mapv #(inc %))]
    (increment [1 2]) (increment [\"text\"])))
(defn unused []
  (let [increment (partial mapv #(inc %))]
    :none))
(defn escaped [] (let [increment (partial mapv #(inc %))] increment))
(defn through-update []
  (let [increment (partial mapv #(inc %))]
    (-> {:items [1]} (update :items increment) :items first inc)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[10 "TSP2345"] [13 "TSP2345"] [16 "TSP210-01"] [18 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [increment (partial mapv #(inc %)) alias increment]
    (is (= [2 3] (alias [1 2])))))

(deftest first-class-zipmap-retains-key-and-value-positions
  (let [file (parse/parse-string "zipmaps.clj" "(ns zipmaps)
(defn known-key []
  (let [with-keys (partial zipmap [:count :name])]
    (inc (:count (with-keys [1 \"name\"])))))
(defn duplicate []
  (let [pair zipmap]
    (subs (:item (pair [:item :item] [0 \"last\"])) 1)))
(defn wrong-element []
  (let [with-keys (partial zipmap [:count])] (inc (:count (with-keys [\"wrong\"])))))
(defn wrong-input []
  (let [pair zipmap] (pair [:count] :bad)))
(defn shortest []
  (let [pair (partial zipmap [:first :next])]
    (subs (get (pair [1]) :next \"fallback\") 0)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[9 "TSP2345"] [11 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [file (parse/parse-string "rebound_zipmap.clj" "(ns rebound-zipmap)
(let [pair zipmap]
  (with-redefs [clojure.core/next (constantly nil)]
    (subs (get (pair [:first :next] [1 :wrong]) :next \"fallback\") 0)))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[4 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (let [build (partial zipmap [:label :label :extra])]
    (is (= {:label "last"} (build ["first" "last"])))))

(deftest first-class-vector-retains-argument-positions
  (let [file (parse/parse-string "vector_calls.clj" "(ns vector-calls (:require [clojure.spec.alpha :as s]))
(s/def ::unknown-items (s/coll-of any? :kind vector?))
(defn indexed {:t/sig '[::unknown-items :-> any?]} [xs]
  (doseq [[idx _] (map-indexed vector xs)] (inc idx)))
(defn local []
  (let [v vector]
    (subs (first (v \"abc\" :keyword)) 1)))
(defn partial-constructor []
  (let [pair (partial vector \"abc\")]
    (subs (first (pair :keyword)) 1)))
(defn wrong-indexed {:t/sig '[::unknown-items :-> any?]} [xs]
  (doseq [[idx _] (map-indexed vector xs)] (subs idx 1)))
(defn wrong-local []
  (let [v vector]
    (subs (second (v \"abc\" :keyword)) 1)))
(defn shadowed []
  (let [vector (fn [_ _] [:wrong \"abc\"])]
    (subs (first (vector \"abc\" :keyword)) 1)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[12 "TSP2345"] [15 "TSP2345"] [18 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [file (parse/parse-string "vector_rebound.clj" "(ns vector-rebound)
(with-redefs [clojure.core/cons (fn [_ xs] xs)]
  (let [make vector]
    (subs (first (make \"known\")) 0)
    (subs (first (make \"opaque\" 2 3 4 5 6 7)) 0)))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[5 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (let [file (parse/parse-string "vector_entries.clj" "(ns vector-entries)
(defn grouped []
  (let [groups (vec (group-by identity [:a :b]))]
    (into [] (mapcat (comp val second)) (map vector [false false] groups))))
(defn wrong []
  (into [] (mapcat (comp val second)) (map vector [false] [[:a [1]]])))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= [[0 :a] [1 :b]] (map-indexed vector [:a :b])))
  (is (= ["abc" :keyword] ((partial vector "abc") :keyword))))

(deftest direct-indexed-callbacks-use-source-length-bounds
  (let [file (parse/parse-string "positions.clj" "(ns positions (:require [clojure.spec.alpha :as s]))
(s/def ::four (s/coll-of any? :kind vector? :max-count 4))
(s/def ::at-most-two (s/int-in 0 2))
(s/def ::at-most-four (s/int-in 0 4))
(defn accept-four {:t/sig '[::at-most-four :-> int?]} [i] i)
(defn accept-two {:t/sig '[::at-most-two :-> int?]} [i] i)
(defn mapped {:t/sig '[::four :-> any?]} [xs]
  (map-indexed (fn [i x] (accept-four i)) xs))
(defn kept {:t/sig '[::four :-> any?]} [xs]
  (keep-indexed (fn [i x] (when x (accept-four i))) xs))
(defn too-small {:t/sig '[::four :-> any?]} [xs]
  (map-indexed (fn [i x] (accept-two i)) xs))
(defn unknown [xs]
  (map-indexed (fn [i x] (accept-four i)) xs))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[12 "TSP2345"] [14 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [file (parse/parse-string "positions_rebound.clj" "(ns positions-rebound (:require [clojure.spec.alpha :as s]))
(defn accept-four {:t/sig '[(s/int-in 0 4) :-> int?]} [i] i)
(defn with-rebound-inc {:t/sig '[(s/coll-of any? :kind vector? :max-count 4) :-> any?]} [xs]
  (with-redefs [clojure.core/inc (fn [_] 5)]
    (map-indexed (fn [i _] (accept-four i)) xs)))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[5 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= [0 1 2 3] (vec (map-indexed (fn [i _] i) [:a :b :c :d]))))
  (is (= [1 3] (vec (keep-indexed (fn [i x] (when x i)) [nil :b nil :d])))))

(deftest into-checks-map-indexed-transducers
  (let [result (check-source "(into [] (map-indexed (fn [i v] (str (inc i) (str/upper-case v)))) [\"a\"])
(into [] (comp (filter string?) (clojure.core/map-indexed #(str %1 (str/upper-case %2)))) [42 \"a\"])
(into [:seed] (map-indexed (fn [_] :unused)) [])
(into [] (map-indexed :item) [\"a\"])
(into [] (map-indexed (fn [i v] (subs i 1))) [\"a\"])
(into [] (map-indexed (fn [i] i)) [1])
(into [] (map-indexed #{0 1}) [1])
(into [] (map-indexed [0 1]) [1])
(let [map-indexed (fn [_] identity)] (into [] (map-indexed identity) [1]))
(second (into [:seed] (map-indexed (fn [_] :unused)) []))")
        ds (:diagnostics result)]
    (is (= [[9 "TSP2345"] [10 "TSP2554"] [11 "TSP2554"] [12 "TSP2554"] [13 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of [:string {:min 1}] :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of string? :kind vector? :max-count 2)"
            "(s/coll-of keyword? :kind vector?)"
            "(s/coll-of string? :kind vector? :min-count 1 :max-count 1)"]
           (mapv #(main/type-at result "callbacks.clj" % 1) (range 5 9))))
    (is (= "nil?" (main/type-at result "callbacks.clj" 14 1)))))

(deftest into-map-indexed-checks-a-spec-from-another-namespace
  (let [api (parse/parse-string
             "labels.clj"
             "(ns sample.labels (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :i int? :value string?) :ret string?)
(defn label [i value] (str i \":\" (subs value 0)))")
        client (parse/parse-string
                "client.clj"
                "(ns sample.client (:require [sample.labels :as labels] [clojure.spec.alpha :as s]))
(s/fdef render :args (s/cat :xs (s/coll-of string?)) :ret (s/coll-of string? :kind vector?))
(defn render [xs] (into [] (map-indexed labels/label) xs))
(into [] (comp (filter string?) (map-indexed labels/label)) [42 \"a\"])
(into [] (map-indexed labels/label) [42])")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest into-keep-transducers-drop-only-nil
  (let [result (check-source "(into [] (keep (fn [_] false)) [1])
(into [:seed] (keep (fn [_] nil)) [1])
(into [] (keep-indexed (fn [i v] (when (string? v) (str i v)))) [42 \"a\"])
(into [] (keep-indexed (fn [i _] (subs i 0))) [1])
(into [:seed] (keep-indexed (fn [_] :unused)) [])
(into [] (comp (keep (fn [v] (when (string? v) v))) (map str/upper-case)) [42 \"a\"])"
                             {:strict-nil true})
        ds (:diagnostics result)]
    (is (= [[8 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))
    (is (= ["(s/coll-of boolean? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of keyword? :kind vector?)"
            "(s/coll-of [:string {:min 2, :max 2}] :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of keyword? :kind vector?)"
            "(s/coll-of string? :kind vector? :min-count 1 :max-count 1)"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7 9 10])))))

(deftest into-keep-transducers-use-specs-from-another-namespace
  (let [api (parse/parse-string
              "labels.clj"
              "(ns labels (:require [clojure.spec.alpha :as s]))
(s/fdef indexed :args (s/cat :i int? :value string?) :ret (s/nilable string?))
(defn indexed [i value] (when i (subs value 0)))")
        client (parse/parse-string
                 "client.clj"
                 "(ns client (:require [labels :as l] [clojure.string :as str]))
(into [] (comp (keep-indexed l/indexed) (map str/upper-case)) [\"a\"])
(into [] (keep-indexed l/indexed) [42])")
        ds (:diagnostics (check/check-files [api client] {:strict-nil true}))]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest into-take-and-drop-prove-length-bounds-with-literal-counts
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::words (s/coll-of string? :kind vector? :min-count 3))
(s/def ::pair (s/tuple string? string?))
(s/fdef window :args (s/cat :words ::words) :ret ::pair)
(defn window [words] (into [] (comp (drop 1) (take 2)) words))
(s/fdef negative-drop :args (s/cat :words ::pair) :ret ::pair)
(defn negative-drop [words] (into [] (drop -1) words))
(s/fdef bounded-take :args (s/cat :words ::words) :ret (s/tuple string?))
(defn bounded-take [words] (into [] (take 0.5) words))
(s/fdef may-drop-all :args (s/cat :words ::pair :n number?) :ret ::pair)
(defn may-drop-all [words n] (into [] (drop n) words))
(s/fdef always-empty :args (s/cat :words ::pair) :ret ::pair)
(defn always-empty [words] (into [] (take 0) words))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/window [\"a\" \"b\" \"c\"])
(a/window [\"a\" \"b\"])
(a/negative-drop [\"a\" \"b\"])
(a/negative-drop [1 \"b\"])
(a/bounded-take [\"a\" \"b\" \"c\" \"d\"])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 11 "TSP330-01"] ["api.clj" 13 "TSP330-01"]
            ["client.clj" 3 "TSP330-01"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest into-keep-transducers-preserve-length-for-nonnil-callbacks
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::words (s/tuple string? string?))
(s/def ::flags (s/tuple boolean? boolean?))
(s/fdef labels :args (s/cat :words ::words) :ret ::words)
(defn labels [words] (into [] (keep #(subs % 0)) words))
(s/fdef flags :args (s/cat :words ::words) :ret ::flags)
(defn flags [words] (into [] (keep-indexed (fn [_ _] false)) words))
(s/fdef uncertain :args (s/cat :words ::words) :ret ::words)
(defn uncertain [words] (into [] (keep #(when (seq %) %)) words))
(s/fdef opaque :args (s/cat :word string?) :ret any?)
(defn opaque [word] (when (seq word) word))
(s/fdef arbitrary :args (s/cat :words ::words) :ret ::words)
(defn arbitrary [words] (into [] (keep opaque) words))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/labels [\"one\" \"two\"])
(a/labels [\"only\"])
(a/flags [\"one\" \"two\"])
(a/flags [\"one\" 2])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 9 "TSP330-01"] ["api.clj" 13 "TSP330-01"]
            ["client.clj" 3 "TSP330-01"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest into-keep-indexed-preserves-a-required-first-element
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::active boolean?)
(s/def ::stage (s/keys :req-un [::label ::active]))
(s/def ::stages (s/coll-of ::stage :kind vector? :min-count 1))
(s/def ::query (s/keys :req-un [::stages]))
(s/fdef drop-empty :args (s/cat :query ::query) :ret ::query)
(defn drop-empty [query]
  (update query :stages (fn [stages]
                          (into [] (keep-indexed (fn [i stage] (when (or (zero? i) (:active stage)) stage))) stages))))
(s/fdef may-drop-all :args (s/cat :query ::query) :ret ::query)
(defn may-drop-all [query]
  (update query :stages (fn [stages]
                          (into [] (keep-indexed (fn [i stage] (when (pos-int? i) stage))) stages))))
(s/fdef from-possibly-empty :args (s/cat :stages (s/coll-of ::stage :kind vector?)) :ret ::stages)
(defn from-possibly-empty [stages] (into [] (keep-indexed (fn [i stage] (when (zero? i) stage))) stages))
(s/fdef nullable-first :args (s/cat :stages ::stages) :ret ::stages)
(defn nullable-first [stages]
  (let [select (fn [i stage] (when (and (zero? i) (:active stage)) stage))]
    (into [] (keep-indexed select) stages)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/drop-empty {:stages [{:label \"first\" :active false}]})
(a/drop-empty {:stages []})
(a/drop-empty {:stages [{:label 3 :active false}]})
(a/from-possibly-empty [])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 13 "TSP2322"] ["api.clj" 16 "TSP330-01"] ["api.clj" 19 "TSP330-01"]
            ["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest into-mapcat-checks-the-callback-and-flattens-its-result
  (let [result (check-source "(into [] (comp (mapcat (fn [v] [v])) (map str/upper-case)) [\"a\"])
(into [] (mapcat (fn [_] 42)) [\"a\"])
(into [] (mapcat (fn [s] s)) [\"abc\"])
(into [:seed] (mapcat (fn [_] nil)) [1])
(second (into [:seed] (mapcat (fn [_ _] :unused)) []))
(into [] (mapcat (fn [_] (eduction (map inc) [1 2]))) [1])")
        ds (:diagnostics result)]
    (is (= [[6 "TSP2345" "mapcat cannot reduce callback result 42"]]
           (mapv (juxt (comp :row :pos) :code :message) ds))
        (pr-str ds))
    (is (= ["(s/coll-of string? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of java.lang.Character :kind vector? :min-count 3 :max-count 3)"
            "(s/coll-of keyword? :kind vector?)"
            "nil?"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 7 8 9])))))

(deftest into-mapcat-uses-a-callback-contract-from-another-namespace
  (let [api (parse/parse-string
             "parts.clj"
             "(ns parts (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef words :args (s/cat :text string?) :ret (s/nilable (s/coll-of string? :kind vector?)))
(defn words [text] (when-not (str/blank? text) (str/split text #\":\")))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [parts :as p] [clojure.string :as str]))
(into [] (comp (mapcat p/words) (map str/upper-case)) [\"a:b\" \"\"])
(into [] (mapcat p/words) [42])")
        ds (:diagnostics (check/check-files [api client] {:strict-nil true}))]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest into-flat-transducers-check-output-cardinality-across-namespaces
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/coll-of string? :kind vector? :min-count 1))
(s/def ::pair (s/tuple string? string?))
(s/fdef flatten-labels :args (s/cat :words ::labels) :ret ::labels)
(defn flatten-labels [words]
  (into [] (comp (mapcat (fn [word] (if (seq word) [word] [\"untitled\"]))) (distinct)) words))
(s/fdef twice :args (s/cat :words (s/tuple string?)) :ret ::pair)
(defn twice [words] (into [] (mapcat (fn [word] [(subs word 0) word])) words))
(s/fdef wrong-size :args (s/cat :words (s/tuple string?)) :ret (s/tuple string?))
(defn wrong-size [words] (into [] (mapcat (fn [word] [word word])) words))
(s/fdef maybe-zero :args (s/cat :words ::labels) :ret ::labels)
(defn maybe-zero [words] (into [] (mapcat (fn [word] (when (seq word) [word]))) words))
(s/fdef concatenate :args (s/cat :pairs (s/tuple ::pair ::pair)) :ret (s/coll-of string? :kind vector? :count 4))
(defn concatenate [pairs] (into [] cat pairs))
(s/fdef invalid :args (s/cat :values (s/coll-of int? :kind vector? :min-count 1)) :ret any?)
(defn invalid [values] (into [] cat values))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/flatten-labels [\"word\" \"\"])
(a/flatten-labels [])
(a/twice [\"word\"])
(a/twice [7])
(a/concatenate [[\"a\" \"b\"] [\"c\" \"d\"]])
(a/concatenate [[\"a\"] [\"c\" \"d\"]])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 10 "TSP330-01"] ["api.clj" 12 "TSP330-01"] ["api.clj" 16 "TSP2345"]
            ["client.clj" 3 "TSP330-01"] ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest into-cat-flattens-one-level-and-checks-input
  (let [result (check-source "(into [] cat [[1 2] nil [3]])
(into [] (comp (map (fn [v] [v])) clojure.core/cat (map str/upper-case)) [\"a\"])
(into [] cat [\"abc\"])
(second (into [:seed] cat []))
(into [] cat [42])
(let [cat identity] (into [] cat [[1]]))")
        ds (:diagnostics result)]
    (is (= [[9 "TSP2345"] [10 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= "cat cannot reduce input 42" (:message (first ds))))
    (is (= ["(s/coll-of int? :kind vector? :min-count 3 :max-count 3)"
            "(s/coll-of string? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of java.lang.Character :kind vector? :min-count 3 :max-count 3)"
            "nil?"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7 8])))))

(deftest flat-transducers-add-bounds-for-individual-groups
  (let [result (check-source "(count (sequence cat [[1] nil [2 3]]))
(count (into [] cat [[1 2 3 4 5 6 7 8 9] nil [10]]))
(count (into [] cat [\"abc\" nil [1 2]]))
(count (into [] (mapcat (fn [x] (when (string? x) [x x]))) [\"a\" 7 \"b\"]))
(defn flatten-bounded {:t/sig '[(s/tuple (s/nilable (s/tuple int?)) (s/tuple int? int?))
                               :-> (s/coll-of int? :kind vector? :min-count 2 :max-count 3)]} [groups]
  (into [] cat groups))")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["3" "10" "5" "4"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7 8]))))
  (is (= 4 (count (into [] (mapcat (fn [x] (when (string? x) [x x]))) ["a" 7 "b"]))))
  (is (= 5 (count (into [] cat ["abc" nil [1 2]])))))

(deftest into-cat-preserves-types-from-a-callback-in-another-namespace
  (let [api (parse/parse-string
             "parts.clj"
             "(ns parts (:require [clojure.spec.alpha :as s]))
(s/fdef words :args (s/cat :text string?) :ret (s/coll-of string? :kind vector?))
(defn words [text] [text])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [parts :as p] [clojure.core :as c] [clojure.string :as str]))
(into [] (comp (map p/words) c/cat (map str/upper-case)) [\"a\"])
(into [] (comp (map p/words) c/cat (map inc)) [\"a\"])")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest into-take-and-drop-preserve-types-and-check-the-count
  (let [result (check-source "(into [] (comp (drop 1) (take 2) (map str/upper-case)) [\"a\" \"b\" \"c\"])
(second (into [:seed] (comp (take 0) (map (fn [a b] :unused)) (filter (fn [] true))) [1]))
(second (into [:seed] (take -1) [1]))
(into [] (take 1.5) [1 2 3])
(into [] (drop \"bad\") [1])
(into [] (take nil) [1])
(into [:seed] (take \"unused\") [])
(into [] (map #(inc %)) [])
(let [take (fn [_] identity)] (into [] (take 1) [1]))")
        ds (:diagnostics result)]
    (is (= [[9 "TSP2345"] [10 "TSP2345"] [13 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of string? :kind vector? :min-count 2 :max-count 2)"
            "nil?"
            "nil?"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of keyword? :kind vector?)"
            "(s/coll-of t/never :kind vector?)"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7 8 11 12])))))

(deftest into-take-and-drop-preserve-source-contracts-from-another-namespace
  (let [source (parse/parse-string
                "labels.clj"
                "(ns labels (:require [clojure.spec.alpha :as s]))
(s/fdef labels :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn labels [] [\"a\" \"b\"])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [labels :as labels] [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef render :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn render [] (into [] (comp (drop 1) (clojure.core/take 2) (map str/upper-case)) (labels/labels)))
(into [] (comp (drop 1) (take 2) (map inc)) (labels/labels))")
        ds (:diagnostics (check/check-files [source client] {}))]
    (is (= [["client.clj" 4 "TSP2345" "inc takes number?, but gets string?"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))))

(deftest into-predicate-transducers-select-the-emitted-elements
  (let [result (check-source "(into [] (comp (remove nil?) (map inc)) [nil 1 2])
(into [] (comp (take-while string?) (map str/upper-case)) [\"a\" 1 \"b\"])
(into [] (drop-while string?) [\"a\" 1 \"b\"])
(second (into [:seed] (drop-while string?) [\"a\" \"b\"]))
(second (into [:seed] (remove (fn [_] :skip)) [1]))
(second (into [:seed] (take-while (fn [_] nil)) [1]))
(into [] (remove nil?) [nil false])
(into [] (comp (drop-while string?) (map inc)) [\"a\" 1 \"b\"])
(into [] (take-while (fn [_ _] true)) [1])
(into [:seed] (drop-while (fn [_ _] true)) [])
(let [remove (fn [_] identity)] (into [] (remove string?) [1]))"
                             {:strict-nil true})
        ds (:diagnostics result)]
    (is (= [[12 "TSP2345"] [13 "TSP2554"] [15 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of int? :kind vector? :max-count 3)"
            "(s/coll-of string? :kind vector? :max-count 3)"
            "(s/coll-of (t/or string? int?) :kind vector? :max-count 3)"
            "nil?"
            "nil?"
            "nil?"
            "(s/coll-of boolean? :kind vector? :max-count 2)"
            "(s/coll-of keyword? :kind vector?)"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7 8 9 10 11 14])))))

(deftest keyword-predicates-refine-optional-fields-in-filtered-maps
  (let [definitions "(s/def ::fk (s/nilable pos-int?))
(s/def ::id (s/or :numeric int? :named string?))
(s/def ::rows (s/coll-of (s/keys :req-un [::id] :opt-un [::fk]) :kind vector?))
(s/def ::ids (s/coll-of pos-int? :kind set?))
(s/fdef foreign-ids :args (s/cat :rows ::rows) :ret ::ids)
"
        filtered (check-source
                  (str definitions
                       "(defn foreign-ids [rows]
  (into #{} (comp (filter (every-pred :fk (comp number? :id))) (map :fk)) rows))
(s/fdef direct :args (s/cat :rows ::rows) :ret (s/coll-of pos-int? :kind vector?))
(defn direct [rows] (mapv :fk (filter :fk rows)))
(s/fdef missing :args (s/cat :rows ::rows) :ret (s/coll-of nil? :kind vector?))
(defn missing [rows] (mapv :fk (remove :fk rows)))")
                  {:strict-nil true})
        shadowed (check-source
                  (str definitions
                       "(defn foreign-ids [rows]
  (let [every-pred (fn [& _] (constantly true))]
    (into #{} (comp (filter (every-pred :fk (comp number? :id))) (map :fk)) rows)))")
                  {:strict-nil true})
        rebound (check-source
                 (str definitions
                      "(defn foreign-ids [rows]
  (with-redefs [clojure.core/every-pred (fn [& _] (constantly true))]
    (set (map :fk (filter (every-pred :fk (comp number? :id)) rows)))))")
                 {:strict-nil true})
        oversized (check-source
                   (str definitions
                        "(defn foreign-ids [rows]
  (into #{} (comp (filter (every-pred :fk "
                        (str/join " " (repeat 64 "(every-pred :fk :id)"))
                        ")) (map :fk)) rows))")
                   {:strict-nil true})]
    (is (empty? (:diagnostics filtered)) (pr-str (:diagnostics filtered)))
    (is (= ["TSP2322"] (codes shadowed)) (pr-str (:diagnostics shadowed)))
    (is (= ["TSP2322"] (codes rebound)) (pr-str (:diagnostics rebound)))
    (is (= ["TSP2322"] (codes oversized)) (pr-str (:diagnostics oversized))))
  (is (= #{7} (into #{} (comp (filter (every-pred :fk (comp number? :id))) (map :fk))
                   [{:id 1} {:id 2 :fk nil} {:id 3 :fk 7} {:id "x" :fk 8}]))))

(deftest collection-predicate-refinement-requires-an-unchanged-root
  (let [definitions "(s/def ::fk (s/nilable pos-int?))
(s/def ::rows (s/coll-of (s/keys :opt-un [::fk]) :kind vector?))
(s/fdef proven-ids :args (s/cat :rows ::rows) :ret (s/coll-of pos-int? :kind vector?))
"
        all-ids "(defn proven-ids [rows]
  (if (every? (every-pred :fk (every-pred :fk :fk)) rows) (mapv :fk rows) []))"
        no-missing-ids "(defn proven-ids [rows]
  (if (not-every? :fk rows) [] (mapv :fk rows)))"
        rebound-every "(alter-var-root #'every? (constantly (constantly true)))\n"
        rebound-not-every "(alter-var-root #'not-every? (constantly (constantly false)))\n"]
    (doseq [[override form expected] [["" all-ids []]
                                      ["" no-missing-ids []]
                                      [rebound-every all-ids ["TSP2322"]]
                                      [rebound-every no-missing-ids []]
                                      [rebound-not-every all-ids []]
                                      [rebound-not-every no-missing-ids ["TSP2322"]]]]
      (let [result (check-source (str definitions override form) {:strict-nil true})]
        (is (= expected (codes result)) (pr-str override form (:diagnostics result)))))))

(deftest into-predicate-transducers-use-guards-from-another-namespace
  (let [api (parse/parse-string
             "parts.clj"
             "(ns parts (:require [clojure.spec.alpha :as s]))
(s/fdef numeric? :args (s/cat :value any?) :ret boolean?)
(defn numeric? [value] (number? value))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [parts :as p] [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef upper :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn upper [] (into [] (comp (remove p/numeric?) (map str/upper-case)) [\"a\" 1 \"b\"]))
(into [] (comp (take-while p/numeric?) (map inc)) [1 \"a\" 2])
(into [] (comp (remove p/numeric?) (map inc)) [1 \"a\"])")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345" "inc takes number?, but gets string?"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))))

(deftest into-partition-all-emits-nonempty-vectors-and-checks-capacity
  (let [result (check-source "(into [] (partition-all 2) [1 2 3])
(into [] (comp (take 1) (partition-all 2) (map #(first %))) [1 2 3])
(into [] (partition-all 0) [1 2 3])
(into [] (partition-all 1.9) [1 2 3])
(into [] (partition-all -0.5) [1 2 3])
(second (into [:seed] (comp (partition-all 2) (map (fn [_ _] :unused))) []))
(second (into [:seed] (comp (take 0) (partition-all 2)) [1]))
(into [] (partition-all -1) [])
(into [] (partition-all 2147483648) [])
(into [] (partition-all \"bad\") [])
(into [] (comp (partition-all 2) (map #(nth % 2))) [1 2 3])
(let [partition-all (fn [_] identity)] (into [] (partition-all 2) [1]))"
                             {:strict-nil true})
        ds (:diagnostics result)]
    (is (= [[12 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"] [15 "TSP330-02"] [16 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of (s/coll-of int? :kind vector? :min-count 1 :max-count 2) :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of (s/coll-of int? :kind vector? :min-count 3 :max-count 3) :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of (s/coll-of int? :kind vector? :min-count 1 :max-count 1) :kind vector? :min-count 3 :max-count 3)"
            "(s/coll-of (s/coll-of int? :kind vector? :min-count 3 :max-count 3) :kind vector? :min-count 1 :max-count 1)"
            "nil?"
            "nil?"]
           (mapv #(main/type-at result "callbacks.clj" % 1) (range 5 12))))))

(deftest into-partition-all-preserves-types-from-another-namespace
  (let [api (parse/parse-string
             "numbers.clj"
             "(ns numbers (:require [clojure.spec.alpha :as s]))
(s/fdef numbers :args (s/cat) :ret (s/coll-of int? :kind vector?))
(defn numbers [] [1 2 3])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [numbers :as n] [clojure.spec.alpha :as s]))
(s/def ::chunk (s/coll-of int? :kind vector? :min-count 1 :max-count 2))
(s/fdef groups :args (s/cat) :ret (s/coll-of ::chunk :kind vector?))
(defn groups [] (into [] (clojure.core/partition-all 2) (n/numbers)))
(s/fdef heads :args (s/cat :size number?) :ret (s/coll-of int? :kind vector?))
(defn heads [size] (into [] (comp (partition-all size) (map #(first %))) (n/numbers)))
(into [] (comp (partition-all 2) (map inc)) (n/numbers))")
        ds (:diagnostics (check/check-files [api client] {:strict-nil true}))]
    (is (= [["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest transducer-construction-happens-before-consuming-the-source
  (let [result (check-source "(into [] (map (throw (Exception.))) [])
(into [] (comp (map (throw (Exception.))) (take 2)) [1])
(into (throw (Exception.)) (map inc) (inc \"unreachable\"))
(transduce (map (throw (Exception.))) + 0 [])
(transduce (throw (Exception.)) + 0 [])
(into [] (map (fn [_] (throw (Exception.)))) [])")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["t/never" "t/never" "t/never" "t/never" "t/never"
            "(s/coll-of t/never :kind vector?)"]
           (mapv #(main/type-at result "callbacks.clj" % 1) (range 5 11)))))
  (is (thrown? IllegalStateException (into [] (map (throw (IllegalStateException.))) [])))
  (is (= [] (into [] (map (fn [_] (throw (IllegalStateException.)))) []))))

(deftest eduction-carries-its-transducer-shape-to-iterating-consumers
  (let [result (check-source "(s/def ::xs (s/coll-of int? :kind vector? :min-count 3 :max-count 5))
(defn labels {:t/sig '[::xs :-> (s/coll-of string? :kind vector? :count 2)]} [xs]
  (vec (eduction (map str) (take 2) xs)))
(defn take-label {:t/sig '[:-> string?]} []
  (first (eduction (map str) [42])))
(defn nested {:t/sig '[::xs :-> (s/coll-of string? :kind vector? :count 2)]} [xs]
  (vec (eduction (map str) (eduction (take 2) xs))))
(vec (eduction))
(vec (eduction (java.util.ArrayList.)))
(eduction (map (throw (Exception.))) [])
(eduction (map inc) [\"wrong\"])
(count (eduction))"
                             {:strict-nil true})]
    (is (= [[15 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of t/never :kind vector? :max-count 0)"
            "(s/coll-of t/unknown :kind vector?)"
            "t/never" "int?"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [12 13 14 16]))))
  (is (= ["1" "2"] (vec (eduction (map str) (take 2) [1 2 3]))))
  (is (empty? (vec (eduction))))
  (is (thrown? UnsupportedOperationException (count (eduction))))
  (let [items (java.util.ArrayList.)
        output (eduction items)]
    (.add items :late)
    (is (= [:late] (vec output)))))

(deftest into-partition-by-checks-the-key-function-and-emits-nonempty-vectors
  (let [result (check-source "(into [] (comp (take 1) (partition-by identity) (map first)) [\"ant\" \"arc\"])
(into [] (partition-by {1 nil 2 false}) [1 1 2])
(into [] (partition-by (fn [_] nil)) [1 2])
(into [] (partition-by (fn [v] (subs v 0 1))) [1])
(into [] (partition-by (fn [a b] a)) [:a])
(second (into [:seed] (comp (take 0) (partition-by (fn [a b] a))) [1]))
(let [partition-by (fn [_] identity)] (into [] (partition-by identity) [1]))"
                             {:strict-nil true})
        ds (:diagnostics result)]
    (is (= [[8 "TSP2345"] [9 "TSP2554"] [11 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of string? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of (t/or (s/coll-of 1 :kind vector?) (s/coll-of 2 :kind vector?)) :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of (s/coll-of #{1 2} :kind vector?) :kind vector? :min-count 1 :max-count 1)"
            "nil?"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7 10])))))

(deftest partition-by-transducers-keep-groups-when-keys-are-known
  (let [source "(ns keyed-groups)
(count (into [] (partition-by {1 nil 2 false}) [1 1 2 2 1]))
(second (first (sequence (partition-by (fn [_] nil)) [:a \"last\"])))
(second (second (into [] (partition-by identity) [:a :clojure.core/none :b :b :a])))
(transduce (partition-by identity)
           (completing (fn [_ group] (if (string? (first group)) (reduced (count group)) (inc (first group)))))
           0 [\"word\" \"word\" :unvisited :later])
(transduce (partition-by identity) (completing (fn [_ group] (count group))) (reduced 0) [1 1 2 2])
(count (into [] (partition-by odd?) [1 3 2 4 5]))
(second (first (into [] (partition-by even?) [0 2 3])))"
        result (check/check-files [(parse/parse-string "keyed-groups.clj" source)] {:strict true :strict-nil true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["3" "\"last\"" ":b" "2" "(s/int-in 1 5)" "3" "2"]
           (mapv #(main/type-at result "keyed-groups.clj" % 1) [2 3 4 5 8 9 10]))))
  (is (= [[:a] [:clojure.core/none :b :b] [:a]]
         (into [] (partition-by identity) [:a :clojure.core/none :b :b :a])))
  (is (= 1 (transduce (partition-by identity) (completing (fn [_ group] (count group))) (reduced 0) [1 1 2 2]))))

(deftest into-partition-by-checks-the-key-contract-from-another-namespace
  (let [api (parse/parse-string
             "items.clj"
             "(ns items (:require [clojure.spec.alpha :as s]))
(s/fdef items :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn items [] [\"ant\" \"arc\" \"bee\"])
(s/fdef bucket :args (s/cat :item string?) :ret (s/nilable string?))
(defn bucket [item] (when (not= item \"nil\") (subs item 0 1)))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [items :as i] [clojure.spec.alpha :as s]))
(s/def ::group (s/coll-of string? :kind vector? :min-count 1))
(s/fdef groups :args (s/cat) :ret (s/coll-of ::group :kind vector?))
(defn groups [] (into [] (clojure.core/partition-by i/bucket) (i/items)))
(into [] (partition-by i/bucket) [42])
(into [] (comp (partition-by i/bucket) (map inc)) (i/items))")
        ds (:diagnostics (check/check-files [api client] {:strict-nil true}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest predicate-transducers-retain-lower-bounds-when-all-inputs-pass
  (let [result (check-source "(s/def ::ints (s/coll-of int? :kind vector? :min-count 2 :max-count 4))
(s/def ::out (s/coll-of int? :kind vector? :min-count 2 :max-count 4))
(s/def ::seq-out (s/coll-of int? :kind seq? :min-count 2 :max-count 4))
(defn filtered {:t/sig '[::ints :-> ::out]} [xs] (into [] (filter int?) xs))
(defn removed {:t/sig '[::ints :-> ::seq-out]} [xs] (sequence (remove nil?) xs))
(defn prefix {:t/sig '[::ints :-> ::out]} [xs] (vec (eduction (take-while int?) xs)))
(defn suffix {:t/sig '[::ints :-> ::out]} [xs] (into [] (drop-while nil?) xs))
(defn truthy {:t/sig '[::ints :-> ::out]} [xs] (into [] (filter (fn [_] :keep)) xs))
(into [] (filter int?) [1 :skip 2])
(count (sequence (take-while nil?) [1 2]))" {:strict-nil true})
        start (inc (count (str/split-lines spec-source)))]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of int? :kind vector? :max-count 3)" "0"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [(+ start 8) (+ start 9)]))))
  (let [xs [1 2]]
    (is (= xs (into [] (filter int?) xs)))
    (is (= xs (vec (sequence (remove nil?) xs))))
    (is (= xs (vec (eduction (take-while int?) xs))))
    (is (= xs (into [] (drop-while nil?) xs)))))

(deftest into-distinct-and-dedupe-preserve-the-input-type
  (let [r (check-source "(into [] (distinct) [nil nil false nil false])
(into [] (dedupe) [nil nil false false nil])
(into [] (comp (distinct) (dedupe) (map inc)) [1 1 2 1])
(second (into [:seed] (comp (distinct) (dedupe) (map (fn [_ _] :unused))) []))
(let [distinct (fn [] identity)] (into [] (distinct) [1]))"
                        {:strict-nil true})
        ds (:diagnostics r)]
    (is (= [[9 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))
    (is (= ["(s/coll-of (s/nilable boolean?) :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of (s/nilable boolean?) :kind vector? :min-count 3 :max-count 3)"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "nil?"]
           (mapv #(main/type-at r "callbacks.clj" % 1) (range 5 9))))))

(deftest dedupe-transducers-can-skip-the-initial-sentinel
  (let [result (check-source "(count (sequence (dedupe) [:clojure.core/none]))
(count (vec (eduction (dedupe) [:clojure.core/none])))
(count (sequence (dedupe) [1]))
(count (sequence (distinct) [:clojure.core/none]))" {:strict-nil true})
        start (inc (count (str/split-lines spec-source)))]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["0" "(s/int-in 0 2)" "1" "1"]
           (mapv #(main/type-at result "callbacks.clj" % 1) (range start (+ start 4))))))
  (is (empty? (sequence (dedupe) [:clojure.core/none])))
  (is (empty? (vec (eduction (dedupe) [:clojure.core/none]))))
  (is (= [1] (vec (sequence (dedupe) [1]))))
  (is (= [:clojure.core/none] (vec (sequence (distinct) [:clojure.core/none])))))

(deftest rebound-transducer-constructors-do-not-prove-result-shapes
  (let [result (check-source "(with-redefs [clojure.core/dedupe (fn [] (drop 1))]
  (sequence (dedupe) [1]))
(with-redefs-fn {#'clojure.core/comp (fn [& _] (drop 1))}
  (fn [] (sequence (comp (map identity)) [1])))" {:strict-nil true})
        diagnostics (:diagnostics result)]
    (is (= ["TSP210-01" "TSP210-01"] (mapv :code diagnostics)) (pr-str diagnostics))
    (is (every? #(str/starts-with? (:message %) "sequence: transducer") diagnostics)
        (pr-str diagnostics)))
  (is (empty? (with-redefs [clojure.core/dedupe (fn [] (drop 1))]
                (sequence (dedupe) [1])))))

(deftest into-distinct-and-dedupe-preserve-source-contracts-from-another-namespace
  (let [api (parse/parse-string
             "items.clj"
             "(ns items (:require [clojure.spec.alpha :as s]))
(s/fdef items :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn items [] [\"ant\" \"ant\" \"bee\" \"ant\"])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [items :as i] [clojure.spec.alpha :as s] [clojure.core :as c] [clojure.string :as str]))
(s/fdef clean :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn clean [] (into [] (comp (dedupe) (c/distinct) (map str/upper-case)) (i/items)))
(into [] (comp (distinct) (map inc)) (i/items))
(into [] (comp (dedupe) (map inc)) (i/items))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345" "inc takes number?, but gets string?"]
            ["client.clj" 5 "TSP2345" "inc takes number?, but gets string?"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))))

(deftest medley-distinct-by-uses-tuple-contracts-across-files
  (let [api (parse/parse-string "producer.clj"
              "(ns producer (:require [clojure.spec.alpha :as s] [medley.core :as m]))
(s/def ::row (s/tuple string? int?))
(s/def ::rows (s/coll-of ::row :kind vector? :min-count 1))
(s/fdef unique :args (s/cat :rows ::rows))
(defn unique [rows] (m/distinct-by first rows))
(s/fdef bad-key :args (s/cat :rows ::rows))
(defn bad-key [rows] (m/distinct-by (fn [[label _]] (inc label)) rows))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [producer :as p] [medley.core :as m]))
(let [[label id] (first (p/unique [[\"ok\" 1]]))] (subs label 0) (inc id))
(let [[label id] (first (p/unique [[\"ok\" 1]]))] (inc label) (subs id 0))
(m/distinct-by inc [])
(m/distinct-by first 42)")
        issues (:diagnostics (check/check-files [client api] {:strict-nil true}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["producer.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [source (parse/parse-string "medley/core.clj"
                 "(ns medley.core) (defn distinct-by [f xs] [(f xs)])")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [medley.core :refer [distinct-by]]))
(distinct-by inc 1)")
        issues (:diagnostics (check/check-files [source client] {}))]
    (is (not-any? #(= "TSP2345" (:code %)) issues) (pr-str issues))))

(deftest into-medley-distinct-by-preserves-nonempty-input
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [medley.core :as m]))
(s/def ::labels (s/coll-of string? :kind vector? :min-count 1))
(s/fdef labels :args (s/cat :xs ::labels) :ret ::labels)
(defn labels [xs] (into [] (comp (map #(subs % 0)) (m/distinct-by count)) xs))
(s/fdef invalid :args (s/cat :xs ::labels) :ret any?)
(defn invalid [xs] (into [] (m/distinct-by inc) xs))
(s/fdef impossible :args (s/cat :xs (s/tuple string? string?)) :ret (s/tuple string? string?))
(defn impossible [xs] (into [] (m/distinct-by count) xs))
(defn empty-source [] (into [:seed] (m/distinct-by inc) []))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/labels [\"a\" \"b\" \"cat\"])
(a/labels [])
(a/labels [7])
(a/empty-source)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 6 "TSP2345"] ["api.clj" 8 "TSP330-01"]
            ["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [source (parse/parse-string "medley/core.clj" "(ns medley.core) (defn distinct-by [f] (map f))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [medley.core :as m]))
(into [] (m/distinct-by count) [\"word\"])")
        issues (:diagnostics (check/check-files [source client] {}))]
    (is (= ["TSP210-01"] (mapv :code issues)) (pr-str issues))))

(deftest into-transducers-preserve-proven-output-lengths
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::strings (s/coll-of string? :kind vector? :min-count 1))
(s/fdef normalized :args (s/cat :xs (s/nilable ::strings)) :ret (s/nilable ::strings))
(defn normalized [xs] (when (seq xs) (into [] (comp (map #(subs % 0)) (distinct)) xs)))
(s/fdef exact :args (s/cat :xs (s/tuple string? string?)) :ret (s/tuple string? string?))
(defn exact [xs] (into [] (map-indexed (fn [_ word] (subs word 0))) xs))
(s/fdef filtered :args (s/cat :xs ::strings) :ret ::strings)
(defn filtered [xs] (into [] (filter (constantly false)) xs))
(s/fdef deduped :args (s/cat :xs (s/tuple string? string?)) :ret (s/tuple string? string?))
(defn deduped [xs] (into [] (comp (map identity) (dedupe)) xs))
(s/fdef sampled :args (s/cat :xs ::strings) :ret ::strings)
(defn sampled [xs] (into [] (comp (map identity) (random-sample 0.5)) xs))
(s/fdef labels :args (s/cat :xs ::strings) :ret (s/coll-of string? :kind set? :min-count 1))
(defn labels [xs] (into #{} (map identity) xs))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/normalized [\"alpha\"])
(a/normalized nil)
(a/normalized [])
(a/exact [\"a\" \"b\"])
(a/exact [\"a\"])
(a/labels [\"a\" \"a\"])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP330-01"] ["api.clj" 10 "TSP330-01"] ["api.clj" 12 "TSP330-01"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP330-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest sequence-keeps-coerced-positions-and-transduced-counts
  (let [source (parse/parse-string "sequences.clj" "(ns sequences)
(nth (sequence [:a 2 \"three\"]) 1)
(second (sequence (lazy-seq [:a :b])))
(count (sequence nil))
(first (sequence (map #(subs % 1)) [\"one\" \"two\"]))
(count (sequence (comp (map inc) (take 1)) [1 2 3]))
(count (sequence (filter (constantly false)) [1 2]))
(sequence (map (fn [a b] (+ a b))) [1 2] [3 4])
(sequence (throw (Exception.)) [])
(sequence (take (throw (Exception.))) [])
(sequence (map identity) (throw (Exception.)))
(sequence (throw (Exception.)) [] [])
(sequence)
(sequence 42)
(sequence (map +) [1] 42)
(sequence (map inc) [\"bad\"])
(defn opaque [xf xs] (sequence xf xs))")
        result (check/check-files [source] {})
        diagnostics (:diagnostics result)]
    (is (= ["2" ":b" "0" "\"ne\"" "1" "0" "(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"
            "t/never" "t/never" "t/never" "t/never"]
           (mapv #(main/type-at result "sequences.clj" % 1) (range 2 13))))
    (is (= [[13 "TSP2554"] [14 "TSP2345"] [15 "TSP2345"] [16 "TSP2345"] [17 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (str/starts-with? (:message (last diagnostics)) "sequence: transducer")))
  (let [source (lazy-seq (throw (Exception.)))]
    (is (identical? source (sequence source))))
  (is (instance? clojure.lang.PersistentList$EmptyList (sequence nil)))
  (is (instance? clojure.lang.PersistentList$EmptyList (sequence (filter (constantly false)) [1 2])))
  (is (instance? clojure.lang.LazySeq (sequence (map inc) [1 2])))
  (is (= [4 6] (vec (sequence (map +) [1 2] [3 4])))))

(deftest sequence-maps-each-input-and-preserves-shortest-counts
  (let [source (parse/parse-string "sequences.clj" "(ns sequences)
(count (sequence (map +) [1 2] [3 4 5]))
(first (sequence (map :missing) [{:available 1}] [\"fallback\"]))
(count (sequence (map (fn [one] (subs one 0))) [] [1]))
(sequence (comp (map +) (take 1)) [1] [2])
(sequence (map (fn [_ _] (throw (Exception.)))) [1] [2])
(sequence (map (throw (Exception.))) [] [1])")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["2" "\"fallback\"" "0" "(s/coll-of int? :kind seq? :min-count 1 :max-count 1)" "t/never" "t/never"]
           (mapv #(main/type-at result "sequences.clj" % 1) (range 2 8)))))
  (is (= ["fallback"] (vec (sequence (map :missing) [{:available 1}] ["fallback"]))))
  (is (empty? (sequence (map (fn [_] :unused)) [] [1])))
  (is (thrown? Exception (sequence (map (fn [_ _] (throw (Exception.)))) [1] [2]))))

(deftest sequence-composes-a-leading-map-over-several-sources
  (let [source (parse/parse-string "zipped.clj" "(ns zipped)
(second (sequence (comp (map (fn [flag value] (when flag value))) (remove nil?))
                  [true false true] [1 :skip \"last\" :unused]))
(first (sequence (comp (comp (map (fn [tag value] [tag value])) (filter second)) (map first) (take 1))
                 [:skip :keep :later] [nil true false]))
(nth (sequence (comp (map +) (take 10)) [1 2] [3]) 1 :end)
(count (sequence (comp (map +) (map inc)) [1 \"outside\"] [2]))
(count (sequence (comp (map (fn [_] :unused)) (filter string?)) [] [2]))
(sequence (comp (map +) (take (throw (Exception.)))) [] [1])
(sequence (comp (map (fn [_ _] (throw (Exception.)))) (take 0)) [1] [2])
(sequence (comp (map +) (take 1)) [1] 42)")
        result (check/check-files [source] {:strict true})]
    (is (= [[11 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"last\"" ":keep" ":end" "1" "0" "t/never" "t/never"]
           (mapv #(main/type-at result "zipped.clj" % 1) [2 4 6 7 8 9 10]))))
  (is (= [1 "last"] (vec (sequence (comp (map (fn [flag value] (when flag value))) (remove nil?))
                                     [true false true] [1 :skip "last" :unused]))))
  (is (thrown? Exception
               (sequence (comp (map (fn [_ _] (throw (Exception.)))) (take 0)) [1] [2]))))

(deftest sequence-reports-the-leading-step-that-cannot-accept-several-inputs
  (let [source (parse/parse-string "zipped-arity.clj" "(ns zipped-arity)
(sequence (filter string?) [\"first\"] [\"extra\"])
(let [xf (comp (take 1) (map +))]
  (sequence xf [1] [2]))
(sequence (drop 1) [] [2])
(sequence (mapcat vector) [1] [2])")
        result (check/check-files [source] {})
        diagnostics (:diagnostics result)]
    (is (= [[2 "TSP2554"] [4 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [[2 "leading transducer"] [3 "leading transducer"]]
           (mapv (fn [diagnostic] ((juxt (comp :row :pos) :message) (first (:related diagnostic))))
                 diagnostics))))
  (is (thrown? clojure.lang.ArityException (sequence (filter string?) ["first"] ["extra"])))
  (is (empty? (sequence (drop 1) [] [2]))))

(deftest sequence-checks-cat-arity-and-preserves-known-empty-results
  (let [source (parse/parse-string "zipped-cat.clj" "(ns zipped-cat)
(sequence cat [[1]] [2])
(sequence (comp cat (map str)) [[1]] [2])
(count (sequence cat [[1]] []))
(count (sequence (drop 1) [] [2]))
(count (sequence (comp cat (fn [rf] (fn [acc] (rf (rf acc :end))))) [] [2]))")
        result (check/check-files [source] {})
        diagnostics (:diagnostics result)]
    (is (= [[2 "TSP2554"] [3 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(= "sequence passes 2 inputs, but cat accepts one" (:message %)) diagnostics))
    (is (= [11 17] (mapv #(get-in % [:related 0 :pos :col]) diagnostics)))
    (is (= ["0" "0" "int?"] (mapv #(main/type-at result "zipped-cat.clj" % 1) [4 5 6]))))
  (is (thrown? clojure.lang.ArityException (sequence cat [[1]] [2])))
  (is (empty? (sequence cat [[1]] [])))
  (is (= [:end] (vec (sequence (comp cat (fn [rf] (fn [acc] (rf (rf acc :end))))) [] [2])))))

(deftest sequence-passes-all-sources-through-leading-identity-steps
  (let [source (parse/parse-string "neutral-steps.clj" "(ns neutral-steps)
(first (sequence (comp identity (map (fn [_ x] x))) [1] [\"text\"]))
(second (sequence (comp identity (comp (comp) (map (fn [_ x] x))) (take 2)) [:a :b :c] [\"skip\" \"ok\" \"extra\"]))
(first (let [expand (mapcat vector)] (sequence (comp (comp) identity expand) [:kept] [1])))
(sequence identity [1] [2])
(count (sequence (comp identity (comp)) [1] []))")
        result (check/check-files [source] {})]
    (is (= [[5 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"text\"" "\"ok\"" ":kept" "0"]
           (mapv #(main/type-at result "neutral-steps.clj" % 1) [2 3 4 6]))))
  (is (= [[1 "text"]] (vec (sequence (comp identity (comp) (map vector)) [1] ["text"]))))
  (is (thrown? clojure.lang.ArityException (sequence (comp identity (comp)) [1] [2]))))

(deftest sequence-resolves-local-transducers-in-their-definition-scopes
  (let [source (parse/parse-string "zipped-aliases.clj" "(ns zipped-aliases)
(count (let [f + xf (map f) alias xf f str]
         (sequence (comp alias (map inc)) [1 \"outside\"] [2])))
(first (let [mapper (map (fn [_ value] value)) offset (drop 1)
             pipeline (comp mapper offset) alias pipeline offset (drop 0)]
         (sequence (comp alias (take 1)) [:first :second] [\"skip\" \"kept\"])))
(second (let [expand (mapcat vector)] (sequence expand [:a :outside] [\"ready\"])))
(count (let [unreached (map (fn [_ _] (inc \"unused\")))] (sequence unreached [] [1])))
(let [xf (map +)] (let [xf (fn [rf] rf)] (sequence xf [1] [2])))
(let [xf (map (fn [_] (throw (Exception.))))] (sequence xf [1]))")
        result (check/check-files [source] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["1" "\"kept\"" "\"ready\"" "0" "(s/coll-of t/unknown :kind seq?)" "t/never"]
           (mapv #(main/type-at result "zipped-aliases.clj" % 1) [2 4 7 8 9 10]))))
  (let [source (parse/parse-string "zipped-invalid.clj" "(ns zipped-invalid)
(let [xf (map (fn [x y] (+ x y))) alias xf]
  (sequence alias [1] [\"bad\"]))")
        result (check/check-files [source] {:strict true})]
    (is (= [[2 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= ["kept"]
         (let [mapper (map (fn [_ value] value)) offset (drop 1)
               pipeline (comp mapper offset) alias pipeline offset (drop 0)]
           (vec (sequence (comp alias (take 1)) [:first :second] ["skip" "kept"]))))))

(deftest sequence-flattens-mapped-rows-over-several-sources
  (let [source (parse/parse-string "zipped-groups.clj" "(ns zipped-groups)
(count (sequence (mapcat vector) [:a :b :outside] [\"ready\" false]))
(second (sequence (mapcat vector) [:a :outside] [\"ready\"]))
(last (sequence (comp (mapcat (fn [flag value] (when flag [value value]))) (take 3))
                [true false true] [1 :skip \"last\" :outside]))
(sequence (mapcat (fn [_ _] 42)) [1] [2])")
        result (check/check-files [source] {:strict true})]
    (is (= [[6 "TSP2345" "mapcat cannot reduce callback result 42"]]
           (mapv (juxt (comp :row :pos) :code :message) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["4" "\"ready\"" "\"last\""]
           (mapv #(main/type-at result "zipped-groups.clj" % 1) [2 3 4]))))
  (is (= [:a "ready" :b false]
         (vec (sequence (mapcat vector) [:a :b :outside] ["ready" false])))))

(deftest sequence-checks-mapped-callbacks-on-aligned-positions
  (let [source (parse/parse-string "mapped-rows.clj" "(ns mapped-rows)
(first (sequence (map identity) [\"first\" 7]))
(second (sequence (map (fn [_ value] value)) [:a :b] [1 \"last\" :unused]))
(nth (sequence (map (fn [_ value] value)) [:a :b] [1 \"last\" :unused]) 2 :end)
(second (sequence (map (fn [flag value] (if flag (inc value) (count value))))
                  [false true] [\"name\" 42]))
(sequence (map (fn [flag value] (if flag (inc value) (count value))))
          [false true] [\"name\" :invalid])")
        result (check/check-files [source] {:strict true})]
    (is (= [[7 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"first\"" "\"last\"" ":end" "43"]
           (mapv #(main/type-at result "mapped-rows.clj" % 1) [2 3 4 5]))))
  (is (= [4 43] (vec (sequence (map (fn [flag value] (if flag (inc value) (count value))))
                               [false true] ["name" 42 :unused])))))

(deftest sequence-checks-nonreturning-single-source-mappers
  (let [source (parse/parse-string "never_sequences.clj" "(ns never-sequences)
(sequence (map (fn [_] (throw (IllegalStateException.)))) [1])
(count (sequence (map (fn [_] (throw (IllegalStateException.)))) []))
(defn maybe-empty [flag]
  (count (sequence (map (fn [_] (throw (IllegalStateException.)))) (if flag [1] []))))")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["t/never" "0" "0"]
           (mapv (fn [[row col]] (main/type-at result "never_sequences.clj" row col)) [[2 1] [3 1] [5 3]]))))
  (let [mapper (map (fn [_] (throw (IllegalStateException.))))]
    (is (empty? (sequence mapper [])))
    (is (thrown? IllegalStateException (sequence mapper [1])))))

(deftest into-interpose-includes-the-separator-when-the-input-can-repeat
  (let [r (check-source "(into [] (interpose nil) [1 2])
(into [] (interpose false) [1 2])
(into [] (comp (interpose :sep) (map inc)) [1])
(into [] (comp (take 0.5) (interpose :sep) (map inc)) [1 2])
(into [] (comp (interpose 0) (drop 2) (interpose :sep) (map inc)) [1 2])
(second (into [:seed] (comp (drop 2) (interpose :sep) (map (fn [_ _] :unused))) [1 2]))
(second (into [:seed] (comp (interpose :sep) (map (fn [_ _] :unused))) []))
(into [] (interpose :sep) {:key 1})
(into [] (comp cat (interpose :sep) (map inc)) [[1 2]])
(into [] (comp (mapcat (fn [group] group)) (interpose :sep) (map inc)) [[1 2]])
(into [] (comp (interpose :sep) (map inc)) [1 2])
(into [] (interpose (inc \"bad\")) [])
(into [] (comp (interpose (throw (Exception.))) (map (fn [_ _] :unused))) [1])
(into [] (interpose :sep) '(1))
(into [] (interpose :sep) (list 1))
(into [] (interpose :sep) (long-array 1))"
                        {:strict-nil true})
        ds (:diagnostics r)]
    (is (= [[13 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of (s/nilable int?) :kind vector? :min-count 3 :max-count 3)"
            "(s/coll-of (t/or int? boolean?) :kind vector? :min-count 3 :max-count 3)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
            "nil?"
            "nil?"
            "(s/coll-of (s/coll-of #{:key 1} :kind vector?) :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"]
           (mapv #(main/type-at r "callbacks.clj" % 1) (concat (range 5 13) [18 19 20]))))))

(deftest into-interpose-uses-spec-bounds-from-another-namespace
  (let [api (parse/parse-string
             "items.clj"
             "(ns items (:require [clojure.spec.alpha :as s]))
(s/fdef one :args (s/cat) :ret (s/coll-of int? :kind vector? :min-count 1 :max-count 1))
(defn one [] [10])
(s/fdef two :args (s/cat) :ret (s/coll-of int? :kind vector? :min-count 2 :max-count 2))
(defn two [] [10 20])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [items :as i] [clojure.spec.alpha :as s] [clojure.core :as c]))
(s/def ::numbers (s/coll-of int? :kind vector?))
(s/fdef single :args (s/cat) :ret ::numbers)
(defn single [] (into [] (comp (c/interpose :sep) (map inc)) (i/one)))
(s/fdef prefix :args (s/cat) :ret ::numbers)
(defn prefix [] (into [] (comp (take 1) (map inc) (interpose :sep) (map inc)) (i/two)))
(s/fdef suffix :args (s/cat) :ret ::numbers)
(defn suffix [] (into [] (comp (drop 1) (interpose :sep) (map inc)) (i/two)))
(into [] (comp (interpose :sep) (map inc)) (i/two))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest into-composes-transducers-in-element-order
  (let [forms ["(into [] (comp (map str) (map str/upper-case)) [1 2])"
               "(into #{} (comp (filter string?) (map count)) [1 \"name\"])"
               "(into [] (clojure.core/comp (comp (map str)) (filter string?) (map count)) [1])"
               "(into [] (comp) [1 2])"
               "(into [42] (comp (filter (fn [_] false)) (map str)) [1])"
               "(into [] (comp (map :name) (map str)) [])"]
        result (check-source (str/join "\n" forms))
        start (inc (count (str/split-lines spec-source)))]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of string? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of int? :kind set? :max-count 2)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of int? :kind vector?)"
            "(s/coll-of t/never :kind vector?)"]
           (mapv #(main/type-at result "callbacks.clj" % 1) (range start (+ start (count forms))))))))

(deftest into-reports-failing-transducer-links-and-opaque-stages
  (let [forms ["(into [] (comp (map str/trim) (map str)) [1])"
               "(into [] (comp (map str) (map inc)) [1])"
               "(into [] (comp (map inc) (fn [rf] rf) (filter (fn [_] false))) [\"bad\"])"
               "(into [] (comp (filter (fn [_] false)) (fn [rf] rf)) [])"
               "(let [comp (fn [& stages] identity)] (into [] (comp (map str) (map inc)) [1]))"
               "(into [] (comp (fn [rf] rf) (map (fn [_] (inc \"bad\")))) [1])"]
        result (check-source (str/join "\n" forms))
        start (inc (count (str/split-lines spec-source)))
        diagnostics (:diagnostics result)]
    (is (= ["TSP2345" "TSP2345" "TSP2345" "TSP210-01" "TSP210-01" "TSP210-01" "TSP210-01" "TSP2345"]
           (codes result)) (pr-str diagnostics))
    (is (= (mapv #(+ start %) [0 1 2 2 3 4 5 5])
           (mapv (comp :row :pos) diagnostics)))
    (is (= (inc (str/index-of (second forms) "inc")) (get-in diagnostics [1 :pos :col])))
    (is (= (inc (str/index-of (nth forms 2) "(fn [rf] rf)")) (get-in diagnostics [3 :pos :col])))
    (is (= "(s/coll-of t/unknown :kind vector?)" (main/type-at result "callbacks.clj" (+ start 3) 1))))
  (let [result (check-source "(into [] (comp (map #(str #_(t/any \"fixture\") %)) (map count)) [1])")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))
    (is (= {:cast 0 :ignore 0 :any 1} (:trust result)))))

(deftest spec-gives-the-inline-callback-a-parameter-type
  (doseq [source ["(use-name (fn [name] (str/upper-case name)))"
                  "(use-name #(str/upper-case %))"
                  "(let [use use-name] (use (clojure.core/fn [name] (str/upper-case name))))"]]
    (let [res (check-source source {:strict true})]
      (is (empty? (codes res)) (pr-str (:diagnostics res)))))
  (let [source "(use-name (fn [name] (str (inc name))))"
        res (check-source source {:strict true})
        col (inc (str/last-index-of source "name"))
        row (inc (count (str/split-lines spec-source)))
        d (first (:diagnostics res))]
    (is (= ["TSP2345"] (codes res)) (pr-str (:diagnostics res)))
    (is (= [row col] ((juxt :row :col) (:pos d))))
    (is (= "string?" (main/type-at res "callbacks.clj" row col)))
    (is (some #(and (= [row col] ((juxt :row :col) (:pos %)))
                    (= {:source :callback :parameter 1 :type {:t :prim :name :string}} (:context %)))
              (:types res))))
  (let [source "(use-name #(str/upper-case %))"
        res (check-source source)
        row (inc (count (str/split-lines spec-source)))]
    (is (= "[string? :-> string?]" (main/type-at res "callbacks.clj" row (inc (str/index-of source "#")))))))

(deftest checks-callback-arity-and-actual-return
  (doseq [[source expected] [["(use-name (fn [a b] (str a b)))" "TSP2554"]
                             ["(use-name #(str %2))" "TSP2554"]
                             ["(use-name #(str \"constant\"))" "TSP2554"]
                             ["(use-name (fn [name] 42))" "TSP2345"]
                             ["(use-name (fn [name] nil))" "TSP2345"]]]
    (let [res (check-source source)]
      (is (= [expected] (codes res)) (pr-str (:diagnostics res)))))
  (let [source "(use-name (fn [name] (.trim ^String name)))"]
    (is (empty? (codes (check-source source))))
    (is (= ["TSP2345"] (codes (check-source source {:strict-nil true})))))
  (is (= ["TSP2345"] (codes (check-source "(use-name (fn [name] (System/getProperty name)))")))))

(deftest explicit-signatures-contextualize-destructuring-and-check-hints
  (let [res (check-source
             "(s/def ::name string?)
              (s/def ::person (s/keys :req-un [::name]))
              (defn use-person {:t/sig '[[::person :-> string?] :-> string?]} [f] (f {:name \"Ada\"}))
              (use-person (fn [{:keys [name]}] (str/upper-case name)))
              (use-person (fn [{:keys [name]}] (str (inc name))))")]
    (is (= ["TSP2345"] (codes res)) (pr-str (:diagnostics res))))
  (let [res (check-source
             "(defn use-number {:t/sig '[[number? :-> string?] :-> string?]} [f] (f 1.5))
              (use-number (fn [^long n] (str n)))")]
    (is (= ["TSP2345"] (codes res)) (pr-str (:diagnostics res)))))

(deftest unresolved-overload-contexts-stay-unresolved
  (let [res (check-source
             "(defn run {:t/sig '(t/fn ([[string? :-> string?] :-> string?]
                                        [[int? :-> int?] :-> int?]))}
                [f] (throw (Exception.)))
              (run (fn [x] x))")]
    (is (= ["TSP210-01"] (codes res)) (pr-str (:diagnostics res)))))

(deftest contextual-bodies-and-directives-are-checked-once
  (let [res (check-source "(use-name (fn [name] (str #_(t/any \"fixture\") name)))")]
    (is (empty? (codes res)) (pr-str (:diagnostics res)))
    (is (= {:any 1 :cast 0 :ignore 0} (:trust res)))))

(deftest overloads-use-ordinary-arguments-before-callbacks
  (let [source "(defn use-kind {:t/sig '(t/fn ([[string? :-> string?] #{:name} :-> string?]
                                              [[int? :-> int?] #{:count} :-> int?]))}
                  [f k] (throw (Exception.)))\n"]
    (is (empty? (codes (check-source (str source
                                          "(use-kind #(str/upper-case %) :name)\n"
                                          "(use-kind #(inc %) :count)")))))
    (is (= ["TSP2345"] (codes (check-source (str source "(use-kind #(str (inc %)) :name)")))))))

(deftest variadic-and-keyword-arguments-have-context
  (let [source "(defn use-rest {:t/sig '[[string? & int? :-> string?] :-> string?]}
                  [f] (f \"Ada\" 1))\n"]
    (doseq [callback ["(fn [name & ns] (if-let [n (first ns)] (str (inc n)) (str/upper-case name)))"
                      "#(if-let [n (first %&)] (str (inc n)) (str/upper-case %))"
                      "(fn ([name] (str/upper-case name))
                           ([name & ns] (if-let [n (first ns)] (str (inc n)) name)))"]]
      (let [res (check-source (str source "(use-rest " callback ")") {:strict-nil true})]
        (is (empty? (codes res)) (pr-str (:diagnostics res)))))
    (is (= ["TSP2345"]
           (codes (check-source (str source "(use-rest (fn ([name] 42) ([name & xs] name)))"))))))
  (is (empty? (codes (check-source "(defn configure [& {:keys [::on-name]}] \"configured\")
                                   (configure ::on-name #(str/upper-case %))")))))

(deftest let-bound-callbacks-capture-their-definition-scope
  (doseq [source ["(let [f (fn [name] (str/upper-case name)) g f] (use-name g))"
                  "(let [title \"old\" f (fn [name] (str (str/upper-case title) name)) title 42] (use-name f))"
                  "(let [f (fn [name] (str/upper-case name))] (f \"Ada\"))"
                  "(use-name (fn self [name] (if (str/blank? name) (self \"Ada\") name)))"]]
    (let [res (check-source source)]
      (is (empty? (codes res)) (pr-str (:diagnostics res)))))
  (doseq [source ["(let [f (fn [name] (str (inc name)))] (use-name f))"
                  "(let [f (fn [x] (inc \"bad\"))] 0)"
                  "(use-name (fn self [name] (self 42)))"]]
    (let [res (check-source source)]
      (is (= ["TSP2345"] (codes res)) (pr-str (:diagnostics res)))))
  (is (= ["TSP210-01"]
         (codes (check-source "(defn- left [x] (right x)) (defn- right [x] (left x))
                              (defn use-cycle {:t/sig '[:-> string?]} [] (left 1))")))))

(deftest collection-callback-selects-the-runtime-arity
  (is (empty? (codes (check-source "(mapv (fn ([x] (inc x)) ([x y] \"other\")) [1 2])"))))
  (is (= ["TSP2554"] (codes (check-source "(mapv (fn [a b] (str a b)) [1 2])"))))
  (is (= ["TSP2345"] (codes (check-source "(mapv #(+ %1 %2) [1 2] [\"a\" \"b\"])"))))
  (is (empty? (codes (check-source "(mapv #(+ %1 %2) [1 2] [3 4])")))))

(deftest directly-invoked-function-literals-use-their-arguments
  (let [api (parse/parse-string
             "source.clj"
             "(ns source (:require [clojure.spec.alpha :as s]))
(s/def ::value int?)
(s/fdef row :args (s/cat) :ret (s/keys :req-un [::value]))
(defn row [] {:value 42})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [source :as s]))
(inc ((fn [{:keys [value]}] value) (s/row)))
(#(subs % 1) \"abc\")
((fn [x] (subs x 1)) 42)
((fn [x] x))")
        r (check/check-files [api client] {:strict true})]
    (is (= [[4 "TSP2345"] [5 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["int?" "string?"] (mapv #(main/type-at r "client.clj" % 1) [2 3]))))
  (let [r (check-source "((fn [x] (str x)) #_(t/any \"fixture\") 42)")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= 1 (get-in r [:trust :any])))))

(deftest set-and-concat-keep-shapes-as-function-values
  (let [source (parse/parse-string "collections.clj" "(ns collections (:require [clojure.spec.alpha :as s]))
(let [make-set set] (count (make-set [:a :a :b])))
(let [append concat] (count (append [:a] [:b :c])))
(let [make-set set] (count (make-set nil)))
(let [append concat] (count (append)))
(defn combined {:t/sig '[:-> (s/coll-of keyword? :kind set? :min-count 1 :max-count 4)]} []
  ((comp set concat) [:a :b] [:b :c]))
(defn merged {:t/sig '[:-> (s/coll-of keyword? :kind set?)]} []
  (:keep (merge-with (comp set concat) {:keep #{:a}} {:keep [:a :b]})))
(defn indirect {:t/sig '[(s/coll-of (s/coll-of keyword? :kind vector? :count 1) :min-count 2) :-> (s/coll-of keyword? :kind seq?)]} [parts]
  (let [append concat]
    (apply append parts)))
(defn direct {:t/sig '[(s/coll-of (s/coll-of keyword? :kind vector? :count 1) :min-count 2) :-> (s/coll-of keyword? :kind seq? :min-count 2)]} [parts]
  (apply concat parts))
(defn from-reducer {:t/sig '[clojure.lang.IReduceInit :-> set?]} [items]
  (let [make-set set] (make-set items)))")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["2" "3" "0" "0"]
           (mapv #(main/type-at result "collections.clj" % 1) (range 2 6))))
    (is (= "(s/coll-of keyword? :kind seq?)"
           (main/type-at result "collections.clj" 12 5)))
    (is (= "(s/coll-of keyword? :kind seq? :min-count 2)"
           (main/type-at result "collections.clj" 14 3))))
  (let [source (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs-fn {#'set (fn [_] :replacement) #'concat (fn [& _] :replacement)} (fn [] nil))
(set [:a])
(concat [:a])
(let [make-set set] (make-set [:a]))
(apply concat [[:a]])")
        result (check/check-files [source] {})]
    (is (= (repeat 4 "t/unknown")
           (map #(main/type-at result "rebound.clj" % 1) (range 3 7)))))
  (is (= #{:a :b :c} ((comp set concat) [:a :b] [:b :c]))))

(deftest get-keeps-lookup-shapes-as-a-function-value
  (let [source (parse/parse-string "lookup.clj" "(ns lookup)
((partial get {:k 1 :other \"text\"}) :k)
(apply get [{:k 1} :missing :fallback])
(let [lookup get] (lookup [1 \"tail\"] 1))
(let [lookup get] (lookup {:k nil} :k :fallback))
(let [read-value (comp (partial get {:k \"good\"}) keyword)] (read-value \"k\"))
(defn opaque [^Object value] (get value :k :fallback))
(defn joined [^Object value flag]
  (get (if flag (Object.) value) :k :fallback))
(defn joined-indirect [^Object value flag]
  (let [lookup get] (lookup (if flag value (Object.)) :k :fallback)))")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["1" ":fallback" "\"tail\"" "nil?"]
           (mapv #(main/type-at result "lookup.clj" % 1) (range 2 6))))
    (is (= ["t/unknown" "t/unknown" "t/unknown"]
           (mapv (fn [[row col]] (main/type-at result "lookup.clj" row col)) [[7 30] [9 3] [11 3]]))))
  (let [by-key (partial get {:k "good"})]
    (is (= "good" ((comp by-key keyword) "k")))))

(deftest entry-readers-keep-fields-as-function-values
  (let [source (parse/parse-string "entry_callbacks.clj" "(ns entry-callbacks)
(let [read-key key] (read-key (find {:rank 42} :rank)))
(let [read-val val] (apply read-val [(java.util.Map/entry :rank \"high\")]))
((comp :label val) (find {:entry {:label :ready}} :entry))
((comp val :entry) {:entry (java.util.Map/entry :rank 42)})
(let [score val] (val (apply max-key score (java.util.Map/of :a 42 :b 42))))
(let [key (fn [_] :local) read-key key] (read-key [:rank 42]))
(defn from-entry {:t/sig '[java.util.Map$Entry :-> any?]} [entry]
  (let [read-val val] (read-val entry)))
(let [read-val val] (read-val (find {:entry nil} :entry)))
(defn commands []
  (filter (comp :command meta val) (ns-interns 'entry-callbacks)))")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= [":rank" "\"high\"" ":ready" "42" "42" ":local" "nil?"]
           (mapv #(main/type-at result "entry_callbacks.clj" % 1) [2 3 4 5 6 7 10])))
    (is (= "t/unknown" (main/type-at result "entry_callbacks.clj" 9 3))))
  (let [source (parse/parse-string "invalid_entry.clj" "(ns invalid-entry)
(key [:rank 42])
(val nil)
(let [read-key key] (read-key [:rank 42]))
(let [read-val val] (apply read-val []))")
        result (check/check-files [source] {})]
    (is (= ["TSP2345" "TSP2531" "TSP2345" "TSP2554"] (codes result))
        (pr-str (:diagnostics result))))
  (let [source (parse/parse-string "rebound_entry.clj" "(ns rebound-entry)
(with-redefs-fn {#'key (fn [_] :replacement) #'val (fn [_] :replacement)} (fn [] nil))
(key (find {:rank 42} :rank))
(let [read-val val] (read-val (find {:rank 42} :rank)))
(apply key [(find {:rank 42} :rank)])
(defn not-refined [flag]
  (let [entry (if flag (find {:rank 42} :rank) (find {:rank \"low\"} :rank))]
    (when (int? (val entry)) (inc (second entry)))))")
        result (check/check-files [source] {})]
    (is (= (repeat 3 "t/unknown")
           (map #(main/type-at result "rebound_entry.clj" % 1) (range 3 6))))
    (is (some #(and (= 8 (get-in % [:pos :row])) (= "TSP2345" (:code %)))
              (:diagnostics result))
        (pr-str (:diagnostics result))))
  (let [entry (java.util.AbstractMap$SimpleImmutableEntry. :rank 42)]
    (is (= [:rank 42] ((juxt key val) entry))))
  (is (thrown? NullPointerException (apply val [nil]))))

(deftest seq-keeps-sequence-shapes-as-a-function-value
  (let [source (parse/parse-string "seq_callback.clj" "(ns seq-callback (:require [clojure.spec.alpha :as s]))
(let [as-seq seq] (as-seq []))
(apply seq [nil])
(first ((comp seq :parameters) {:parameters [:ready :tail]}))
((comp seq :parameters) {})
(let [as-seq seq] (count (as-seq \"abc\")))
(let [as-seq seq] (count (as-seq (int-array 3))))
(let [seq (fn [_] :replacement) as-seq seq] (as-seq [:a]))
(defn qualifier {:t/sig '[qualified-keyword? :-> (s/nilable (s/coll-of java.lang.Character :kind seq? :min-count 1))]} [key]
  ((comp seq namespace) key))
(defn from-iseq {:t/sig '[clojure.lang.ISeq :-> (s/nilable (s/coll-of any? :kind seq? :min-count 1))]} [items]
  (let [as-seq seq] (as-seq items)))
(defn from-seqable {:t/sig '[clojure.lang.Seqable :-> (s/nilable (s/coll-of any? :kind seq? :min-count 1))]} [items]
  (let [as-seq seq] (as-seq items)))")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["nil?" "nil?" ":ready" "nil?" "3" "3" ":replacement"]
           (mapv #(main/type-at result "seq_callback.clj" % 1) (range 2 9)))))
  (let [source (parse/parse-string "invalid_seq.clj" "(ns invalid-seq)
(let [as-seq seq] (as-seq 42))
(let [as-seq seq] (as-seq))")
        result (check/check-files [source] {})]
    (is (= ["TSP2345" "TSP2554"] (codes result)) (pr-str (:diagnostics result))))
  (let [source (parse/parse-string "rebound_seq.clj" "(ns rebound-seq)
(with-redefs-fn {#'seq (fn [_] :replacement)} (fn [] nil))
(let [as-seq seq] (as-seq [:a]))")
        result (check/check-files [source] {})]
    (is (= "t/unknown" (main/type-at result "rebound_seq.clj" 3 1)))))

(deftest first-and-second-retain-position-types-as-values
  (let [source (parse/parse-string "position_callbacks.clj" "(ns position-callbacks (:require [clojure.spec.alpha :as s]))
(let [head first] (head [:ready :tail]))
(let [next-item second] (next-item [:ready]))
(let [head first] (head nil))
(let [next-item second] (apply next-item [[:ready :tail]]))
((partial first [:ready :tail]))
(let [head first] ((comp :value head) [{:value :ready}]))
(let [first (fn [_] :local) read first] (read [:ready]))
(defn heads {:t/sig '[(s/coll-of (s/tuple int? string?) :kind vector?) :-> (s/coll-of int? :kind vector?)]} [items]
  (let [head first] (mapv head items)))
(defn selected {:t/sig '[(s/coll-of (s/tuple int? boolean?) :kind vector?) :-> (s/coll-of (s/tuple int? boolean?) :kind vector?)]} [items]
  (let [accept? second] (into [] (filter accept?) items)))")
        result (check/check-files [source] {:strict-nil true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= [":ready" "nil?" "nil?" ":tail" ":ready" ":ready" ":local"]
           (mapv #(main/type-at result "position_callbacks.clj" % 1) (range 2 9)))))
  (let [source (parse/parse-string "invalid_positions.clj" "(ns invalid-positions)
(let [head first] (head 42))
(let [next-item second] (next-item))
(let [head first] (mapv head [42]))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= ["TSP2345" "TSP2554" "TSP2345"] (codes result)) (pr-str (:diagnostics result))))
  (let [source (parse/parse-string "rebound_positions.clj" "(ns rebound-positions)
(with-redefs-fn {#'clojure.core/next (fn [_] nil)} (fn [] nil))
(let [next-item second] (next-item [:ready :tail]))
(second [:ready :tail])
(let [head first] (head [:ready :tail]))
(let [items [:ready :tail]]
  (if (nil? (second items))
    (nth items 1)
    nil))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= ["t/unknown" "t/unknown" ":ready"]
           (mapv #(main/type-at result "rebound_positions.clj" % 1) (range 3 6))))
    (is (= ":tail" (main/type-at result "rebound_positions.clj" 8 5))))
  (let [source (parse/parse-string "dynamic_positions.clj" "(ns dynamic-positions)
(defn from-bindings {:t/sig '[clojure.lang.Associative :-> any?]} [bindings]
  (with-redefs-fn bindings (fn [] (first [:ready]))))
(with-redefs [identity (constantly nil)] (first [:ready]))
(with-redefs-fn {} (fn [] (first [:ready])))
(with-redefs-fn (hash-map #'comp (fn [_] (constantly :replacement)))
  (fn [] ((comp (fn [_] :original)) 42)))")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= "t/unknown" (main/type-at result "dynamic_positions.clj" 3 3)))
    (is (= [":ready" ":ready" "t/unknown"]
           (mapv #(main/type-at result "dynamic_positions.clj" % 1) [4 5 6]))))
  (is (= :ready ((comp :value first) [{:value :ready}])))
  (is (= [[:ready true]] (vec (filter second [[:ready true] [:skip false]])))))

(deftest count-retains-proven-sizes-in-composition-and-apply
  (let [source (parse/parse-string "count_callback.clj" "(ns count-callback)
((comp count range) 6)
(apply count [[:ready :tail]])
(let [measure count] (measure (int-array 3)))
(comp str count)
(let [length-plus-one (comp #(inc %) count)] (length-plus-one [:ready]))
((comp #(subs % 0) str count) [:ready])
(comp (throw (IllegalStateException.)) count)
(comp count (throw (IllegalStateException.)))")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["6" "2" "3" "[t/count-input :-> string?]" "int?" "string?" "t/never" "t/never"]
           (mapv #(main/type-at result "count_callback.clj" % 1) [2 3 4 5 6 7 8 9])))))

(deftest let-bound-callbacks-check-each-direct-use
  (let [api (parse/parse-string
             "rows.clj"
             "(ns rows (:require [clojure.spec.alpha :as s]))
(s/def ::text string?)
(s/def ::num int?)
(s/def ::text-row (s/keys :req-un [::text]))
(s/def ::number-row (s/keys :req-un [::num]))
(s/fdef text-row :args (s/cat) :ret ::text-row)
(defn text-row [] {:text \"hello\"})
(s/fdef number-row :args (s/cat) :ret ::number-row)
(defn number-row [] {:num 3})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [rows :as r] [clojure.string :as str]))
(let [add (fn [row] (assoc row :kind :demo)) alias add
      text (add (r/text-row)) number (alias (r/number-row))]
  [(str/upper-case (:text text)) (inc (:num number))])
(let [step (fn [x]
             (inc x))]
  (step 1)
  (step \"bad\"))")
        ds (:diagnostics (check/check-files [api client] {:strict true}))]
    (is (= [["client.clj" 6 "TSP2345" "string? is not assignable to number?"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))))

(deftest let-bound-callbacks-use-each-higher-order-context
  (let [r (check-source "(let [id (fn [x] x) alias id]
  (id :first-use)
  (use-name id)
  [(mapv str/upper-case (mapv alias [\"hi\"])) (mapv inc (mapv id [1]))])
(let [step (fn [x] (inc x))]
  (mapv step [1])
  (mapv step [\"bad\"]))")
        ds (:diagnostics r)]
    (is (= [[9 "TSP2345" "string? is not assignable to number?"]]
           (mapv (juxt (comp :row :pos) :code :message) ds))
        (pr-str ds))
    (is (= "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
           (main/type-at r "callbacks.clj" 8 47)))))

(deftest let-bound-callbacks-infer-only-the-selected-arity
  (let [api (parse/parse-string
             "numbers.clj"
             "(ns numbers (:require [clojure.spec.alpha :as s]))
(s/def ::combine (s/fspec :args (s/cat :x int? :y int?) :ret int?))
(s/fdef combine :args (s/cat :f ::combine) :ret int?)
(defn combine [f] (f 1 2))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [numbers :as n]))
(let [f (fn ([x] (subs x 1)) ([x y] (+ x y))) alias f]
  [(f \"abc\") (n/combine alias)])
(let [f (fn ([x] (subs x 1)) ([x y] (+ x y)))]
  (n/combine f)
  (f \"abc\")
  (f 1 \"bad\"))
(let [f (fn ([x] x) ([x y] (inc \"bad\")))]
  (f \"abc\"))")
        r (check/check-files [api client] {:strict true})
        ds (:diagnostics r)]
    (is (= [["client.clj" 4 "TSP2345" "string? is not assignable to number?"]
            ["client.clj" 8 "TSP2345" "\"bad\" is not assignable to number?"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))
    (is (= "(s/coll-of (t/or string? int?) :kind vector?)"
           (main/type-at r "client.clj" 3 3)))))

(deftest unused-local-callbacks-can-provide-arity-context
  (let [r (check-source "(let [f (fn [x] (subs x 1))
      unused (fn [] (f \"abc\"))]
  :ok)
(let [f (fn ([x] x) ([x y] (+ x y)))
      unused (fn [] (f 1 2))]
  (f \"abc\"))
(let [f (fn ([x] x) ([x y] (+ x y)))]
  f)")]
    (is (= [[11 "TSP210-01"] [11 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest let-bound-callbacks-preserve-trust-across-contexts
  (let [r (check-source "(let [id (fn [x] [(str #_(t/any \"fixture\") x) x])]
  (id 1)
  (id \"two\")
  (id \"three\"))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= 1 (get-in r [:trust :any]))))
  (let [r (check-source "(let [f (fn [x] (if (string? x) #_(t/any \"fixture\") x x))]
  (f 1)
  (f \"two\")
  (f \"three\"))")]
    (is (= 1 (get-in r [:trust :any]))))
  (let [r (check-source "(let [id (fn [x] x)
      assumed #_(t/cast string?) \"assumed\"]
  (id \"clean\")
  #_(t/satisfies string?) (id assumed)
  #_(t/satisfies string?) (id \"clean\"))")
        ds (:diagnostics r)]
    (is (= [["TSP280-01" #{:cast}]] (mapv (juxt :code :reasons) ds))
        (pr-str ds))))

(deftest recursive-callback-calls-use-the-implemented-arities
  (let [res (check-source
             "(map (fn node [x & [option]] (if option (+ x option) (node x 1))) [1 2])
(map (fn node [x & [option]] (if option x (apply node [x 1]))) [1 2])
(map (fn node ([x] (node x 1)) ([x y] (str x y))) [1])
(use-name (fn node [name & [option]] (if (str/blank? name) (node \"Ada\") name)))
(use-name (fn node [name & [option]] (if (str/blank? name) (use-name node) name)))
(map (fn node [x & [option]] (node)) [1 2])
(map (fn node [x] (node x 1)) [1 2])
(map (fn node [x & [option]] (apply node [])) [1 2])
(map (fn node [^String x & [option]] (if option x (node 42 :opt))) [\"a\"])")
        ds (:diagnostics res)]
    (is (= [[10 "TSP2554"] [11 "TSP2554"] [12 "TSP2554"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= "node expects 1+ argument(s), got 0" (get-in ds [0 :message])))))

(deftest recursive-callback-uses-context-from-another-namespace
  (let [api (parse/parse-string
             "api.clj"
             "(ns visitors.api (:require [clojure.spec.alpha :as s]))
(s/def ::visitor (s/fspec :args (s/cat :name string?) :ret string?))
(s/fdef visit :args (s/cat :f ::visitor) :ret string?)
(defn visit [f] (f \"Ada\"))")
        client (parse/parse-string
                "client.clj"
                "(ns visitors.client (:require [visitors.api :as api] [clojure.string :as str]))
(api/visit (fn step [^String name & [option]]
  (if option name (str (step name :present)))))
(api/visit (fn step [^String name & [option]]
  (if option name (str (step 42 :present)))))
(api/visit (fn step [name & [option]] (str/upper-case name)))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest named-callbacks-infer-the-arity-they-forward-to
  (let [api (parse/parse-string
             "visitors.clj"
             "(ns visitors (:require [clojure.spec.alpha :as s]))
(s/def ::visitor (s/fspec :args (s/cat :name string?) :ret int?))
(s/fdef visit :args (s/cat :f ::visitor) :ret int?)
(defn visit [f] (f \"abc\"))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [visitors :as v]))
(v/visit (fn step
  ([s offset] (count (subs s offset)))
  ([s] (step s 1))))
(v/visit (fn step
  ([s] (step s \"wrong\"))
  ([s offset] (count (subs s offset)))))")
        r (check/check-files [api client] {:strict true})
        ds (:diagnostics r)]
    (is (= [["client.clj" 7 "TSP2345" "string? is not assignable to int?"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))
    (is (= "int?" (main/type-at r "client.clj" 4 8)))))

(deftest scans-as-values-check-only-reachable-callbacks
  (let [good "(defn search {:t/sig '[:-> int?]} [] ((partial some :id) [{:id 1}]))
(defn present {:t/sig '[:-> boolean?]} [] (let [f every?] (f int? [1 2])))
(defn skip {:t/sig '[:-> nil?]} [] ((partial some inc) []))
(defn fallback {:t/sig '[:-> nil?]} [] ((partial some identity) [false nil]))
(defn changed {:t/sig '[:-> int?]} [] ((partial some (fn [x] (inc x))) [2]))
(defn run-it {:t/sig '[:-> nil?]} [] ((partial run! inc) [1]))
(defn none {:t/sig '[:-> boolean?]} [] (let [f not-any?] (f false? [true])))
(defn missing {:t/sig '[:-> boolean?]} [] ((partial not-every? int?) [1]))
(defn first-id {:t/sig '[:-> int?]} [] (:id (first (:x ((partial group-by :key) [{:key :x :id 1}])))))
((partial some inc) [])
((partial run! inc) [])"
        bad "(defn search {:t/sig '[:-> keyword?]} [] ((partial some :id) [{:id 1}]))
(defn present {:t/sig '[:-> keyword?]} [] (let [f every?] (f int? [1 2])))
(defn skip {:t/sig '[:-> keyword?]} [] ((partial some inc) []))
(defn fallback {:t/sig '[:-> keyword?]} [] ((partial some identity) [false nil]))
(defn changed {:t/sig '[:-> keyword?]} [] ((partial some (fn [x] (inc x))) [2]))
((partial some inc) [\"wrong\"])
((partial some inc) 4)
((partial some inc) [nil])
((partial every? inc) [\"wrong\"])
(defn run-it {:t/sig '[:-> keyword?]} [] ((partial run! inc) [1]))
(defn none {:t/sig '[:-> keyword?]} [] (let [f not-any?] (f false? [true])))
(defn missing {:t/sig '[:-> keyword?]} [] ((partial not-every? int?) [1]))
(defn first-id {:t/sig '[:-> keyword?]} [] (:id (first (:x ((partial group-by :key) [{:key :x :id 1}])))))
((partial run! inc) [\"wrong\"])
((partial not-any? inc) [\"wrong\"])
((partial not-every? inc) [\"wrong\"])
((partial group-by inc) [\"wrong\"])"
        opts {:strict-nil true}]
    (is (empty? (codes (check-source good opts))))
    (is (= (concat (repeat 5 "TSP2322") ["TSP2345" "TSP2345" "TSP2531" "TSP2345"]
                   (repeat 4 "TSP2322") (repeat 4 "TSP2345"))
           (codes (check-source bad opts))))))

(deftest identity-scans-preserve-false-and-stop-at-a-known-position
  (let [good "(defn d {:t/sig '[:-> nil?]} [] (some identity [false nil]))
(defn p {:t/sig '[:-> nil?]} [] ((partial some identity) [false nil]))
(defn a {:t/sig '[:-> nil?]} [] (let [f (partial some identity)] (f [false nil])))
(defn first-true {:t/sig '[:-> int?]} [] ((partial some identity) [2 \"bad\"]))
(defn really-false {:t/sig '[:-> false?]} [] ((partial every? identity) [nil 4]))"
        bad "(defn wrong {:t/sig '[:-> int?]} [] ((partial some identity) [false nil]))
(defn wrong2 {:t/sig '[:-> string?]} [] ((partial some identity) [2 \"bad\"]))
(defn shadow {:t/sig '[:-> nil?]} [] (let [identity (constantly 1)] ((partial some identity) [false])))
(defn wrong3 {:t/sig '[:-> true?]} [] ((partial every? identity) [nil 4]))"
        opts {:strict-nil true}]
    (is (empty? (codes (check-source good opts))))
    (is (= (repeat 4 "TSP2322") (codes (check-source bad opts))))))

(deftest mapcat-flattens-bounded-results-through-partial-and-apply
  (let [good "(defn ids {:t/sig '[:-> int?]} [] (first (mapcat :items [{:items [1 2]}])))
(defn joined {:t/sig '[:-> int?]} [] (nth ((partial mapcat vector) [1 2] [3 4]) 3))
(defn aliases {:t/sig '[:-> string?]} [] (let [f mapcat] (first (f identity [[\"a\"]]))))
(defn count-values {:t/sig '[:-> int?]} [] ((comp count (partial mapcat val)) {:a [1]}))
((partial mapcat inc) [])
((partial mapcat +) [1] [])
(defn inline {:t/sig '[:-> number?]} [] (first ((partial mapcat (fn [n] [(inc n)])) [1])))
(defn spread {:t/sig '[:-> number?]} [] (first (apply mapcat (fn [n] [(inc n)]) [[1]])))"
        bad "(defn ids {:t/sig '[:-> string?]} [] (first (mapcat :items [{:items [1 2]}])))
(defn joined {:t/sig '[:-> int?]} [] (nth ((partial mapcat vector) [1 2] [3 4]) 4))
(defn aliases {:t/sig '[:-> int?]} [] (let [f mapcat] (first (f identity [[\"a\"]]))))
(defn count-values {:t/sig '[:-> string?]} [] ((comp count (partial mapcat val)) {:a [1]}))
((partial mapcat inc) [1])
((partial mapcat +) [1] [2])
((partial mapcat inc) [1] [2])
(let [f mapcat] (f vector 42))
(let [f mapcat] (f))
(defn inline {:t/sig '[:-> number?]} [] (first ((partial mapcat (fn [n] [(inc n)])) [\"bad\"])))
(defn spread {:t/sig '[:-> number?]} [] (first (apply mapcat (fn [n] [(inc n)]) [[\"bad\"]])))"
        opts {:strict-nil true}]
    (is (empty? (codes (check-source good opts))))
    (is (= ["TSP2322" "TSP330-02" "TSP2322" "TSP2322" "TSP2345" "TSP2345"
            "TSP2554" "TSP2345" "TSP2554" "TSP2345" "TSP2345"]
           (codes (check-source bad opts)))))
  (is (= ["TSP330-02" "TSP330-02"]
         (codes (check-source "(nth (mapcat vector [1 2 3] [4]) 2)
(nth (mapcat (constantly []) [1]) 0)")))))

(deftest mapcat-checks-the-input-and-callback-sequences
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef normalize :args (s/cat :input (s/coll-of int? :kind vector?)) :ret seq?)
(defn normalize [input] (mapcat #(when (pos? %) [1 %]) input))
(s/fdef bad-return :args (s/cat :input (s/coll-of int? :kind vector?)) :ret seq?)
(defn bad-return [input] (mapcat identity input))
(defn bad-input [] (mapcat vector 42))
(defn empty-input [] (mapcat (fn [_] 42) []))
(defn empty-zip [] (mapcat (fn [_ _] 42) [1] []))
(mapcat)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/normalize [1 -1])
(a/normalize [\"wrong\"])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP2345"] ["api.clj" 6 "TSP2345"]
            ["api.clj" 9 "TSP2554"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-indexed-passes-map-entry-types-to-the-callback
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::catalog (s/map-of symbol? string?))
(s/fdef indexed :args (s/cat :catalog ::catalog) :ret (s/coll-of string? :kind seq?))
(defn indexed [catalog]
  (map-indexed (fn [index [tag label]] (str (inc index) \":\" (name tag) \":\" (subs label 1))) catalog))
(s/fdef bad :args (s/cat :catalog ::catalog) :ret (s/coll-of number? :kind seq?))
(defn bad [catalog]
  (map-indexed (fn [_ [_ label]] (inc label)) catalog))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/indexed {'phase/start \"ready\"})
(a/indexed {'phase/start 42})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest mapcat-retains-typed-map-entries-as-input-and-result
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/map-of keyword? string?))
(s/fdef tokens :args (s/cat :labels ::labels) :ret (s/coll-of string? :kind seq?))
(defn tokens [labels]
  (mapcat (fn [[key value]] [(name key) (subs value 1)]) labels))
(s/fdef bad :args (s/cat :labels ::labels) :ret (s/coll-of number? :kind seq?))
(defn bad [labels]
  (mapcat (fn [[_ value]] [(inc value)]) labels))
(s/fdef flattened :args (s/cat :labels ::labels) :ret (s/coll-of string? :kind seq?))
(defn flattened [labels]
  (map (fn [[key value]] (str (name key) \"=\" (subs value 1)))
       (mapcat identity [labels])))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/tokens {:status \"ready\"})
(a/tokens {:status 42})
(a/flattened {:status \"done\"})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest fixed-apply-map-contextualizes-inline-callbacks
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/map-of keyword? string?))
(s/fdef trim :args (s/cat :labels ::labels) :ret (s/coll-of string? :kind seq?))
(defn trim [labels]
  (apply map (fn [[_ value]] (subs value 1)) [labels]))
(s/fdef invalid :args (s/cat :labels ::labels) :ret (s/coll-of number? :kind seq?))
(defn invalid [labels]
  (apply map (fn [[_ value]] (inc value)) [labels]))
(defn opaque [sources]
  (apply map (fn [_] (subs 42 1)) sources))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(first (a/trim {:status \"ready\"}))
(a/trim {:status 42})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["api.clj" 10 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest named-callbacks-forward-through-apply-and-collections-without-looping
  (let [r (check-source "(let [prefix \"start\"
      render (fn step
               ([s] (apply step [s 1]))
               ([s offset] (str (subs prefix 1) (subs s offset))))
      prefix 42]
  (subs (render \"abc\") 1))
(let [f (fn step
          ([s] (mapv step [s] [1]))
          ([s offset] (subs s offset)))]
  (mapv #(subs % 0) (f \"abc\")))
(s/fdef finish :args (s/cat :n int?) :ret any?)
(defn finish [n]
  (let [f (fn step
            ([n] (if (zero? n) :done (step n true)))
            ([n _] (step (dec n))))]
    (f n)))" {:strict true})]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["string?" "(s/coll-of string? :kind vector? :min-count 1 :max-count 1)"]
           (mapv #(apply main/type-at r "callbacks.clj" %) [[10 3] [14 3]])))))

(deftest recursive-calls-can-change-the-shape-of-entry-arguments
  (let [api (parse/parse-string
             "walk.clj"
             "(ns walk (:require [clojure.spec.alpha :as s]))
(s/fdef start :args (s/cat :xs (s/coll-of string? :kind vector?)) :ret any?)
(defn start [xs]
  (letfn [(copy [remaining out]
            (if (empty? remaining) out
                (copy (next remaining) (conj out (first remaining)))))]
    (copy xs [])))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [walk :as w]))
(w/start [\"a\" \"b\"])
((fn grow [acc] (if (empty? acc) (apply grow [(conj acc :one)]) acc)) [])
((fn step [^String value] (if (empty? value) (step 42) value)) \"a\")
((fn step [^String value] (if (empty? value) (apply step [42]) value)) \"a\")")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest letfn-checks-forward-references-and-outer-context
  (let [api (parse/parse-string
             "visitors.clj"
             "(ns visitors (:require [clojure.spec.alpha :as s]))
(s/def ::visitor (s/fspec :args (s/cat :name string?) :ret string?))
(s/fdef visit :args (s/cat :f ::visitor) :ret string?)
(defn visit [f] (f \"abc\"))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [visitors :as v]))
(let [prefix \"start\"]
  (letfn [(render [s] (trim-at s 1))
          (trim-at [s offset] (str (subs prefix 1) (subs s offset)))]
    (subs (v/visit render) 1)))
(letfn [(render [s] (trim-at s \"wrong\"))
        (trim-at [s offset] (subs s offset))]
  (v/visit render))
(letfn [(unused [] (inc \"wrong\"))]
  :ok)")
        r (check/check-files [api client] {:strict true})
        ds (:diagnostics r)]
    (is (= [["client.clj" 7 "TSP2345" "string? is not assignable to int?"]
            ["client.clj" 9 "TSP2345" "\"wrong\" is not assignable to number?"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))
    (is (= "string?" (main/type-at r "client.clj" 5 5)))))

(deftest letfn-supports-mutual-recursion-and-local-shadowing
  (let [r (check-source "(letfn [(even-step [n] (if (zero? n) true (odd-step (dec n))))
        (odd-step [n] (if (zero? n) false (even-step (dec n))))]
  (even-step 2))
(letfn [(inc [s] (subs s 1))]
  (inc \"abc\"))
(letfn [(run [x] (read-it x))
        (read-it [^String s] (subs s 1))]
  (run 4))")]
    (is (= [[10 "TSP2345"] [11 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "string?" (main/type-at r "callbacks.clj" 9 3)))))

(deftest map-indexed-infers-the-callback-and-lazy-result
  (let [result (check-source "(clojure.core/map-indexed #(str (inc %1) (str/upper-case %2)) [\"abc\"])
(->> [\"abc\"] (map-indexed #(str %1 %2)) (into []))
(map-indexed (fn [i x] (str i x)) nil)
(map-indexed (fn [i x] (str i x)) [])
(let [map-indexed str] (map-indexed :left :right))
(first (map-indexed str []))
(s/def ::entry (s/tuple string? int?))
(s/fdef labels :args (s/cat :xs (s/coll-of ::entry :min-count 1 :max-count 3))
  :ret (s/coll-of string? :kind seq? :min-count 1 :max-count 3))
(defn labels [xs] (map-indexed (fn [i [label n]] (str (+ i n) (str/upper-case label))) xs))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of [:string {:min 1}] :kind seq? :min-count 1 :max-count 1)"
            "(s/coll-of [:string {:min 4, :max 4}] :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "string?"
            "nil?"]
           (mapv #(main/type-at result "callbacks.clj" % 1) (range 5 11))))))

(deftest map-indexed-checks-callbacks-and-arity
  (let [result (check-source "(map-indexed (fn [i x] (subs i 1)) [\"abc\"])
(map-indexed (fn [i x] (inc x)) [\"abc\"])
(map-indexed (fn [i] i) [\"abc\"])
(map-indexed (fn [i x] x) 42)
(map-indexed)
(map-indexed str [1] [2])
(map-indexed (fn [i x] (str i x)))")]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"] [9 "TSP2554"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "[any? :-> fn?]" (main/type-at result "callbacks.clj" 11 1)))))

(deftest map-indexed-resolves-the-callback-spec-across-namespaces
  (let [api (parse/parse-string "indexed/api.clj"
                               "(ns indexed.api (:require [clojure.spec.alpha :as s]))
                                (s/fdef label :args (s/cat :index int? :item string?) :ret string?)
                                (defn label [i item] (str i item))")
        caller (parse/parse-string "indexed/caller.clj"
                                  "(ns indexed.caller (:require [clojure.spec.alpha :as s] [indexed.api :as api]))
(s/fdef good :args (s/cat :xs (s/coll-of string?)) :ret (s/coll-of string? :kind seq?))
(defn good [xs] (map-indexed api/label xs))
(s/fdef bad :args (s/cat :xs (s/coll-of int?)) :ret (s/coll-of string? :kind seq?))
(defn bad [xs] (map-indexed api/label xs))")
        result (check/check-files [caller api] {})]
    (is (= [["indexed/caller.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest reduce-checks-cardinality-and-the-accumulator
  (doseq [source ["(defn f {:t/sig '[:-> int?]} [] (reduce (fn [a b] \"unused\") 0 []))"
                  "(defn f {:t/sig '[:-> int?]} [] (reduce (fn [a b] \"unused\") [1]))"
                  "(defn f {:t/sig '[:-> string?]} [] (reduce (fn [] \"empty\") []))"
                  "(defn f {:t/sig '[:-> string?]} [] (reduce (fn [a b] \"changed\") 0 [1 2]))"
                  "(defn f {:t/sig '[:-> (s/coll-of int? :kind vector?)]} []
                     (reduce (fn [acc x] (conj acc x)) [] [1 2]))"
                  "(defn f {:t/sig '[(s/coll-of int?) :-> (t/or string? int?)]} [xs]
                     (reduce (fn ([] \"empty\") ([a b] (+ a b))) xs))"]]
    (let [res (check-source source)]
      (is (empty? (codes res)) (pr-str {:source source :diagnostics (:diagnostics res)}))))
  (is (= ["TSP2554"] (codes (check-source "(reduce (fn [a b] 42) [])"))))
  (is (= ["TSP2345"] (codes (check-source "(reduce (fn [a b] (if (string? a) (inc a) \"changed\")) 0 [1 2])"))))
  (let [res (check-source "(reduce (fn [a b] (str #_(t/any \"fixture\") a)) 0 [1 2])")]
    (is (empty? (codes res)) (pr-str (:diagnostics res)))
    (is (= 1 (get-in res [:trust :any]))))
  (let [res (check-source "(defn- f [rf] (reduce rf 0 [1 2]))" {:strict true})]
    (is (= ["TSP210-01"] (codes res)) (pr-str (:diagnostics res)))
    (is (= #{:accumulator} (get-in res [:diagnostics 0 :reasons])))))

(deftest reduce-follows-ordered-items-through-inline-reducers
  (let [source "(ns ordered)
(reduce (fn [acc item] (if (string? item) (inc acc) (count acc))) \"abc\" [1 \"finish\"])
(reduce (fn [acc item] (if (string? item) (inc acc) (count acc))) [\"abc\" :step \"finish\"])
(reduce (fn [acc item] (if (string? item) (reduced :done) (inc item))) 0 [\"finish\" :bad])
(reduce (fn [acc item] (if (string? item) (inc acc) \"invalid\")) 0 [1 \"finish\"])
(reduce (fn [acc item] (str #_(t/any \"fixture\") item acc)) \"\" [1 \"finish\"])
(defn maybe-stop {:t/sig '[[:-> clojure.lang.IDeref] :-> t/unknown]} [step]
  (reduce (fn [_ item] (if (string? item) :done (step))) :seed [0 \"finish\"]))
(defn stop-or-throw {:t/sig '[boolean? :-> keyword?]} [stop?]
  (reduce (fn [acc item]
            (if (string? item) (throw (Exception.)) (if stop? (reduced :done) acc)))
          :seed [0 \"finish\"]))
(reduce (fn [acc item] (if (nil? item) (recur acc \"retry\") :done)) :seed [nil \"finish\"])"
        result (check/check-files [(parse/parse-string "ordered.clj" source)] {:strict true})]
    (is (= [[5 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["4" "4" ":done" "string?" "t/unknown" ":done" ":done"]
           (mapv (fn [[row col]] (main/type-at result "ordered.clj" row col))
                 [[2 1] [3 1] [4 1] [6 1] [8 3] [10 3] [13 1]])))
    (is (= (t/union (t/lit "abc") (t/lit 3))
           (some (fn [{:keys [pos type]}]
                   (when (= [2 14] ((juxt :row :col) pos)) type))
                 (:types result))))
    (is (= 1 (get-in result [:trust :any]))))
  (is (= 4 (reduce (fn [acc item] (if (string? item) (inc acc) (count acc))) "abc" [1 "finish"])))
  (is (= :done (reduce (fn [_ item] (if (string? item) (reduced :done) (inc item))) 0 ["finish" :bad])))
  (is (= :early (reduce (fn [_ item] (if (string? item) :done (reduced :early))) :seed [0 "finish"]))))

(deftest reducers-separate-reduced-payloads-from-the-next-accumulator
  (let [api (parse/parse-string
             "numbers.clj"
             "(ns numbers (:require [clojure.spec.alpha :as s]))
(s/fdef values :args (s/cat) :ret (s/coll-of int? :kind vector? :min-count 2))
(defn values [] [1 2])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [numbers :as n] [clojure.spec.alpha :as s]))
(s/fdef stop :args (s/cat) :ret string?)
(defn stop [] (reduce (fn [acc x] (if (number? acc) (reduced (str x)) (inc acc))) (n/values)))
(inc (reduce (fn [_ _] (reduced \"wrong\")) 0 (n/values)))
(s/fdef stop-kv :args (s/cat) :ret string?)
(defn stop-kv [] (reduce-kv (fn [_ k _] (reduced (name k))) \"\" {:a 1 :b 2}))")
        r (check/check-files [api client] {:strict true})]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest reduced-unwrapping-follows-the-runtime-call
  (let [r (check-source "(reduce (fn [] (reduced 7)) [])
@(reduce (fn [] (reduced 7)) [])
@(reduce (fn [_ _] (reduced (reduced 7))) 0 [1])
(reduce (fn [acc x] (if (number? x) (+ acc x) (reduced \"done\"))) 0 [1 :stop])
(reduced)
(deref (reduced 7) 1 nil)")]
    (is (= [[9 "TSP2554"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["clojure.lang.Reduced" "7" "7" "\"done\""]
           (mapv #(main/type-at r "callbacks.clj" % 1) [5 6 7 8]))))
  (is (reduced? (reduce (fn [] (reduced 7)) [])))
  (is (= 7 @(reduce (fn [_ _] (reduced (reduced 7))) 0 [1]))))

(deftest reduced-operations-preserve-payloads-through-function-values
  (let [source "(ns early)
(unreduced (reduced :payload))
(:id (unreduced (ensure-reduced {:id 7})))
(unreduced (ensure-reduced (reduced (reduced 7))))
(unreduced (unreduced (ensure-reduced (reduced (reduced 7)))))
((comp unreduced reduced) 7)
((comp unreduced ensure-reduced name) :demo/hello)
(reduce (comp ensure-reduced +) 0 [1 2])
(let [finished? reduced?] (finished? (ensure-reduced nil)))
(reduced? {:id 7})
(defn choose {:t/sig '[boolean? :-> int?]} [flag]
  (let [x (if flag (reduced 7) 8)]
    (if (reduced? x) (inc (deref x)) (inc x))))
(defn opaque {:t/sig '[t/unknown :-> t/unknown]} [x]
  (unreduced (ensure-reduced x)))
(ensure-reduced)
(let [unreduced (fn [_] :local)] (unreduced (reduced 7)))"
        result (check/check-files [(parse/parse-string "early.clj" source)] {:strict true})]
    (is (= [[16 "TSP2554"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= [":payload" "7" "clojure.lang.Reduced" "7" "7" "\"hello\"" "int?" "true" "false"
            "t/unknown" ":local"]
           (mapv (fn [[row col]] (main/type-at result "early.clj" row col))
                 (concat (map #(vector % 1) (range 2 11)) [[15 3] [17 1]])))))
  (let [source (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs [clojure.core/reduced (constantly :replacement)]
  (ensure-reduced 7))
(with-redefs [clojure.core/deref (constantly :replacement)]
  (unreduced (clojure.lang.Reduced. 7)))
(with-redefs [clojure.core/reduced? (constantly false)]
  (let [finished? clojure.core/reduced?] (finished? (clojure.lang.Reduced. 7))))")
        result (check/check-files [source] {})]
    (is (= (repeat 3 "t/unknown")
           (map #(main/type-at result "rebound.clj" % 1) [2 4 6]))))
  (is (= 1 (reduce (comp ensure-reduced +) 0 [1 2])))
  (is (= 7 (unreduced (unreduced (ensure-reduced (reduced (reduced 7))))))))

(deftest reduce-reads-map-entries-and-counts-known-keys
  (let [api (parse/parse-string
             "scores.clj"
             "(ns scores (:require [clojure.spec.alpha :as s]))
(s/def ::scores (s/map-of keyword? int?))
(s/fdef scores :args (s/cat) :ret ::scores)
(defn scores [] {:a 2 :b 3})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [scores :as n] [clojure.spec.alpha :as s]))
(s/fdef sum :args (s/cat) :ret int?)
(defn sum [] (reduce (fn [acc [_ v]] (+ acc v)) 0 (n/scores)))
(defn- bad [] (reduce (fn [acc [k _]] (+ acc k)) 0 (n/scores)))
(defn- seq-sum [] (reduce (fn [acc entry] (+ acc (val entry))) 0 (seq (n/scores))))
(reduce + 0 42)
(val (reduce (fn [a b] :unused) {:score 2}))")
        r (check/check-files [api client] {:strict true})
        ds (:diagnostics r)]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(t/or 0 int?)" "(t/or 0 int?)" "2"]
           (mapv #(apply main/type-at r "client.clj" %) [[3 14] [5 19] [7 1]])))))

(deftest reduce-uses-the-vector-conj-result
  (let [api (parse/parse-string
             "labels.clj"
             "(ns labels (:require [clojure.spec.alpha :as s]))
(s/fdef labels :args (s/cat) :ret (s/coll-of string?))
(defn labels [] [\"a\" \"b\"])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [labels :as l] [clojure.spec.alpha :as s]))
(s/fdef gather :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn gather [] (reduce clojure.core/conj [] (l/labels)))
(reduce conj [])
(let [conj (fn [x y] (str x y))] (reduce conj \"\" [1 2]))
(reduce conj 42 [1])")
        r (check/check-files [api client] {:strict true})
        ds (:diagnostics r)]
    (is (= [["client.clj" 6 "TSP2345" "conj cannot add elements to int?"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))
    (is (= ["(s/coll-of t/never :kind vector?)" "string?"]
           (mapv #(main/type-at r "client.clj" % 1) [4 5])))))

(deftest reduce-conj-accumulates-sets-lists-and-maps
  (let [api (parse/parse-string
             "rows.clj"
             "(ns rows (:require [clojure.spec.alpha :as s]))
(s/fdef entries :args (s/cat) :ret (s/coll-of (s/tuple keyword? int?) :kind vector?))
(defn entries [] [[:a 1] [:b 2]])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [rows :as r] [clojure.spec.alpha :as s]))
(s/fdef gather :args (s/cat) :ret (s/map-of keyword? int?))
(defn gather [] (reduce conj {:old 0} (r/entries)))
(s/fdef unique-letters :args (s/cat) :ret (s/coll-of string? :kind set?))
(defn unique-letters [] (reduce conj #{} [\"a\" \"b\" \"a\"]))
(reduce conj nil [1 2])
(reduce conj {} [[:a 1 2]])
(reduce conj {} [nil {:a 1} [:b 2]])
(reduce conj {} [42])")
        r (check/check-files [api client] {:strict true})
        ds (:diagnostics r)]
    (is (= [[7 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of int? :kind seq? :min-count 1)"
            "(s/map-of #{:a :b} #{1 2})"]
           (mapv #(main/type-at r "client.clj" % 1) [6 8])))))

(deftest reduce-into-shares-vector-accumulation-with-ordinary-into
  (let [api (parse/parse-string
             "chunks.clj"
             "(ns chunks (:require [clojure.spec.alpha :as s]))
(s/fdef chunks :args (s/cat) :ret (s/coll-of (s/coll-of string? :kind vector?) :kind vector?))
(defn chunks [] [[\"a\"] [\"b\"]])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [chunks :as c] [clojure.spec.alpha :as s]))
(s/fdef flatten-chunks :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn flatten-chunks [] (reduce into [] (c/chunks)))
(reduce into [])
(reduce into [] [[1] 42])
(into [] 42)
(mapv (fn [entry] (inc (val entry))) (into [] {:n 1}))
(let [into (fn [acc x] (str acc x))] (reduce into \"\" [1 2]))")
        r (check/check-files [api client] {:strict true})]
    (is (= [[5 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of t/never :kind vector?)"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"
            "string?"]
           (mapv #(main/type-at r "client.clj" % 1) [4 7 8])))))

(deftest reduce-set-union-shares-set-inference-with-direct-calls
  (let [source (parse/parse-string
                "unions.clj"
                "(ns unions (:require [clojure.set :as set] [clojure.spec.alpha :as s]))
(reduce set/union #{} [#{:a} #{:b}])
(reduce set/union [])
(reduce clojure.set/union nil [#{}])
(reduce set/union #{} [nil])
(defn gather {:t/sig '[(s/coll-of (s/nilable (s/coll-of keyword? :kind set?))) :-> (s/coll-of keyword? :kind set?)]} [groups]
  (reduce set/union #{} groups))
(let [union (fn [acc x] (str acc x))] (reduce union \"\" [1 2]))")
        result (check/check-files [source] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of keyword? :kind set? :min-count 1)"
            "(s/coll-of t/never :kind set? :max-count 0)"
            "nil?"
            "(s/coll-of t/never :kind set? :max-count 0)"
            "string?"]
           (mapv #(main/type-at result "unions.clj" % 1) [2 3 4 5 8]))))
  (let [source (parse/parse-string
                "rebound.clj"
                "(ns rebound (:require [clojure.set :as set]))
(with-redefs [set/union (fn [acc xs] :replacement)]
  (reduce set/union #{} [#{:a} #{:b}]))
(clojure.set/union #{:a} #{:b})")
        result (check/check-files [source] {})]
    (is (= [[3 "TSP210-01" #{:accumulator}]]
           (mapv (juxt (comp :row :pos) :code :reasons) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/unknown" (main/type-at result "rebound.clj" 4 1)))))

(deftest reduce-set-overlap-retains-element-types-and-checks-empty-input
  (let [source (parse/parse-string "reduce-sets.clj" "(ns reduce-sets (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(s/def ::set (s/coll-of string? :kind set? :max-count 8))
(defn remaining {:t/sig '[::set (s/coll-of ::set) :-> ::set]} [base others]
  (reduce set/difference base others))
(defn common {:t/sig '[(s/coll-of ::set :min-count 1) :-> ::set]} [inputs]
  (reduce set/intersection inputs))
(reduce set/intersection [])
(reduce set/difference [])")
        result (check/check-files [source] {})]
    (is (= [[7 "TSP2554"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= #{"b"} (reduce clojure.set/intersection [#{"a" "b"} #{"b" "c"}])))
  (is (= #{"a"} (reduce clojure.set/difference #{"a" "b"} [#{"b"} #{"c"}]))))

(deftest reduce-merge-shares-map-inference-with-direct-calls
  (let [source (parse/parse-string
                "folds.clj"
                "(ns folds (:require [clojure.spec.alpha :as s]))
(defrecord Row [label])
(:label (reduce merge {:label \"left\"} [{:label \"right\"}]))
(:label (reduce merge nil [{:label \"right\"}]))
(reduce merge [])
(reduce merge nil [nil])
(:label (reduce merge {:label \"seed\"} []))
(defn patched {:t/sig '[:-> Row]} []
  (reduce clojure.core/merge (->Row \"left\") [{:label \"right\"}]))
(:label (reduce merge (->Row \"left\") [{:label \"right\"}]))
(defn gather {:t/sig '[(s/map-of keyword? string?) (s/coll-of (s/map-of keyword? string?)) :-> (s/map-of keyword? string?)]} [base overlays]
  (reduce merge base overlays))
(let [merge (fn [acc item] :shadow)] (reduce merge nil [{:label \"right\"}]))
(defn- unproved [overlays] (reduce merge overlays))")
        result (check/check-files [source] {:strict true})]
    (is (= [[14 "TSP210-01" #{:accumulator}]]
           (mapv (juxt (comp :row :pos) :code :reasons) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"right\"" "\"right\"" "nil?" "nil?" "\"seed\"" "\"right\"" ":shadow"]
           (mapv #(main/type-at result "folds.clj" % 1) [3 4 5 6 7 10 13]))))
  (let [source (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs-fn {#'clojure.core/merge (fn [& _] :replacement)} (fn [] nil))
(reduce merge {} [{:label \"new\"}])")
        result (check/check-files [source] {})]
    (is (= [[3 "TSP210-01" #{:accumulator}]]
           (mapv (juxt (comp :row :pos) :code :reasons) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/unknown" (main/type-at result "rebound.clj" 3 1))))
  (let [source (parse/parse-string "external.clj" "(ns external)
(reduce clojure.core/merge nil [nil])")
        entry {:source :extern
               :type {:t :fn :arities [{:params [t/any t/any] :ret (t/lit :external)}]}}
        result (check/check-files [source] {:extern-contracts {:vars {'clojure.core/merge entry}}})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ":external" (main/type-at result "external.clj" 2 1)))))

(deftest reduce-kv-reads-key-and-value-types-from-map-entry-sequences
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn entries [] (seq {:n \"text\"}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(reduce-kv (fn [acc key value] (str acc (name key) (subs value 0))) \"\" (a/entries))
(reduce-kv (fn [acc _ value] (+ acc value)) 0 (a/entries))
(reduce-kv (fn [acc] acc) :seed '())
(reduce-kv (fn [acc index _] (+ acc index)) 0 [(first (a/entries))])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= [":seed" "int?"] (mapv #(main/type-at result "client.clj" % 1) [4 5]))))
  (is (= [[:n "text"]] (reduce-kv (fn [acc key value] (conj acc [key value])) [] (seq {:n "text"}))))
  (is (= :seed (reduce-kv (fn [acc] acc) :seed '()))))

(deftest reduce-kv-with-assoc-preserves-map-and-vector-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef flat :args (s/cat :rows (s/map-of string? int?))
       :ret (s/map-of string? int?))
(defn flat [rows] (reduce-kv assoc {} rows))
(defn one [] (reduce-kv assoc nil {:count 3}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (:count (a/one)))
(subs (:count (a/one)) 0)
(a/flat {\"count\" 3})
(reduce-kv assoc [0] {\"bad\" 42})
(reduce-kv assoc [0 0] [1 2])
(reduce-kv assoc nil {})")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "nil?" (main/type-at result "client.clj" 7 1))))
  (is (= {:count 3} (reduce-kv assoc nil {:count 3})))
  (is (= [1 2] (reduce-kv assoc [0 0] [1 2])))
  (is (thrown? IllegalArgumentException (reduce-kv assoc [0] {"bad" 42}))))

(deftest transient-map-accumulators-preserve-their-collection-kind
  (let [source "(ns builders (:require [clojure.spec.alpha :as s]))
(defn build {:t/sig '[(s/map-of keyword? int?) :-> map?]} [entries]
  (persistent! (reduce-kv assoc! (transient {}) entries)))
(defn copy-entries {:t/sig '[(s/coll-of (s/tuple keyword? int?)) :-> map?]} [entries]
  (let [put! assoc! seed (transient {})]
    (persistent! (reduce (fn [acc [key value]] (put! acc key value)) seed entries))))
(let [make transient finish persistent! original {:a 1}]
  (finish (assoc! (make original) :b 2)))
(assoc! {} :a 1)
(persistent! {})
(let [transient (fn [_] :local)] (transient {}))
(transient (sorted-map :a 1))
(defn finish-unknown {:t/sig '[clojure.lang.ITransientCollection :-> t/unknown]} [source]
  (persistent! source))"
        result (check/check-files [(parse/parse-string "builders.clj" source)] {:strict true})]
    (is (= [[9 "TSP2345"] [10 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["map?" "map?" ":local" "t/never" "t/unknown"]
           (mapv (fn [[row col]] (main/type-at result "builders.clj" row col))
                 [[3 3] [7 1] [11 1] [12 1] [14 3]]))))
  (let [source (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs [clojure.core/assoc! (fn [& _] :replacement)]
  (let [put! clojure.core/assoc!] (put! (transient {}) :a 1)))")
        result (check/check-files [source] {})]
    (is (= "t/unknown" (main/type-at result "rebound.clj" 2 1))))
  (is (thrown? ClassCastException (transient (sorted-map :a 1))))
  (is (= {:a 1 :b 2} (persistent! (reduce-kv assoc! (transient {:a 1}) {:b 2}))))
  (is (thrown? ClassCastException (assoc! {} :a 1))))

(deftest reduce-kv-with-assoc-in-preserves-nested-map-shapes
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::path (s/tuple symbol? symbol?))
(s/fdef grouped :args (s/cat :rows (s/map-of ::path int?))
       :ret (s/map-of symbol? (s/map-of symbol? int?)))
(defn grouped [rows] (reduce-kv assoc-in {} rows))
(defn group-one [] (reduce-kv assoc-in {} {[:a :b] 3}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(inc (get-in (a/group-one) [:a :b]))
(subs (get-in (a/group-one) [:a :b]) 0)
(a/grouped {['a 'b] 3 ['c 'd] 4})
(reduce-kv assoc-in {} {false 3})
(s/def ::number int?)
(reduce-kv assoc-in {} {[::number] \"invalid\"})")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= {:a {:b 3} :c {:d 4}} (reduce-kv assoc-in {} {[:a :b] 3 [:c :d] 4})))
  (is (thrown? IllegalArgumentException (reduce-kv assoc-in {} {false 3}))))

(deftest reduce-kv-rejects-scalar-sources-that-cannot-supply-entries
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef source :args (s/cat) :ret string?)
(defn source [] \"nonempty\")")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(reduce-kv (fn [acc _ value] (+ acc value)) 0 {:x 3})
(reduce-kv (fn [acc _ value] (+ acc value)) 0 [1 2])
(reduce-kv (fn [acc _ _] acc) :seed \"\")
(reduce-kv (fn [acc _ _] acc) :seed nil)
(reduce-kv (fn [acc _ _] acc) :seed (a/source))
(reduce-kv (fn [acc _ _] acc) :seed 5)
(reduce-kv (throw (Exception.)) :seed 5)")
        result (check/check-files [client api] {})]
    (is (= [[6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["int?" "3" ":seed" ":seed" "t/never"]
           (mapv #(main/type-at result "client.clj" % 1) [2 3 4 5 8]))))
  (let [read-entries (fn [acc k v] (conj acc [k v]))]
    (is (= [] (reduce-kv read-entries [] "")))
    (is (= [[:x 3]] (reduce-kv read-entries [] (list (clojure.lang.MapEntry/create :x 3)))))
    (is (thrown? ClassCastException (reduce-kv read-entries [] "invalid")))))

(deftest reduce-kv-checks-reducer-spec-across-namespaces
  (let [api (parse/parse-string "fold/api.clj"
                               "(ns fold.api (:require [clojure.spec.alpha :as s]))
                                (s/def ::acc (s/coll-of int? :kind vector?))
                                (s/fdef step :args (s/cat :acc ::acc :key string? :value int?) :ret ::acc)
                                (defn step [acc _ value] (conj acc value))")
        caller (parse/parse-string "fold/caller.clj"
                                  "(ns fold.caller (:require [clojure.spec.alpha :as s] [fold.api :as api]))
(s/fdef good :args (s/cat :m (s/map-of string? int?)) :ret ::api/acc)
(defn good [m] (reduce-kv api/step [] m))
(s/fdef wrong-value :args (s/cat :m (s/map-of string? string?)) :ret ::api/acc)
(defn wrong-value [m] (reduce-kv api/step [] m))
(s/fdef wrong-key :args (s/cat :m (s/map-of keyword? int?)) :ret ::api/acc)
(defn wrong-key [m] (reduce-kv api/step [] m))
(defn- wrong-seed [] (reduce-kv api/step [\"bad\"] {\"a\" 1}))")
        result (check/check-files [caller api] {})]
    (is (= [["fold/caller.clj" 5 "TSP2345"]
            ["fold/caller.clj" 7 "TSP2345"]
            ["fold/caller.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest reduce-kv-contextualizes-key-and-value
  (let [result (check-source "(clojure.core/reduce-kv (fn [acc k v] (conj acc (str (str/upper-case k) (inc v)))) [] {\"a\" 1 \"b\" 2})
(reduce-kv #(+ %1 %2 %3) 0 [1 2])
(reduce-kv (fn [acc _ {:keys [n]}] (+ acc n)) 0 {:a {:n 2}})
(reduce-kv (fn [acc k v] (inc k)) 0 {:a 1})
(reduce-kv (fn [acc k v] (inc v)) 0 {\"a\" \"bad\"})
(reduce-kv (fn [acc _] acc) 0 {:a 1})
(reduce-kv (fn [acc k v] acc) 0)
(s/fdef sum-indices :args (s/cat :v vector?) :ret int?)
(defn sum-indices [v] (reduce-kv (fn [acc i _] (+ acc i)) 0 v))")]
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of [:string {:min 1}] :kind vector? :min-count 1)" "4" "int?"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7])))))

(deftest reduce-kv-follows-persistent-vector-positions
  (let [source "(ns indexed (:require [clojure.spec.alpha :as s]))
(reduce-kv (fn [acc i item] (+ (if (= i 0) (count acc) acc) item)) \"abc\" [2 3])
(reduce-kv (fn [_ i item] (if (= i 0) (reduced :done) (inc item))) 0 [1 :bad])
(reduce-kv (fn [acc i item] (if (= i 0) \"bad\" (+ acc item))) 0 [1 2])
(nth (reduce-kv assoc [] [:first \"last\"]) 0)
(reduce-kv (fn [_ i _] (instance? Integer i)) false [0 1])
(defn last-key {:t/sig '[(s/tuple int? int?) :-> int?]} [v]
  (reduce-kv (fn [_ i _] i) 0 v))"
        result (check/check-files [(parse/parse-string "indexed.clj" source)] {:strict true})]
    (is (= [[4 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["8" ":done" ":first" "true" "int?"]
           (mapv (fn [[row col]] (main/type-at result "indexed.clj" row col))
                 [[2 1] [3 1] [5 1] [6 1] [8 3]]))))
  (doseq [operator '[clojure.core/reduce-kv clojure.core.protocols/kv-reduce clojure.core/assoc]]
    (let [source (str "(ns rebound)\n"
                      "(with-redefs [" operator " (fn [& _] :replacement)]\n"
                      "  (reduce-kv assoc [] [1 2]))")
          result (check/check-files [(parse/parse-string "rebound.clj" source)] {})]
      (is (= "t/unknown" (main/type-at result "rebound.clj" 2 1)) (str operator))))
  (is (= 8 (reduce-kv (fn [acc i item] (+ (if (= i 0) (count acc) acc) item)) "abc" [2 3])))
  (is (= :done (reduce-kv (fn [_ i item] (if (= i 0) (reduced :done) (inc item))) 0 [1 :bad])))
  (is (true? (reduce-kv (fn [_ i _] (instance? Integer i)) false [0 1])))
  (is (= [:first "last"] (reduce-kv assoc [] [:first "last"]))))

(deftest reduce-kv-checks-the-accumulator-only-when-stepping
  (let [result (check-source "(let [m {}] (reduce-kv (fn [acc k] \"unused\") :seed m))
(reduce-kv (fn [acc k] \"unused\") :seed nil)
(reduce-kv (fn [acc k v] \"changed\") 0 {:a 1})
(reduce-kv (fn [acc k v] (if (string? acc) (inc acc) \"changed\")) 0 {:a 1 :b 2})
(s/fdef maybe-fold :args (s/cat :m (s/nilable (s/map-of keyword? int?))) :ret (s/or :init keyword? :step string?))
(defn maybe-fold [m] (reduce-kv (fn [acc k v] \"changed\") :seed m))
(reduce-kv (fn [acc k v] acc) 0 (throw (Exception.)))")]
    (is (= [[8 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= [":seed" ":seed" "\"changed\"" "t/never"]
           (mapv #(main/type-at result "callbacks.clj" % 1) [5 6 7 11])))))

(deftest class-hierarchy-collections-contextualize-callbacks
  (let [source "(ns class-hierarchy)
(defn primitive-fn? [f]
  (and (fn? f) (boolean (some (fn [^Class c] (.startsWith (.getName c) \"clojure.lang.IFn$\")) (supers (class f))))))
(some (fn [^Class c] (.getName c)) (bases String))
(bases Object)
(supers Runnable)
(bases nil)
(supers nil)
(bases :not-a-class)
(supers \"not a class\")"
        result (check/check-files [(parse/parse-string "class-hierarchy.clj" source)] {})]
    (is (= [[9 "TSP2345"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["(s/nilable (s/coll-of java.lang.Class :kind seq? :min-count 1))"
            "(s/nilable (s/coll-of java.lang.Class :kind set? :min-count 1))"]
           (mapv #(main/type-at result "class-hierarchy.clj" % 1) [5 6]))))
  (is (some #{Object} (bases String)))
  (is (contains? (supers String) Object))
  (is (every? class? (concat (bases String) (supers String))))
  (is (every? nil? [(bases Object) (supers Runnable) (apply bases [nil]) (apply supers [nil])]))
  (is (thrown? ClassCastException (apply bases [:not-a-class])))
  (is (thrown? ClassCastException (apply supers ["not a class"]))))

(deftest predicates-on-entry-projections-refine-filtered-map-types
  (let [definitions "(s/def ::nullable-text (s/map-of keyword? (s/nilable string?)))
(s/def ::text (s/map-of keyword? string?))
(s/def ::earliest (s/nilable string?))
(s/def ::raw-stats (s/keys :opt-un [::earliest]))
(s/def :output/earliest string?)
(s/def ::stats (s/keys :opt-un [:output/earliest]))
(s/fdef clean-stats :args (s/cat :stats ::raw-stats) :ret (s/nilable ::stats))
(s/fdef clean :args (s/cat :input ::nullable-text) :ret ::text)
"
        check (fn [body] (codes (check-source (str definitions body) {:strict-nil true})))]
    (is (empty? (check "(defn clean-stats [stats]
  (not-empty (into {} (remove (comp nil? val)) (select-keys stats [:earliest]))))
(defn clean [input] (into {} (filter (comp some? val) input)))")))
    (is (= ["TSP2322"] (check "(defn clean [input]
  (into {} (remove (comp nil? key)) input))")))
    (is (= ["TSP2322"] (check "(defn clean [input]
  (let [val (constantly :value)] (into {} (remove (comp nil? val)) input)))")))
    (is (= ["TSP210-01" "TSP210-01"] (check "(defn clean [input]
  (with-redefs [clojure.core/val (constantly :value)]
    (into {} (remove (comp nil? val)) input)))")))
    (is (= ["TSP2322"] (check "(defn clean [input]
  (let [comp (fn [& _] (constantly false))] (into {} (remove (comp nil? val)) input)))"))))
  (is (= ["TSP2345"]
         (codes (check-source "(mapv name (keys (into {} (remove (comp string? key)) {42 nil :ok false})))"))))
  (is (= {:retained false} (into {} (remove (comp nil? val)) {:retained false :omitted nil}))))

(deftest first-class-map-checks-callback-inputs-and-sequence-length
  (let [file (parse/parse-string "map_values.clj" "(ns map-values (:require [clojure.spec.alpha :as s]))
(s/def ::values (s/coll-of int? :kind vector? :min-count 1))
(defn known-map {:t/sig '[::values :-> int?]} [xs]
  (let [transform (partial map inc)] (inc (first (transform xs)))))
(defn several []
  (let [transform map] (inc (first (transform + [1 2] [3 4])))))
(defn wrong-element []
  (let [transform (partial map inc)] (first (transform [\"bad\"]))))
(defn wrong-source []
  (let [transform map] (transform inc :bad)))
(defn empty [] (let [transform map] (count (transform inc []))))
(defn shortest []
  (let [transform map] (inc (first (rest (transform + [1 2] [3]))))))
(defn wrong-arity [] (let [transform map] (transform)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[8 "TSP2345"] [10 "TSP2345"] [13 "TSP2531"] [14 "TSP2554"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest first-class-filterv-retains-checked-positions
  (let [file (parse/parse-string "filter_values.clj" "(ns filter-values)
(defn all-items []
  (let [keep-all (partial filterv (constantly true))]
    (subs (get (keep-all [0 \"abc\"]) 1) 1)))
(defn no-items []
  (let [drop-all (partial filterv (constantly nil))]
    (subs (get (drop-all [0]) 0 \"fallback\") 1)))
(defn wrong-value []
  (let [keep-all (partial filterv (constantly true))]
    (inc (get (keep-all [0 \"abc\"]) 1))))
(defn wrong-callback []
  (let [select filterv] (select even? [\"bad\"])))
(defn missing-item []
  (let [drop-all (partial filterv (constantly nil))]
    (inc (get (drop-all [0]) 0))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[10 "TSP2345"] [12 "TSP2345"] [15 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest first-class-filters-preserve-selection-and-check-elements
  (let [file (parse/parse-string "filters.clj" "(ns filters)
(defn retain []
  (let [keep-all (partial filter (constantly true))]
    (subs (first (keep-all [\"abc\"])) 1)))
(defn retain-inverse []
  (let [keep-all (partial remove (constantly nil))]
    (inc (first (keep-all [1 2])))))
(defn wrong-element []
  (let [keep-all (partial filter (constantly true))]
    (inc (first (keep-all [\"abc\"])))))
(defn wrong-predicate []
  (let [reject remove] (reject even? [\"bad\"])))
(defn emptied []
  (let [drop-all (partial remove (constantly true))]
    (inc (first (drop-all [1 2])))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[10 "TSP2345"] [12 "TSP2345"] [15 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest inline-partial-map-checks-only-invoked-callbacks
  (let [file (parse/parse-string "contextual.clj" "(ns contextual)
(defn safe []
  (let [parse-rows (partial map #(inc (:count %)))
        alias parse-rows]
    (inc (first (alias [{:count 1}])))))
(defn direct-safe []
  (inc (first ((partial map #(inc (:count %))) [{:count 1}]))))
(defn wrong []
  (let [parse-rows (partial map #(inc (:count %)))]
    (first (parse-rows [{:count \"bad\"}]))))
(defn direct-wrong []
  (first ((partial map #(inc (:count %))) [{:count \"bad\"}])))
(defn escaped []
  (partial map #(inc (:count %))))
(defn one-arg []
  (let [xf (partial map #(inc (:count %)))]
    (xf)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[9 "TSP2345"] [12 "TSP2345"] [14 "TSP210-01"] [16 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= ["%1" "%1"] (mapv (comp :symbol :unknown-origin) (drop 2 issues))))))))


(deftest partial-filters-check-the-predicate-at-each-invocation
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn keep-safe []
  (let [screen (partial filter #(pos? (:size %)))
        alias screen]
    (count (alias [{:size 1}]))))
(defn keep-bad []
  (let [screen (partial filter #(pos? (:size %)))]
    (count (screen [{:size \"big\"}]))))
(defn remove-safe []
  (first ((partial remove #(pos? (:size %))) [{:size 1}])))
(defn remove-bad []
  (first ((partial remove #(pos? (:size %))) [{:size \"big\"}])))
(defn vector-safe []
  (count ((partial filterv #(pos? (:size %))) [{:size 1}])))
(defn vector-bad []
  (count ((partial filterv #(pos? (:size %))) [{:size \"big\"}])))
(defn unsupplied-source []
  (let [xf (partial filter #(pos? (:size %)))]
    (xf)))
(defn reused []
  (let [screen (partial filter #(pos? (:size %)))]
    [(screen [{:size 1}])
     (screen [{:size \"big\"}])]))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2345"] [12 "TSP2345"] [16 "TSP2345"] [18 "TSP210-01"] [21 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= "%1" (get-in (nth issues 3) [:unknown-origin :symbol])))))))


(deftest reduce-joins-tuple-branches-by-position
  (let [file (parse/parse-string "fixture.clj" "(ns fixture (:require [clojure.spec.alpha :as s]))

(defn batch {:t/sig '[int? (s/coll-of int? :kind vector?) :-> any?]} [budget entries]
  (let [[groups batch] (reduce (fn [[groups batch size] n]
                                (if (and (seq batch) (> (+ size n) budget))
                                  [(conj groups batch) [n] n]
                                  [groups (conj batch n) (+ size n)]))
                              [[] [] 0] entries)]
    (cond-> groups (seq batch) (conj batch))))

(defn mislabeled {:t/sig '[int? (s/coll-of int? :kind vector?) :-> any?]} [budget entries]
  (reduce (fn [[batch size] n]
            (if (> size budget)
              [[n] :wrong]
              [(conj batch n) (+ size n)]))
          [[] 0] entries))

(defn different-widths {:t/sig '[(s/coll-of int? :kind vector?) :-> any?]} [xs]
  (reduce (fn [[values size] n]
            (if (zero? n) [values] [(conj values n) (+ size n)]))
          [[] 0] xs))

(defn guarded-size {:t/sig '[(s/coll-of int? :kind vector?) :-> any?]} [xs]
  (reduce (fn [[values size] n]
            (if (zero? n) [values] [(conj values n) (+ (or size 0) n)]))
          [[] 0] xs))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[13 "TSP2345"] [15 "TSP2345"] [20 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= "size may be nil" (:message (last issues))))
        (is (= [1] (:binding-path (last issues))))
        (is (re-find #"keyword\?" (:message (first issues))))
        (is (not (re-find #"vector\?" (:message (first issues)))))))))

(deftest indexed-arguments-visit-each-input-once-in-order
  (doseq [n [0 1 2 3 4 33]
          :let [xs (vec (range n))]
          args [xs (seq xs) (subvec (into [:head] xs) 1)]]
    (let [visits (atom [])
          result (#'check/indexed-arguments
                  (fn [i arg]
                    (swap! visits conj [i arg])
                    (when (even? i) arg))
                  args)]
      (is (= (mapv vector xs xs) @visits))
      (is (= (mapv #(when (even? %) %) xs) result))
      (is (vector? result)))))

(deftest source-search-stops-at-first-directive-or-recur
  (let [tree {:val :root :children [{:val :branch :children (list {:val :a} {:val 'recur})}
                                    {:val :other :directives [:ignore]}]}
        seen (atom [])]
    (is (#'check/source-contains? #(do (swap! seen conj (:val %)) (= 'recur (:val %))) tree))
    (is (= [:root :branch :a 'recur] @seen))
    (is (#'check/source-contains? :directives tree))
    (is (false? (#'check/source-contains? :directives (first (:children tree)))))
    (is (#'check/source-contains? :directives
                                  (nth (iterate #(hash-map :children [%]) {:directives [:ignore]}) 5000)))))

(deftest indexed-and-keep-function-values-check-callbacks-and-bounds
  (let [check (fn [source] (:diagnostics (check/check-files [(parse/parse-string "keep.clj" source)]
                                                           {:strict-nil true})))
        ok (check "(ns ok)
(inc (first ((partial keep identity) [nil 1 nil \"a\"])))
(subs (second ((partial keep identity) [nil 1 nil \"a\"])) 0)
(inc (first (apply keep [inc [1]])))
(inc (first ((partial map-indexed +) [1])))
(inc (first ((partial keep-indexed +) [2])))
(subs (first ((partial map-indexed (fn [i x] (subs x i))) [\"a\"])) 0)
(let [f keep] (inc (first (f inc [1]))))
(let [f map-indexed] (f inc []))
(let [f keep-indexed] (f inc []))
(inc (first (apply map-indexed [+ [1]])))
(inc (first (apply keep-indexed [+ [1]])))
(let [f (partial keep #(subs % 0))] (subs (first (f [\"x\"])) 0))
(let [f (partial keep-indexed #(subs %2 %1))] (subs (first (f [\"x\"])) 0))")
        bad (check "(ns bad)
(inc (second ((partial keep identity) [nil 1 nil \"a\"])))
(subs (first ((partial keep identity) [nil 1 nil \"a\"])) 0)
(inc (first (apply keep [inc [\"a\"]])))
(inc (first ((partial map-indexed +) [\"a\"])))
(inc (first ((partial keep-indexed +) [\"b\"])))
((partial map-indexed (fn [i x] (subs x i))) [1])
(let [f keep] (f inc 42))
(let [f map-indexed] (f inc [1]))
(let [f keep-indexed] (f inc [2]))
(inc (first (apply map-indexed [str [1]])))
(inc (first (apply keep-indexed [str [1]])))
(nth ((partial keep identity) [nil false nil 1]) 2)
(let [f (partial keep #(subs % 0))] (f [1]))
(let [f (partial keep-indexed #(subs %2 %1))] (f [1]))")]
    (is (empty? ok) (pr-str ok))
    (is (= (mapv (fn [row] [row (case row (9 10) "TSP2554" 13 "TSP330-02" "TSP2345")])
                 (range 2 16))
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) bad)))
        (pr-str bad))
    (is (= [4 5 6] (mapv (comp :row :pos) (filter #(= "TSP210-01" (:code %)) bad))))))

(deftest while-function-values-preserve-the-stop-item-in-the-tail
  (let [check (fn [source] (:diagnostics (check/check-files [(parse/parse-string "prefix.clj" source)]
                                                           {:strict-nil true})))
        ok (check "(ns ok)
(inc (second ((partial take-while identity) [1 2 false \"x\"])))
(subs (second ((partial drop-while identity) [1 nil \"a\"])) 0)
(let [[prefix tail] ((partial split-with identity) [1 false \"x\"])]
  (inc (first prefix)) (subs (second tail) 0))
(inc (first (apply take-while [identity [1 nil \"s\"]])))
(let [cut split-with] (subs (second (second (cut identity [false \"s\"]))) 0))
(let [f (partial take-while #(pos? (count %)))] (f [\"x\"]))
(let [f drop-while] (f + []))
(let [f take-while] (f subs []))
(inc (first ((partial take-while number?) [1 2 \"a\"])))")
        bad (check "(ns bad)
(inc (second ((partial take-while identity) [1 \"x\" false 2])))
(inc (second ((partial drop-while identity) [1 nil \"a\"])))
(let [[prefix tail] ((partial split-with identity) [\"s\" false \"x\"])]
  (inc (first prefix)) (inc (second tail)))
(subs (first (apply take-while [identity [1 nil \"s\"]])) 0)
(let [cut split-with] (inc (second (second (cut identity [false \"s\"])))))
(let [f (partial take-while #(pos? (count %)))] (f [1]))
(let [f drop-while] (f inc 1))
(let [f take-while] (f subs [\"a\"]))
(nth ((partial take-while identity) [1 2 nil 4]) 2)
(nth ((partial drop-while identity) [1 false \"s\"]) 2)
(let [f split-with] (f identity))")]
    (is (empty? ok) (pr-str ok))
    (is (= (mapv (fn [row] [row (case row (10 13) "TSP2554" (11 12) "TSP330-02" "TSP2345")])
                 [2 3 5 5 6 7 8 9 10 11 12 13])
           (mapv (juxt (comp :row :pos) :code) bad))
        (pr-str bad))))

(deftest transient-builders-retain-kind-without-freezing-elements
  (let [source "(ns builders)
(defn vector-only {:t/sig '[vector? :-> int?]} [_] 1)
(defn set-only {:t/sig '[set? :-> int?]} [_] 1)
(defn map-only {:t/sig '[map? :-> int?]} [_] 1)
(vector-only (persistent! (reduce conj! (transient []) [1 2])))
(vector-only (persistent! (reduce (fn [acc x] (conj! acc x)) (transient []) [1 2])))
(vector-only (persistent! (assoc! (transient []) 0 :x)))
(vector-only (persistent! (conj!)))
(vector-only (conj! []))
(let [s #{}] (set-only (persistent! (reduce conj! (transient s) [1 2]))))
(map-only (persistent! (apply conj! [(transient {}) [:x 1]])))
(map-only (persistent! (reduce conj! (transient []) [1 2])))
(vector-only (persistent! (conj! (transient #{}) 1)))
(vector-only (persistent! (conj! (transient {}) [:x 1])))
(conj! [] 1)
(conj! (transient []) 1 2)
(persistent! (conj! []))
(assoc! (transient #{}) :x 1)
(let [conj! str] (conj! [] 1))
(defn finish {:t/sig '[clojure.lang.ITransientVector :-> t/unknown]} [v]
  (persistent! v))
(let [xs (transient [1])] (conj! xs :b) (persistent! xs))"
        file (parse/parse-string "builders.clj" source)]
    (doseq [opts [{} {:strict-nil true}]]
      (let [result (check/check-files [file] opts)
            issues (:diagnostics result)]
        (is (= [[12 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"]
                [16 "TSP2554"] [17 "TSP2345"] [18 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
        (is (= ["string?" "t/unknown" "vector?"]
               (mapv (fn [[row col]] (main/type-at result "builders.clj" row col)) [[19 1] [21 3] [22 1]]))))))
  (is (= [1 2] (persistent! (reduce conj! (transient []) [1 2]))))
  (is (= #{1 2} (persistent! (reduce conj! (transient #{}) [1 2]))))
  (is (= [] (conj! [])))
  (is (thrown? ClassCastException (conj! [] 1))))

(deftest local-volatile-builders-keep-only-proven-kinds
  (let [source "(ns builders)
(defn vec-only {:t/sig '[vector? :-> int?]} [_] 1)
(defn set-only {:t/sig '[set? :-> int?]} [_] 1)
(defn map-only {:t/sig '[map? :-> int?]} [_] 1)
(let [v (volatile! (transient []))] (vswap! v conj! 1) (vec-only (persistent! @v)))
(let [s (volatile! (transient #{}))]
  (run! (fn [x] (vswap! s conj! x)) [1 2])
  (set-only (persistent! @s)))
(let [m (volatile! (transient {}))] (vswap! m assoc! :k 1) (map-only (persistent! (deref m))))
(let [v (volatile! (transient []))] (map-only (persistent! @v)))
(let [s (volatile! (transient #{}))] (vswap! s conj! :x) (vec-only (persistent! @s)))
(let [m (volatile! (transient {}))] (vswap! m assoc! :k 1) (vec-only (persistent! @m)))"
        file (parse/parse-string "builders.clj" source)]
    (doseq [opts [{} {:strict-nil true}]]
      (let [ds (:diagnostics (check/check-files [file] opts))]
        (is (= [[10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds)))))
  (doseq [mutation ["(vreset! v (transient {}))"
                    "(let [alias v] (vreset! alias (transient {})))"
                    "(vswap! v (fn [_] (transient {})))"
                    "(let [conj! (fn [_ _] (transient {}))] (vswap! v conj! 1))"
                    "(with-redefs [conj! (fn [_ _] (transient {}))] (vswap! v conj! 1))"]]
    (let [ds (:diagnostics (check-source
                            (str "(defn accept {:t/sig '[map? :-> int?]} [_] 1)\n"
                                 "(let [v (volatile! (transient []))] " mutation " (accept (persistent! @v)))")))]
      (is (= ["TSP210-01" "TSP210-01"] (mapv :code ds)) (str mutation (pr-str ds))))))

(deftest mapped-sum-uses-unary-callback-return
  (let [result (check/check-files
                [(parse/parse-string "sums.clj" "(ns sums)
(defn total [f xs] (transduce (map f) + 0 xs))
(defn batches [n f ids] (transduce (map (comp f vec)) + 0 (partition-all n (sequence (distinct) ids))))
(defn fraction [f xs] (transduce (map f) + 0.5 xs))
(defn inner [f xs] (transduce (map (comp double f)) + 0 xs))")
                 (parse/parse-string "consumer.clj" "(ns consumer (:require [sums :as s]))
(s/total count [[1]])
(s/batches 2 (fn [_] 2) [1 2 3])
(s/batches 2 (fn [_] 2.5) [1 2 3])
(s/total (fn ([x] 1) ([x y] 2.5)) [1])
(s/total (fn [x] (if x 1 2.5)) [1])
(s/fraction count [[1]])
(s/inner count [[1]])
(s/total (fn [_] nil) [1])
(s/total (fn [a b] 1) [1])
(s/total (fn [x] (unresolved x)) [1])
(s/total (fn [_] \"bad\") [1])
(s/total (fn [_] 1N) [1])
(s/total (fn [_] 1/2) [1])")] {})
        at #(main/type-at result "consumer.clj" % 1)]
    (doseq [row [2 3 5]] (is (= "int?" (at row)) (str row " " (at row))))
    (doseq [row [4 6 7 8 9 10 11 12 13 14]] (is (not= "int?" (at row)) (str row " " (at row))))))

(deftest mapped-sums-check-seeds-and-reachable-callbacks
  (let [result (check/check-files
                [(parse/parse-string "sums.clj" "(ns sums)
(defn total [f xs] (transduce (map f) + xs))
(defn seeded [xs f] (reduce + 0 (map f xs)))
(defn raw [f xs] (reduce + (map f xs)))
(total count [[1]])
(seeded [[1]] count)
(total (fn [_] \"bad\") [1])
(seeded [1] (fn [_] :bad))
(total (fn [_] \"unused\") [])
(raw (fn [_] \"single\") [1])
(total (fn [x] (if x 1 :bad)) [1])
(seeded [1] (fn [_] 1N))
(total (fn [_] 2.5) [1])")] {})
        errors (filter #(= :error (:severity %)) (:diagnostics result))
        at #(main/type-at result "sums.clj" % 1)]
    (is (= ["int?" "int?"] (mapv at [5 6])))
    (is (= [[7 8 "TSP2345"] [8 13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) errors)) (pr-str errors))
    (is (every? #(not= "int?" (at %)) [10 11 12 13]))))

(deftest callbacks-guarded-by-their-own-nonempty-vector
  (let [file (parse/parse-string "guarded.clj" "(ns guarded (:require [clojure.spec.alpha :as s]))
(s/def ::ids (s/coll-of keyword? :kind vector?))
(s/fdef lookup :args (s/cat :ids ::ids :other ::ids :ok boolean?))
(defn lookup [ids other ok]
  (let [table (when (seq ids) {:a 1})
        maybe (when (seq ids) (when ok {:a 1}))]
    (keep table ids)
    (filter table ids)
    (mapv table ids)
    (into [] (comp (keep table) (distinct)) ids)
    (into [] (map table) ids)
    (keep table other)
    (let [ids other] (keep table ids))
    (keep maybe ids)
    (into [] (keep table) other)
    (table :a)
    (into [] (comp identity (keep table)) ids)
    (let [xf (keep table)] (into [] xf ids))
    (let [xf (keep table)] (into [] xf other))
    (let [table maybe] (map table ids))
    (into [] (map maybe) ids)))")
        ds (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [12 13 14 15 16 19 20 21] (mapv (comp :row :pos) (filter #(= "TSP2531" (:code %)) ds))) (pr-str ds))))

(deftest vector-wrappers-use-the-unary-mapper-return
  (let [result (check/check-files
                [(parse/parse-string "rows.clj" "(ns rows)
(defn collect [xs f] (mapv f xs))
(defn batches [n f ids] (into [] (mapcat (comp f vec)) (partition-all n (sequence (distinct) ids))))
(defn flatten-one [f xs] (into [] (mapcat f) xs))
(defn other [f xs] (into [] (mapcat (comp vector f)) xs))
(defn seeded [f xs] (into [:tag] (mapcat f) xs))")
                 (parse/parse-string "consumer.clj" "(ns consumer (:require [rows :as r]))
(r/collect [1] (fn [_] \"row\"))
(r/batches 2 (fn [_] [\"row\"]) [1 2 3])
(r/flatten-one (fn [_] [\"row\"]) [1])
(r/other (fn [_] [\"row\"]) [1])
(r/seeded (fn [_] [\"row\"]) [1])
(r/flatten-one (fn [x y] [\"row\"]) [1])
(r/flatten-one (fn [_] (unresolved)) [1])
(inc (first (r/batches 2 (fn [_] [\"row\"]) [1 2 3])))
(inc (first (r/collect [1] (fn [_] 42))))
(r/collect [] (fn ([x] \"row\") ([x y] 42)))
(r/flatten-one (fn [_] \"row\") [1])
(r/flatten-one (fn [_] [[\"row\"]]) [1])")] {})
        at #(main/type-at result "consumer.clj" % 1)]
    (doseq [row [2 3 4 11]] (is (re-find #"row|string\?" (at row)) (str row " " (at row))))
    (doseq [row [5 6 7 8 12]] (is (not (re-find #"row|string\?" (at row))) (str row " " (at row))))
    (is (re-find #"coll-of .*coll-of" (at 13)) (at 13))
    (is (= [9] (mapv #(get-in % [:pos :row]) (filter #(= "TSP2345" (:code %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest annotated-callbacks-preserve-expected-parameter-types
  (let [issues (:diagnostics (check-source "(use-name ^:demo (fn [x] (str/upper-case x)))
(use-name ^:demo (fn [x] (inc x) x))"))]
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest locals-shadow-class-and-core-names
  (let [issues (:diagnostics (check-source "(let [inc str] (inc \"ok\"))
(let [String \"ok\"] (inc String))"))]
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))
