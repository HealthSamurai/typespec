(ns typespec.collection-length-test
  (:require [clojure.spec.alpha :as s]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.length :as length]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(defn- checked
  ([source] (checked source {:strict-nil true}))
  ([source opts]
   (check/check-files
    [(parse/parse-string "length.clj"
                         (str "(ns example (:require [clojure.spec.alpha :as s] [clojure.string :as str]))\n" source))]
    opts)))

(defn- codes [r] (mapv :code (:diagnostics r)))
(defn- at [r row] (main/type-at r "length.clj" row 1))

(deftest sequence-readers-reject-known-non-seqable-values
  (let [r (checked "(first (atom []))
(seq (fn [] 0))
(rest (transient []))
(next (java.util.Date.))
(second (delay 2))
(last (Object.))
(empty? (atom 1))
(nth (transient [1]) 0)
(rand-nth (transient [1]))
(bounded-count 0 (atom 1))
(seq (int-array 2))
(seq (java.util.HashMap.))
(seq (java.util.ArrayList.))
(first (fn [] 0))")]
    (is (= [2 3 4 5 6 7 8 11 15] (mapv (comp :row :pos) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (every? #{"TSP2345"} (codes r)))))

(deftest sequence-operations-check-the-interface-they-use
  (let [r (checked "(empty? (transient []))
(bounded-count :ignored (transient [1]))
(not-empty (transient []))
(nth (transient [1]) 0)
(take 0 (atom 1))
(distinct (java.util.HashSet.))
(nth (java.util.HashMap.) 0)
(sort (StringBuilder. \"ab\"))
(sort (StringBuilder.))
(sort-by str (new StringBuffer \"ba\"))
(let [source (StringBuilder. \"a\")] (.setLength source 0) (sort source))
(first (java.util.ArrayList.))
(map inc (atom []))
(apply str (transient []))")]
    (is (= [4 7 8 9 11 14 15] (mapv (comp :row :pos) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (every? #{"TSP2345"} (codes r))))
  (is (= 1 (bounded-count :ignored (transient [1]))))
  (is (empty? (transient [])))
  (is (thrown? IllegalArgumentException (not-empty (transient [])))))

(deftest first-class-pmap-checks-arity-sources-and-results
  (let [r (checked "(apply pmap [identity (atom [])])
(let [p pmap] (p inc [\"s\"]))
((partial pmap inc) [\"s\"])
(apply pmap [inc])
(apply pmap [])
(let [p pmap] (count (p + [1 2] [3])))
(first ((partial pmap str) [1]))
(apply pmap [(fn [x] (inc x)) [\"s\"]])
((comp first (partial pmap str)) [1])")]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2345"] [5 "TSP2554"] [6 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["1" "string?" "string?"] (mapv #(at r %) [7 8 10])))))

(deftest indirect-mapping-infers-inline-callback-arguments
  (let [r (checked "(let [p pmap] (p (fn [x] (inc x)) [\"bad\"]))
(apply map [(fn [x] (inc x)) [\"bad\"]])
(apply mapcat [(fn [x] [(inc x)]) [\"bad\"]])
((partial pmap (fn [x] (inc x))) [\"bad\"])
(let [p pmap] (p (fn [x y] (+ x y)) [1] [2]))
(apply pmap [inc [1] [2]])
(let [pmap (fn [x] x)] (pmap \"ok\"))")]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest seqable-sequential-and-counted-have-different-domains
  (let [r (checked "(seqable? nil)
(seqable? 1)
(seqable? \"abc\")
(sequential? [1])
(sequential? (list 1))
(counted? (range 3))
(counted? (map inc [1]))
(s/valid? seqable? {})
(s/valid? counted? [1])
(first (filter sequential? [1 [2]]))
(bounded-count 1 (map inc [1 2]))
(bounded-count 1 (range 3))
(bounded-count 1 (range 3N))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["true" "false" "true" "true" "true" "true" "false" "true" "true"
            "(s/coll-of int? :kind vector?)" "1" "3" "1"]
           (mapv #(at r %) (range 2 15))))))

(deftest sequence-predicates-refine-branches-and-spec-counts
  (let [r (checked "(s/conform seqable? nil)
(s/valid? sequential? nil)
(let [p counted?] (p (seq {:a 1})))
(counted? (seq (hash-map :x 1)))
(apply counted? [(seq (array-map :a 1))])
(counted? (seq (int-array 2)))
(sequential? (rest (object-array 3)))
(s/valid? (s/coll-of any? :count 1) (range 3N))
(s/valid? (s/coll-of any? :count 1) (range 3))
(let [x (rand-nth [1 \"abc\"])] (if (seqable? x) (subs x 0) (inc x)))
(let [x (rand-nth [1 [2]])] (if (counted? x) (first x) (inc x)))
(seqable? (transient []))
(sequential? (transient {}))
(counted? (transient #{}))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["nil?" "false" "true" "false" "true" "true" "true" "true" "false"
            "#{\"abc\" 2}" "2" "false" "false" "true"]
           (mapv #(at r %) (range 2 16))))))

(deftest map-entry-sequences-retain-counting-behavior
  (let [r (checked "(bounded-count 1 (seq (hash-map :a 1 :b 2)))
(bounded-count 1 (seq {:a 1 :b 2}))
(counted? (seq (apply hash-map [:a 1])))
(let [m (assoc {:a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8} :i 9)] (counted? (seq (dissoc m :i))))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["1" "2" "false" "false"] (mapv #(at r %) (range 2 6))))))

(deftest explicit-array-maps-can-start-above-the-promotion-threshold
  (let [r (checked "(counted? (seq (array-map :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9)))
(counted? (seq {:a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9}))
(counted? (seq (merge {:a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8} {:i 9})))
(counted? (seq (assoc (empty (hash-map :a 1)) :b 2)))
(counted? (rest (hash-map :a 1)))
(counted? (drop 1 (hash-map :a 1)))
(counted? (next (hash-map :a 1 :b 2)))
(sequential? (rest (hash-map :a 1 :b 2)))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["true" "false" "false" "false" "true" "false" "false" "true"]
           (mapv #(at r %) (range 2 10))))))

(deftest collection-interface-predicates-recognize-standard-implementations
  (let [r (checked "(list? (list 1))
(list? [])
(associative? {})
(associative? [1])
(indexed? [1])
(indexed? (list 1))
(sorted? (sorted-map))
(sorted? (sorted-set 1))
(s/valid? indexed? [1])
(first (filter associative? [1 {:a 2}]))
(first (filter list? [[1] (list 2)]))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["true" "false" "true" "true" "true" "false" "true" "true" "true"
            "(s/keys :req [:a])" "(s/coll-of int? :kind seq?)"]
           (mapv #(at r %) (range 2 13))))))

(deftest collection-operations-preserve-interface-evidence
  (let [r (checked "(let [x (rand-nth [[:a] (list 1)])] (if (indexed? x) (first x) (inc (first x))))
(let [x (rand-nth [(sorted-set 1) #{\"a\"}])] (if (sorted? x) (inc (first x)) (subs (first x) 0)))
(s/valid? (s/coll-of indexed?) [[1] [2]])
(s/valid? (s/coll-of indexed?) [[1] (list 2)])
(sorted? (merge nil (sorted-map :x 1)))
(sorted? (merge (sorted-map) {:x 1}))
(list? (rest [1]))
(chunked-seq? (seq [1 2]))
(chunked-seq? (map inc [1]))
(chunked-seq? (seq (map inc [1])))
(chunked-seq? (range 1N 3N))
(list? (range 0N))
(chunked-seq? (range 0N 1N 0N))
(apply indexed? [(vec (list 1))])
(sorted? (empty (sorted-set 1)))
(sorted? (disj (sorted-set 1) 1))
(sorted? (into (sorted-set) [1 2]))
(sorted? (set (sorted-set 2)))
(sorted? (empty (sorted-map :x 1)))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["#{:a 2}" "#{2 \"a\"}" "true" "false"]
           (mapv #(at r %) (range 2 6))))
    (is (= ["false" "true" "true" "true" "false" "true" "true" "true" "false" "true"]
           (mapv #(at r %) (range 6 16))))
    (is (= (repeat 5 "true") (map #(at r %) (range 16 21))))))

(deftest promoting-ranges-preserve-the-first-number-and-exact-length
  (let [r (checked "(range 9223372036854775806 9223372036854775810N)
(count (range 1N 3N))
(int? (first (range 0 3 1N)))
(int? (second (range 0 3 1N)))
(int? (nth (range 9223372036854775806 9223372036854775810N) 2))
(count (range 7N 1N -2N))
(first (range 3N 2N))
(count (range 1N 1N 0N))
(first (range 2N 4N 0N))
(first (range 4N 2N 0N))
(chunked-seq? (nthrest (range 1N 3N) 1))
(list? (nthrest (range 1N 3N) 2))
(indexed? (drop 1 (seq \"xy\")))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of integer? :kind seq?)" "2" "true" "false" "false" "3"
            "nil?" "0" "2N" "4N" "true" "true" "false"]
           (mapv #(at r %) (range 2 15))))
    (is (= [true false false] (mapv int? (range 0 3 1N))))
    (is (= [true true false false] (mapv int? (range 9223372036854775806 9223372036854775810N))))))

(deftest sorted-map-bases-and-lazy-tails-match-clojure
  (let [r (checked "(sorted? (merge-with + (sorted-map 1 2) {1 2}))
(sorted? (merge nil (sorted-map 1 2)))
(sorted? (empty (sorted-map-by compare 1 2)))
(list? (rest (map inc [])))
(list? (rest (map inc [1])))
(chunked-seq? (seq (map inc (list 1))))
(chunked-seq? (seq (map inc (range 1))))
(chunked-seq? (seq (take 1 (map inc [1 2]))))
(list? (drop 1 (list 1 2)))
(list? (nthrest (list 1 2) 1))
(chunked-seq? (drop 1 (map inc [1 2])))
(chunked-seq? (nthrest (map inc [1 2]) 1))
(chunked-seq? (range 1 3 0))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["true" "false" "true"] (mapv #(at r %) (range 2 5))))
    (is (= ["true" "false" "false" "true" "false"] (mapv #(at r %) (range 5 10))))
    (is (= ["false" "true" "false" "true" "false"] (mapv #(at r %) (range 10 15))))))

(deftest collection-interface-guards-preserve-live-diagnostics
  (let [r (checked "(let [x (rand-nth [1 [2]])] (if (indexed? x) (inc (first x)) (inc x)))
(first (filter sorted? [#{} (sorted-set 1)]))
(first (filter (partial s/valid? list?) [[1] (list 2)]))
(if (indexed? (list 1)) (inc :dead) 0)
(if (associative? {}) (inc :live) 0)
(let [sorted? (constantly false)] (sorted? (sorted-map)))
(apply chunked-seq? [(range 2)])
(s/conform sorted? {:x 1})")]
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["#{3 2}" "(s/coll-of 1 :kind set? :min-count 1 :max-count 1)"
            "(s/coll-of int? :kind seq?)" "0" "number?" "false" "true" ":clojure.spec.alpha/invalid"]
           (mapv #(at r %) (range 2 10)))))
  (let [r (checked "(with-redefs [sorted? (constantly false)] (sorted? (sorted-set 1)))
(with-redefs [indexed? (constantly true)] (indexed? (list 1)))")]
    (is (= ["t/unknown" "t/unknown"] (mapv #(at r %) [2 3])))))

(deftest core-lazy-producers-retain-sequential-proof
  (let [result (checked "(defn accept {:t/sig '[(s/coll-of int? :kind sequential?) :-> any?]} [xs] xs)
(accept (for [x [1]] x))
(accept (concat [1] [2]))
(accept (mapcat vector [1]))
(accept (map-indexed (fn [i _] i) [1]))
(accept (keep identity [1 nil]))
(accept (keep-indexed (fn [i _] i) [1]))
(accept (interpose 0 [1 2]))
(accept (iterate inc 1))
(accept (lazy-seq [1]))
(accept (lazy-seq []))
(accept (take 0 [1]))
(accept (take-while int? [1]))
(accept (drop-while nil? [nil 1]))
(accept (first (split-with int? [1 2])))
(defn accept-groups {:t/sig '[(s/coll-of (s/coll-of int? :kind sequential?) :kind sequential?) :-> any?]} [xs] xs)
(accept-groups (partition-all 2 [1 2 3]))
(defn arbitrary {:t/sig '[(s/coll-of int? :kind seq?) :-> any?]} [xs] (accept xs))
(accept (first (partitionv-all 2 [1 2 3])))
(defn lazy-groups {:t/sig '[clojure.lang.LazySeq :-> any?]} [xs] xs)
(lazy-groups (partitionv-all 2 [1 2 3]))
(lazy-groups (partitionv 2 [1 2 3]))
(lazy-groups (interleave [1 2] (repeat 0)))")]
    (is (= [[19 "TSP210-01" #{:sequence-kind}]]
           (mapv (juxt (comp :row :pos) :code :reasons) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest successful-some-guards-a-reduction-without-an-initial-value
  (let [result (checked "(defn direct [& values]
  (when (some identity values) (reduce (fn [a _] a) values)))
(defn captured [& values]
  (let [found (some identity values)]
    (when found (reduce (fn [a _] a) values))))
(defn present [& values]
  (when-some [found (some identity values)] (reduce (fn [a _] a) values)))
(defn no-match [& values]
  (when-not (some identity values) (reduce (fn [a _] a) values)))
(defn shadowed [some & values]
  (when (some identity values) (reduce (fn [a _] a) values)))")
        rebound (checked "(defn rebound [& values]
  (with-redefs [clojure.core/some (constantly true)]
    (when (clojure.core/some identity values) (reduce (fn [a _] a) values))))")]
    (is (= [[10 "TSP2554"] [12 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code)
                 (filter #(= "TSP2554" (:code %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))
    (is (some #{"TSP2554"} (codes rebound)) (pr-str (:diagnostics rebound)))))

(deftest concat-retains-small-keyword-domains-across-optional-sources
  (let [result (checked "(defn accept {:t/sig '[(s/coll-of #{:distinct :sum :avg} :kind sequential?) :-> any?]} [xs] xs)
(defn valid {:t/sig '[boolean? :-> any?]} [flag]
  (accept (concat [:distinct] (when flag [:sum :avg]))))
(accept (concat [:distinct] [:bad]))")]
    (is (= [[5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest sequential-collection-contracts-check-kind-size-and-items
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::words (s/coll-of string? :kind sequential? :min-count 1))
(s/fdef lengths :args (s/cat :words ::words) :ret (s/coll-of int? :kind vector?))
(defn lengths [words] (mapv count words))
(s/fdef wrong :args (s/cat :words ::words) :ret number?)
(defn wrong [words] (inc (first words)))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/lengths [\"hello\" \"world\"])
(a/lengths (list \"hello\"))
(a/lengths #{\"hello\"})
(a/lengths [9])
(a/lengths [])")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP330-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [spec (s/coll-of string? :kind sequential? :min-count 1)]
    (is (= [true true false false false]
           (mapv #(s/valid? spec %) [["hello"] (list "hello") #{"hello"} [9] []])))))

(deftest repeat-preserves-elements-and-uses-the-jvm-long-count
  (let [r (checked "(first (repeat \"word\"))
(repeat 1.9 \"word\")
(repeat 0.5 \"word\")
(first (repeat -1 :unused))
(inc (first (repeat 1 \"wrong\")))
(repeat :bad :value)
(repeat 9223372036854775808N :value)
(repeat)")]
    (is (= ["\"word\"" "(s/coll-of string? :kind seq? :min-count 1 :max-count 1)"
            "(s/coll-of t/never :kind seq? :max-count 0)" "nil?"]
           (mapv #(at r %) (range 2 6))))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [:value] (vec (repeat 1.9 :value))))
  (is (empty? (repeat 0.5 :value)))
  (is (thrown? IllegalArgumentException (repeat 9223372036854775808N :value))))

(deftest repeat-preserves-bounded-counts-and-normalizes-negative-counts
  (let [r (checked "(defn bounded {:t/sig '[(s/int-in -3 4) :-> (s/coll-of string? :kind seq? :max-count 3)]} [n]
  (repeat n \"word\"))
(defn positive {:t/sig '[(s/int-in 2 5) :-> string?]} [n]
  (first (repeat n \"word\")))
(defn negative {:t/sig '[(s/int-in -6 0) :-> (s/coll-of string? :kind seq? :max-count 0)]} [n]
  (repeat n \"word\"))
(defn wide {:t/sig '[(s/int-in 2147483648 2147483651) :-> any?]} [n]
  (repeat n \"word\"))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of string? :kind seq? :max-count 3)" "\"word\""
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of string? :kind seq? :min-count 2147483648 :max-count 2147483650)"]
           (mapv #(main/type-at r "length.clj" % 3) [3 5 7 9])))))

(deftest repeat-retains-the-exact-value-and-known-positions
  (let [r (checked "(defn finite {:t/sig '[:-> #{:value}]} []
  (nth (repeat 40 :value) 39 :missing))
(defn infinite {:t/sig '[:-> (s/tuple #{false} #{false} #{false})]} []
  (into [] (take 3 (repeat false))))
(defn bounded {:t/sig '[(s/int-in 2 6) :-> (s/tuple #{\"word\"} #{\"word\"})]} [n]
  (into [] (take 2 (repeat n \"word\"))))
(defn optional {:t/sig '[(s/int-in -1 2) :-> (s/nilable #{:value})]} [n]
  (first (repeat n :value)))
(defn unknown-count {:t/sig '[number? :-> #{:value :missing}]} [n]
  (nth (repeat n :value) 0 :missing))
(defn repeated-nil {:t/sig '[:-> nil?]} []
  (nth (repeat 40 nil) 39 :missing))
(defn absent {:t/sig '[:-> #{:missing}]} []
  (nth (repeat 40 :value) 40 :missing))
(defn may-be-empty {:t/sig '[(s/int-in -1 2) :-> #{:value}]} [n]
  (nth (repeat n :value) 0 :missing))")
        cells (checked "(let [direct (atom (repeat 2 \"initial\"))
      trimmed (atom (rest (repeat 2 \"initial\")))]
  (reset! direct (list \"next\"))
  (reset! trimmed (repeat 2 \"next\")))")]
    (is (= [[17 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (empty? (:diagnostics cells)) (pr-str (:diagnostics cells)))))

(deftest repeatedly-checks-the-zero-arity-callback-when-it-can-run
  (let [r (checked "(first (repeatedly (fn [] \"word\")))
(repeatedly 1.9 (fn [] \"word\"))
(first (repeatedly 0 42))
(first (repeatedly 0.5 (fn [] \"word\")))
(repeatedly 2 inc)
(repeatedly 2 42)
(repeatedly :bad (fn [] :value))
(repeatedly)
(repeatedly 1 :key)")]
    (is (= ["string?" "(s/coll-of string? :kind seq? :min-count 2 :max-count 2)" "nil?" "string?"]
           (mapv #(at r %) (range 2 6))))
    (is (= [[6 "TSP2554"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [:value :value] (vec (repeatedly 1.9 (constantly :value)))))
  (is (empty? (repeatedly 0 42)))
  (is (thrown? clojure.lang.ArityException (first (repeatedly 2 inc)))))

(deftest repeatedly-preserves-bounded-counts-and-skips-unused-callback-invocation
  (let [r (checked "(defn mixed {:t/sig '[(s/int-in -3 4) :-> (s/coll-of string? :kind seq? :max-count 3)]} [n]
  (repeatedly n (fn [] \"word\")))
(defn positive {:t/sig '[(s/int-in 2 5) :-> string?]} [n]
  (first (repeatedly n (fn [] \"word\"))))
(defn empty-sequence {:t/sig '[(s/int-in -4 1) :-> nil?]} [n]
  (first (repeatedly n :unused)))
(defn eager-callback {:t/sig '[(s/int-in -4 1) :-> any?]} [n]
  (repeatedly n (throw (Exception.))))
(defn wide {:t/sig '[(s/int-in 2147483648 2147483651) :-> any?]} [n]
  (repeatedly n (fn [] \"word\")))
(defn invalid-callback {:t/sig '[(s/int-in 2 5) :-> any?]} [n]
  (repeatedly n inc))")]
    (is (= ["(s/coll-of string? :kind seq? :max-count 3)" "string?" "nil?" "t/never"
            "(s/coll-of string? :kind seq? :min-count 2147483648 :max-count 2147483650)"]
           (mapv #(main/type-at r "length.clj" % 3) [3 5 7 9 11])))
    (is (= [[13 "TSP2554"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= [0 0 2 4] (mapv #(count (repeatedly % (constantly :value))) [-3 0 2 4])))
  (is (empty? (repeatedly Long/MIN_VALUE (fn [] (throw (AssertionError.))))))
  (is (thrown? IllegalStateException (repeatedly 0 (throw (IllegalStateException.))))))

(deftest iterate-checks-the-callback-for-repeated-application
  (let [r (checked "(first (iterate inc 0))
(first (iterate str/upper-case \"word\"))
(iterate (fn [x] (if (string? x) x (str x))) 0)
(iterate inc \"wrong\")
(iterate (fn [] 1) 0)
(iterate 42 :value)
(iterate inc)
(iterate parse-long \"1\")")]
    (is (= ["0" "\"word\"" "(s/coll-of (t/or int? string?) :kind seq? :min-count 16)"]
           (mapv #(at r %) (range 2 5))))
    (is (= [[5 "TSP2345"] [6 "TSP2554"] [7 "TSP2345"] [8 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [0 "0" "0"] (vec (take 3 (iterate #(if (string? %) % (str %)) 0)))))
  (is (thrown? ClassCastException (second (iterate inc "wrong")))))

(deftest iteration-checks-continuation-tokens-and-produced-values
  (let [result (checked "(s/def ::value string?)
(s/def ::next (s/nilable boolean?))
(defn page {:t/sig '[(s/nilable boolean?) :-> (s/keys :req-un [::value ::next])]} [k]
  (if (nil? k) {:value \"first\" :next false} {:value \"second\" :next nil}))
(mapv str/upper-case (iteration page :vf :value :kf :next))
(mapv inc (iteration page :vf :value :kf :next))
(mapv str/upper-case (iteration page {:vf :value :kf :next}))
(count (mapv inc (iteration (constantly nil))))
(iteration)
(mapv str/upper-case (iteration (constantly nil) :somef (constantly true)
                                :vf (constantly \"value\") :kf (constantly nil)))
(mapv inc (iteration identity :initk \"bad\" :kf (constantly nil)))")]
    (is (= [[7 "TSP2345"] [10 "TSP2554"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result))) (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of string? :kind vector?)" "(s/coll-of string? :kind vector?)" "0"
            "(s/coll-of string? :kind vector?)"]
           (mapv #(at result %) [6 8 9 11]))))
  (let [calls (atom [])
        page (fn [token] (swap! calls conj token)
               (if (nil? token) {:value "first" :next false} {:value "second" :next nil}))
        values (iteration page :vf :value {:kf :next})]
    (is (empty? @calls))
    (is (= ["first" "second"] (reduce conj [] values)))
    (is (= [nil false] @calls))
    (is (empty? (iteration (constantly nil) :vf (fn [_] (throw (AssertionError.))))))))

(deftest iterate-seed-supports-positional-access-and-nonempty-take-while
  (let [r (checked "(let [values (iterate (constantly 1) :start)] (nth values 0))
(first (if (rand-nth [true false]) (iterate identity :left) (iterate identity :right)))
(count (take-while some? (iterate (constantly :after) nil)))
(first (rest (iterate (constantly 1) :start)))
(s/fdef forms :args (s/cat :error Throwable) :ret (s/coll-of Throwable :min-count 1))
(defn forms [error] (reverse (take-while some? (iterate ex-cause error))))
(s/fdef cause :args (s/cat :error Throwable) :ret Throwable)
(defn cause [error] (first (take-while some? (iterate ex-cause error))))
(let [cell (atom (iterate identity 1))] (reset! cell (iterate identity 2)) (first @cell))")]
    (is (= [":start" "#{:left :right}" "0" "(t/or keyword? int?)" "int?"]
           (mapv #(at r %) [2 3 4 5 10])))
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r))))
  (is (= ["seed" 1] (vec (take 2 (iterate (constantly 1) "seed")))))
  (is (empty? (take-while some? (iterate (constantly :after) nil)))))

(deftest class-guarded-sequence-returns-flow-through-source-calls
  (let [api (parse/parse-string "chain.clj" "(ns chain)
(defn chain [error]
  (when (instance? Throwable error)
    (take-while some? (iterate ex-cause error))))
(defn reversed [error] (reverse (chain error)))
(defn forwarded [error] (reversed error))")
        client (parse/parse-string "client.clj" "(ns client (:require [chain :as chain] [clojure.spec.alpha :as s]))
(s/fdef nonempty :args (s/cat :xs (s/coll-of Throwable :min-count 1)) :ret Throwable)
(defn nonempty [xs] (first xs))
(s/fdef response :args (s/cat :error Throwable) :ret Throwable)
(defn response [error] (nonempty (chain/forwarded error)))
(s/fdef via-comp :args (s/cat :error Throwable) :ret Throwable)
(defn via-comp [error] ((comp first chain/forwarded) error))
(s/fdef via-partial :args (s/cat :error Throwable) :ret Throwable)
(defn via-partial [error] (let [f (partial chain/forwarded error)] (first (f))))
(count (chain/forwarded :not-an-error))
(s/fdef changed :args (s/cat :error Throwable) :ret Throwable)
(defn changed [error]
  (with-redefs [chain/chain (constantly nil)]
    (first (chain/forwarded error))))")
        mutation (parse/parse-string "override.clj" "(ns override (:require [chain :as chain]))
(alter-var-root #'chain/chain (constantly (constantly nil)))")
        r (check/check-files [client api] {:strict-nil true})
        mutated (check/check-files [client api mutation] {:strict-nil true})]
    (is (= "0" (main/type-at r "client.clj" 10 1)))
    (is (= [[13 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "int?" (main/type-at mutated "client.clj" 10 1)))))

(deftest reductions-checks-the-selected-reducer-arities-and-early-stops
  (let [r (checked "(reductions + 0 [1 2])
(reductions + [])
(first (reductions inc [1]))
(first (reductions 42 (reduced \"done\") :unused))
(count (reductions (fn [_ x] (reduced x)) 0 [1 2 3]))
(reductions inc [])
(reductions inc 0 [1])
(reductions 42 0 [1])
(reductions + 0 42)
(reductions +)")]
    (is (= ["(s/coll-of int? :kind seq? :min-count 3 :max-count 3)"
            "(s/coll-of int? :kind seq? :min-count 1 :max-count 1)"
            "int?" "string?" "2"]
           (mapv #(at r %) (range 2 7))))
    (is (= [[7 "TSP2554"] [8 "TSP2554"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [0 1 3] (vec (reductions + 0 [1 2]))))
  (is (= ["done"] (vec (reductions 42 (reduced "done") :unused))))
  (is (= [0 1] (vec (reductions (fn [_ x] (reduced x)) 0 [1 2 3]))))
  (is (thrown? clojure.lang.ArityException (first (reductions inc [])))))

(deftest reductions-preserves-the-order-of-intermediate-accumulators
  (let [result (checked "(first (reductions (fn [acc x] (if (string? x) (inc acc) (count acc))) \"abc\" [0 \"finish\"]))
(nth (reductions (fn [acc x] (if (string? x) (inc acc) (count acc))) \"abc\" [0 \"finish\"]) 1)
(nth (reductions (fn [acc x] (if (string? x) (inc acc) (count acc))) [\"abc\" 0 \"finish\"]) 2)
(count (reductions (fn [_ x] (if (string? x) (reduced :done) (inc x))) 0 [\"finish\" :invalid]))
(last (reductions (fn [_ x] (if (string? x) (reduced :done) (inc x))) 0 [\"finish\" :invalid]))
(first (reductions (fn [_ _] (throw (Exception.))) :seed [1 2]))
(defn optional-stop {:t/sig '[boolean? :-> (t/or int? keyword?)]} [stop?]
  (nth (reductions (fn [acc x] (if (and stop? (= x 1)) (reduced :done) (+ acc x))) 0 [1 2]) 2 :missing))
(reductions (fn [acc x] (if (string? x) (inc acc) \"bad\")) 0 [1 \"finish\"])
(first (reductions (fn [acc x] (+ acc x)) [(reduced :done) :bad]))")]
    (is (= [[10 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["\"abc\"" "3" "4" "2" ":done" "keyword?"]
           (mapv #(at result %) (range 2 8))))
    (is (= "#{3 :missing}" (main/type-at result "length.clj" 9 3)))
    (is (= ":done" (at result 11))))
  (doseq [operator '[clojure.core/reductions clojure.core/cons clojure.core/rest]]
    (let [result (checked (str "(with-redefs [" operator " (fn [& _] :replacement)]\n"
                               "  (reductions (fn [acc x] acc) :seed [1 2]))"))]
      (is (= "t/unknown" (at result 2)) (str operator))))
  (is (= ["abc" 3 4]
         (vec (reductions (fn [acc x] (if (string? x) (inc acc) (count acc))) ["abc" 0 "finish"]))))
  (is (= [0 :done]
         (vec (reductions (fn [_ x] (if (string? x) (reduced :done) (inc x))) 0 ["finish" :invalid]))))
  (is (= :seed (first (reductions (fn [_ _] (throw (Exception.))) :seed [1 2])))))

(deftest count-returns-known-jvm-lengths-at-contract-boundaries
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::two #{2})
(s/fdef require-two :args (s/cat :amount ::two) :ret int?)
(defn require-two [amount] amount)
(s/fdef pair-size :args (s/cat :pair (s/tuple string? int?)) :ret ::two)
(defn pair-size [pair] (count pair))
(s/fdef table-size :args (s/cat :table (s/map-of keyword? string? :count 2)) :ret ::two)
(defn table-size [table] (count table))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/require-two (count [1 2]))
(a/require-two (count {:x 1 :y 2}))
(a/require-two (count (int-array 2)))
(a/require-two (count \"🐈\"))
(a/require-two (a/pair-size [\"name\" 4]))
(a/require-two (a/table-size {:x \"1\" :y \"2\"}))
(a/require-two (count nil))
(a/require-two (count [1]))
(defn possible-one [flag] (a/require-two (count (if flag [1] [1 2]))))
(defn always-two [flag] (a/require-two (count (if flag [1 2] {:x 1 :y 2}))))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 4 "TSP210-01"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "0 is not assignable to :api/two (2)" (:message (second issues)))))
  (is (s/valid? #{2} (bigint 2)))
  (is (not (int? (bigint 2))))
  (is (= 2 (count "🐈")))
  (is (= Integer (class (count [1 2])))))

(deftest count-carries-bounded-lengths-into-integer-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::text (s/and string? #(<= 2 (count %) 4)))
(s/def ::values (s/coll-of int? :kind vector? :min-count 2 :max-count 4))
(s/fdef width :args (s/cat :x ::text) :ret (s/int-in 2 5))
(defn width [x] (count x))
(s/fdef value-count :args (s/cat :x (s/nilable ::values)) :ret (t/or #{0} (s/int-in 2 5)))
(defn value-count [x] (count x))
(s/fdef map-size :args (s/cat :x (s/map-of keyword? int? :max-count 4)))
(defn map-size [x] (count x))
(s/fdef wrong-width :args (s/cat :x ::text) :ret (s/int-in 5 7))
(defn wrong-width [x] (count x))
(s/fdef unknown-width :args (s/cat :x string?) :ret (s/int-in 2 5))
(defn unknown-width [x] (count x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :n (s/int-in 0 5)) :ret int?)
(defn size [n] n)
(size (a/map-size {:a 1}))
(a/width \"😀\")
(a/width \"a\")
(a/value-count nil)
(a/value-count [1])")
        issues (:diagnostics (check/check-files [client api] {:strict-nil true}))]
    (is (= [["api.clj" 11 "TSP2322"] ["api.clj" 13 "TSP210-01"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:integer-range} (:reasons (second issues)))))
  (is (= [2 3 4] (mapv count ["😀" "abc" "😀😀"]))))

(deftest count-checks-direct-and-higher-order-jvm-inputs
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef count-sequence :args (s/cat :values (s/nilable (s/coll-of int? :kind vector?))) :ret int?)
(defn count-sequence [values] (count values))
(s/fdef count-java :args (s/cat :values java.util.Collection) :ret int?)
(defn count-java [values] (count values))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/count-sequence [1 2]))
(inc (a/count-sequence nil))
(inc (a/count-java (java.util.ArrayList.)))
(count (StringBuilder. \"text\"))
(count (int-array [1 2]))
(count (into-array String [\"one\"]))
(count (java.util.HashMap.))
(count (java.util.AbstractMap$SimpleEntry. :k \"v\"))
(count (map inc [1 2]))
(count 42)
(count :label)
(count (java.util.Date.))
(count (.iterator (java.util.ArrayList.)))
(mapv count [42 43])
(a/count-sequence [\"wrong\"])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv (fn [row] ["client.clj" row "TSP2345"]) (range 11 17))
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "count takes t/count-input, but gets int?" (:message (nth issues 4)))))
  (is (zero? (count nil)))
  (is (= 2 (count (int-array [1 2]))))
  (is (= 2 (count (java.util.AbstractMap$SimpleEntry. :k "v"))))
  (is (= 3 (count (reify clojure.lang.Counted (count [_] 3)))))
  (is (thrown? UnsupportedOperationException (count 42)))
  (is (thrown? UnsupportedOperationException (count (.iterator (java.util.ArrayList.))))))

(deftest bounded-count-uses-counted-collections-and-clips-other-sources
  (let [r (checked "(bounded-count :unused [:a :b])
(bounded-count 0 {:a 1})
(bounded-count :unused nil)
(bounded-count 1 \"ab\")
(bounded-count 1.5 (int-array [1 2 3]))
(bounded-count 0 (list 1 2))
(nth [:only] (bounded-count 0 [:a]))
(bounded-count :bad \"ab\")
(bounded-count 0 true)
(bounded-count 1)")]
    (is (= ["2" "1" "0" "1" "2" "2"] (mapv #(at r %) (range 2 8))))
    (is (= [[8 "TSP330-02"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= 2 (bounded-count :unused [:a :b])))
  (is (= 2 (bounded-count 1.5 (int-array [1 2 3]))))
  (is (thrown? ClassCastException (bounded-count :bad "ab"))))

(deftest not-empty-preserves-the-original-collection-and-refines-the-input
  (let [r (checked "(not-empty [])
(first (not-empty [\"word\" 2]))
(not-empty \"text\")
(not-empty (int-array 0))
(s/fdef safe :args (s/cat :xs (s/coll-of int? :kind vector?)) :ret (s/nilable int?))
(defn safe [xs] (when (not-empty xs) (first xs)))
(inc (first (not-empty [\"wrong\"])))
(not-empty true)
(not-empty)")]
    (is (= ["nil?" "\"word\"" "\"text\"" "nil?"]
           (mapv #(at r %) (range 2 6))))
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (let [values (int-array [1])]
    (is (identical? values (not-empty values))))
  (is (nil? (not-empty [])))
  (is (thrown? IllegalArgumentException (not-empty true))))

(deftest frequencies-types-known-counts-and-generic-map-keys
  (let [r (checked "(get (frequencies [:a :a :b]) :a)
(get (frequencies (list \"a\" \"a\")) \"a\")
(get (frequencies [:a :a :b]) :missing :none)
(get (frequencies nil) :missing 0)
(s/fdef tally :args (s/cat :xs (s/coll-of string?)) :ret (s/map-of string? int?))
(defn tally [xs] (frequencies xs))
(subs (get (frequencies [:a]) :a) 0)
(frequencies 42)
(frequencies [:a] :extra)")]
    (is (= ["2" "2" ":none" "0"] (mapv #(at r %) (range 2 6))))
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= {:a 2 :b 1} (frequencies [:a :a :b])))
  (is (thrown? ClassCastException (subs (:a (frequencies [:a])) 0))))

(deftest frequencies-uses-source-bounds-and-finite-key-domains
  (let [r (checked "(s/def ::sources (s/coll-of #{:a :b} :kind vector? :min-count 3 :max-count 6))
(defn number-of-keys {:t/sig '[::sources :-> (s/int-in 1 3)]} [items]
  (count (frequencies items)))
(defn counters {:t/sig '[(s/coll-of keyword? :kind vector? :max-count 5) :-> (s/map-of keyword? (s/int-in 1 6))]} [items]
  (frequencies items))
(defn exact-counter {:t/sig '[(s/coll-of #{:only} :kind vector? :count 4) :-> #{4}]} [items]
  (:only (frequencies items)))
(defn optional-counter {:t/sig '[(s/coll-of #{:only} :kind vector? :max-count 4) :-> (s/nilable (s/int-in 1 5))]} [items]
  (:only (frequencies items)))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r))))
  (is (= {:only 4} (frequencies [:only :only :only :only])))
  (is (nil? (:only (frequencies [])))))

(deftest frequencies-preserves-types-through-function-values
  (let [r (checked "(let [tally frequencies] (:a (tally [:a :a :b])))
(:b ((partial frequencies [:a :b :b])))
((comp :a frequencies) [:a :a :a])
(:a ((comp frequencies first) [[:a :a :b]]))
(:a (apply frequencies [[:a :a :a :b]]))
(let [tally frequencies] (get (apply tally [nil]) :absent :missing))
(let [tally frequencies] (tally 42))
(let [tally frequencies] (tally))
(apply frequencies [[] []])")
        rebound (checked "(let [tally frequencies] (tally [:a :a]))
(with-redefs [frequencies (fn [] :replacement)]
  (let [tally frequencies] (tally)))")]
    (is (= ["2" "2" "3" "2" "3" ":missing"] (mapv #(at r %) (range 2 8))))
    (is (= [[8 "TSP2345"] [9 "TSP2554"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "t/unknown" (at rebound 2)))
    (is (empty? (:diagnostics rebound)) (pr-str (:diagnostics rebound)))))

(deftest zipmap-pairs-positions-and-uses-the-last-value-for-duplicates
  (let [api (parse/parse-string "values.clj" "(ns values (:require [clojure.spec.alpha :as s]))
(s/fdef read-values :args (s/cat) :ret (s/tuple string? int?))
(defn read-values [] [\"word\" 2])")
        client (parse/parse-string "client.clj" "(ns client (:require [values :as api] [clojure.string :as str]))
(str/upper-case (:word (zipmap [:word :n] (api/read-values))))
(inc (:n (zipmap [:word :n] (api/read-values))))
(inc (:word (zipmap [:word :n] (api/read-values))))
(:word (zipmap [:word :word] [\"first\" 2]))
(:missing (zipmap [:word :missing] [\"first\"]) :fallback)
(:missing (zipmap nil [1]) :fallback)
(zipmap :bad [1])
(zipmap [:key])")
        r (check/check-files [api client] {})]
    (is (= [[4 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["2" ":fallback" ":fallback"] (mapv #(main/type-at r "client.clj" % 1) [5 6 7]))))
  (is (= {:word 2} (zipmap [:word :word] ["first" 2])))
  (is (thrown? IllegalArgumentException (zipmap :bad [1]))))

(deftest zipmap-with-a-bounded-value-prefix-retains-possible-keys
  (let [r (checked "(s/def ::values (s/coll-of string? :kind vector? :min-count 2 :max-count 3))
(defn required {:t/sig '[::values :-> string?]} [xs]
  (:a (zipmap [:a :b :a :c] xs)))
(defn outside {:t/sig '[::values :-> nil?]} [xs]
  (:c (zipmap [:a :b :a :c] xs)))
(defn unique-count {:t/sig '[::values :-> #{2}]} [xs]
  (count (zipmap [:a :b :a :c] xs)))
(defn maybe-present {:t/sig '[(s/coll-of int? :kind vector? :min-count 1 :max-count 2) :-> (s/nilable int?)]} [xs]
  (:b (zipmap [:a :b :c] xs)))
(defn wrongly-certain {:t/sig '[(s/coll-of int? :kind vector? :min-count 1 :max-count 2) :-> int?]} [xs]
  (:b (zipmap [:a :b :c] xs)))")]
    (is (= [[12 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= [{:a "x" :b "y"} {:a "z" :b "y"}]
         (mapv #(zipmap [:a :b :a :c] %) [["x" "y"] ["x" "y" "z"]]))))

(deftest random-sample-preserves-bounds-for-deterministic-probabilities
  (let [r (checked "(second (random-sample 1 [0 \"word\"]))
(first (random-sample 0 [0 \"word\"]))
(first (random-sample :unused []))
(random-sample 0.5 [1 2])
(into [] (random-sample -1) [1 2])
(into [] (random-sample 2) [1 2])
(inc (first (random-sample 1 [\"word\"])))
(random-sample :bad [1])
(into [] (random-sample :bad) [1])
(random-sample 1 42)
(random-sample)")]
    (is (= ["\"word\"" "nil?" "nil?" "(s/coll-of int? :kind seq? :max-count 2)"
            "(s/coll-of t/never :kind vector?)" "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"]
           (mapv #(at r %) (range 2 8))))
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [1 2] (vec (random-sample 2 [1 2]))))
  (is (empty? (into [] (random-sample -1) [1 2])))
  (is (thrown? ClassCastException (first (random-sample :bad [1])))))

(deftest parity-predicates-check-integers-and-preserve-literal-results
  (let [r (checked "(odd? 18446744073709551617N)
(even? -2)
(even? 1.0)
(odd? 2.5)
(into [] (partition-by odd?) [2.0])")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "true"] (mapv #(at r %) [2 3]))))
  (let [r (checked "(with-redefs [clojure.core/even? (constantly true)]
  (odd? 1))")]
    (is (= "boolean?" (main/type-at r "length.clj" 3 3))))
  (is (odd? 18446744073709551617N)))

(deftest distinct-predicate-checks-arity-and-known-repeats
  (let [r (checked "(distinct? nil)
(distinct? :x :y \"word\")
(distinct? :x :y :x)
(distinct? 1 1.0)
(let [x (fn [y] (distinct? :x y :x))] (x 1))
(if (distinct? :x :x) (inc \"unreachable\") :ok)
(if (distinct? :x :y) (inc \"bad\") :ok)
(distinct?)")]
    (is (= ["true" "true" "false" "true" "false" ":ok"] (mapv #(at r %) (range 2 8))))
    (is (= [[8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (distinct? 1 1.0))
  (is (not (distinct? :x :y :x))))

(deftest flatten-infers-leaves-and-length-from-known-sequential-values
  (let [r (checked "(flatten [1 [2 (list 3)] []])
(flatten nil)
(flatten \"abc\")
(flatten {:a [1]})
(flatten #{1})
(flatten [nil \"abc\" {:a 1} #{2}])
(mapv inc (flatten [1 [2]]))
(mapv inc (flatten [1 [\"wrong\"]]))
(flatten)")]
    (is (= [[9 "TSP2345"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind seq? :min-count 3 :max-count 3)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"]
           (mapv #(at r %) (range 2 7))))
    (is (re-find #"string\?.*:min-count 4 :max-count 4" (at r 7))))
  (is (= [nil "abc" {:a 1} #{2}] (vec (flatten [nil "abc" {:a 1} #{2}]))))
  (is (empty? (flatten "abc")))
  (is (thrown? ClassCastException (mapv inc (flatten [1 ["wrong"]])))))

(deftest flatten-preserves-depth-first-positions
  (let [r (checked "(first (flatten [[:head] [] [nil [\"end\"]]]))
(second (flatten [[:head] (list nil [\"end\"])]))
(nth (flatten [[:head] [] [nil [\"end\"]]]) 2)
(nth (flatten [[:head] [] [nil [\"end\"]]]) 3 :missing)
(get (first (flatten [[{:value :kept}] [:tail]])) :value)
(defn middle {:t/sig '[boolean? :-> #{:head \"end\"}]} [flag]
  (second (flatten [(if flag [7] [[:head :head]]) \"end\"])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= [":head" "nil?" "\"end\"" ":missing" ":kept"] (mapv #(at r %) (range 2 7))))))

(deftest flatten-accepts-sequential-specs-and-proves-sequential-results
  (let [r (checked "(defn flatten-rows
  {:t/sig '[(s/coll-of (s/coll-of int? :kind sequential? :min-count 2 :max-count 3)
                      :kind sequential? :min-count 2 :max-count 2)
            :-> (s/coll-of int? :kind sequential? :min-count 4 :max-count 6)]}
  [rows] (flatten rows))
(defn nested
  {:t/sig '[(s/coll-of int? :kind sequential? :min-count 2 :max-count 3)
            :-> (s/coll-of int? :kind sequential? :min-count 3 :max-count 4)]}
  [row] (flatten [row 7]))
(defn empty-result {:t/sig '[:-> sequential?]} []
  (flatten :atom))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest flatten-uses-vector-specs-from-another-namespace
  (let [api (parse/parse-string
             "rows.clj"
             "(ns rows (:require [clojure.spec.alpha :as s]))
(s/def ::row (s/coll-of int? :kind vector? :min-count 2 :max-count 3))
(s/fdef read-rows :args (s/cat) :ret (s/coll-of ::row :kind vector? :min-count 2 :max-count 2))
(defn read-rows [] [[1 2] [3 4]])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [rows :as r] [clojure.spec.alpha :as s]))
(s/fdef leaves :args (s/cat) :ret (s/coll-of int? :kind seq? :min-count 4 :max-count 6))
(defn leaves [] (flatten (r/read-rows)))
(s/fdef wrong :args (s/cat) :ret (s/coll-of string? :kind seq?))
(defn wrong [] (flatten (r/read-rows)))")
        r (check/check-files [api client] {:strict true})]
    (is (= [["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "(s/coll-of int? :kind seq? :min-count 4 :max-count 6)"
           (main/type-at r "client.clj" 3 17)))))

(def ^:private vector-guard-api
  (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::nums (s/coll-of int? :kind vector? :max-count 5))
(s/def ::nullable (s/coll-of (s/nilable int?) :kind vector? :max-count 5))
(s/def ::long (s/coll-of int? :kind vector? :min-count 3 :max-count 5))
(s/def ::long-nullable (s/coll-of (s/nilable int?) :kind vector? :min-count 3 :max-count 5))
(s/def ::short (s/coll-of int? :kind vector? :max-count 2))
(s/def ::short-nullable (s/coll-of (s/nilable int?) :kind vector? :max-count 2))
(s/fdef long-enough :args (s/cat :v ::long) :ret int?)
(defn long-enough [v] (count v))
(s/fdef nullable-long-enough :args (s/cat :v ::long-nullable) :ret int?)
(defn nullable-long-enough [v] (count v))
(s/fdef short-enough :args (s/cat :v ::short) :ret int?)
(defn short-enough [v] (count v))
(s/fdef nullable-short-enough :args (s/cat :v ::short-nullable) :ret int?)
(defn nullable-short-enough [v] (count v))
(s/def ::seqs (s/nilable (s/coll-of int? :kind seq? :max-count 5)))
(s/fdef enough-two :args (s/cat :v (s/coll-of int? :kind vector? :min-count 2 :max-count 5)) :ret int?)
(defn enough-two [v] (count v))
(s/fdef short-seq :args (s/cat :v (s/coll-of int? :kind seq? :max-count 1)) :ret int?)
(defn short-seq [v] (count v))
(s/fdef integer :args (s/cat :n int?) :ret int?)
(defn integer [n] n)"))

(defn- vector-guard-diagnostics [source]
  (let [client (parse/parse-string "client.clj"
                                 (str "(ns client (:require [clojure.spec.alpha :as s] [api :as api]))\n" source))]
    (:diagnostics (check/check-files [vector-guard-api client] {}))))

(deftest get-in-guards-refine-vector-length-across-namespaces
  (let [issues (vector-guard-diagnostics
                 "(s/fdef present :args (s/cat :v ::api/nums) :ret int?)
(defn present [v]
  (if (some? (get-in v [2])) (+ (api/long-enough v) (api/integer (get-in v [2]))) 0))
(s/fdef absent :args (s/cat :v ::api/nums) :ret int?)
(defn absent [v] (if (nil? (get-in v [2])) (api/short-enough v) 0))
(s/fdef nullable-value :args (s/cat :v ::api/nullable) :ret int?)
(defn nullable-value [v] (if (some? (get-in v [2])) (api/nullable-long-enough v) 0))
(s/fdef unsafe-short :args (s/cat :v ::api/nullable) :ret int?)
(defn unsafe-short [v] (if (nil? (get-in v [2])) (api/nullable-short-enough v) 0))")]
    (is (= [["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest get-guards-refine-vector-positions-across-namespaces
  (let [issues (vector-guard-diagnostics
                 "(s/fdef from-get :args (s/cat :v ::api/nums :i #{2}) :ret int?)
(defn from-get [v i]
  (if (some? (get v i nil)) (+ (api/long-enough v) (api/integer (get v 2))) 0))
(s/fdef tuple-lookup :args (s/cat :v (s/tuple (s/nilable int?))) :ret int?)
(defn tuple-lookup [v]
  (if (some? (get v 4294967296)) (api/integer (nth v 0)) 0))
(s/fdef incorrect-default :args (s/cat :v ::api/nums) :ret int?)
(defn incorrect-default [v]
  (if (some? (get v 2 0)) (api/integer (get v 2)) 0))
(s/fdef map-keys :args (s/cat :m (s/map-of int? int?)) :ret int?)
(defn map-keys [m]
  (if (some? (get m 4294967296)) (api/integer (get m 0)) 0))")]
    (is (= [["client.clj" 10 "TSP2531"] ["client.clj" 13 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest contains-guards-refine-vector-length-across-namespaces
  (let [issues (vector-guard-diagnostics
                 "(s/fdef present :args (s/cat :v ::api/nullable) :ret int?)
(defn present [v]
  (if (contains? v 2) (api/nullable-long-enough v) (api/nullable-short-enough v)))
(s/fdef singleton :args (s/cat :v ::api/nums :i #{2}) :ret int?)
(defn singleton [v i] (if (contains? v i) (api/integer (get v 2)) 0))
(s/fdef wrapped :args (s/cat :v (s/nilable (s/tuple int?))) :ret int?)
(defn wrapped [v] (if (contains? v 4294967296N) (api/integer (get v 0)) 0))
(s/fdef nil-element :args (s/cat :v ::api/nullable) :ret int?)
(defn nil-element [v] (if (contains? v 2) (api/integer (get v 2)) 0))
(s/fdef shadowed :args (s/cat :v ::api/nums) :ret int?)
(defn shadowed [v]
  (let [contains? (fn [v i] true)] (if (contains? v 2) (api/integer (get v 2)) 0)))")]
    (is (= [["client.clj" 10 "TSP2531"] ["client.clj" 13 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nth-rejects-inputs-without-positional-access
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef id :args (s/cat :row (s/tuple string? int?)) :ret int?)
(defn id [row] (nth row 1))
(s/fdef bad :args (s/cat :row int?) :ret any?)
(defn bad [row] (nth row 0 :missing))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/id [\"valid\" 1])
(a/id [\"invalid\" \"1\"])
(nth {:a 1} 0 nil)
(nth #{1} 0 nil)
(nth 42 -1 :fallback)
(nth 42 -1)
(nth \"abc\" 0)
(nth nil 0 :missing)
(nth (first {:a 1}) 1)
(nth (int-array [1]) 0)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 5 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ":fallback" (main/type-at result "client.clj" 6 1))))
  (is (= :fallback (nth 42 -1 :fallback)))
  (is (thrown? UnsupportedOperationException (nth 42 -1)))
  (is (thrown? UnsupportedOperationException (nth {:a 1} 0 nil))))

(deftest vector-lookups-use-bounded-indices-and-matching-count-guards
  (let [result (checked "(s/def ::names (s/coll-of string? :kind vector?))
(defn selected {:t/sig '[(s/nilable ::names) nat-int? :-> string?]} [names index]
  (if (< index (count names)) (nth names index :missing) \"\"))
(defn selected-after-exit {:t/sig '[(s/nilable ::names) int? :-> string?]} [names index]
  (when (or (>= index (count names)) (neg? index)) (throw (IndexOutOfBoundsException.)))
  (nth names index :missing))
(defn tuple-prefix {:t/sig '[(s/tuple string? string? keyword?) (s/int-in 0 2) :-> string?]} [row index]
  (nth row index :missing))
(defn negative-still-misses {:t/sig '[::names (s/int-in -1 4) :-> string?]} [names index]
  (if (< index (count names)) (nth names index :missing) \"\"))
(defn rebound {:t/sig '[::names nat-int? :-> string?]} [names index]
  (if (< index (count names)) (let [names []] (nth names index :missing)) \"\"))
(defn condition-may-bypass {:t/sig '[::names nat-int? boolean? :-> string?]} [names index skip?]
  (if (or skip? (< index (count names))) (nth names index :missing) \"\"))
(defn nil-element {:t/sig '[(s/tuple (s/nilable string?) string?) (s/int-in 0 2) :-> string?]} [row index]
  (nth row index :missing))
(defn eager-default {:t/sig '[::names nat-int? :-> string?]} [names index]
  (if (< index (count names)) (nth names index (do (inc :wrong) :missing)) \"\"))
(defn may-equal-count {:t/sig '[::names nat-int? :-> string?]} [names index]
  (if (<= index (count names)) (nth names index :missing) \"\"))
(defn selected-lookup {:t/sig '[(s/nilable ::names) nat-int? :-> string?]} [names index]
  (if (< index (count names)) (get names index) \"\"))
(defn prefix-lookup {:t/sig '[(s/tuple string? string? keyword?) (s/int-in 0 2) :-> string?]} [row index]
  (get row index :missing))")]
    (is (= [[11 "TSP2322"] [13 "TSP2322"] [15 "TSP2322"] [17 "TSP2322"] [19 "TSP2345"] [21 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= :missing (nth ["present"] 1 :missing)))
  (is (nil? (nth [nil] 0 :missing))))

(deftest comparisons-refine-fixed-integer-intervals
  (let [file (parse/parse-string "bounds.clj" "(ns bounds (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/coll-of (s/tuple int?) :kind vector?))
(defn guarded {:t/sig '[::rows (s/int-in -4 16) :-> int?]} [rows i]
  (if (and (<= 0 i) (< i (count rows))) (inc (get-in rows [i 0])) 0))
(defn negative {:t/sig '[::rows (s/int-in -4 16) :-> int?]} [rows i]
  (if (< i (count rows)) (inc (get-in rows [i 0])) 0))
(defn exact-int {:t/sig '[(s/int-in -5 10) :-> (s/int-in 0 3)]} [i]
  (if (and (<= 0 i) (< i 3)) i 0))
(defn off-by-one {:t/sig '[(s/int-in -5 10) :-> (s/int-in 0 3)]} [i]
  (if (and (<= 0 i) (<= i 3)) i 0))
(defn reversed {:t/sig '[(s/int-in -5 10) :-> (s/int-in 0 3)]} [i]
  (if (and (>= i 0) (> 3 i)) i 0))
(defn minimum {:t/sig '[(s/int-in -5 10) :-> int?]} [i]
  (if (< i -9223372036854775808) \"unreachable\" i))
(defn maximum {:t/sig '[(s/int-in -5 10) :-> int?]} [i]
  (if (> i 9223372036854775807) \"unreachable\" i))")
        shadowed (parse/parse-string "shadowed.clj" "(ns shadowed (:require [clojure.spec.alpha :as s]))
(defn accept {:t/sig '[(s/int-in 0 3) :-> int?]} [i] i)
(let [< (constantly true) i 3]
  (if (< i 3) (accept i) 0))")]
    (doseq [strict-nil [false true]]
      (let [opts {:strict-nil strict-nil}
            diagnostics (:diagnostics (check/check-files [file] opts))
            shadowed-diagnostics (:diagnostics (check/check-files [shadowed] opts))]
        (is (= [[6 "TSP2531"] [10 "TSP2322"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics))
        (is (= [[4 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) shadowed-diagnostics))
            (pr-str shadowed-diagnostics)))))
  (is (= [0 0 1 2 0] (mapv #(if (and (<= 0 %) (< % 3)) % 0) (range -1 4))))
  (is (= 3 (let [i 3] (if (and (<= 0 i) (<= i 3)) i 0)))))

(deftest partial-vector-index-ranges-retain-reachable-positions-and-default
  (let [result (checked "(s/def ::row (s/tuple #{:head} #{:middle} #{:tail}))
(defn upper-miss {:t/sig '[::row (s/int-in 2 5) :-> #{:tail :missing}]} [row index]
  (nth row index :missing))
(defn lower-miss {:t/sig '[::row (s/int-in -2 1) :-> #{:head :missing}]} [row index]
  (get row index :missing))
(defn all-miss {:t/sig '[::row (s/int-in 3 6) :-> #{:missing}]} [row index]
  (nth row index :missing))
(defn nullable-row {:t/sig '[(s/nilable ::row) (s/int-in 1 2) :-> #{:middle :missing}]} [row index]
  (get row index :missing))
(defn disjoint-ranges {:t/sig '[::row (s/or :head (s/int-in 0 1) :tail (s/int-in 2 4)) :-> #{:head :tail :missing}]} [row index]
  (nth row index :missing))
(defn default-still-reachable {:t/sig '[::row (s/int-in 2 5) :-> #{:tail}]} [row index]
  (get row index :missing))
(defn large-key {:t/sig '[::row (s/int-in 4294967296 4294967297) :-> #{:missing}]} [row index]
  (get row index :missing))")]
    (is (= [[14 "TSP2322"] [16 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= :head (get [:head :middle :tail] 4294967296 :missing))))

(deftest bounded-indices-prove-entry-presence-and-position-types
  (let [result (checked "(defn found {:t/sig '[(s/int-in 1 3) :-> string?]} [i]
  (val (find [42 \"one\" \"two\"] i)))
(defn absent {:t/sig '[(s/int-in 3 8) :-> nil?]} [i]
  (find [42 \"one\" \"two\"] i))
(defn text-position {:t/sig '[(s/int-in 0 2) :-> #{true}]} [i]
  (contains? \"😀\" i))
(defn array-position {:t/sig '[(s/int-in 2 4) :-> #{false}]} [i]
  (contains? (int-array 2) i))
(defn wrapped {:t/sig '[(s/int-in 4294967296 4294967297) :-> boolean?]} [i]
  (contains? [:head] i))")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["nil?" "true" "false" "boolean?"]
           (mapv #(main/type-at result "length.clj" % 3) [5 7 9 11]))))
  (is (= ["one" "two"] (mapv #(val (find [42 "one" "two"] %)) [1 2])))
  (is (contains? [:head] 4294967296)))

(deftest bounded-index-reads-preserve-array-and-string-element-types
  (let [result (checked "(s/def ::inside (s/int-in 0 2))
(s/def ::partial (s/int-in 1 3))
(s/def ::outside (s/int-in 2 4))
(defn get-chars {:t/sig '[::inside :-> char?]} [index]
  (get \"😀\" index :missing))
(defn nth-chars {:t/sig '[::inside :-> char?]} [index]
  (nth \"😀\" index :missing))
(defn get-ints {:t/sig '[::inside :-> int?]} [index]
  (get (int-array [1 2]) index :missing))
(defn nth-ints {:t/sig '[::inside :-> int?]} [index]
  (nth (int-array [1 2]) index :missing))
(defn some-chars {:t/sig '[::partial :-> (t/or char? #{42})]} [index]
  (nth (char-array \"ab\") index 42))
(defn absent {:t/sig '[::outside :-> #{42}]} [index]
  (nth (int-array [1 2]) index 42))
(defn get-refs {:t/sig '[::inside :-> (s/nilable string?)]} [index]
  (get (make-array String 2) index :missing))
(defn nth-refs {:t/sig '[::inside :-> (s/nilable string?)]} [index]
  (nth (make-array String 2) index :missing))
(defn guarded {:t/sig '[(s/nilable string?) (s/int-in 0 5) :-> (t/or char? #{:outside})]} [text index]
  (if (< index (count text)) (nth text index :missing) :outside))
(defn partial-miss {:t/sig '[::partial :-> char?]} [index]
  (nth \"😀\" index))
(defn complete-miss {:t/sig '[::outside :-> char?]} [index]
  (nth (char-array \"ab\") index))")
        issues (:diagnostics result)]
    (is (= [[24 "TSP330-02"] [26 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["index range 1 to 2 may be out of bounds for length 2"
            "index range 2 to 3 is out of bounds for length 2"]
           (mapv :message issues))))
  (is (= [\a \b 42] (mapv #(nth "ab" % 42) (range 3))))
  (is (= [nil nil 42] (mapv #(get (make-array String 2) % 42) (range 3)))))

(deftest nth-without-default-distinguishes-possible-and-certain-range-failure
  (let [result (checked "(s/def ::row (s/tuple #{:head} #{:middle} #{:tail}))
(defn partial-hit {:t/sig '[::row (s/int-in 2 5) :-> #{:tail}]} [row index]
  (nth row index))
(defn no-hit {:t/sig '[::row (s/int-in 3 5) :-> string?]} [row index]
  (nth row index))
(defn nullable-row {:t/sig '[(s/nilable ::row) (s/int-in 3 5) :-> nil?]} [row index]
  (nth row index))
(defn negative-index {:t/sig '[::row (s/int-in -2 1) :-> #{:head}]} [row index]
  (nth row index))
(defn unknown-size {:t/sig '[(s/coll-of string? :kind vector?) (s/int-in 0 10) :-> string?]} [row index]
  (nth row index))
(defn guarded {:t/sig '[::row (s/int-in 2 5) :-> #{:tail :outside}]} [row index]
  (if (< index (count row)) (nth row index) :outside))")
        issues (:diagnostics result)]
    (is (= [[4 "TSP330-02"] [6 "TSP330-02"] [8 "TSP330-02"] [10 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["may be" "is" "may be" "may be"]
           (mapv #(second (re-find #"(may be|is) out of bounds" (:message %))) issues)))
    (is (= [":tail" "t/never" "nil?"]
           (mapv #(main/type-at result "length.clj" % 3) [4 6 8]))))
  (is (nil? (nth nil 4)))
  (is (thrown? IndexOutOfBoundsException (nth [:head :middle :tail] 3))))

(deftest bounded-nth-reads-known-sequence-positions
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn inside {:t/sig '[(s/int-in 1 3) ::tail :-> (s/nilable string?)]} [i tail]
  (nth (concat [:head nil \"text\"] tail) i :missing))
(defn disjoint {:t/sig '[(s/or :head (s/int-in 0 1) :last (s/int-in 2 3)) ::tail
                        :-> #{:head :last}]} [i tail]
  (nth (list* :head :middle :last tail) i :missing))
(defn nil-source {:t/sig '[boolean? (s/int-in 0 1) ::tail :-> #{:head :missing}]} [present? i tail]
  (nth (when present? (cons :head tail)) i :missing))
(defn partial {:t/sig '[(s/int-in 1 4) ::tail :-> #{:last :missing}]} [i tail]
  (nth (take 2 (list* :head :last tail)) i :missing))
(defn tail-can-end {:t/sig '[(s/int-in 0 3) ::tail :-> #{:head}]} [i tail]
  (nth (cons :head tail) i :missing))
(defn negative {:t/sig '[(s/int-in -1 1) ::tail :-> #{:head}]} [i tail]
  (nth (cons :head tail) i))
(defn absent {:t/sig '[(s/int-in 2 4) :-> string?]} [i]
  (nth (list :head :last) i))")
        issues (:diagnostics r)]
    (is (= [[13 "TSP2322"] [15 "TSP330-02"] [17 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["index range -1 to 0 may be out of bounds for length at least 1"
            "index range 2 to 3 is out of bounds for length 2"]
           (mapv :message (rest issues))))))

(deftest subvec-preserves-positions-length-bounds-and-checked-indices
  (let [result (checked "(nth (subvec [:head 7 \"tail\"] 1 3) 0)
(nth (subvec [:head 7 \"tail\"] 1.9 3.0) 1)
(count (subvec [:head 7 \"tail\"] 3))
(defn suffix {:t/sig '[(s/coll-of string? :kind vector? :min-count 3 :max-count 5) :-> (s/coll-of string? :kind vector? :min-count 2 :max-count 4)]} [items]
  (subvec items 1))
(defn window {:t/sig '[(s/tuple #{:head} string? string? #{:tail}) (s/int-in 1 3) :-> (s/coll-of string? :kind vector? :min-count 1 :max-count 2)]} [items start]
  (subvec items start 3))
(subvec [1] 2)
(subvec [1] 1 0)
(subvec [1] 4294967296)
(subvec '(1 2) 0)
(subvec [1])")]
    (is (= ["7" "\"tail\"" "0" "t/never" "t/never" "t/never"]
           (mapv #(at result %) [2 3 4 9 10 11])))
    (is (= [[9 "TSP330-02"] [10 "TSP330-02"] [11 "TSP330-02"] [12 "TSP2345"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [:b :c] (subvec [:a :b :c] 1.9 3.0)))
  (is (thrown? IndexOutOfBoundsException (subvec [1] 2)))
  (is (thrown? ArithmeticException (subvec [1] 4294967296))))

(deftest subvec-slice-information-survives-function-values
  (let [result (checked "(nth (apply subvec [[:head 7 \"tail\"] 1 3]) 0)
(nth (apply subvec [:head 7 \"tail\"] [1 3]) 1)
(let [slice subvec] (first (slice [:head 7 \"tail\"] 1)))
(first ((partial subvec [:head 7 \"tail\"] 1) 3))
(nth ((partial (partial subvec [:head 7 \"tail\"]) 1) 3) 1)
((comp first subvec) [:head 7 \"tail\"] 1 3)
(apply subvec [[1] 2])
((partial subvec [1] 0) 4294967296)")
        rebound (checked "(first (let [slice subvec] (slice [:original] 0)))
(with-redefs-fn {#'clojure.core/subvec (fn [& args] [:replacement])} (fn [] nil))")]
    (is (= ["7" "\"tail\"" "7" "7" "\"tail\"" "7" "t/never" "t/never"]
           (mapv #(at result %) (range 2 10))))
    (is (= [[8 "TSP330-02"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/unknown" (at rebound 2)))))

(deftest nth-guards-with-nil-default-refine-vectors-across-namespaces
  (let [issues (vector-guard-diagnostics
                 "(s/fdef from-nth :args (s/cat :v ::api/nums :i #{2}) :ret int?)
(defn from-nth [v i] (if (some? (nth v i nil)) (api/long-enough v) 0))
(s/fdef tuple-lookup :args (s/cat :v (s/tuple (s/nilable int?))) :ret int?)
(defn tuple-lookup [v] (if (some? (nth v 0 nil)) (api/integer (nth v 0)) 0))
(s/fdef fractional :args (s/cat :v ::api/nums) :ret int?)
(defn fractional [v] (if (some? (nth v 2.9 nil)) (api/long-enough v) 0))
(s/fdef incorrect-default :args (s/cat :v ::api/nums) :ret int?)
(defn incorrect-default [v]
  (if (some? (nth v 2 0)) (api/integer (get v 2)) 0))
(defn overflow [v] (nth v 4294967296 nil))")]
    (is (= [["client.clj" 10 "TSP2531"] ["client.clj" 11 "TSP330-02"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest sequence-positions-share-length-facts-across-namespaces
  (let [issues (vector-guard-diagnostics
                 "(s/fdef vec-second :args (s/cat :v ::api/nums) :ret int?)
(defn vec-second [v]
  (if (some? (second v)) (+ (api/enough-two v) (api/integer (first v))) 0))
(s/fdef seq-second :args (s/cat :v ::api/seqs) :ret int?)
(defn seq-second [v] (if (some? (second v)) (api/integer (first v)) 0))
(s/fdef seq-absent :args (s/cat :v ::api/seqs) :ret int?)
(defn seq-absent [v] (if (and (some? v) (nil? (second v))) (api/short-seq v) 0))
(s/fdef nil-element :args (s/cat :v ::api/nullable) :ret int?)
(defn nil-element [v] (if (some? (second v)) (api/integer (first v)) 0))
(s/fdef alias :args (s/cat :v ::api/nullable) :ret int?)
(defn alias [v] (let [n (second v)] (if (some? n) (api/integer n) 0)))
(s/fdef destructured :args (s/cat :v ::api/nums) :ret int?)
(defn destructured [v]
  (let [[a b] v] (if (some? b) (+ (api/enough-two v) (api/integer a)) 0)))
(s/fdef destructured-alias :args (s/cat :v ::api/nullable) :ret int?)
(defn destructured-alias [[a b :as all]]
  (if (some? b) (+ (count all) (api/integer b)) 0))
(s/fdef destructured-bad :args (s/cat :v ::api/nullable) :ret int?)
(defn destructured-bad [v] (let [[a b] v] (if (some? b) (api/integer a) 0)))")]
    (is (= [["client.clj" 10 "TSP2531"] ["client.clj" 20 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest range-checks-start-stop-and-step
  (let [r (checked "(range)
(range 4.5)
(range 1 4.5)
(range 0.5 4)
(range 4 0 -2)
(range 1 4.5 2)
(clojure.core/range 0 2 0.5)
(range 4 9 0)
(range 0 2 \"bad\")
(range 0 2 1 :extra)")
        ds (:diagnostics r)]
    (is (= [[10 12 "TSP2345"] [11 1 "TSP2554"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of integer?)"
            "(s/coll-of int?)"
            "(s/coll-of int?)"
            "(s/coll-of number?)"
            "(s/coll-of (s/int-in 1 5) :kind seq?)"
            "(s/coll-of int?)"
            "(s/coll-of number?)"
            "(s/coll-of (s/int-in 4 5) :kind seq? :min-count 1)"]
           (mapv #(at r %) (range 2 10))))))

(deftest reduce-uses-proven-collection-lengths
  (let [r (checked "(map (fn [group] (reduce (fn [a b] (+ a b)) group))
       (vals (group-by odd? [1 2 3])))
(s/fdef single :args (s/cat :xs (s/coll-of int? :min-count 1 :max-count 1)) :ret int?)
(defn single [xs] (reduce (fn [a b c] :unused) xs))
(s/fdef at-least-two :args (s/cat :xs (s/coll-of int? :min-count 2)) :ret string?)
(defn at-least-two [xs] (reduce (fn [a b] \"always\") xs))
(s/fdef empty-with-init :args (s/cat :xs (s/coll-of int? :max-count 0)) :ret int?)
(defn empty-with-init [xs] (reduce (fn [a] :unused) 42 xs))
(reduce (fn [a b c] :unused) '(1))
(s/fdef maybe-empty :args (s/cat :xs (s/coll-of int?)) :ret any?)
(defn maybe-empty [xs] (reduce (fn [a b] (+ a b)) xs))
(reduce (fn [a b] 0) [])
(s/fdef invalid-step :args (s/cat :xs (s/coll-of int? :min-count 2)) :ret any?)
(defn invalid-step [xs] (reduce (fn [a] a) xs))
(s/fdef maybe-nil :args (s/cat :xs (s/nilable (s/coll-of int? :min-count 1))) :ret any?)
(defn maybe-nil [xs] (reduce (fn [a b] 0) xs))")
        ds (:diagnostics r)]
    (is (= [[12 "TSP2554"] [13 "TSP2554"] [15 "TSP2554"] [17 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["0" "0" "2" "0"]
           (mapv #(second (re-find #"is called with (\d+) argument" (:message %))) ds)))))

(deftest sorted-set-by-checks-comparators-only-on-reachable-comparisons
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::ordered (s/coll-of int? :kind seq? :min-count 1 :max-count 3))
(s/fdef descending :args (s/cat :x int? :y int?) :ret ::ordered)
(defn descending [x y] (rseq (sorted-set-by > x y 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (reduce (fn [x y] (+ x y)) (a/descending 3 9)))
(a/descending 2 \"wrong\")
(inc (first (rseq (sorted-set-by nil 1))))
(sorted-set-by (fn [x y] (compare (str x) (str y))) 1 \"b\")
(sorted-set-by (java.util.Comparator/naturalOrder) 1 2)
(sorted-set-by (fn [_ _] \"wrong\") 1)
(sorted-set-by (fn [_ _] \"wrong\") 1 2)
(sorted-set-by (fn [_] 0) 1 2)
(sorted-set-by nil 1 2)
(sorted-set-by :bad)
(sorted-set-by)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2554"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2345"] ["client.clj" 12 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= '(1 2 3) (rseq (sorted-set-by > 1 3 2))))
  (is (= #{1} (sorted-set-by (fn [_ _] "wrong") 1)))
  (is (thrown? ClassCastException (sorted-set-by (fn [_ _] "wrong") 1 2))))

(deftest sorted-set-preserves-reversibility-and-comparator-equality
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::reversible reversible?)
(s/fdef describe :args (s/cat :x ::reversible) :ret (s/nilable seq?))
(defn describe [x] (rseq x))
(s/def ::exact-two (s/coll-of number? :kind vector? :count 2))
(s/fdef count-two :args (s/cat :xs ::exact-two) :ret int?)
(defn count-two [xs] (count xs))
(s/fdef fixed :args (s/cat :n int?) :ret int?)
(defn fixed [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/describe (sorted-set 3 1 2))
(inc (reduce (fn [a b] (+ a b)) (rseq (sorted-set 3 1 2))))
(a/count-two (vec (rseq (sorted-set 1 1.0 2))))
(a/count-two (vec (rseq (sorted-set 1 1.0))))
(sorted-set 1 \"not comparable\")
(inc (first (rseq (sorted-set))))
(a/describe (sorted-set nil \"ok\"))
(a/fixed (first (rseq (sorted-set 1 1.0))))
(a/fixed (first (rseq (sorted-set 1.0 1))))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP330-01"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2531"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= '(2 1) (rseq (sorted-set 1 1.0 2))))
  (is (int? (first (sorted-set 1 1.0))))
  (is (double? (first (sorted-set 1.0 1)))))

(deftest rseq-preserves-nonempty-counts-and-reversed-tuple-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/tuple string? int?))
(s/fdef length-last :args (s/cat :pair ::pair) :ret int?)
(defn length-last [pair]
  (let [[n text] (rseq pair)] (+ n (count text))))
(s/fdef total :args (s/cat :xs (s/coll-of int? :kind vector? :min-count 1)) :ret int?)
(defn total [xs] (reduce (fn [a b] (+ a b)) (rseq xs)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/length-last [\"left\" 2]))
(a/length-last [2 \"wrong\"])
(let [[n text] (rseq [\"abc\" 2])] (subs text n))
(let [[n text] (rseq [\"abc\" 2])] (subs n 0))
(let [[k n] (first (rseq (sorted-map :a 1 :b 2)))] (+ (count (name k)) n))
(inc (first (rseq [])))
(rseq {:x 1})
(rseq (list 1 2))
(rseq (int-array [1 2]))
(rseq nil)
(rseq)
(apply rseq [(sorted-map :x 1)])
(apply rseq [(list 1 2)])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2531"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2345"] ["client.clj" 12 "TSP2554"]
            ["client.clj" 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= '(2 "abc") (rseq ["abc" 2])))
  (is (nil? (rseq [])))
  (is (thrown? ClassCastException (rseq (list 1 2)))))

(deftest for-preserves-generator-bounds-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/coll-of int? :kind vector? :count 2))
(s/fdef sum-shifted :args (s/cat :xs ::pair) :ret int?)
(defn sum-shifted [xs]
  (reduce (fn [a b] (+ a b)) (for [x xs :let [y (inc x)]] y)))
(s/fdef pairwise :args (s/cat :xs ::pair :ys ::pair)
  :ret (s/coll-of int? :kind seq? :count 4))
(defn pairwise [xs ys] (for [x xs y ys] (+ x y)))
(s/fdef requires-two :args (s/cat :xs ::pair) :ret int?)
(defn requires-two [xs] (reduce + xs))
(s/fdef unsafe-filtered :args (s/cat :xs ::pair) :ret int?)
(defn unsafe-filtered [xs]
  (reduce (fn [a b] (+ a b)) (for [x xs :when (pos? x)] x)))
(s/fdef empty-rows :args (s/cat) :ret (s/coll-of int? :kind seq? :count 0))
(defn empty-rows [] (for [x [1 2] :while true y []] y))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/sum-shifted [1 2]))
(a/sum-shifted [1])
(a/requires-two (vec (for [x [1 2] :when true] x)))
(a/requires-two (vec (for [x [1 2] y [3 4]] (+ x y))))
(a/requires-two (vec (for [x [0 1] :while (pos? x)] x)))")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 13 "TSP210-01"] ["api.clj" 13 "TSP2554"]
            ["client.clj" 3 "TSP330-01"] ["client.clj" 5 "TSP330-01"] ["client.clj" 6 "TSP330-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest core-concat-and-dissoc-are-checked-as-reducers
  (let [result (checked "(defn combine {:t/sig '[(s/coll-of (s/coll-of string? :kind vector?)) :-> (s/coll-of string? :kind seq?)]} [chunks]
  (reduce concat (concat) chunks))
(defn discard {:t/sig '[(s/coll-of #{:drop}) :-> string?]} [keys]
  (:keep (reduce dissoc {:drop 42 :keep \"kept\"} keys)))
(count (reduce concat [\"seed\"] [[\"step\"]]))
(reduce concat [] [42])
(reduce dissoc 42 [:key])")
        issues (:diagnostics result)]
    (is (= "2" (at result 6)))
    (is (= [[7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= ["seed" "step"] (vec (reduce concat ["seed"] [["step"]]))))
  (is (= {:keep "kept"} (reduce dissoc {:drop 42 :keep "kept"} [:drop]))))

(deftest core-vector-reducers-preserve-bounded-source-positions
  (let [r (checked "(nth (reduce conj [:seed] [1 \"ready\"]) 2)
(nth (reduce clojure.core/conj [[:seed] 9 \"done\"]) 1)
(nth (reduce conj [] '(1 :tail)) 1)
(nth (reduce into [:seed] [[1] nil [\"ready\" :tail]]) 3)
(count (reduce into [[:seed] [1] []]))
(count (reduce conj [:seed] []))
(nth (reduce conj [[:seed]]) 0)
(count (reduce conj [] [1 2 3 4 5 6 7 8 9]))
(defn typed-items {:t/sig '[(s/tuple int? string?) :-> string?]} [items]
  (nth (reduce conj [:seed] items) 2))
(nth (reduce conj [] [:a :b]) 2)
(reduce conj 42 [1])")
        trusted (checked "(reduce conj [] [#_(t/cast string?) (identity \"ready\") :tail])")
        reduce-type (some (fn [{:keys [pos type]}]
                            (when (= [2 1] ((juxt :row :col) pos)) type))
                          (:types trusted))]
    (is (= [[12 "TSP330-02"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"ready\"" "9" ":tail" ":tail" "2" "1" ":seed" "int?"]
           (mapv #(at r %) (range 2 10))))
    (is (= :cast (t/assumption reduce-type))))
  (is (= [:seed 9 "done"] (reduce conj [[:seed] 9 "done"])))
  (is (= [:seed 1 "ready" :tail] (reduce into [:seed] [[1] nil ["ready" :tail]]))))

(deftest reducer-invariants-preserve-fixed-vector-positions
  (let [result (checked "(defn cursor {:t/sig '[(s/coll-of t/unknown) :-> int?]} [keys]
  (let [[index cursor] (reduce (fn [[m i] key] [(assoc-in m [key :rank] i) (inc i)])
                               [{} 0] keys)]
    (count index)
    (inc cursor)))
(defn collect {:t/sig '[(s/coll-of string?) :-> (s/coll-of string? :kind vector?)]} [labels]
  (let [[result position] (reduce (fn [[result n] label] [(conj result label) (inc n)])
                                  [[] 0] labels)]
    (inc position)
    (mapv str/upper-case result)))")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))))

(deftest reducer-invariants-join-growing-nested-maps
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/coll-of (s/tuple string? string? int?) :kind vector?))
(s/def ::files (s/map-of string? int?))
(s/def ::index (s/map-of string? ::files))
(s/fdef index-files :args (s/cat :rows ::rows) :ret ::index)
(defn index-files [rows]
  (reduce (fn [acc [name ext bytes]]
            (if (contains? #{\"json\" \"xml\" \"edn\" \"csv\" \"txt\" \"html\"} ext)
              (assoc-in acc [name ext] bytes)
              acc))
          {} rows))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/index-files [[\"item\" \"json\" 10] [\"item\" \"xml\" 20] [\"item\" \"edn\" 30] [\"item\" \"csv\" 40]])
(a/index-files [[\"item\" \"csv\" \"wrong\"]])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest reducer-invariants-retain-keys-added-on-later-steps
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/coll-of (s/tuple string? string? string?) :kind vector?))
(s/fdef index-files :args (s/cat :rows ::rows))
(defn index-files [rows]
  (reduce (fn [acc [p ext blob]]
            (if (contains? #{\"json\" \"tgz\"} ext)
              (assoc-in acc [p ext] blob)
              acc))
          {} rows))")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as a]))
(s/fdef inspect-index :args (s/cat :rows :api/rows) :ret string?)
(defn inspect-index [rows]
  (let [file (get (a/index-files rows) \"example\")]
    (if (and (contains? file \"json\") (contains? file \"tgz\"))
      (subs 42 0)
      \"missing\")))
(inspect-index [[\"example\" \"json\" \"one\"]])
(inspect-index [[\"example\" \"tgz\" 42]])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest reduce-imports-nonempty-specs-across-namespaces
  (let [api (parse/parse-string
             "groups.clj"
             "(ns sample.groups (:require [clojure.spec.alpha :as s]))
(s/fdef nonempty :args (s/cat) :ret (s/coll-of int? :min-count 1))
(defn nonempty [] [1 2])
(s/fdef maybe-empty :args (s/cat) :ret (s/coll-of int?))
(defn maybe-empty [] [])")
        client (parse/parse-string
                "client.clj"
                "(ns sample.client (:require [sample.groups :as g]))
(reduce (fn [a b] (+ a b)) (g/nonempty))
(reduce (fn [a b] (+ a b)) (g/maybe-empty))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest partition-all-preserves-nested-types-and-bounds
  (let [r (checked "(s/def ::chunk (s/coll-of int? :kind seq? :min-count 1 :max-count 2))
(s/fdef chunks :args (s/cat :xs (s/coll-of int?)) :ret (s/coll-of ::chunk :kind seq?))
(defn chunks [xs] (partition-all 2 xs))
(first (first (partition-all 2 [1])))
(nth (first (partition-all 2 [1])) 1)
(partition-all 3 2 [1 2 3 4 5])
(partition-all 2 nil)
(partition-all 0 [1])
(partition-all 2 1 [(inc \"bad\")])
(partition-all 2 \"bad\" [])
(partition-all 2 3 42)
(partition-all)")]
    (is (= [[6 "TSP330-02"] [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["1"
            "(s/coll-of (t/or (s/coll-of #{1 2 3} :kind seq?) (s/coll-of #{3 4 5} :kind seq?) (s/coll-of 5 :kind seq?)) :kind seq? :min-count 3 :max-count 3)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of (s/coll-of t/never :kind seq? :max-count 0) :kind seq? :min-count 1)"]
           (mapv #(at r %) [5 7 8 9])))))

(deftest partition-all-keeps-groups-for-bounded-size-and-step
  (let [result (checked "(s/def ::row (s/tuple #{:a} #{:b} #{:c} #{:d}))
(defn default-step {:t/sig '[::row (s/int-in 2 4) :-> #{:c :d}]} [items size]
  (first (second (partitionv-all size items))))
(defn group-count {:t/sig '[::row (s/int-in 1 3) :-> (s/coll-of (s/coll-of keyword? :kind seq? :min-count 1 :max-count 2) :kind seq? :min-count 2 :max-count 4)]} [items step]
  (partition-all 2 step items))
(defn third-group {:t/sig '[::row (s/int-in 1 3) (s/int-in 1 3) :-> (s/nilable #{:c})]} [items size step]
  (first (nth (partitionv-all size step items) 2 nil)))
(defn empty-input {:t/sig '[(s/int-in 1 3) :-> nil?]} [size]
  (first (partitionv-all size [])))
(defn assumes-third-group {:t/sig '[::row (s/int-in 1 3) (s/int-in 1 3) :-> #{:c}]} [items size step]
  (first (nth (partitionv-all size step items) 2 nil)))")]
    (is (= [[12 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [[:a :b :c] [:d]] (vec (partitionv-all 3 [:a :b :c :d]))))
  (is (= [[:a] [:c]] (mapv vec (partition-all 1 2 [:a :b :c :d])))))

(deftest partition-all-uses-count-bounds-for-wide-positive-ranges
  (let [r (checked "(s/def ::source (s/coll-of int? :kind vector? :min-count 20 :max-count 30))
(s/def ::groups (s/coll-of (s/coll-of int? :kind seq? :min-count 1 :max-count 12) :kind seq? :min-count 2 :max-count 15))
(defn wide-default {:t/sig '[::source (s/int-in 2 13) :-> ::groups]} [items width]
  (partition-all width items))
(defn wide-vector {:t/sig '[::source (s/int-in 1 13) (s/int-in 2 11) :-> (s/coll-of (s/coll-of int? :kind vector? :min-count 1 :max-count 12) :kind seq? :min-count 2 :max-count 15)]} [items width step]
  (partitionv-all width step items))
(defn wrong-bound {:t/sig '[::source (s/int-in 2 13) :-> (s/coll-of seq? :kind seq? :max-count 14)]} [items width]
  (partition-all width items))
(partitionv-all 2 2 \"abc\")")]
    (is (= [[9 "TSP330-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "(s/coll-of (s/coll-of java.lang.Character :kind vector? :min-count 1 :max-count 2) :kind seq? :min-count 2 :max-count 2)"
           (at r 10))))
  (is (instance? clojure.lang.LazySeq (partitionv-all 2 [1 2 3]))))

(deftest partition-family-keeps-complete-groups-from-a-known-prefix
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn sequence-groups {:t/sig '[::tail :-> #{\"word\"}]} [tail]
  (nth (second (partition-all 2 (list* :head nil :next \"word\" tail))) 1))
(defn vector-groups {:t/sig '[::tail :-> (s/tuple (s/tuple #{:head} nil?) (s/tuple #{:next} #{\"word\"}))]} [tail]
  (into [] (take 2 (partitionv-all 2 (list* :head nil :next \"word\" tail)))))
(defn overlapping {:t/sig '[::tail :-> #{\"word\"}]} [tail]
  (nth (second (partition-all 3 1 (list* :head :second nil \"word\" tail))) 2))
(defn gaps {:t/sig '[::tail :-> #{:next}]} [tail]
  (first (second (partition 2 3 (list* :a :b :unused :next nil tail)))))
(defn padded {:t/sig '[::tail :-> #{\"word\"}]} [tail]
  (nth (second (partitionv 2 2 [:padding] (list* :head nil :next \"word\" tail))) 1))
(defn bounded-width {:t/sig '[(s/int-in 2 4) ::tail :-> #{:head}]} [n tail]
  (first (first (partition-all n (list* :head :a :b tail)))))
(defn fixed-output {:t/sig '[(s/coll-of int? :min-count 1) :-> (s/tuple (s/tuple #{:head} #{:next}))]} [tail]
  (into [] (partitionv 2 3 (take 4 (list* :head :next :skip tail)))))
(defn may-be-incomplete {:t/sig '[::tail :-> int?]} [tail]
  (nth (first (partitionv-all 3 (list* :head :mark tail))) 2 :missing))")]
    (is (= [[18 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest rebound-core-operations-do-not-use-built-in-sequence-shapes
  (let [r (checked "(defn sampled {:t/sig '[(s/int-in 1 3) :-> any?]} [step]
  (take-nth step [:a :b]))
(partitionv-all 2 [:a :b])
(partitionv-all (throw (Exception.)) [:a :b])
(with-redefs [interpose (fn [& _] [:replacement])]
  (interpose :separator [:a :b]))
(with-redefs-fn {#'take-nth (fn [& _] [:replacement])
                 #'clojure.core/partitionv-all (fn [& _] [:replacement])}
  (fn [] nil))
(first (into [] (take-nth 2) [:a :b :c]))")
        aliases (check/check-files
                 [(parse/parse-string "aliases.clj"
                    "(ns aliases (:refer-clojure :rename {with-redefs-fn rebind take-nth stride}))
(stride 2 [:a :b])
(rebind {#'stride (fn [& _] [:replacement])} (fn [] nil))")]
                 {})]
    (is (= [[11 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["t/unknown" "t/unknown" "t/never" "t/unknown"]
           (mapv (fn [[row col]] (main/type-at r "length.clj" row col))
                 [[3 3] [4 1] [5 1] [7 3]])))
    (is (= "t/unknown" (main/type-at aliases "aliases.clj" 2 1)))))

(deftest partition-all-transducers-bound-the-number-and-size-of-groups
  (let [r (checked "(into [] (partition-all 5) [10 20])
(into [] (partition-all 0) [])
(into [] (comp (take 2) (partition-all 4) (interpose :unused)) [10 20 30])
(s/def ::group (s/coll-of int? :kind vector? :min-count 1))
(s/fdef unsplit :args (s/cat :xs (s/coll-of int?)) :ret (s/coll-of ::group :kind vector? :max-count 1))
(defn unsplit [xs] (into [] (partition-all 0) xs))
(s/def ::short (s/coll-of int? :kind vector? :min-count 1 :max-count 2))
(s/fdef groups :args (s/cat :capacity int?) :ret (s/coll-of ::short :kind vector? :max-count 2))
(defn groups [capacity] (into [] (partition-all capacity) [10 20]))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of (s/coll-of int? :kind vector? :min-count 2 :max-count 2) :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of t/never :kind vector?)"
            "(s/coll-of (s/coll-of #{10 20} :kind vector?) :kind vector? :min-count 1 :max-count 1)"]
           (mapv #(at r %) [2 3 4])))))

(deftest partition-all-transducers-refine-bounded-capacities
  (let [r (checked "(defn positive {:t/sig '[(s/coll-of int? :kind vector? :min-count 20 :max-count 25) (s/int-in 2 11) :-> any?]} [items capacity]
  (into [] (partition-all capacity) items))
(defn maybe-unsplit {:t/sig '[(s/int-in 0 4) :-> any?]} [capacity]
  (into [] (partitionv-all capacity) [1 2 3 4 5]))
(defn unsplit {:t/sig '[(s/int-in 0 1) :-> any?]} [capacity]
  (into [] (partition-all capacity) [1 2 3 4 5]))
(defn empty-source {:t/sig '[(s/int-in 0 4) :-> any?]} [capacity]
  (into [] (partitionv-all capacity) []))
(defn possibly-invalid {:t/sig '[(s/int-in -1 3) :-> any?]} [capacity]
  (into [] (partition-all capacity) [1 2 3 4 5]))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of (s/coll-of int? :kind vector? :min-count 1 :max-count 10) :kind vector? :min-count 2 :max-count 13)"
            "(s/coll-of (s/coll-of int? :kind vector? :min-count 1 :max-count 5) :kind vector? :min-count 1 :max-count 5)"
            "(s/coll-of (s/coll-of int? :kind vector? :min-count 5 :max-count 5) :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of t/never :kind vector?)"
            "(s/coll-of (s/coll-of int? :kind vector? :min-count 1 :max-count 5) :kind vector? :max-count 5)"]
           (mapv #(main/type-at r "length.clj" % 3) [3 5 7 9 11]))))
  (is (= [[[1 2 3 4 5]] [[1 2] [3 4] [5]]]
         (mapv #(into [] (partitionv-all %) [1 2 3 4 5]) [0 2]))))

(deftest partition-all-transducers-bound-the-shortest-group
  (let [r (checked "(into [] (comp (partition-all 2) (map second) (map inc)) [1 2 3 4])
(inc (second (first (sequence (partitionv-all 2) [1 2 3 4]))))
(defn complete-groups {:t/sig '[(s/coll-of int? :kind vector? :min-count 8 :max-count 9) :-> (s/coll-of int? :kind vector?)]} [items]
  (into [] (comp (partition-all 3) (map second)) items))
(defn possibly-short {:t/sig '[(s/coll-of int? :kind vector? :min-count 8 :max-count 10) :-> (s/coll-of int? :kind vector?)]} [items]
  (into [] (comp (partition-all 3) (map second)) items))
(into [] (comp (partition-all 0) (map second) (map inc)) [1 2 3])
(into (reduced []) (comp (partition-all 2) (map second) (map inc)) [1 2])")]
    (is (= [[7 "TSP2322"] [9 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind vector? :min-count 2 :max-count 2)" "int?"
            "(s/coll-of int? :kind vector? :min-count 1 :max-count 1)"]
           (mapv #(at r %) [2 3 8]))))
  (is (= [2 3] (mapv #(apply min (map count (into [] (partition-all 3) (range %)))) [8 9])))
  (is (= 1 (apply min (map count (into [] (partition-all 3) (range 10))))))
  (is (= [[1]] (into (reduced []) (partition-all 2) [1 2]))))

(deftest partition-all-transducers-use-counts-from-another-namespace
  (let [api (parse/parse-string
             "items.clj"
             "(ns items (:require [clojure.spec.alpha :as s]))
(s/fdef items :args (s/cat) :ret (s/coll-of int? :kind vector? :min-count 3 :max-count 3))
(defn items [] [10 20 30])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [items :as i] [clojure.spec.alpha :as s]))
(s/fdef heads :args (s/cat) :ret (s/coll-of int? :kind vector? :max-count 2))
(defn heads [] (into [] (comp (partition-all 2) (map first)) (i/items)))
(s/def ::group (s/coll-of int? :kind vector? :min-count 1 :max-count 3))
(s/fdef unsplit :args (s/cat) :ret (s/coll-of ::group :kind vector? :max-count 1))
(defn unsplit [] (into [] (comp (partition-all 0) (interpose :unused)) (i/items)))
(nth (into [] (partition-all 2) (i/items)) 2)
(nth (into [] (partition-all 0) (i/items)) 1)
(into [] (comp (take 1) (partition-all 3) (map #(nth % 1))) (i/items))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP330-02"] ["client.clj" 8 "TSP330-02"] ["client.clj" 9 "TSP330-02"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest partition-by-checks-the-key-and-preserves-sequence-bounds
  (let [r (checked "(partition-by odd? [1 3 2])
(first (first (partition-by identity [42])))
(partition-by nil nil)
(partition-by (fn [a b] a) [])
(partition-by (fn [x] (subs x 0)) [1])
(partition-by identity 42)
(partition-by)
(partition-by identity [1] :extra)
(partition-by {1 nil 2 false} [1 1 2])
(count (partition-by identity [:clojure.core/none :next :next]))
(count (into [] (partition-by identity) [:clojure.core/none :next :next]))
(nth (partition-by odd? [1 3 2]) 2)
(get (second (second (partition-by :group [{:group :a} {:group :b} {:group :b :value 1}]))) :value)
(count (partition-by nil? [nil false nil]))
(first (second (partition-by some? [nil false nil])))")
        ds (:diagnostics r)]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"] [9 "TSP2554"] [13 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of (t/or (s/coll-of #{1 3} :kind seq?) (s/coll-of 2 :kind seq?)) :kind seq?)"
            "42"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of (t/or (s/coll-of 1 :kind seq?) (s/coll-of 2 :kind seq?)) :kind seq?)"
            "2" "1"]
           (mapv #(at r %) [2 3 4 5 10 11 12])))
    (is (= ["1" "3" "false"] (mapv #(at r %) [14 15 16]))))
  (let [items [:clojure.core/none :next :next]]
    (is (= [[:clojure.core/none] [:next :next]] (mapv vec (partition-by identity items))))
    (is (= [items] (into [] (partition-by identity) items)))))

(deftest partition-by-preserves-spec-bounds-from-another-namespace
  (let [api (parse/parse-string
             "items.clj"
             "(ns items (:require [clojure.spec.alpha :as s]))
(s/fdef items :args (s/cat) :ret (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(defn items [] [\"ant\" \"arc\" \"bee\"])
(s/fdef bucket :args (s/cat :item string?) :ret string?)
(defn bucket [item] (subs item 0 1))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [items :as i] [clojure.spec.alpha :as s]))
(s/def ::group (s/coll-of string? :kind seq? :min-count 1 :max-count 3))
(s/fdef groups :args (s/cat) :ret (s/coll-of ::group :kind seq? :min-count 1 :max-count 3))
(defn groups [] (partition-by i/bucket (i/items)))
(s/fdef heads :args (s/cat) :ret (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(defn heads [] (mapv first (partition-by i/bucket (i/items))))
(doall (partition-by i/bucket [42]))
(doall (partition-by (fn [a b] a) (i/items)))")
        ds (:diagnostics (check/check-files [api client] {:strict-nil true}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest positional-callbacks-use-tuple-positions-and-collection-lengths
  (let [r (checked "(mapv first [[:a 1] [:b 2]])
(mapv clojure.core/second [[:a \"ant\"] [:b \"bee\"]])
(let [first (fn [_] true)] (mapv first [[1]]))
(into [] (comp (partition-all 2) (map second)) [1 2 3])
(into [] (comp (partition-all 2) (map first)) [1 2 3])")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of keyword? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of string? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of boolean? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of (s/nilable int?) :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"]
           (mapv #(at r %) (range 2 7))))))

(deftest positional-callbacks-use-specs-from-another-namespace
  (let [api (parse/parse-string
             "data.clj"
             "(ns data (:require [clojure.spec.alpha :as s]))
(s/fdef numbers :args (s/cat) :ret (s/coll-of int? :kind vector?))
(defn numbers [] [1 2 3])
(s/fdef pairs :args (s/cat) :ret (s/coll-of (s/tuple keyword? string?) :kind vector?))
(defn pairs [] [[:a \"ant\"] [:b \"bee\"]])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [data :as d] [clojure.spec.alpha :as s] [clojure.core :as c]))
(s/fdef heads :args (s/cat) :ret (s/coll-of int? :kind vector?))
(defn heads [] (into [] (comp (partition-all 2) (map first)) (d/numbers)))
(s/fdef labels :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn labels [] (mapv c/second (d/pairs)))
(into [] (comp (partition-all 2) (map second) (map inc)) (d/numbers))
(into [] (comp (map first) (map inc)) (d/pairs))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 6 "TSP2531"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest interpose-keeps-separators-elements-and-lengths
  (let [r (checked "(interpose 42 [\"a\" \"b\"])
(interpose 42 [\"a\"])
(interpose nil [1 2])
(interpose :sep [])
(interpose :sep nil)
(interpose :sep 42)
(interpose)
(interpose :sep [] :extra)
(interpose :sep [(inc \"bad\")])
(interpose :sep)
(s/fdef labels :args (s/cat :labels (s/coll-of string?)) :ret (s/coll-of string? :kind seq?))
(defn labels [labels] (->> labels (map-indexed (fn [i label] (str i label))) (interpose \" / \")))
(s/fdef bad-labels :args (s/cat :labels (s/coll-of string?)) :ret (s/coll-of string? :kind seq?))
(defn bad-labels [labels] (->> labels (map-indexed (fn [i label] (str i label))) (interpose 42)))")]
    (is (= [[7 "TSP2345"] [8 "TSP2554"] [9 "TSP2554"] [10 "TSP2345"] [15 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of (t/or string? int?) :kind seq? :min-count 3 :max-count 3)"
            "(s/coll-of string? :kind seq? :min-count 1 :max-count 1)"
            "(s/coll-of (s/nilable int?) :kind seq? :min-count 3 :max-count 3)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "[any? :-> fn?]"]
           (mapv #(at r %) [2 3 4 5 6 11])))))

(deftest interpose-keeps-known-positions-and-counts-literal-strings
  (let [result (checked "(first (interpose :separator [\"first\" 7]))
(second (interpose :separator [\"first\" 7]))
(nth (interpose nil [\"first\" 7]) 2)
(second (interpose nil [\"first\" 7]))
(count (interpose :separator \"ab\"))
(count (interpose :separator (int-array 3)))")]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["\"first\"" ":separator" "7" "nil?" "3" "5"]
           (mapv #(at result %) (range 2 8)))))
  (is (= ["first" nil 7] (vec (interpose nil ["first" 7])))))

(deftest interpose-keeps-a-known-prefix-and-guaranteed-separators
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn first-item {:t/sig '[(s/coll-of string? :min-count 1) :-> string?]} [xs]
  (first (interpose 42 xs)))
(defn separator {:t/sig '[(s/coll-of int? :min-count 2) :-> #{:sep}]} [xs]
  (second (interpose :sep xs)))
(defn exact-length {:t/sig '[(s/coll-of int? :kind vector? :count 2) :-> (s/tuple int? #{:sep} int?)]} [xs]
  (into [] (interpose :sep xs)))
(defn taken-prefix {:t/sig '[::tail :-> (s/tuple #{:head} nil? #{\"value\"})]} [xs]
  (into [] (take 3 (interpose nil (concat [:head \"value\"] xs)))))
(defn ranged {:t/sig '[(s/int-in 1 3) ::tail :-> #{:sep \"value\"}]} [i xs]
  (nth (interpose :sep (list* :head \"value\" xs)) i :missing))
(defn literal-string {:t/sig '[:-> #{:sep}]} []
  (second (interpose :sep \"ab\")))
(defn possibly-absent {:t/sig '[(s/coll-of int? :min-count 1) :-> #{:sep}]} [xs]
  (second (interpose :sep xs)))")]
    (is (= [[16 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest concat-combines-element-types-and-length-bounds
  (let [r (checked "(concat)
(concat nil [] [\"sql\"] [1 2])
(clojure.core/concat \"id\" \"\")
(concat (throw (Exception.)) [])
(concat nil 42 [1] :separator)
(s/fdef optional :args (s/cat :xs (s/nilable (s/coll-of int? :kind vector? :min-count 2 :max-count 3))))
(defn optional [xs] (concat xs [\"x\"]))
(s/fdef unbounded :args (s/cat :xs (s/coll-of string? :kind vector? :min-count 1)))
(defn unbounded [xs] (concat xs [\"x\"]))
(s/def ::fragments (s/coll-of string? :kind vector? :min-count 1 :max-count 2))
(s/def ::sql (s/coll-of string? :kind seq? :min-count 3 :max-count 4))
(s/fdef fragments :args (s/cat :acc ::fragments) :ret ::sql)
(defn fragments [acc] (concat acc [\"name\" \",\"]))
(s/fdef bad-content :args (s/cat :acc ::fragments) :ret ::sql)
(defn bad-content [acc] (concat acc [\"name\" 42]))
(s/fdef bad-length :args (s/cat :acc ::fragments) :ret ::sql)
(defn bad-length [acc] (concat acc [\"name\"]))")]
    (is (= [[6 "TSP2345"] [6 "TSP2345"] [16 "TSP2322"] [18 "TSP330-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of (t/or string? int?) :kind seq? :min-count 3 :max-count 3)"
            "(s/coll-of java.lang.Character :kind seq? :min-count 2 :max-count 2)"
            "t/never"]
           (mapv #(at r %) [2 3 4 5])))
    (is (= ["(s/coll-of (t/or int? string?) :kind seq? :min-count 1 :max-count 4)"
            "(s/coll-of string? :kind seq? :min-count 2)"]
           (mapv (fn [[row col]] (main/type-at r "length.clj" row col)) [[8 21] [10 22]])))))

(deftest concat-keeps-ordered-source-positions
  (let [result (checked "(first (concat nil [\"head\" 7] [:tail]))
(nth (concat [:start] [nil 7] [:tail]) 1)
(nth (apply concat [[\"head\"] [7 :tail]]) 1)
(let [join concat] (second (join [:start] [:tail])))
(defn front {:t/sig '[boolean? :-> string?]} [flag]
  (first (concat (if flag [\"left\"] [\"right\" 7]) [:tail])))
(defn next-item {:t/sig '[boolean? :-> #{:tail 7}]} [flag]
  (second (concat (if flag [\"left\"] [\"right\" 7]) [:tail])))
(defn size {:t/sig '[boolean? :-> #{1 3}]} [flag]
  (count (concat (when flag [7 \"extra\"]) [:tail])))
(defn bad {:t/sig '[:-> int?]} []
  (second (concat [42] [:tail])))")]
    (is (= ["\"head\"" "nil?" "7" ":tail"] (mapv #(at result %) (range 2 6))))
    (is (= [[13 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest concat-keeps-a-known-prefix-with-a-variable-tail
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn head {:t/sig '[::tail :-> #{:head}]} [tail]
  (first (concat nil [:head] tail)))
(defn next-item {:t/sig '[::tail :-> nil?]} [tail]
  (second (concat [:head nil] tail)))
(defn exact-index {:t/sig '[::tail :-> #{\"payload\"}]} [tail]
  (nth (concat [:head] [nil \"payload\"] tail) 2 :missing))
(defn drop-head {:t/sig '[::tail :-> #{\"payload\"}]} [tail]
  (first (drop 1 (concat [:head \"payload\"] tail))))
(defn nested {:t/sig '[::tail :-> #{\"payload\"}]} [tail]
  (second (concat [:head] (concat [\"payload\"] tail) [:last])))
(defn spread {:t/sig '[(s/coll-of ::tail :kind vector?) :-> #{:head}]} [chunks]
  (first (apply concat [:head] chunks)))
(defn join-prefixes {:t/sig '[boolean? (s/coll-of keyword? :kind vector?) :-> #{:left :right}]} [left? tail]
  (first (if left? (concat [:left] tail) (concat [:right] tail))))
(defn unknown-before {:t/sig '[::tail :-> #{:head}]} [tail]
  (first (concat tail [:head])))
(defn prepended {:t/sig '[::tail :-> #{:head}]} [tail]
  (first (conj (concat [:head] tail) :new)))")]
    (is (= [[18 "TSP2322"] [20 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest sequence-prefixes-survive-construction-and-slicing
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn from-cons {:t/sig '[::tail :-> #{:head}]} [tail]
  (first (cons :head tail)))
(defn from-list {:t/sig '[::tail :-> nil?]} [tail]
  (second (list* :head nil tail)))
(defn take-prefix {:t/sig '[::tail :-> (s/tuple #{:head} nil?)]} [tail]
  (into [] (take 2 (concat [:head nil \"third\"] tail))))
(defn take-beyond-prefix {:t/sig '[::tail :-> #{:head}]} [tail]
  (first (take 10 (concat [:head] tail))))
(defn take-bounded {:t/sig '[(s/int-in 2 4) ::tail :-> #{:second}]} [n tail]
  (second (take n (list* :first :second :third tail))))
(defn split-prefix {:t/sig '[::tail :-> #{:head}]} [tail]
  (first (first (split-at 4 (cons :head tail)))))
(defn split-tail {:t/sig '[::tail :-> #{\"third\"}]} [tail]
  (first (second (split-at 2 (concat [:head nil \"third\"] tail)))))
(defn split-vector {:t/sig '[::tail :-> (s/tuple #{:head} nil?)]} [tail]
  (first (splitv-at 2 (list* :head nil tail))))
(defn prepend-to-a-taken-prefix
  {:t/sig '[(s/coll-of int? :kind vector? :min-count 1) :-> #{:second}]}
  [tail] (nth (cons :extra (take 3 (list* :first :second tail))) 2))
(defn suffix-is-variable {:t/sig '[::tail :-> #{:head}]} [tail]
  (first (take-last 1 (cons :head tail))))")]
    (is (= [[23 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest group-by-preserves-nonempty-values-and-optional-keys
  (let [r (checked "(s/def ::name string?)
(s/def ::package (s/keys :req-un [::name]))
(s/def ::packages (s/coll-of ::package :kind vector?))
(s/def ::group (s/coll-of ::package :kind vector? :min-count 1))
(s/def ::index (s/map-of string? ::group))
(s/fdef by-name :args (s/cat :packages ::packages) :ret ::index)
(defn by-name [packages] (group-by :name packages))
(s/fdef checked-first :args (s/cat :packages ::packages) :ret (s/nilable ::package))
(defn checked-first [packages]
  (when-let [group (get-in (by-name packages) [\"example\"])]
    (first group)))
(s/fdef unchecked-first :args (s/cat :packages ::packages) :ret ::package)
(defn unchecked-first [packages] (first (get-in (group-by :name packages) [\"example\"])))
(get (group-by (fn [_] :found) nil) :found :missing)
(get (group-by (fn [_] :found) []) :found :missing)")]
    (is (= [[14 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "::package" (main/type-at r "length.clj" 12 5)))
    (is (= [":missing" ":missing"] (mapv #(at r %) [15 16])))))

(deftest comparator-preserves-a-proven-predicate-domain-and-result
  (let [r (checked "(defn lexical? {:t/sig '[string? string? :-> boolean?]} [left right] (neg? (compare left right)))
(defn always {:t/sig '[string? string? :-> #{:ordered}]} [left right] :ordered)
(defn never-ordered {:t/sig '[string? string? :-> false?]} [left right] false)
((comparator always) \"a\" \"b\")
(apply (comparator never-ordered) [\"a\" \"b\"])
(defn bounded {:t/sig '[:-> (s/int-in -1 2)]} [] ((comparator <) 1 2))
(count (sort (comparator lexical?) [\"b\" \"a\"]))
(sorted-set-by (comparator lexical?) \"b\" \"a\")
((comparator lexical?) 1 \"b\")
(sort (comparator lexical?) [1 2])
(sorted-set-by (comparator lexical?) 1 2)
(comparator (throw (Exception.)))
(comparator)
(comparator (fn [_ _] true))
(defn takes-int-comparator {:t/sig '[[int? int? :-> int?] :-> nil?]} [f] nil)
(takes-int-comparator (comparator lexical?))
(defn asymmetric {:t/sig '[string? int? :-> boolean?]} [left right] false)
(comparator asymmetric)
(defn boxed {:t/sig '[string? string? :-> java.lang.Object]} [left right] false)
(defn cannot-assume-truth {:t/sig '[:-> #{-1}]} [] ((comparator boxed) \"a\" \"b\"))")]
    (is (= ["-1" "0" "2" "t/never" "t/unknown" "t/unknown"]
           (mapv #(at r %) [5 6 8 13 15 19])))
    (is (= [[10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"] [14 "TSP2554"] [17 "TSP2345"] [21 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [r (checked "(with-redefs-fn {#'comparator (fn [_] :replacement)} (fn [] nil))
(comparator <)")]
    (is (= "t/unknown" (at r 3))))
  (let [compare-number (comparator <)]
    (is (instance? java.util.Comparator compare-number))
    (is (= [-1 0 1] [(compare-number 1 2) (compare-number 1 1) (compare-number 2 1)])))
  (is (= -1 ((comparator (constantly 0)) :a :b))))

(deftest sort-values-keep-length-and-check-called-key-functions-and-comparators
  (let [r (checked "(first ((comp vec sort) [2 1]))
(first ((partial sort-by count >) [\"a\" \"bbb\"]))
(first (apply sort [[:only]]))
(first ((partial sort-by inc) [:only]))
(second ((partial sort-by :id) [{:id 1}]))
(let [f sort-by] (f 42 []))
(let [f sort] (f 42 []))
(let [f sort] (f 42))
(let [f sort-by] (f 42 [1 2]))
((partial sort-by inc) [\"bad\" \"worse\"])
((partial sort-by identity nil) [1 2])
(let [f sort] (f 42 [1]))
(let [f sort] (f (fn [x] x) [1 2]))
(let [f sort-by] (f :id))
(let [sort identity] (first (sort [:a :b])))")]
    (is (= ["1" "string?" ":only" ":only" "nil?" ":a"]
           (mapv #(at r %) [2 3 4 5 6 16])))
    (is (= [[9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"]
            [13 "TSP2345"] [14 "TSP2554"] [15 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= [19 28] (mapv (comp :col :pos) (take 2 (drop 2 (:diagnostics r))))))
    (is (= [:only] ((partial sort-by inc) [:only])))
    (is (thrown? ClassCastException ((partial sort-by inc) ["a" "b"])))))

(deftest sort-by-preserves-element-types-and-lengths
  (let [r (checked "(sort-by identity > [3 1 2])
(sort-by identity [])
(sort-by identity nil)
(sort-by identity \"ba\")
(sort-by identity 42)
(sort-by identity)
(sort-by identity > [1] :extra)
(sort-by identity (throw (Exception.)) [1])
(sort-by #(inc %) [\"bad\" \"worse\"])
(s/def ::name string?)
(s/def ::tool (s/keys :req-un [::name]))
(s/def ::tools (s/coll-of ::tool :kind vector? :min-count 1 :max-count 3))
(s/def ::ordered (s/coll-of ::tool :kind seq? :min-count 1 :max-count 3))
(s/fdef ordered :args (s/cat :tools ::tools) :ret ::ordered)
(defn ordered [tools] (sort-by :name tools))
(s/fdef first-tool :args (s/cat :tools ::tools) :ret ::tool)
(defn first-tool [tools] (first (sort-by :name tools)))
(s/fdef maybe-first :args (s/cat :tools (s/nilable ::tools)) :ret ::tool)
(defn maybe-first [tools] (first (sort-by :name tools)))")]
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2554"] [10 "TSP2345"] [20 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind seq? :min-count 3 :max-count 3)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of java.lang.Character :kind seq? :min-count 2 :max-count 2)"
            "t/never"]
           (mapv #(at r %) [2 3 4 5 9])))))

(deftest sorting-retains-singletons-and-checks-reachable-comparators
  (let [r (checked "(first (sort [42]))
(first (sort nil [:solo]))
(first (sort-by #(inc %) nil [\"word\"]))
(count (sort 42 []))
(sort 42 [1])
(sort (fn [_] 0) [1 2])
(sort (fn [_ _] \"wrong\") [1 2])
(sort-by identity nil [1 2])
(sort-by (throw (Exception.)) [])
(count (sort-by val > {:high 2 :low 1}))
(defn mixed {:t/sig '[(s/or :single (s/tuple string?) :many (s/tuple int? int?)) :-> any?]} [xs]
  (sort > xs))
(first (sort (fn [x _] (inc x)) [:solo]))
(sort-by (fn ^String [_] 42) [:solo])
(sort (throw (Exception.)) [])")]
    (is (= ["42" ":solo" "\"word\"" "0" "t/never" "2" ":solo" "t/never"]
           (mapv #(at r %) [2 3 4 5 10 11 14 16])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"] [9 "TSP2345"] [15 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (empty? (sort 42 [])))
  (is (= ["word"] (vec (sort-by #(inc %) nil ["word"]))))
  (is (= [:solo] (vec (sort (fn [x _] (inc x)) [:solo]))))
  (is (thrown? ClassCastException (sort 42 [1])))
  (is (thrown? NullPointerException (sort-by identity nil [1 2]))))

(deftest sort-reads-the-collection-in-both-arities
  (let [r (checked "(sort [3 1 2])
(sort > [3 1])
(sort (java.util.Comparator/reverseOrder) [\"b\" \"a\"])
(sort nil)
(sort > 42)
(sort)
(sort > [1] :extra)
(sort (throw (Exception.)) [1])
(s/def ::versions (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(s/def ::ordered (s/coll-of string? :kind seq? :min-count 1 :max-count 3))
(s/fdef ordered :args (s/cat :versions ::versions) :ret ::ordered)
(defn ordered [versions] (sort compare versions))")]
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind seq? :min-count 3 :max-count 3)"
            "(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"
            "(s/coll-of string? :kind seq? :min-count 2 :max-count 2)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "t/never"]
           (mapv #(at r %) [2 3 4 5 9])))))

(deftest reverse-keeps-length-and-reverses-known-positions
  (let [r (checked "(first (reverse [1 \"tail\"]))
(nth (reverse [1 \"tail\"]) 1)
(nth (reverse [1 \"tail\"]) 2 :missing)
(reverse nil)
(reverse [])
(reverse \"ab\")
(reverse 42)
(reverse)
(reverse [1] [])
(reverse (throw (Exception.)))
(s/def ::versions (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(s/def ::output (s/coll-of string? :kind seq? :min-count 1 :max-count 3))
(s/fdef newest-first :args (s/cat :versions ::versions) :ret ::output)
(defn newest-first [versions] (reverse (sort compare versions)))")]
    (is (= [[8 "TSP2345"] [9 "TSP2554"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"tail\"" "1" ":missing"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of java.lang.Character :kind seq? :min-count 2 :max-count 2)"
            "t/never"]
           (mapv #(at r %) [2 3 4 5 6 7 11])))))

(deftest drop-last-trims-length-and-preserves-prefix-positions
  (let [r (checked "(drop-last [1 2 \"tail\"])
(first (drop-last 2 [\"head\" 1 2]))
(nth (drop-last [1 \"head\" :tail]) 1)
(drop-last 3 [\"short\"])
(drop-last 0 [1 2])
(drop-last -1 [1 2])
(drop-last nil)
(drop-last 42)
(drop-last \"bad\" [1])
(drop-last)
(drop-last 2 [] :extra)
(s/def ::input (s/coll-of string? :kind vector? :min-count 2 :max-count 4))
(s/def ::output (s/coll-of string? :kind seq? :min-count 1 :max-count 3))
(s/fdef trim-comma :args (s/cat :fragments ::input) :ret ::output)
(defn trim-comma [fragments] (->> fragments (drop-last)))
(s/fdef trim-n :args (s/cat :n int? :fragments ::input))
(defn trim-n [n fragments] (drop-last n fragments))")]
    (is (= [[9 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"] [12 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"
            "\"head\"" "\"head\""
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"
            "(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"
            "(s/coll-of t/never :kind seq? :max-count 0)"]
           (mapv #(at r %) (range 2 9))))
    (is (= "(s/coll-of string? :kind seq? :max-count 4)"
           (main/type-at r "length.clj" 18 28)))))

(deftest drop-last-with-bounded-amount-keeps-prefix-shape
  (let [result (checked "(s/def ::row (s/tuple #{:head} #{:middle} #{:tail}))
(defn first-item {:t/sig '[::row (s/int-in 1 3) :-> #{:head}]} [items offset]
  (first (drop-last offset items)))
(defn unchanged-tail {:t/sig '[::row (s/int-in -4 1) :-> #{:tail}]} [items offset]
  (nth (drop-last offset items) 2))
(defn wide-prefix {:t/sig '[(s/coll-of string? :kind vector? :min-count 20 :max-count 25) (s/int-in 2 19) :-> (s/coll-of string? :kind seq? :min-count 2 :max-count 23)]} [items offset]
  (drop-last offset items))
(defn wrongly-assume-prefix {:t/sig '[::row (s/int-in 3 6) :-> #{:head}]} [items offset]
  (first (drop-last offset items)))")]
    (is (= [[10 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [:head] (vec (drop-last 2 [:head :middle :tail]))))
  (is (empty? (drop-last 4 [:head :middle :tail]))))

(deftest trimming-a-variable-tail-keeps-guaranteed-prefix-positions
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn fixed {:t/sig '[::tail :-> #{\"kept\"}]} [xs]
  (second (drop-last 1 (list* :head \"kept\" :spare xs))))
(defn small-range {:t/sig '[(s/int-in 0 2) ::tail :-> nil?]} [n xs]
  (nth (drop-last n (list* :head nil :spare xs)) 1 :missing))
(defn wide-range {:t/sig '[(s/int-in 2 19) (s/coll-of int? :min-count 20) :-> #{\"kept\"}]} [n xs]
  (second (drop-last n (list* :head \"kept\" xs))))
(defn maybe-empty {:t/sig '[::tail :-> (s/nilable #{:head})]} [xs]
  (first (butlast (cons :head xs))))
(defn exact-output {:t/sig '[(s/coll-of int? :min-count 1) :-> (s/tuple #{:head} nil?)]} [xs]
  (into [] (drop-last (take 3 (list* :head nil xs)))))
(defn ranged-index {:t/sig '[(s/int-in 0 2) ::tail :-> (s/nilable #{:head})]} [i xs]
  (nth (butlast (list* :head nil :spare xs)) i :missing))
(defn unknown-size {:t/sig '[number? ::tail :-> #{:head}]} [n xs]
  (first (drop-last n (cons :head xs))))")]
    (is (= [[16 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest mapv-keeps-the-shortest-input-length
  (let [r (checked "(mapv inc [1 2])
(mapv + [1 2 3] [4 5])
(mapv (fn [a b c d] (str a b c d)) [1 2] [3] [4 5] [6 7])
(mapv inc nil)
(mapv vector [] [\"unused\"])
(mapv identity (throw (Exception.)))
(mapv identity 42)
(mapv identity)
(mapv inc [\"bad\"])
(s/def ::name string?)
(s/def ::package (s/keys :req-un [::name]))
(s/def ::packages (s/coll-of ::package :kind vector? :min-count 1 :max-count 3))
(s/def ::names (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(s/fdef names :args (s/cat :packages ::packages) :ret ::names)
(defn names [packages] (mapv :name packages))
(s/fdef first-name :args (s/cat :packages ::packages) :ret string?)
(defn first-name [packages] (first (mapv :name packages)))
(s/fdef cap :args (s/cat :xs (s/coll-of int?)))
(defn cap [xs] (mapv + xs [1 2]))")]
    (is (= [[8 "TSP2345"] [9 "TSP2554"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of string? :kind vector? :min-count 1 :max-count 1)"
            "(s/coll-of t/never :kind vector? :max-count 0)"
            "(s/coll-of t/never :kind vector? :max-count 0)"
            "t/never"]
           (mapv #(at r %) (range 2 8))))
    (is (= "(s/coll-of int? :kind vector? :max-count 2)"
           (main/type-at r "length.clj" 20 16)))))

(deftest map-infers-sequence-length-and-transducer-arity
  (let [r (checked "(map inc [1 2])
(map str [1 2 3] [4])
(map str nil)
(map str)
(map)
(map identity 42)
(s/fdef limited :args (s/cat :xs (s/coll-of int?)))
(defn limited [xs] (map + xs [1 2]))")]
    (is (= [[6 "TSP2554"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"
            "(s/coll-of string? :kind seq? :min-count 1 :max-count 1)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "[any? :-> fn?]"]
           (mapv #(at r %) (range 2 6))))
    (is (= "(s/coll-of int? :kind seq? :max-count 2)"
           (main/type-at r "length.clj" 9 20)))))

(deftest filterv-keeps-an-upper-bound-and-allows-empty-results
  (let [r (checked "(filterv some? [nil 2 3])
(filterv string? [1 2])
(filterv some? nil)
(filterv some? 42)
(filterv some?)
(s/def ::file string?)
(s/def ::migration (s/keys :req-un [::file]))
(s/def ::migrations (s/coll-of ::migration :kind vector? :min-count 1 :max-count 3))
(s/def ::selected (s/coll-of ::migration :kind vector? :max-count 3))
(s/fdef select-file :args (s/cat :file string? :migrations ::migrations) :ret ::selected)
(defn select-file [file migrations] (filterv #(= file (:file %)) migrations))
(s/fdef unchecked-first :args (s/cat :file string? :migrations ::migrations) :ret ::migration)
(defn unchecked-first [file migrations] (first (filterv #(= file (:file %)) migrations)))")]
    (is (= [[5 "TSP2345"] [6 "TSP2554"] [14 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of #{2 3} :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of t/never :kind vector? :max-count 0)"
            "(s/coll-of t/never :kind vector? :max-count 0)"]
           (mapv #(at r %) [2 3 4])))))

(deftest filter-and-remove-preserve-sequential-results-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::input (s/coll-of string? :kind vector?))
(s/def ::output (s/coll-of string? :kind sequential?))
(s/fdef filtered :args (s/cat :xs ::input) :ret ::output)
(defn filtered [xs] (filter seq xs))
(s/fdef without-empty :args (s/cat :xs ::input))
(defn without-empty [xs] (remove empty? xs))
(s/fdef needs-seq :args (s/cat :xs sequential?) :ret int?)
(defn needs-seq [_] 0)
(s/fdef needs-vector :args (s/cat :xs vector?) :ret int?)
(defn needs-vector [xs] (count xs))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/needs-seq (a/filtered [\"\" \"ok\"]))
(a/needs-seq (a/without-empty [\"\" \"ok\"]))
(a/needs-seq (filter seq []))
(a/needs-vector (a/without-empty [\"ok\"]))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest filter-and-remove-keep-the-upper-bound-and-narrow-elements
  (let [r (checked "(filter some? [nil 2 3])
(remove nil? [nil 2 3])
(filter string? [1 2])
(remove nil? [nil nil])
(filter some?)
(remove nil?)
(filter some? 42)
(remove)")]
    (is (= [[8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of #{2 3} :kind seq? :min-count 2 :max-count 2)"
            "(s/coll-of #{2 3} :kind seq? :min-count 2 :max-count 2)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "(s/coll-of t/never :kind seq? :max-count 0)"
            "[any? :-> fn?]" "[any? :-> fn?]"]
           (mapv #(at r %) (range 2 8))))))

(deftest filtering-keeps-order-and-bounds-for-possible-results
  (let [r (checked "(count (filterv some? [nil 2 false 3]))
(second (remove nil? [nil false nil \"last\"]))
(nth (filter string? [1 \"only\"]) 1)
(count (filter (constantly false) [1 2 3]))
(defn first-match {:t/sig '[(s/tuple (t/or #{:skip} #{\"maybe\"}) #{\"always\"} int?) :-> #{\"maybe\" \"always\"}]} [items]
  (first (filterv string? items)))
(defn many-options {:t/sig '[(s/tuple (s/nilable string?) (s/nilable string?) (s/nilable string?) (s/nilable string?) string? int?)
                            :-> (s/coll-of string? :kind seq? :min-count 1 :max-count 5)]} [items]
  (filter string? items))
(filterv (fn [x] (pos? x)) [0 \"still tested\"])
(filterv (throw (Exception.)) [])")]
    (is (= [[4 "TSP330-02"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["3" "\"last\"" "0" "t/never"] (mapv #(at r %) [2 3 5 12]))))
  (is (= [2 false 3] (filterv some? [nil 2 false 3])))
  (is (= [false "last"] (vec (remove nil? [nil false nil "last"]))))
  (is (= ["always" "maybe"]
         (mapv #(first (filterv string? [% "always" 2])) [:skip "maybe"]))))

(deftest into-vectors-adds-length-bounds
  (let [r (checked "(into [] [1 2])
(into [1] [\"one\"])
(into [] \"ab\")
(first (into [] nil))
(into [1] (throw (Exception.)))
(into #{} [1 1])
(s/def ::parts (s/coll-of string? :kind vector? :min-count 1 :max-count 2))
(s/def ::tail (s/coll-of string? :kind seq? :min-count 2 :max-count 3))
(s/def ::result (s/coll-of string? :kind vector? :min-count 3 :max-count 5))
(s/fdef append-parts :args (s/cat :parts ::parts :tail ::tail) :ret ::result)
(defn append-parts [parts tail] (into parts tail))
(s/fdef append-fragments :args (s/cat :parts ::parts) :ret ::result)
(defn append-fragments [parts] (into [] (concat parts [\"name\" \",\"])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of (t/or int? string?) :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of java.lang.Character :kind vector? :min-count 2 :max-count 2)"
            "nil?" "t/never" "(s/coll-of int? :kind set?)"]
           (mapv #(at r %) (range 2 8))))))

(deftest into-transducer-results-retain-collection-bounds
  (let [r (checked "(into [0] (take 1) [10 20])
(into #{0} (map (fn [_] 0)) [10 20])
(into nil (map inc) [10 20])
(into nil (take 0) [10 20])
(into [0] cat [[1 2]])
(first (into [0] (filter (fn [_] false)) [10 20]))
(nth (into [] (take 1) [10 20]) 1)
(nth (into [0] (interpose 0) [10 20]) 4)
(s/def ::input (s/coll-of int? :kind seq? :min-count 1 :max-count 2))
(s/def ::result (s/coll-of int? :kind seq? :min-count 1 :max-count 3))
(s/fdef prepend :args (s/cat :items ::input) :ret ::result)
(defn prepend [items] (into items (take 1) [10 20]))
(into [0] identity [10 20])
(defn maybe-prepend {:t/sig '[[int? :-> boolean?] :-> any?]} [keep?]
  (into nil (filter keep?) [10 20]))")
        ds (:diagnostics r)]
    (is (= [[8 "TSP330-02"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= "(s/coll-of int? :kind vector? :min-count 3 :max-count 3)" (at r 14)))
    (is (= "(s/nilable (s/coll-of int? :kind seq? :min-count 1 :max-count 2))"
           (main/type-at r "length.clj" 16 3)))
    (is (= ["(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of (t/or 0 int?) :kind set? :min-count 1 :max-count 3)"
            "(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"
            "nil?"
            "(s/coll-of int? :kind vector? :min-count 3 :max-count 3)"
            "0"]
           (mapv #(at r %) (range 2 8))))))

(deftest into-transducer-bounds-use-specs-from-another-namespace
  (let [api (parse/parse-string
             "growth.clj"
             "(ns growth (:require [clojure.spec.alpha :as s]))
(s/fdef pair :args (s/cat) :ret (s/coll-of int? :kind vector? :min-count 2 :max-count 2))
(defn pair [] [10 20])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [growth :as g] [clojure.spec.alpha :as s]))
(s/fdef prefix :args (s/cat) :ret (s/coll-of int? :kind vector? :min-count 1 :max-count 2))
(defn prefix [] (into [0] (take 1) (g/pair)))
(s/fdef items :args (s/cat) :ret (s/coll-of int? :kind set? :min-count 1 :max-count 3))
(defn items [] (into #{0} (map inc) (g/pair)))
(nth (into [] (take 1) (g/pair)) 1)
(nth (into [0] (interpose 0) (g/pair)) 4)")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 6 "TSP330-02"] ["client.clj" 7 "TSP330-02"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest vec-keeps-bounds-and-known-positions
  (let [r (checked "(vec nil)
(vec #{1 2})
(vec \"ab\")
(get (vec (reverse [1 \"tail\"])) 0)
(get (vec (drop-last [1 nil :tail])) 1 :missing)
(vec (throw (Exception.)))
(vec 42)
(vec)
(vec [] [])
(s/def ::input (s/coll-of string? :kind vector? :min-count 2 :max-count 4))
(s/def ::result (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(s/fdef trim-fragments :args (s/cat :parts ::input) :ret ::result)
(defn trim-fragments [parts] (-> parts drop-last vec))")]
    (is (= [[8 "TSP2345"] [9 "TSP2554"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of t/never :kind vector? :max-count 0)"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of java.lang.Character :kind vector? :min-count 2 :max-count 2)"
            "\"tail\"" "nil?" "t/never"]
           (mapv #(at r %) (range 2 8))))))

(deftest sequence-tails-check-inputs-and-arity
  (let [r (checked "(s/fdef needed :args (s/cat :xs (s/coll-of int? :kind seq? :min-count 1)) :ret int?)
(defn needed [xs] (count xs))
(needed (seq [1]))
(needed (next [1 2]))
(seq nil)
(next [1])
(rest nil)
(next (throw (Exception.)))
(seq 42)
(next :wrong)
(rest false)
(seq)
(clojure.core/rest [] :extra)")]
    (is (= [[10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"] [13 "TSP2554"] [14 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["nil?" "nil?" "(s/coll-of t/never :kind seq? :max-count 0)" "t/never"]
           (mapv #(at r %) [6 7 8 9])))))

(deftest take-preserves-the-selected-prefix-and-its-bounds
  (let [r (checked "(first (take 1 [\"word\" 2]))
(first (take 0 42))
(first (take 0.5 [\"one\" :two]))
(take 2 [1 2 3])
(inc (first (take 1 [\"word\" 2])))
(take \"invalid\" [1])
(take 1 42)
(take)")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"word\"" "nil?" "\"one\"" "(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"]
           (mapv #(at r %) (range 2 6))))))

(deftest sequence-slices-refine-bounded-integer-amounts
  (let [result (checked "(s/def ::row (s/tuple #{:head} #{:middle} #{:tail}))
(defn prefix-start {:t/sig '[::row (s/int-in 1 3) :-> #{:head}]} [items amount]
  (first (take amount items)))
(defn suffix-start {:t/sig '[::row (s/int-in 1 3) :-> #{:middle :tail}]} [items amount]
  (first (drop amount items)))
(defn last-items {:t/sig '[::row (s/int-in 1 3) :-> #{:middle :tail}]} [items amount]
  (first (take-last amount items)))
(defn maybe-last {:t/sig '[::row (s/int-in 0 2) :-> (s/nilable (s/coll-of #{:tail} :kind seq? :count 1))]} [items amount]
  (take-last amount items))
(defn wide-prefix {:t/sig '[(s/coll-of string? :kind vector? :min-count 20 :max-count 25) (s/int-in 2 19) :-> (s/coll-of string? :kind seq? :min-count 2 :max-count 18)]} [items amount]
  (take amount items))
(defn wide-tail {:t/sig '[(s/coll-of string? :kind vector? :min-count 20 :max-count 25) (s/int-in 2 19) :-> (s/coll-of string? :kind seq? :min-count 2 :max-count 23)]} [items amount]
  (drop amount items))
(defn nonpositive {:t/sig '[(s/int-in -5 1) :-> #{0}]} [amount]
  (count (take amount 42)))
(defn empty-tail {:t/sig '[::row (s/int-in 3 10) :-> #{0}]} [items amount]
  (count (drop amount items)))")
        trusted (checked "(take #_(t/cast (s/int-in -5 1)) (identity -2) 42)")
        take-type (some (fn [{:keys [pos type]}]
                          (when (= [2 1] ((juxt :row :col) pos)) type))
                        (:types trusted))]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= :cast (t/assumption take-type))))
  (is (empty? (take -2 42)))
  (is (nil? (take-last 0 [1]))))

(deftest drop-keeps-the-selected-tail-and-its-bounds
  (let [r (checked "(first (drop 1 [1 \"word\" :tail]))
(first (drop 0.5 [:first :second]))
(first (drop 8 [1]))
(first (drop 2 [:gone 1 2 3]))
(inc (first (drop 1 [2 \"word\"])))
(drop 0 42)
(drop 1 [] :extra)")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"word\"" ":second" "nil?" "2"]
           (mapv #(at r %) (range 2 6))))))

(deftest nthrest-preserves-the-source-at-zero-and-known-positions-after-skipping
  (let [r (checked "(nthrest nil 0)
(nthrest 42 -1)
(first (nthrest [1 \"word\"] 0.5))
(first (nthrest [1] 2))
(inc (first (nthrest [1 \"word\"] 1)))
(nthrest 42 1)
(nthrest [] :invalid)
(nthrest [])
(nthrest 42 1.5)")]
    (is (= ["nil?" "42" "\"word\"" "nil?"]
           (mapv #(at r %) (range 2 6))))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= 42 (nthrest 42 -1)))
  (is (thrown? IllegalArgumentException (nthrest 42 1.5))))

(deftest nthnext-sequences-at-zero-and-returns-nil-when-the-tail-is-empty
  (let [r (checked "(first (nthnext [1 \"word\"] 1))
(nthnext [1] 1)
(nthnext [] 0)
(nthnext nil :unused)
(first (nthnext \"ab\" 0))
(inc (first (nthnext [1 \"word\"] 1)))
(nthnext 42 0)
(nthnext [] :invalid)
(nthnext [])")]
    (is (= ["\"word\"" "nil?" "nil?" "nil?" "java.lang.Character"]
           (mapv #(at r %) (range 2 7))))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (nil? (nthnext nil :unused)))
  (is (thrown? ClassCastException (nthnext [] :invalid))))

(deftest nthrest-and-nthnext-preserve-bounded-offset-results
  (let [result (checked "(s/def ::row (s/tuple #{:head} #{:middle} #{:tail}))
(defn keep-scalar {:t/sig '[(s/int-in -3 1) :-> #{:original}]} [offset]
  (nthrest :original offset))
(defn maybe-keep-scalar {:t/sig '[(s/int-in 0 2) :-> #{:original}]} [offset]
  (nthrest :original offset))
(defn rest-label {:t/sig '[::row (s/int-in 1 3) :-> #{:middle :tail}]} [items offset]
  (first (nthrest items offset)))
(defn rest-with-zero {:t/sig '[::row (s/int-in 0 2) :-> #{:head :middle}]} [items offset]
  (first (nthrest items offset)))
(defn next-label {:t/sig '[::row (s/int-in 1 3) :-> #{:middle :tail}]} [items offset]
  (first (nthnext items offset)))
(defn exhausted {:t/sig '[::row (s/int-in 3 8) :-> nil?]} [items offset]
  (nthnext items offset))
(defn maybe-tail {:t/sig '[::row (s/int-in 2 5) :-> (s/nilable #{:tail})]} [items offset]
  (first (nthnext items offset)))
(defn must-skip-scalar {:t/sig '[(s/int-in 1 3) :-> any?]} [offset]
  (nthrest :original offset))")]
    (is (= [[18 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (vector? (nthrest [:head :middle :tail] 0)))
  (is (= [:tail nil nil] (mapv #(first (nthnext [:head :middle :tail] %)) [2 3 4]))))

(deftest nth-applies-known-string-and-array-lengths
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/and string? #(= 2 (count %))))
(s/fdef second-char :args (s/cat :text ::pair) :ret char?)
(defn second-char [text] (nth text 1 nil))
(s/fdef second-number :ret int?)
(defn second-number [] (nth (int-array [3 4]) 1 nil))
(s/fdef absent :ret #{:missing})
(defn absent [] (nth \"a\" 1 :missing))
(s/fdef nil-case :ret #{:missing})
(defn nil-case [] (nth nil 99 :missing))
(defn outside-string [] (nth \"😀\" 2))
(defn outside-array [] (nth (int-array [3 4]) 2))
(s/fdef require-missing :args (s/cat :value #{:missing}) :ret keyword?)
(defn require-missing [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/second-char \"😀\")
(a/second-number)
(a/require-missing (a/absent))
(a/require-missing (a/nil-case))
(a/require-missing (nth (int-array [3 4]) 2 :missing))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 11 "TSP330-02"] ["api.clj" 12 "TSP330-02"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest vector-writes-preserve-finite-index-alternatives
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef edit :args (s/cat :index #{0 1}))
(defn edit [index] (assoc [7 \"old\"] index :changed))
(s/fdef updated :args (s/cat :index #{0 1}))
(defn updated [index] (update [7 \"old\"] index (constantly :changed)))
(s/fdef accept :args (s/cat :value (s/or :left (s/tuple keyword? string?) :right (s/tuple int? keyword?))) :ret keyword?)
(defn accept [_] :ok)
(s/fdef fixed :args (s/cat :value (s/tuple int? string?)) :ret keyword?)
(defn fixed [_] :ok)
(s/fdef bad :args (s/cat :index #{0 2}))
(defn bad [index] (assoc [7] index 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/edit 0))
(a/accept (a/updated 1))
(a/fixed (a/edit 0))
(a/accept (apply assoc [[7 \"old\"] (if (System/getProperty \"branch\") 0 1) :changed]))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 11 "TSP330-02"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest vector-update-keeps-the-read-and-written-position-correlated
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::row (s/tuple int? string?))
(s/fdef accept :args (s/cat :row ::row) :ret keyword?)
(defn accept [_] :ok)
(s/fdef unchanged :args (s/cat :row ::row :index #{0 1}))
(defn unchanged [row index] (update row index identity))
(s/fdef changed :args (s/cat :row ::row :index #{0 1}))
(defn changed [row index] (update row index (fn [x] (if (string? x) (str x \"!\") (inc x)))))
(s/fdef wrong :args (s/cat :row ::row :index #{0 1}))
(defn wrong [row index] (update row index inc))
(s/fdef wrong-result :args (s/cat :row ::row :index #{0 1}))
(defn wrong-result [row index] (update row index (constantly 0)))
(s/fdef spread :args (s/cat :row ::row :index #{0 1}))
(defn spread [row index] (apply update [row index identity]))
(s/def ::single (s/or :numeric (s/tuple int?) :text (s/tuple string?)))
(s/fdef single :args (s/cat :row ::single) :ret keyword?)
(defn single [_] :ok)
(s/fdef keep-single :args (s/cat :row ::single))
(defn keep-single [row] (update row 0 identity))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/unchanged [1 \"x\"] 0))
(a/accept (a/changed [1 \"x\"] 1))
(a/accept (a/wrong-result [1 \"x\"] 1))
(a/accept (a/spread [1 \"x\"] 1))
(a/single (a/keep-single [\"x\"]))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 10 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest vector-path-writes-preserve-neighboring-items-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/tuple int? string?))
(s/def ::config (s/keys :req-un [::pair]))
(s/fdef trim-label :args (s/cat :settings ::config))
(defn trim-label [settings] (update-in settings [:pair 1] subs 1))
(s/fdef trim-spread :args (s/cat :settings ::config))
(defn trim-spread [settings] (apply update-in [settings [:pair 1] subs 1]))
(defn appended [] (assoc-in [7] [1 :label] \"new\"))
(s/def ::label string?)
(s/fdef accept :args (s/cat :items (s/tuple int? (s/keys :req-un [::label]))) :ret string?)
(defn accept [[_ opts]] (:label opts))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (get-in (a/trim-label {:pair [7 \"word\"]}) [:pair 1]) 0)
(subs (get-in (a/trim-spread {:pair [7 \"word\"]}) [:pair 1]) 0)
(a/accept (a/appended))
(subs (get-in (a/trim-label {:pair [7 \"word\"]}) [:pair 0]) 0)
(update-in {:pair [7 \"wrong\"]} [:pair 1] inc)
(assoc-in [7] [2 :label] \"out\")")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= {:pair [7 "ord"]} (update-in {:pair [7 "word"]} [:pair 1] subs 1)))
  (is (= [7 {:label "new"}] (assoc-in [7] [1 :label] "new"))))

(deftest vector-update-checks-callbacks-and-preserves-known-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef parts :args (s/cat :items (s/tuple int? string?)))
(defn parts [items] (update items 1 subs 1))
(defn append-one [] (update [7] 1 (fn [old] (if (nil? old) \"new\" (subs old 0)))))
(defn applied [] (apply update [[7 \"word\"] 1 subs 1]))
(s/fdef accept :args (s/cat :items (s/tuple int? string?)) :ret string?)
(defn accept [[_ label]] label)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/parts [7 \"word\"]))
(a/accept (a/append-one))
(a/accept (a/applied))
(update [7 \"wrong\"] 1 inc)
(update [7] 2 (constantly \"out of range\"))
(assoc [7] -1 \"out of range\")
(nth (a/append-one) 2)
(a/accept (update [7] 4294967297N (constantly \"new\")))
(a/accept (assoc [7 \"old\"] 4294967297N \"new\"))
(update [7] 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[5 "TSP2345"] [6 "TSP330-02"] [7 "TSP330-02"] [8 "TSP330-02"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= [7 "ord"] (update [7 "word"] 1 subs 1)))
  (is (= [7 "new"] (update [7] 4294967297N (fn [previous] (when (nil? previous) "new")))))
  (is (thrown? IndexOutOfBoundsException (update [7] 2 (constantly "out of range")))))

(deftest partition-checks-complete-sequence-groups-and-reachable-padding
  (let [r (checked "(defn accepts-seq {:t/sig '[(s/coll-of int? :kind seq?) :-> nil?]} [xs] nil)
(accepts-seq (first (partition 2 [1 2 :extra])))
(inc (second (first (partition 2 [1 \"bad\" :tail]))))
(nth (partition 2 [1]) 0)
(count (partition 2 1 [1 2 3]))
(subs (second (last (partition 2 1 [\"end\"] [1 2 :tail]))) 0)
(inc (second (last (partition 2 1 [\"end\"] [1 2 :tail]))))
(partition 2 42)
(partition 2)
(first (partition 2 2 42 [7 \"complete\"]))
(first (partition 2 2 42 [7]))
(nth (first (partition 0 1 [1 2])) 0)
(count (first (partition 3 3 nil [1])))
(defn bounded {:t/sig '[(s/int-in 2 4) :-> (s/nilable string?)]} [width]
  (first (nth (partition width 1 [1 \"ready\" :tail]) 1 nil)))")]
    (is (= [[4 "TSP2345"] [5 "TSP330-02"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"]
            [12 "TSP2345"] [13 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["2" "1"] (mapv #(at r %) [6 14]))))
  (is (= [[1 2] [2 :tail] [:tail "end"]] (mapv vec (partition 2 1 ["end"] [1 2 :tail]))))
  (is (instance? clojure.lang.LazySeq (first (partition 2 [1 2 :extra]))))
  (is (thrown? IllegalArgumentException (second (first (partition 2 2 42 [7]))))))

(deftest partition-family-checks-fixed-apply-tails-and-respects-rebinding
  (let [r (checked "(second (first (apply partition [2 [1 \"ready\" :extra]])))
(first (second (apply partition-all 2 1 [[1 \"ready\" :extra]])))
(first (second (apply partitionv 2 [1 [1 \"ready\" :extra]])))
(nth (first (apply partitionv-all 2 [[1 \"ready\" :extra]])) 1)
(inc (second (first (apply partition [2 [1 \"bad\"]]))))
(apply partition [2])
(apply partition [2 42])
(let [groups partition] (second (first (groups 2 [1 \"aliased\"]))))
(let [groups partition-all] (last (first (apply groups [2 [1 \"aliased\"]]))))
(let [groups partitionv] (inc (second (first (groups 2 [1 \"bad\"])))))")
        rebound (checked "(partition 2 [1 2 3])
(apply partition [2 [1 2 3]])
(with-redefs [partition (fn [& _] :changed)] (partition 2 []))
(let [partition (fn [_ _] :local)] (partition 2 []))")]
    (is (= ["\"ready\"" "\"ready\"" "\"ready\"" "\"ready\"" "\"aliased\"" "\"aliased\""]
           (mapv #(at r %) [2 3 4 5 9 10])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [[3 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics rebound)))
        (pr-str (:diagnostics rebound)))
    (is (= ["t/unknown" "t/unknown" ":local"] (mapv #(at rebound %) [2 3 5])))))

(deftest partitionv-padding-preserves-positions-and-requires-seq-only-when-used
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef padded :args (s/cat :items (s/tuple int?)))
(defn padded [items] (partitionv 2 2 [\"pad\"] items))
(s/fdef pair :args (s/cat :item (s/tuple int? string?)) :ret string?)
(defn pair [[_ label]] label)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/pair (first (a/padded [7])))
(a/pair (first (partitionv 2 2 [:wrong] [7])))
(a/pair (first (partitionv 2 2 nil [7])))
(a/pair (first (partitionv 2 2 42 [7 \"complete\"])))
(first (partitionv 2 2 42 [7]))
(nth (a/padded [7]) 1)
(subs (second (last (partitionv 2 1 [\"end\"] [1 2 :tail]))) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[3 "TSP2345"] [4 "TSP330-01"] [6 "TSP2345"] [7 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= [[7 "complete"]] (vec (partitionv 2 2 42 [7 "complete"]))))
  (is (= [[7]] (vec (partitionv 2 2 nil [7]))))
  (is (thrown? IllegalArgumentException (first (partitionv 2 2 42 [7])))))

(deftest partitionv-keeps-only-complete-vector-groups
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef chunks :args (s/cat :items (s/tuple int? string? keyword?)))
(defn chunks [items] (partitionv 2 items))
(s/fdef pair :args (s/cat :item (s/tuple int? string?)) :ret string?)
(defn pair [[_ label]] label)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/pair (first (a/chunks [1 \"ready\" :tail])))
(nth (a/chunks [1 \"ready\" :tail]) 1)
(a/pair (second (partitionv 2 1 [1 \"ready\" :tail])))
(partitionv 2 42)
(partitionv 2)
(nth (partitionv 2 (list :lonely)) 0)
(nth (first (partitionv 0 1 [1 2])) 0)
(nth (partitionv -1 1 [1 2]) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[3 "TSP330-02"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"]
            [7 "TSP330-02"] [8 "TSP330-02"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= [[1 "ready"]] (vec (partitionv 2 [1 "ready" :tail]))))
  (is (= [[1 "ready"] ["ready" :tail]] (vec (partitionv 2 1 [1 "ready" :tail])))))

(deftest partitionv-uses-bounded-widths-and-steps-for-complete-groups
  (let [r (checked "(s/def ::source (s/coll-of int? :kind vector? :min-count 20 :max-count 25))
(defn wide-explicit {:t/sig '[::source (s/int-in 2 11) (s/int-in 2 19) :-> any?]} [items width step]
  (partitionv width step items))
(defn wide-shared {:t/sig '[(s/coll-of int? :kind vector? :count 24) (s/int-in 2 12) :-> any?]} [items width]
  (partitionv width items))
(defn too-wide {:t/sig '[(s/int-in 2147483638 2147483648) :-> any?]} [width]
  (partitionv width [:a :b :c :d :e]))
(defn overlapping {:t/sig '[(s/tuple int? string? keyword?) (s/int-in 2 4) :-> (s/nilable string?)]} [items width]
  (first (nth (partitionv width 1 items) 1 nil)))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of (s/coll-of int? :kind vector? :min-count 2 :max-count 10) :kind seq? :min-count 1 :max-count 12)"
            "(s/coll-of (s/coll-of int? :kind vector? :min-count 2 :max-count 11) :kind seq? :min-count 2 :max-count 12)"
            "(s/coll-of t/never :kind seq? :max-count 0)"]
           (mapv #(main/type-at r "length.clj" % 3) [4 6 8]))))
  (is (= ["ready" nil]
         (mapv #(first (nth (partitionv % 1 [1 "ready" :tail]) 1 nil)) [2 3]))))

(deftest partitionv-all-keeps-exact-group-positions-and-transducer-bounds
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef chunks :args (s/cat :items (s/tuple int? string? keyword?)))
(defn chunks [items] (partitionv-all 2 items))
(s/fdef head :args (s/cat :item (s/tuple int? string?)) :ret string?)
(defn head [[_ label]] label)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/head (first (a/chunks [1 \"ready\" :tail])))
(inc (first (second (a/chunks [1 \"ready\" :tail]))))
(nth (into [] (partitionv-all 2) [1 \"ready\" :tail]) 2)
(partitionv-all 2 42)
(partitionv-all 2 1 [] 17)
(a/head (first (partitionv-all 2 1 [1 \"ready\" :tail])))
(a/head (second (partitionv-all 2 1 [1 \"ready\" :tail])))
(nth (first (partitionv-all 0 1 [1 2])) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[3 "TSP2345"] [4 "TSP330-02"] [5 "TSP2345"] [6 "TSP2554"] [8 "TSP2345"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= [[1 "ready"] ["ready" :tail] [:tail]] (vec (partitionv-all 2 1 [1 "ready" :tail]))))
  (is (= [[1 "ready"] [:tail]] (into [] (partitionv-all 2) [1 "ready" :tail]))))

(deftest splitv-at-keeps-the-prefix-vector-and-tail-positions-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef parts :args (s/cat :items (s/tuple int? string? keyword?)))
(defn parts [items] (splitv-at 2 items))
(s/fdef head :args (s/cat :head (s/tuple int? string?)) :ret string?)
(defn head [[_ label]] label)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/head (first (a/parts [1 \"ready\" :tail])))
(inc (first (second (a/parts [1 \"ready\" :tail]))))
(a/head (second (a/parts [1 \"ready\" :tail])))
(splitv-at 0 42)
(splitv-at 1)
(nth (first (splitv-at 1 [1 \"ready\"])) 1)
(subs (first (second (splitv-at 0 [\"ok\"]))) 0)
(inc (first (first (splitv-at 0.5 [1 \"ready\"]))))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"] [7 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [[prefix tail] (splitv-at 2 [1 "ready" :tail])]
    (is (= [true true [1 "ready"] [:tail]] [(vector? prefix) (seq? tail) prefix (vec tail)])))
  (is (thrown? IllegalArgumentException (splitv-at 0 42))))

(deftest split-at-keeps-the-positions-in-both-parts
  (let [r (checked "(let [[head tail] (split-at 1 [1 \"word\"])] (str (first head) (str/upper-case (first tail))))
(first (second (split-at 0 [\"whole\"])))
(first (first (split-at 8 [\"whole\"])))
(first (second (split-at 8 [\"whole\"])))
(inc (first (second (split-at 1 [1 \"word\"]))))
(split-at 1 42)
(split-at 1)")]
    (is (= ["[:string {:min 1}]" "\"whole\"" "\"whole\"" "nil?"]
           (mapv #(at r %) (range 2 6))))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [[1] ["word"]] (mapv vec (split-at 1 [1 "word"]))))
  (is (thrown? IllegalArgumentException (first (second (split-at 1 42))))))

(deftest split-keeps-positions-and-lengths-for-bounded-offsets
  (let [result (checked "(s/def ::row (s/tuple #{:head} #{:middle} #{:tail}))
(defn first-item {:t/sig '[::row (s/int-in 1 3) :-> #{:head}]} [items offset]
  (first (first (split-at offset items))))
(defn prefix {:t/sig '[::row (s/int-in 1 3) :-> (s/or :one (s/tuple #{:head}) :two (s/tuple #{:head} #{:middle}))]} [items offset]
  (first (splitv-at offset items)))
(defn tail {:t/sig '[::row (s/int-in 1 3) :-> (s/coll-of #{:middle :tail} :kind seq? :min-count 1 :max-count 2)]} [items offset]
  (second (split-at offset items)))
(defn wide-prefix {:t/sig '[(s/coll-of string? :kind vector? :min-count 20 :max-count 25) (s/int-in 2 19) :-> (s/coll-of string? :kind seq? :min-count 2 :max-count 18)]} [items offset]
  (first (split-at offset items)))
(defn wide-tail {:t/sig '[(s/coll-of string? :kind vector? :min-count 20 :max-count 25) (s/int-in 2 19) :-> (s/coll-of string? :kind seq? :min-count 2 :max-count 23)]} [items offset]
  (second (split-at offset items)))
(defn nonpositive {:t/sig '[::row (s/int-in -4 1) :-> #{:head}]} [items offset]
  (first (second (split-at offset items))))
(defn wrongly-assume-tail {:t/sig '[::row (s/int-in 2 5) :-> #{:tail}]} [items offset]
  (first (second (split-at offset items))))")]
    (is (= [[16 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [[:head :middle :tail] []] (mapv vec (split-at 4 [:head :middle :tail]))))
  (is (= [[] [:head :middle :tail]] (mapv vec (split-at -2 [:head :middle :tail])))))

(deftest split-with-keeps-both-sides-of-the-first-rejected-element
  (let [r (checked "(first (first (split-with number? [1 \"word\" 2])))
(first (second (split-with number? [1 \"word\" 2])))
(second (second (split-with number? [1 \"word\" 2])))
(first (second (split-with :unused [])))
(inc (first (second (split-with number? [1 \"word\" 2]))))
(split-with inc 42)
(split-with number?)")]
    (is (= ["1" "\"word\"" "2" "nil?"]
           (mapv #(at r %) (range 2 6))))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [[1] ["word" 2]] (mapv vec (split-with number? [1 "word" 2]))))
  (is (thrown? ClassCastException (inc (first (second (split-with number? [1 "word" 2])))))))

(deftest take-nth-keeps-strided-positions-and-counts
  (let [r (checked "(second (take-nth 2 [1 :skip \"word\"]))
(take-nth 2 [1 2 3 4 5])
(first (take-nth 0 [\"same\" 2]))
(first (take-nth :unused []))
(into [] (take-nth -2) [1 2 3 4 5])
(inc (second (take-nth 2 [1 :skip \"word\"])))
(take-nth :invalid [1])
(take-nth 2 42)
(take-nth)
(into [] (take-nth 0) [1])
(into [] (take-nth 0) [])")]
    (is (= ["\"word\"" "(s/coll-of int? :kind seq? :min-count 3 :max-count 3)"
            "\"same\"" "nil?" "(s/coll-of int? :kind vector? :min-count 3 :max-count 3)"]
           (mapv #(at r %) (range 2 7))))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= ["same" "same" "same"] (vec (take 3 (take-nth 0 ["same" 2])))))
  (is (= [1 3 5] (into [] (take-nth -2) [1 2 3 4 5])))
  (is (thrown? ArithmeticException (into [] (take-nth 0) [1]))))

(deftest range-refines-lengths-and-elements-for-fixed-integer-arguments
  (let [r (checked "(count (range 5))
(nth (range 2 9 2) 2)
(nth (range 9 2 -3) 2)
(count (range 8 3))
(count (range 3 3 0))
(first (range 4 2 0))
(defn rising {:t/sig '[(s/int-in 0 2) (s/int-in 5 8) (s/int-in 2 4) :-> (s/int-in 2 5)]} [start end step]
  (count (range start end step)))
(defn falling {:t/sig '[(s/int-in 8 10) (s/int-in 1 4) (s/int-in -3 -1) :-> (s/int-in 2 5)]} [start end step]
  (count (range start end step)))
(defn element {:t/sig '[(s/int-in 5 8) :-> (s/int-in 3 7)]} [end]
  (first (range 3 end)))
(count (range 9223372036854775807 9223372036854775806 -1))
(count (range 0 9223372036854775807 9223372036854775807))
(count ((partial range 2) 5))
(count (apply range [2 10 3]))
(range 9223372036854775806 9223372036854775810N)
(defn mixed {:t/sig '[(s/int-in -2 3) :-> (s/coll-of (s/int-in 1 5) :kind seq?)]} [step]
  (range 4 0 step))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["5" "6" "3" "0" "0" "(s/int-in 4 5)" "1" "1" "3" "3" "(s/coll-of integer? :kind seq?)"]
           (mapv #(at r %) [2 3 4 5 6 7 14 15 16 17 18])))
    (is (= ["(s/int-in 2 5)" "(s/int-in 2 5)" "(s/int-in 3 7)"]
           (mapv #(main/type-at r "length.clj" % 3) [9 11 13]))))
  (is (= [4 4 4] (vec (take 3 (range 4 2 0)))))
  (is (= [9 6 3] (vec (range 9 2 -3))))
  (is (instance? clojure.lang.BigInt (nth (range 9223372036854775806 9223372036854775810N) 2))))

(deftest take-nth-refines-bounded-strides
  (let [result (checked "(s/def ::items (s/tuple #{:head} #{:one} #{:two} #{:three} #{:four}))
(defn second-item {:t/sig '[::items (s/int-in 2 4) :-> #{:two :three}]} [items step]
  (second (take-nth step items)))
(defn count-items {:t/sig '[::items (s/int-in 2 4) :-> #{2 3}]} [items step]
  (count (take-nth step items)))
(defn bounded-length {:t/sig '[(s/coll-of string? :kind vector? :min-count 20 :max-count 30) (s/int-in 2 19) :-> (s/coll-of string? :kind seq? :min-count 2 :max-count 15)]} [items step]
  (take-nth step items))
(defn repeats-first {:t/sig '[(s/tuple string? int?) (s/int-in -4 1) :-> string?]} [items step]
  (first (take-nth step items)))
(defn wrongly-assume-finite {:t/sig '[::items (s/int-in 0 3) :-> (s/coll-of keyword? :kind seq? :max-count 5)]} [items step]
  (take-nth step items))")]
    (is (= [[12 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [[:head :two :four] [:head :three]] (mapv #(vec (take-nth % [:head :one :two :three :four])) [2 3])))
  (is (= [:head :head :head] (vec (take 3 (take-nth -2 [:head :tail]))))))

(deftest take-nth-keeps-strided-prefixes-with-a-variable-tail
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn positive {:t/sig '[::tail :-> #{\"word\"}]} [tail]
  (second (take-nth 2 (list* :head :skip \"word\" tail))))
(defn small-range {:t/sig '[(s/int-in 2 4) ::tail :-> #{:two :three}]} [stride tail]
  (second (take-nth stride (list* :head :skip :two :three tail))))
(defn wide-range {:t/sig '[(s/int-in 2 19) ::tail :-> #{:head}]} [stride tail]
  (first (take-nth stride (cons :head tail))))
(defn repeat-first {:t/sig '[(s/int-in -4 1) ::tail :-> #{:head}]} [stride tail]
  (first (take-nth stride (cons :head tail))))
(defn unknown-step {:t/sig '[number? ::tail :-> #{:head}]} [stride tail]
  (first (take-nth stride (cons :head tail))))
(defn exact-output {:t/sig '[::tail :-> (s/tuple #{:head})]} [tail]
  (into [] (take-nth 5 (take 3 (list* :head :skip tail)))))
(defn ranged-index {:t/sig '[(s/int-in 0 2) ::tail :-> #{:head \"word\"}]} [i tail]
  (nth (take-nth 2 (list* :head :skip \"word\" tail)) i :missing))
(defn maybe-short {:t/sig '[::tail :-> int?]} [tail]
  (nth (take-nth 2 (cons :head tail)) 1 :missing))")]
    (is (= [[18 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest take-nth-transducer-refines-bounded-strides
  (let [r (checked "(s/def ::items (s/coll-of keyword? :kind vector? :min-count 20 :max-count 30))
(s/def ::strided (s/coll-of keyword? :kind vector? :min-count 2 :max-count 15))
(defn positive {:t/sig '[::items (s/int-in 2 19) :-> ::strided]} [items step]
  (into [] (take-nth step) items))
(defn negative {:t/sig '[::items (s/int-in -18 -1) :-> ::strided]} [items step]
  (into [] (take-nth step) items))
(defn mixed {:t/sig '[::items (s/int-in -3 4) :-> (s/coll-of keyword? :kind vector? :min-count 7 :max-count 30)]} [items step]
  (into [] (take-nth step) items))
(defn too-tight {:t/sig '[::items (s/int-in 2 19) :-> (s/coll-of keyword? :kind vector? :max-count 14)]} [items step]
  (into [] (take-nth step) items))
(defn zero-stride {:t/sig '[(s/int-in 0 1) :-> any?]} [step]
  (into [] (take-nth step) [:a]))
(defn no-items {:t/sig '[(s/int-in 0 1) :-> #{0}]} [step]
  (count (into [] (take-nth step) [])))
(into [] (comp (take 0) (take-nth 0)) [:a])
(into [] (comp (take-nth 0) (take 0)) [:a])")]
    (is (= [[11 "TSP330-01"] [13 "TSP2345"] [17 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= [3 3 2 2] (mapv #(count (into [] (take-nth %) [:a :b :c :d :e])) [2 -2 3 -3])))
  (is (= [:a] (into [] (take-nth Long/MIN_VALUE) [:a :b :c])))
  (is (= [] (into [] (take-nth 0) [])))
  (is (= [] (into [] (comp (take 0) (take-nth 0)) [:a])))
  (is (thrown? ArithmeticException (into [] (comp (take-nth 0) (take 0)) [:a]))))

(deftest take-and-drop-transducers-keep-bounded-counts
  (let [r (checked "(s/def ::items (s/coll-of keyword? :kind vector? :min-count 8 :max-count 10))
(defn clip {:t/sig '[::items (s/int-in 2 5) :-> (s/coll-of keyword? :kind vector? :min-count 2 :max-count 4)]} [items amount]
  (into [] (take amount) items))
(defn skip {:t/sig '[::items (s/int-in 2 5) :-> (s/coll-of keyword? :kind vector? :min-count 4 :max-count 8)]} [items amount]
  (into [] (drop amount) items))
(defn negative {:t/sig '[(s/int-in -4 1) :-> (s/coll-of int? :kind vector? :max-count 0)]} [amount]
  (into [] (comp (take amount) (map inc)) [:unused]))
(defn huge {:t/sig '[(s/int-in 2147483648 2147483650) :-> #{0}]} [amount]
  (count (into [] (drop amount) [:a :b])))
(defn too-tight {:t/sig '[::items (s/int-in -2 5) :-> (s/coll-of keyword? :kind vector? :max-count 9)]} [items amount]
  (into [] (drop amount) items))")]
    (is (= [[12 "TSP330-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= [[0 8] [2 6] [4 4]]
         (mapv (fn [amount]
                 [(count (into [] (take amount) (range 8)))
                  (count (into [] (drop amount) (range 8)))])
               [-2 2 4]))))

(deftest interpose-and-partition-by-transducers-preserve-nonempty-counts
  (let [r (checked "(s/def ::items (s/coll-of int? :kind vector? :min-count 2 :max-count 5))
(s/def ::group (s/coll-of int? :kind vector? :min-count 1 :max-count 5))
(defn pad {:t/sig '[::items :-> (s/coll-of int? :kind vector? :min-count 3 :max-count 9)]} [items]
  (into [] (interpose 0) items))
(defn groups {:t/sig '[::items :-> (s/coll-of ::group :kind vector? :min-count 1 :max-count 5)]} [items]
  (into [] (partition-by odd?) items))
(defn small-groups {:t/sig '[::items :-> (s/coll-of (s/coll-of int? :kind vector? :min-count 1 :max-count 2) :kind vector? :min-count 1 :max-count 2)]} [items]
  (into [] (comp (take 2) (partition-by odd?)) items))
(count (into [] (interpose :separator) [:a :b :c]))
(count (into [] (partition-by odd?) []))
(defn one-group {:t/sig '[::items :-> (s/coll-of ::items :kind vector? :count 1)]} [items]
  (into [] (partition-by (constantly nil)) items))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["5" "0"] (mapv #(at r %) [10 11]))))
  (is (= [1 0 3 0 2] (into [] (interpose 0) [1 3 2])))
  (is (= [[1 3] [2 4] [5]] (into [] (partition-by odd?) [1 3 2 4 5]))))

(deftest interleave-keeps-row-order-and-stops-at-the-shortest-source
  (let [r (checked "(second (interleave [1] [\"word\" :unused]))
(nth (interleave [1 3] [\"word\"] [:tag :unused]) 2)
(interleave [1 2] [3] [4 5])
(first (interleave [1] []))
(first (interleave [\"only\"]))
(interleave)
(inc (second (interleave [1] [\"word\"])))
(interleave 42 [1])")]
    (is (= ["\"word\"" ":tag" "(s/coll-of int? :kind seq? :min-count 3 :max-count 3)"
            "nil?" "\"only\"" "(s/coll-of t/never :kind seq? :max-count 0)"]
           (mapv #(at r %) (range 2 8))))
    (is (= [[8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [1 "word" :tag] (vec (interleave [1 3] ["word"] [:tag :unused]))))
  (is (thrown? ClassCastException (inc (second (interleave [1] ["word"]))))))

(deftest interleave-uses-finite-rows-with-direct-infinite-repeat
  (let [r (checked "(count (interleave [:a :b] (clojure.core/repeat [:inline 0])))
(nth (interleave [:a :b] (repeat [:inline 0])) 2)
(first (nth (interleave [:a :b] (repeat [:inline 0])) 1))
(nth (interleave (repeat false) [nil :b] (repeat :tag)) 5)
(count (interleave [1 2] (repeat :sep) (repeat 1 :tag)))
(first (interleave [] (repeat :sep)))
(interleave (repeat :sep) (repeat :tag))
(count (interleave (repeat 129 :finite) (repeat :sep)))
(let [repeat (fn [_] [:local])] (count (interleave [:a :b] (repeat :sep))))
(count (interleave [:a :b] #_(t/cast (s/coll-of keyword? :kind seq? :min-count 1 :max-count 1)) (repeat :sep)))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["4" ":b" ":inline" ":tag" "3" "nil?"
            "(s/coll-of keyword? :kind seq? :min-count 32)" "258" "2" "2"]
           (mapv #(at r %) (range 2 12)))))
  (is (= [:a [:inline 0] :b [:inline 0]] (vec (interleave [:a :b] (repeat [:inline 0])))))
  (is (= [1 :sep :tag] (vec (interleave [1 2] (repeat :sep) (repeat 1 :tag))))))

(deftest interleave-keeps-guaranteed-positions-with-variable-lengths
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn from-prefixes {:t/sig '[::tail ::tail :-> #{\"word\"}]} [left right]
  (nth (interleave (list* :left :next left) (list* nil \"word\" right)) 3 :missing))
(defn typed-columns {:t/sig '[(s/coll-of string? :min-count 2) (s/coll-of int? :min-count 2) :-> int?]} [left right]
  (nth (interleave left right) 3 :missing))
(defn fixed-output {:t/sig '[(s/coll-of int? :min-count 2) :-> (s/tuple #{:left} int? #{:next} int?)]} [right]
  (into [] (interleave [:left :next] right)))
(defn infinite-column {:t/sig '[::tail :-> (s/tuple #{:sep} nil? #{:sep} #{\"word\"})]} [tail]
  (into [] (take 4 (interleave (repeat :sep) (list* nil \"word\" tail)))))
(defn ranged {:t/sig '[(s/int-in 1 3) ::tail ::tail :-> #{:right :next}]} [i left right]
  (nth (interleave (list* :left :next left) (list* :right :last right)) i :missing))
(defn possibly-empty {:t/sig '[::tail :-> #{:left}]} [right]
  (first (interleave [:left] right)))")]
    (is (= [[14 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest keep-removes-nil-and-retains-false-and-known-positions
  (let [r (checked "(first (keep identity [nil false \"word\"]))
(second (keep identity [nil false \"word\"]))
(keep (fn [_] \"word\") [1 2])
(first (keep (fn [_] nil) [1 2]))
(first (keep 42 []))
(inc (first (keep identity [nil \"bad\"])))
(keep inc [\"bad\"])
(keep 42 [1])
(keep inc 42)
(keep)")]
    (is (= ["false" "\"word\"" "(s/coll-of string? :kind seq? :min-count 2 :max-count 2)"
            "nil?" "nil?"]
           (mapv #(at r %) (range 2 7))))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [false "word"] (vec (keep identity [nil false "word"]))))
  (is (thrown? ClassCastException (first (keep inc ["bad"])))))

(deftest keep-indexed-checks-the-index-and-the-element
  (let [r (checked "(keep-indexed (fn [i x] (+ i x)) [2 3])
(first (keep-indexed (fn [_ _] false) [nil]))
(first (keep-indexed (fn [_ _] :unused) []))
(first (keep-indexed :lookup [\"word\"]))
(first (keep-indexed (fn [_ _] (throw (Exception.))) [1]))
(keep-indexed inc [1])
(keep-indexed (fn [i _] (str/trim i)) [1])
(keep-indexed (fn [_ x] (inc x)) [\"wrong\"])
(keep-indexed identity 42)
(keep-indexed)")]
    (is (= ["(s/coll-of int? :kind seq? :min-count 2 :max-count 2)" "false"
            "nil?" "\"word\"" "nil?"]
           (mapv #(at r %) (range 2 7))))
    (is (= [[7 "TSP2554"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [false "word"] (vec (keep-indexed (fn [i x] (case i 0 nil 1 false x)) [0 1 "word"]))))
  (is (thrown? clojure.lang.ArityException (first (keep-indexed inc [1])))))

(deftest lazy-mapping-keeps-short-tuple-positions
  (let [r (checked "(second (map-indexed (fn [i x] (if (zero? i) (inc x) x)) [1 \"tail\"]))
(first (keep (fn [x] (when (string? x) x)) [nil 1 \"tail\"]))
(first (keep :name [{:id 1} {:name \"ok\"}]))
(second (keep-indexed (fn [i x] (case i 0 nil 1 false x)) [0 1 \"word\"]))
(count (keep-indexed (fn [i x] (case i 0 nil 1 false x)) [0 1 \"word\"]))
(let [flag (boolean (System/getProperty \"typespec-fixture\"))]
  (count (keep-indexed (fn [i x] (case i 0 nil 1 (when flag x) x)) [0 false :tail])))
(first (map-indexed (fn [i _] i) [0 1 2 3 4 5 6 7 8]))
(map-indexed (throw (Exception.)) [])
(nth (keep :name [{:id 1} {:name \"ok\"}]) 1)
(map-indexed (fn [i x] (if (zero? i) x (inc x))) [1 \"bad\"])
(keep-indexed (fn [i x] (case i 0 x 1 x 2 :unreachable x)) [1 2])
(second (into [] (keep-indexed (fn [i x] (case i 0 nil 1 false x))) [0 1 \"word\"]))
(second (sequence (map-indexed (fn [i x] (if (zero? i) (inc x) x))) [1 \"tail\"]))
(s/def ::name string?)
(defn count-names {:t/sig '[(s/keys :opt-un [::name]) :-> (s/int-in 1 3)]} [m]
  (count (keep :name [m {:id 1} {:name \"ok\"}])))")]
    (is (= ["\"tail\"" "\"tail\"" "\"ok\"" "\"word\"" "2" "#{1 2}"
            "(s/int-in 0 9)" "t/never" "\"word\"" "\"tail\""]
           (mapv #(at r %) [2 3 4 5 6 7 9 10 14 15])))
    (is (= [[11 "TSP330-02"] [12 "TSP2345"] [13 "TSP2678"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest keep-retains-positions-around-optional-results
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (keep (fn [x] (if (= x :maybe) (when p x) x)) [:head :maybe 9])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (keep (fn [x] (if (= x :maybe) (when p x) x)) [:head :maybe 9])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (nth (keep (fn [x] (if (= x :maybe) (when p x) x)) [:head :maybe 9]) 2 :absent))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (keep-indexed (fn [i x] (case i 0 (when p x) 1 nil x)) [false 42 :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (last (sequence (keep-indexed (fn [i x] (case i 0 (when p x) 1 nil x))) [false 42 :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (into [] (keep-indexed (fn [i x] (case i 0 (when p x) 1 nil x))) [false 42 :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (count (into [] (keep-indexed (fn [i x] (case i 0 x 1 nil (when p x)))) [:head :drop :a :b :c :d])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep-indexed (fn [i x] (case i 0 (when p x) 1 nil x))) (drop 2)) [false 42 :end])))
(s/def ::value (s/nilable string?))
(defn first-identity {:t/sig '[(s/tuple #{:head} ::value #{:end}) :-> #{:head}]} [xs]
  (first (keep identity xs)))
(defn first-lookup {:t/sig '[(s/keys :opt-un [::value]) :-> #{:head}]} [m]
  (first (keep :value [{:value :head} m {:value :end}])))
(defn first-lookup-xf {:t/sig '[(s/keys :opt-un [::value]) :-> #{:head}]} [m]
  (first (sequence (keep :value) [{:value :head} m {:value :end}])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (into [] (keep (fn [x] (if (= x :maybe) (when p x) x))) [:head :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (nth (keep-indexed (fn [i x] (case i 0 (when p x) 1 nil x)) [false 42 :end]) 1))")]
    (is (= [[28 "TSP330-02" "index 1 may be out of bounds for length 1"]]
           (mapv (juxt (comp :row :pos) :code :message) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":head" "#{9 :maybe}" "#{:absent 9}" "(s/nilable :end)"
            ":end" "#{:end false}" "(s/int-in 1 6)" "nil?" ":head" ":end"]
           (mapv #(at r %) (concat (range 2 17 2) [25 27]))))))

(deftest eduction-retains-positions-for-iterating-consumers
  (let [r (checked "(defn raw {:t/sig '[boolean? :-> #{:a :c}]} [p]
  (last (vec (eduction (if p [:a] [:b :c])))))
(defn dropped {:t/sig '[boolean? :-> #{:tail}]} [p]
  (first (eduction (drop 1) (if p [:skip :tail] [:other :tail :extra]))))
(defn nested {:t/sig '[boolean? :-> #{:tail}]} [p]
  (let [source (eduction (if p [:skip :tail] [:other :maybe :tail]))]
    (last (into [] (eduction (drop 1) source)))))
(defn kept {:t/sig '[boolean? boolean? :-> #{:tail}]} [p q]
  (last (vec (eduction (keep (fn [x] (if (= x :maybe) (when q x) x)))
                       (if p [:head :tail] [:head :maybe :tail])))))
(defn maybe-empty {:t/sig '[boolean? :-> #{0 2}]} [p]
  (count (vec (eduction (if p nil [:a :b])))))
(defn sequenced {:t/sig '[boolean? :-> (s/nilable #{:tail})]} [p]
  (second (sequence (eduction (if p [:head :tail] [:other])))))
(instance? clojure.core.Eduction (eduction [:item]))
(count (eduction [:item]))")]
    (is (= ["TSP2345"] (codes r)) (pr-str (:diagnostics r)))
    (is (= "true" (at r 16))))
  (is (= [[:a] [:b :c]]
         (mapv (fn [p] (vec (eduction (if p [:a] [:b :c])))) [true false])))
  (is (thrown? UnsupportedOperationException (count (eduction [:item])))))

(deftest eduction-shares-equivalent-literal-arguments-across-layouts
  (let [r (checked "(defn repeated {:t/sig '[boolean? :-> #{:b :tail}]} [p]
  (last (vec (eduction (keep (fn [x] (when (not= :drop x) x)))
                       (if p [:a :b :drop :a :b] [:a :b :drop :a :tail])))))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (vec (eduction (map (fn [x] (instance? Long x))) (if p [1 :left] [1N :right])))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= "#{true false}" (at r 6)))))

(deftest into-and-sequence-retain-positional-source-alternatives
  (let [r (checked "(defn collect-last {:t/sig '[boolean? :-> #{:a :c}]} [p]
  (last (into [] identity (if p [:a] [:b :c]))))
(defn direct-map {:t/sig '[boolean? :-> #{:a :c}]} [p]
  (last (sequence (map identity) (if p [:a] [:b :c]))))
(defn tail {:t/sig '[boolean? :-> #{:tail}]} [p]
  (first (sequence (comp (drop 1) (take 1)) (if p [:skip :tail] [:ignored :tail :other]))))
(defn onto-map {:t/sig '[boolean? :-> #{10 20}]} [p]
  (:value (into {:value 0} identity (if p [[:value 10]] [[:ignored false] [:value 20]]))))
(defn aligned {:t/sig '[boolean? :-> #{:head}]} [p]
  (second (first (sequence (map vector) (if p [:a 3] [:b]) [:head :tail]))))
(defn shorter {:t/sig '[boolean? boolean? :-> #{1 2}]} [p q]
  (count (sequence (map vector) (if p [:a :b] [:c :d :e]) (if q [1] [2 3]))))
(defn skip-tail {:t/sig '[boolean? :-> (s/nilable #{:head})]} [p]
  (second (first (sequence (map (fn [x y] [(inc x) y])) [1 :unvisited] (if p nil [:head])))))
(defn flatten {:t/sig '[boolean? :-> #{1 2}]} [p]
  (last (sequence (mapcat vector) (if p [:a] [:a :b]) [1 2])))
(defn case-map {:t/sig '[boolean? :-> #{1 2}]} [p]
  (first (sequence (map (fn [x] (case x :a 1 :b 2))) (if p [:a] [:b]))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r))))
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (sequence (map (fn [x y] [(inc x) y])) (if p [1 :visited] [2]) [:head :tail]))")]
    (is (= ["TSP2345"] (codes r)) (pr-str (:diagnostics r))))
  (is (= [[1 :head]] (vec (sequence (map (fn [x y] [(inc x) y])) [0 :unvisited] [:head])))))

(deftest sequence-retains-positions-when-aligned-arguments-repeat
  (let [r (checked "(defn repeated {:t/sig '[boolean? :-> #{4}]} [p]
  (count (sequence (mapcat (fn [x y] (case x :head [:start y] :tail [y])))
                   (if p [:head :tail :tail] [:head :tail :tail :ignored]) [:item :end :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (map (fn [x y] (if (instance? Long x) y :big)))
                   (if p [1 :tail :tail] [1N :tail :tail]) [:long :repeat :repeat])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= "#{:long :big}" (at r 5)))))

(deftest sequence-counts-distinct-aligned-arguments-toward-budget
  (let [r (checked "(defn mapped {:t/sig '[boolean? boolean? :-> #{:end}]} [p q]
  (last (sequence (map (fn [x y] (if (= x :keep) y :other)))
                  (if p [:skip :skip :skip :skip :keep] [:skip :other :skip :skip :keep])
                  (if q [:a :b :a :b :end] [:b :a :b :a :end]))))
(defn flattened {:t/sig '[boolean? boolean? :-> #{:end}]} [p q]
  (first (sequence (mapcat (fn [x y] (when (= x :keep) [y])))
                   (if p [:skip :skip :skip :skip :keep] [:skip :other :skip :skip :keep])
                   (if q [:a :b :a :b :end] [:b :a :b :a :end]))))
(let [p (boolean (System/getProperty \"typespec-fixture-p\"))
      q (boolean (System/getProperty \"typespec-fixture-q\"))]
  (last (sequence (map (fn [x y] (if (= x :keep) y :other)))
                  (if p [1 2 3 4 :keep] [5 6 7 8 :keep])
                  (if q [:a :a :a :a :end] [:b :b :b :b :end]))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= "keyword?" (main/type-at r "length.clj" 12 3)))))

(deftest slicing-transducers-retain-alternative-layouts
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (drop 1)) [:head :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (last (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (drop 1) (take 2)) [:head :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\")) k (take-nth -2)]
  (second (sequence (comp (keep-indexed (fn [i x] (case i 1 (when p x) x))) k) [:head false :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (take 1) (map-indexed (fn [i _] i))) [:head :maybe :end])))
(defn bounded-drop {:t/sig '[(s/int-in 1 3) boolean? :-> #{:maybe :tail :end}]} [n p]
  (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (drop n)) [:head :maybe :tail :end])))
(defn bounded-nth {:t/sig '[(s/int-in 2 4) boolean? :-> #{:two :three :four}]} [n p]
  (second (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (take-nth n)) [:head :maybe :two :three :four])))
(defn clamped-take {:t/sig '[(s/int-in 2000000000 2000000002) boolean? :-> #{:head}]} [n p]
  (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (take n)) [:head :maybe :end])))
(defn bounded-by-budget {:t/sig '[(s/int-in 1 6) boolean? :-> (s/int-in 1 6)]} [n p]
  (count (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (take n)) [:head :maybe :c :d :e])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["#{:end :maybe}" ":end" "(s/nilable :end)" "0"]
           (mapv #(at r %) [2 4 6 8])))))

(deftest slicing-transducers-count-distinct-layouts-toward-budget
  (let [r (checked "(defn prefix {:t/sig '[(s/int-in 1 7) boolean? :-> #{:head}]} [n p]
  (first (sequence (take n)
                   (if p [:head :a :b :a :b :left] [:head :a :b :a :b :right]))))
(defn suffix {:t/sig '[(s/int-in 0 6) boolean? :-> #{:end}]} [n p]
  (last (into [] (drop n)
              (if p [:left :a :b :a :b :end] [:right :a :b :a :b :end]))))
(defn strided {:t/sig '[(s/int-in 1 7) boolean? :-> #{:head}]} [n p]
  (first (eduction (take-nth n)
                   (if p [:head :a :b :a :b :left] [:head :a :b :a :b :right]))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest sliced-layouts-preserve-jvm-number-alternatives
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (instance? Long (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p 1N) 1))) (take 1)) [:maybe :tail]))))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (instance? Long (first (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p [1N]) [1]))) (take 1)) [:maybe :tail])))))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (instance? Long (:value (first (into [] (comp (keep (fn [x] (if (= x :maybe) (when p {:value 1N}) {:value 1}))) (take 1)) [:maybe :tail])))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["boolean?" "boolean?" "boolean?"] (mapv #(at r %) [2 4 6])))))

(deftest mapping-transducers-retain-alternative-layouts
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (map-indexed (fn [i x] (if (zero? i) (do (inc x) :head) x)))) [1 :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (map-indexed (fn [i x] (case i 0 :start 1 x 2 :last)))) [1 :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (map (fn [x] (if (int? x) (do (inc x) :head) x)))) [1 :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (map (fn [x] (when (keyword? x) x)))) [1 :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (into [] (comp (keep (fn [x] (if (zero? x) x (when p x)))) (map-indexed (fn [i _] i))) [0 1 2 3])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep (fn [x] (if (keyword? x) (when p x) x))) (map-indexed (fn [i _] i))) [0 :a :b :c 1 2 3])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (map-indexed (fn [i x] (if (zero? i) x (inc x))))) [1 :maybe :end]))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (map-indexed (fn [i x] (case i 0 :start 1 x 2 :last 3 :unreachable x)))) [1 :maybe 9]))")]
    (is (= [":head" "#{:end :maybe}" ":head" "nil?" "0" "int?"]
           (mapv #(at r %) [2 4 6 8 10 12])))
    (is (= [[15 "TSP2345"] [15 "TSP2345"] [17 "TSP2678"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest keeping-transducers-retain-alternative-layouts
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (keep-indexed (fn [i x] (if (zero? i) (do (inc x) :head) x)))) [1 :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (into [] (comp (keep-indexed (fn [i x] (if (zero? i) (when p x) x))) (keep :value)) [{:id 1} {:value false} {:value :end}])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (keep-indexed (fn [i x] (case i 0 nil 1 x :last)))) [0 :maybe :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep-indexed (fn [i x] (if (zero? i) (when p x) x))) (map :value) (keep identity)) [{:id 1} {:value false} {:value :end}])))
(let [p (boolean (System/getProperty \"typespec-fixture\")) q (boolean (System/getProperty \"typespec-other\"))]
  (count (into [] (comp (keep (fn [x] (if (#{:head :end} x) x (when p x)))) (keep (fn [x] (if (= :end x) x (when q x))))) [:head :a :b :c :end])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= [":head" "false" "(s/nilable :last)" "false" "(s/int-in 1 6)"]
           (mapv #(at r %) [2 4 6 8 10])))))

(deftest filtering-transducers-retain-alternative-layouts
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep (fn [x] (if (= :maybe x) (when p x) x))) (filter string?)) [:maybe \"head\" \"tail\"])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (into [] (comp (keep (fn [x] (if (= :maybe x) (when p x) x))) (remove keyword?)) [:maybe false :skip \"tail\"])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (count (into [] (comp (keep (fn [x] (if (= :maybe x) (when p x) x))) (filter string?)) [:maybe \"head\" \"tail\"])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (last (sequence (comp (keep-indexed (fn [i x] (if (zero? i) (when p x) x))) (filter :active) (map :v))
                  [{:active true :v :maybe} {:active false :v :bad} {:active true :v :last}])))
(let [p (boolean (System/getProperty \"typespec-fixture\")) q (boolean (System/getProperty \"typespec-other\"))]
  (count (into [] (comp (keep (fn [x] (if (keyword? x) (when p x) x))) (filter (fn [x] (or (string? x) (and (keyword? x) q)))))
               [:a :b :c nil \"head\" \"tail\"])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (sequence (comp (keep (fn [x] (if (= :maybe x) (when p x) x))) (filter string?) (map-indexed (fn [i _] i)))
                    [:maybe \"head\" \"tail\"])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (into [] (comp (keep (fn [x] (if (= :maybe x) (when p x) x))) (filter (constantly true))) [:head :maybe :end])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["\"head\"" "\"tail\"" "2" ":last" "(s/int-in 2 6)" "1" ":head"]
           (mapv #(at r %) [2 4 6 8 11 14 17])))))

(deftest filtering-layouts-works-in-direct-inference
  (let [file (parse/parse-string "filter-inference.clj"
                                 "(into [] (comp (take n) (filter string?)) [1 \"a\" \"b\"])")
        ctx {:env {} :file file :locals {'n (t/fixed-int-range 1 3)} :opts {:strict-nil true}}
        result (binding [check/*diags* (atom [])]
                 (check/infer ctx (first (:forms file))))]
    (is (= #{[] [(t/lit "a")]} (set (map :items (t/members {} result)))))))

(deftest while-transducers-retain-alternative-layouts
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep (fn [x] (if (= x :optional) (when p x) x)))
                         (take-while (fn [x] (count x) (not= x \"\")))) [\"go\" \"\" 42 :optional])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (into [] (comp (keep (fn [x] (if (= x :optional) (when p x) x)))
                         (drop-while (fn [x] (count x) (not= x \"\")))) [\"go\" \"\" 42 :optional])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (into [] (comp (keep (fn [x] (if (false? x) (when p x) x)))
                         (take-while string?)) [\"head\" false \"tail\" :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (sequence (comp (keep (fn [x] (if (false? x) (when p x) x)))
                         (drop-while string?)) [\"head\" false \"tail\" :end])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))
      q (boolean (System/getProperty \"typespec-other\"))]
  (second (into [] (comp (keep (fn [x] (if (= x :optional) (when p x) x)))
                         (take-while (fn [x] (or (string? x) (and (= x :maybe) q))))
                         (map-indexed (fn [i _] i))) [\"head\" :maybe \"tail\" false :optional])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))
      q (boolean (System/getProperty \"typespec-other\"))
      k (keep (fn [x] (if (= x :a) (when p x) x)))
      match? (fn [x] (or (string? x) (and (keyword? x) q)))]
  #_(t/satisfies (s/int-in 1 6)) (count (into [] (comp k (take-while match?)) [\"head\" :a :b :c :d false]))
  #_(t/satisfies (s/int-in 1 6)) (count (into [] (comp k (drop-while match?)) [\"head\" :a :b :c :d false])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (into [] (comp (keep (fn [x] (if (= x :optional) (when p x) x)))
                 (drop-while (fn [x] (count x) (not= x \"\")))) [\"go\" 42 \"\" :optional]))")]
    (is (= ["\"go\"" "42" "(s/nilable \"tail\")" "#{:end false}" "(s/nilable 1)"]
           (mapv #(at r %) [3 6 9 12 16])))
    (is (= "(s/int-in 1 6)" (at r 23)))
    (is (= [[27 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest grouping-and-interposing-transducers-retain-alternative-layouts
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (first (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                                (partition-all 2)) [:head :maybe :tail]))))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                         (partitionv-all 2) (map (fn [group] (first group)))) [:head :maybe :tail])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (last (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                               (partitionv-all 0)) [:head :maybe :tail]))))
(defn bounded {:t/sig '[(s/int-in 0 3) boolean? :-> #{:head}]} [size p]
  (first (first (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                              (partition-all size)) [:head :maybe :tail]))))
(defn bounded-after-take {:t/sig '[(s/int-in 1 4) :-> (s/nilable #{:maybe :tail})]} [size]
  (first (second (sequence (comp (take 3) (partitionv-all size)) [:head :maybe :tail :end]))))
(defn over-budget {:t/sig '[(s/int-in 1 4) boolean? :-> (s/int-in 1 6)]} [size p]
  (count (into [] (comp (keep (fn [x] (if (#{:head :tail} x) x (when p x))))
                       (partition-all size)) [:head :a :b :c :tail])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (second (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                          (interpose :separator)) [:head :maybe :tail])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (nth (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                      (interpose nil)) [:head :maybe :tail]) 2))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (count (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                        (interpose :separator)) [:head :maybe :tail])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= [":head" "(s/nilable :tail)" ":tail" ":separator" "#{:tail :maybe}" "#{3 5}"]
           (mapv #(at r %) [3 6 9 19 22 25])))))

(deftest flattening-transducers-retain-alternative-layouts
  (let [r (checked "(defn flatten {:t/sig '[boolean? :-> #{:head}]} [p]
  (first (sequence (comp (keep-indexed (fn [i row] (if (= i 1) (when p row) row))) cat)
                   [[:head 1] [:maybe] [] [:tail]])))
(defn group-and-flatten {:t/sig '[boolean? :-> #{:tail}]} [p]
  (last (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                       (partitionv-all 2) cat) [:head :maybe :tail])))
(defn expand {:t/sig '[boolean? :-> #{:head}]} [p]
  (first (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                        (mapcat (fn [x] (if (= x :tail) [] [x x])))) [:head :maybe :tail])))
(defn optional-groups {:t/sig '[boolean? boolean? :-> #{1 2 3}]} [p q]
  (count (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                         (mapcat (fn [x] (if (= x :head) [x] (when q [x]))))) [:head :maybe :tail])))
(defn keyword-groups {:t/sig '[boolean? :-> #{:tail}]} [p]
  (last (sequence (comp (keep-indexed (fn [i row] (if (= i 1) (when p row) row)))
                        (mapcat :values)) [{:values [:head]} {} {:values [:tail]}])))
(defn wrap-and-flatten {:t/sig '[boolean? :-> #{:head}]} [p]
  (first (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                         (mapcat vector)) [:head :maybe :tail])))
(defn unbounded {:t/sig '[(s/coll-of int? :kind vector?) boolean? :-> (s/coll-of int? :kind vector? :min-count 1)]} [more p]
  (into [] (comp (keep-indexed (fn [i row] (if (= i 1) (when p row) row))) cat) [[1] [2] more]))
(defn budget {:t/sig '[boolean? :-> (s/int-in 6 13)]} [p]
  (count (into [] (comp (keep-indexed (fn [i row] (if (= i 1) (when p row) row))) cat)
               [[1 2 3 4 5 6] [7 8 9 10 11 12]])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r))))
  (let [r (checked "(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (into [] (comp (keep-indexed (fn [i row] (if (= i 1) (when p row) row))) cat) [[1] 42]))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x)))
                 (mapcat (fn [x] (if (= x :maybe) 42 [x])))) [:head :maybe]))")]
    (is (= ["cat cannot reduce input 42" "mapcat cannot reduce callback result 42"]
           (mapv :message (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest duplicate-removing-transducers-retain-alternative-layouts
  (let [r (checked "(defn distinct-tail {:t/sig '[boolean? :-> #{:tail}]} [p]
  (last (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (distinct))
              [:head :head :maybe :tail :head])))
(defn deduped-count {:t/sig '[boolean? :-> #{2 4}]} [p]
  (count (sequence (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (dedupe))
                   [:head :head :maybe :head :tail])))
(defn starts-with-sentinel {:t/sig '[boolean? :-> #{:tail}]} [p]
  (first (sequence (comp (keep-indexed (fn [i x] (if (zero? i) (when p x) x))) (dedupe))
                   [:clojure.core/none :tail])))
(defn sometimes-empty {:t/sig '[boolean? :-> #{0 2}]} [p]
  (count (sequence (comp (keep-indexed (fn [i x] (if (= i 1) (when p x) x))) (dedupe))
                   [:clojure.core/none false :clojure.core/none])))
(defn second-distinct {:t/sig '[#{:a :b} :-> (s/nilable #{:b})]} [x]
  (second (into [] (distinct) [:a x])))
(defn separated {:t/sig '[#{:a :b} :-> #{1 3}]} [x]
  (count (into [] (dedupe) [:a x :a])))
(defn mixed-dedupe {:t/sig '[#{:clojure.core/none :a} string? :-> (s/int-in 1 4)]} [x label]
  (count (into [] (dedupe) [:clojure.core/none x label])))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (instance? Long
             (first (into [] (comp (keep-indexed (fn [i x] (if (zero? i) (when p x) x))) (distinct))
                          [1N 1 :tail]))))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (instance? Long
             (first (into [] (comp (keep-indexed (fn [i x] (if (zero? i) (when p x) x))) (dedupe))
                          [1N 1 :tail]))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["boolean?" "boolean?"] (mapv #(at r %) [20 24])))))

(deftest partition-by-transducers-retain-alternative-layouts
  (let [r (checked "(defn parity {:t/sig '[boolean? :-> #{2 4}]} [p]
  (count (into [] (comp (keep (fn [x] (if (= 2 x) (when p x) x))) (partition-by odd?)) [1 2 3 4])))
(defn first-pair {:t/sig '[boolean? :-> (s/nilable #{3})]} [p]
  (second (first (sequence (comp (keep (fn [x] (if (= 2 x) (when p x) x))) (partition-by odd?))
                           [1 2 3 4]))))
(defn sentinel {:t/sig '[boolean? :-> #{:b}]} [p]
  (last (second (into [] (comp (keep-indexed (fn [i x] (if (= i 1) (when p x) x))) (partition-by identity))
                      [:a :clojure.core/none :b :b :a]))))
(defn finite {:t/sig '[#{:a :b} :-> #{1 3}]} [x]
  (count (into [] (partition-by identity) [:a x :a])))
(defn finite-group {:t/sig '[#{:a :b} :-> (s/nilable #{:a})]} [x]
  (second (first (into [] (partition-by identity) [:a x :tail]))))
(defn bounded {:t/sig '[#{:a :b} #{:a :b} #{:a :b} #{:a :b} :-> (s/int-in 2 7)]} [a b c d]
  (count (into [] (partition-by identity) [:a :b a b c d])))
(defn by-keyword {:t/sig '[boolean? :-> (s/nilable #{:maybe})]} [p]
  (:id (first (second (sequence (comp (keep-indexed (fn [i x] (if (= i 1) (when p x) x))) (partition-by :bucket))
                                [{:id :start} {:bucket false :id :maybe} {:id :end}])))))
(defn flattened {:t/sig '[boolean? :-> #{4}]} [p]
  (last (sequence (comp (keep (fn [x] (if (= 2 x) (when p x) x)))
                        (partition-by (fn [x] (odd? x))) cat) [1 2 3 4])))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r))))
  (let [r (checked "(defn odd-key {:t/sig '[int? :-> boolean?]} [x] (odd? x))
(let [p (boolean (System/getProperty \"typespec-fixture\"))]
  (into [] (comp (keep (fn [x] (if (= x :maybe) (when p x) x))) (partition-by odd-key)) [1 :maybe 3]))")]
    (is (= ["TSP2345"] (codes r)) (pr-str (:diagnostics r)))))

(deftest dedupe-removes-only-consecutive-repeats
  (let [r (checked "(second (dedupe [\"a\" \"a\" \"b\" \"a\"]))
(nth (dedupe [\"a\" \"a\" \"b\" \"a\"]) 2)
(first (dedupe [:clojure.core/none :clojure.core/none 1]))
(first (dedupe [:clojure.core/none]))
(second (dedupe [nil nil false false]))
(inc (second (dedupe [\"a\" \"a\" \"b\"])))
(dedupe 42)
(dedupe [] :extra)")]
    (is (= ["\"b\"" "\"a\"" "1" "nil?" "false"]
           (mapv #(at r %) (range 2 7))))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [1 :clojure.core/none] (vec (dedupe [:clojure.core/none :clojure.core/none 1 :clojure.core/none]))))
  (is (thrown? IllegalArgumentException (first (dedupe 42)))))

(deftest cycle-preserves-elements-and-can-repeat-beyond-the-input-length
  (let [r (checked "(first (cycle [\"word\"]))
(cycle [1 2])
(cycle [])
(first (cycle nil))
(take 8 (cycle (int-array [1])))
(inc (first (cycle [\"bad\"])))
(cycle 42)
(cycle [] :extra)")]
    (is (= ["\"word\"" "(s/coll-of int? :kind seq? :min-count 16)"
            "(s/coll-of t/never :kind seq? :max-count 0)" "nil?"
            "(s/coll-of int? :kind seq? :min-count 8 :max-count 8)"]
           (mapv #(at r %) (range 2 7))))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [1 2 1 2 1 2] (vec (take 6 (cycle [1 2])))))
  (is (thrown? IllegalArgumentException (cycle 42))))

(deftest cycle-keeps-periodic-positions-within-a-bounded-prefix
  (let [r (checked "(s/def ::tail (s/coll-of int? :kind vector?))
(defn repeated-position {:t/sig '[:-> nil?]} []
  (nth (cycle [:head nil]) 11 :missing))
(defn repeated-tuple {:t/sig '[:-> (s/tuple #{:head} nil? #{:head} nil? #{:head})]} []
  (into [] (take 5 (cycle [:head nil]))))
(defn ranged {:t/sig '[(s/int-in 3 5) :-> (s/nilable #{:head})]} [i]
  (nth (cycle [:head nil]) i :missing))
(defn known-start {:t/sig '[::tail :-> #{\"word\"}]} [tail]
  (nth (cycle (list* :head \"word\" tail)) 1 :missing))
(defn maybe-empty {:t/sig '[boolean? :-> #{0 4}]} [present?]
  (count (take 4 (cycle (when present? [:head])))))
(defn generic-length {:t/sig '[(s/coll-of int? :min-count 1) :-> #{7}]} [xs]
  (count (take 7 (cycle xs))))
(defn unknown-period {:t/sig '[::tail :-> #{:head}]} [tail]
  (nth (cycle (list* :head nil tail)) 2))")
        rebound (checked "(with-redefs [cycle (fn [_] [:changed])]
  (cycle [:head]))")]
    (is (= [[16 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "t/unknown" (main/type-at rebound "length.clj" 3 3)))))

(deftest take-last-keeps-the-suffix-and-returns-nil-when-empty
  (let [r (checked "(first (take-last 1 [1 \"word\"]))
(first (take-last 0.5 [:first :second]))
(take-last 0 [1])
(take-last 2 nil)
(take-last 2 [1 2 3])
(inc (first (take-last 1 [2 \"word\"])))
(take-last 1)
(take-last true [1])")]
    (is (= [[7 "TSP2345"] [8 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"word\"" ":second" "nil?" "nil?" "(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"]
           (mapv #(at r %) (range 2 7))))))

(deftest distinct-keeps-the-first-occurrence-and-known-length
  (let [r (checked "(first (distinct [:first :first :second]))
(second (distinct [:first :first :second]))
(distinct [nil nil false nil])
(distinct [])
(distinct 42)
(distinct [] :extra)
(distinct #{1 2})
(distinct {:k 1})")]
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":first" ":second" "(s/coll-of (s/nilable boolean?) :kind seq? :min-count 2 :max-count 2)"
            "(s/coll-of t/never :kind seq? :max-count 0)"]
           (mapv #(at r %) (range 2 6))))))

(deftest distinct-as-a-value-preserves-positions-and-checks-its-input
  (let [r (checked "(second ((comp distinct conj) [:a :a] :b))
(let [f distinct] (first (f [1 1 :b])))
(second ((partial distinct) [:a :a]))
(let [f distinct] (f))
(let [f distinct] (f 42))
(let [f distinct] (f {:a 1}))
(let [f distinct] (f [] []))
(let [distinct identity] (second (distinct [:a :a])))")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":b" "1" "nil?" ":a"] (mapv #(at r %) [2 3 4 9])))
    (is (= :b (second ((comp distinct conj) [:a :a] :b))))
    (is (thrown? UnsupportedOperationException (vec (distinct {:a 1}))))))

(deftest shuffle-returns-a-vector-with-the-input-cardinality
  (let [r (checked "(shuffle [1 2 3])
(second (shuffle [:only]))
(shuffle [])
(shuffle nil)
(shuffle {:x 1})
(shuffle \"abc\")
(shuffle (int-array [1]))
(shuffle 42)
(shuffle [] :extra)
(mapv inc (shuffle [\"wrong\"]))")]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"]
            [10 "TSP2554"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of int? :kind vector? :min-count 3 :max-count 3)" "nil?"
            "(s/coll-of t/never :kind vector? :max-count 0)"]
           (mapv #(at r %) (range 2 5))))))

(deftest set-counts-distinct-values-without-retaining-positions
  (let [r (checked "(set [\"a\" \"a\" \"b\"])
(set [nil nil false])
(set #{1 2})
(set nil)
(set 42)
(set)
(mapv inc (set [\"bad\"]))")]
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of string? :kind set? :min-count 2 :max-count 2)" "(s/coll-of (s/nilable boolean?) :kind set? :min-count 2 :max-count 2)" "(s/coll-of int? :kind set? :min-count 2 :max-count 2)" "(s/coll-of t/never :kind set? :max-count 0)"]
           (mapv #(at r %) (range 2 6))))))

(deftest set-construction-preserves-known-keyword-enumerations
  (let [r (checked "(def ^:private permissions [:view :edit])
(defn available
  {:t/sig '[boolean? keyword? :-> (s/coll-of #{:view :edit} :kind set?)]}
  [all? current]
  (if all?
    (set permissions)
    (into #{} (filter #(= current %)) permissions)))
(defn bad {:t/sig '[:-> (s/coll-of #{:view :edit} :kind set?)]} []
  (into #{} (filter keyword?) [:audit]))
(:view (set permissions) :missing)
(:audit (into #{} permissions) :missing)")]
    (is (= ["TSP2322"] (mapv :code (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= [":view" ":missing"] (mapv #(at r %) [11 12])))))

(deftest a-checked-vector-invocation-refines-related-positions
  (let [r (checked "(defn good [flag]
  (let [parts (if flag [\"token\" 16] [nil nil])
        ^String token (parts 0)]
    (when token (int (parts 1)))))
(defn still-nil [flag]
  (let [parts (if flag [\"token\" nil] [nil 16])
        token (parts 0)]
    (when token (int (parts 1)))))
(defn shadowed [flag]
  (let [parts (if flag [\"token\" 16] [nil nil])
        token (parts 0)]
    (when token
      (let [parts [nil nil]]
        (int (parts 1))))))")]
    (is (= [9 15] (mapv (comp :row :pos) (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (every? #(= :error (:severity %)) (:diagnostics r)))))

(deftest ffirst-checks-both-sequence-levels
  (let [r (checked "(ffirst [[\"name\" 42] [:other]])
(ffirst [])
(ffirst [nil])
(ffirst [\"text\"])
(inc (ffirst [[\"bad\"]]))
(ffirst [42])
(ffirst 42)
(ffirst [] :extra)")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"name\"" "nil?" "nil?" "java.lang.Character"] (mapv #(at r %) (range 2 6))))))

(deftest composed-sequence-readers-keep-nested-positions-and-empty-tails
  (let [r (checked "(fnext [:zero :one])
(first (nfirst [[:zero :one]]))
(first (nnext [:zero :one :two]))
(nnext [1 2])
(nfirst [[1]])
(nfirst [nil])
(fnext nil)
((comp ffirst vector) [:x :y])
((partial fnext) [:x :y])
(first ((partial nfirst) [[:x :y]]))
(first (apply nnext [[1 2 3]]))
(let [fnext first] (fnext [:x :y]))
(nfirst [1])
(nnext :not-a-sequence)
(fnext [] 1)
((partial ffirst) [1])
(let [f nnext] (f 1))")]
    (is (= [":one" ":one" ":two" "nil?" "nil?" "nil?" "nil?" ":x" ":y" ":y" "3" ":x"]
           (mapv #(at r %) (range 2 14))))
    (is (= [[14 "TSP2345"] [15 "TSP2345"] [16 "TSP2554"] [17 "TSP2345"] [18 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [:one :one :two nil nil nil nil]
           [(fnext [:zero :one]) (first (nfirst [[:zero :one]])) (first (nnext [:zero :one :two]))
            (nnext [1 2]) (nfirst [[1]]) (nfirst [nil]) (fnext nil)]))))

(deftest composed-readers-require-stable-core-operations
  (doseq [[op dep] [["ffirst" "first"] ["fnext" "next"] ["fnext" "first"]]]
    (let [r (checked (str "(let [pick " op "]
  (with-redefs [clojure.core/" dep " (constantly nil)]
    (inc (pick [[:bad] :bad]))))"))]
      (is (= ["TSP210-01"] (codes r)) (pr-str (:diagnostics r))))))

(deftest rand-nth-returns-an-element-and-rejects-known-invalid-input
  (let [r (checked "(rand-nth [\"only\"])
(rand-nth [:a :b])
(rand-nth nil)
(rand-nth \"x\")
(rand-nth [])
(rand-nth #{1})
(rand-nth {:x 1})
(rand-nth \"\")
(rand-nth [] :extra)
(inc (rand-nth [\"bad\"]))")]
    (is (= [[6 "TSP330-02"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP330-02"] [10 "TSP2554"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"only\"" "#{:a :b}" "nil?" "java.lang.Character"] (mapv #(at r %) (range 2 6))))))

(deftest take-while-keeps-the-proved-prefix
  (let [r (checked "(take-while string? [\"one\" \"two\" 3 \"later\"])
(first (take-while string? [\"one\" 2]))
(first (take-while number? [\"one\" 2]))
(second (take-while (fn [_] true) [1 :two]))
(inc (first (take-while string? [\"bad\"])))
(take-while number? 42)
(take-while)
(take-while (fn [_ _] true) [])")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of string? :kind seq? :min-count 2 :max-count 2)" "\"one\"" "nil?" ":two"]
           (mapv #(at r %) (range 2 6))))))

(deftest drop-while-preserves-elements-after-the-first-rejection
  (let [r (checked "(first (drop-while string? [\"skip\" 2 \"keep\"]))
(second (drop-while string? [\"skip\" 2 \"keep\"]))
(first (drop-while string? [\"all\"]))
(first (drop-while (fn [_] false) [\"first\"]))
(str/trim (first (drop-while string? [\"skip\" 2 \"keep\"])))
(drop-while number? 42)
(drop-while string? [] :extra)
(drop-while (fn [_ _] true) [])")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["2" "\"keep\"" "nil?" "\"first\""] (mapv #(at r %) (range 2 6))))))

(deftest while-operations-keep-types-at-each-possible-cut
  (let [r (checked "(s/def ::items (s/tuple (t/or int? string?) #{2} #{\"tail\"}))
(defn number-head {:t/sig '[::items :-> number?]} [items]
  (first (drop-while string? items)))
(defn wrong-head {:t/sig '[::items :-> string?]} [items]
  (first (drop-while string? items)))
(defn suffix-second {:t/sig '[::items :-> #{2 \"tail\"}]} [items]
  (second (second (split-with string? items))))
(defn suffix-size {:t/sig '[::items :-> #{2 3}]} [items]
  (count (second (split-with string? items))))
(defn prefix-second {:t/sig '[(s/tuple (t/or int? string?) #{\"kept\"} int?) :-> (s/nilable #{\"kept\"})]} [items]
  (second (take-while string? items)))")
        rebound (checked "(with-redefs [split-with (fn [_ _] :changed)]
  (split-with string? [1 2]))")]
    (is (= [[6 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "(t/or int? 2)" (main/type-at r "length.clj" 4 3)))
    (is (= "t/unknown" (main/type-at rebound "length.clj" 3 3))))
  (is (= [[nil [1 2 "tail"]] ["start" [2 "tail"]]]
         (mapv (fn [items]
                 [(first (take-while string? items)) (vec (drop-while string? items))])
               [[1 2 "tail"] ["start" 2 "tail"]])))
  (let [calls (atom 0)
        pred (every-pred string? (fn [_] (odd? (swap! calls inc))))
        [prefix suffix] (split-with pred ["word" 1])]
    (is (= ["word"] (vec prefix)))
    (is (= ["word" 1] (vec suffix)))))

(deftest while-operations-check-predicate-arguments-through-the-first-rejection
  (let [r (checked "(defn one? {:t/sig '[int? :-> boolean?]
                            :t/guard '{:type #{1} :mode :checked :two-sided true}} [x]
  (= 1 x))
(first (take-while one? [1 0 \"untested\"]))
(second (drop-while one? [1 0 \"untested\"]))
(first (second (split-with one? [1 0 \"untested\"])))
(take-while one? [1 \"tested\" 0])
(defn uncertain {:t/sig '[(s/tuple int? int? string?) :-> any?]} [items]
  (drop-while one? items))
(defn either-cut {:t/sig '[(t/or (s/tuple (s/int-in 0 1) string?)
                                 (s/tuple (s/int-in -1 0) keyword?)) :-> any?]} [items]
  (split-with one? items))
(defn may-reach-tail {:t/sig '[(t/or (s/tuple (s/int-in 0 1) string?)
                                      (s/tuple (s/int-in 1 2) keyword?)) :-> any?]} [items]
  (take-while one? items))")]
    (is (= [[8 "TSP2345"] [10 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["1" "\"untested\"" "0"] (mapv #(at r %) [5 6 7]))))
  (let [one? (fn [x]
               (when-not (int? x) (throw (IllegalArgumentException. "integer required")))
               (= 1 x))]
    (is (= [1] (vec (take-while one? [1 0 "untested"]))))
    (is (= [0 "untested"] (vec (drop-while one? [1 0 "untested"]))))
    (is (= [[1] [0 "untested"]] (mapv vec (split-with one? [1 0 "untested"]))))
    (is (thrown? IllegalArgumentException (doall (take-while one? [1 "tested" 0]))))))

(deftest some-and-every-predicates-stop-on-their-respective-branches
  (let [r (checked "(defn one? {:t/sig '[int? :-> boolean?]
                            :t/guard '{:type #{1} :mode :checked :two-sided true}} [x]
  (= 1 x))
(some one? [0 1 \"untested\"])
(every? one? [1 0 \"untested\"])
(not-any? one? [0 1 \"untested\"])
(not-every? one? [1 0 \"untested\"])
(some one? [0 \"tested\" 1])
(every? one? [1 \"tested\" 0])
(defn maybe-some {:t/sig '[(s/nilable (s/tuple (s/int-in 1 2) string?)) :-> (s/nilable true?)]} [items]
  (some one? items))
(defn maybe-every {:t/sig '[(s/nilable (s/tuple (s/int-in 0 1) string?)) :-> boolean?]} [items]
  (every? one? items))")]
    (is (= [[9 "TSP2345"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "false" "false" "true"] (mapv #(at r %) (range 5 9))))
    (is (= ["(s/nilable true)" "boolean?"]
           (mapv #(main/type-at r "length.clj" % 3) [12 14]))))
  (let [one? (fn [x]
               (when-not (int? x) (throw (IllegalArgumentException. "integer required")))
               (= x 1))]
    (is (= [true false false true]
           [(some one? [0 1 "untested"])
            (every? one? [1 0 "untested"])
            (not-any? one? [0 1 "untested"])
            (not-every? one? [1 0 "untested"])]))))

(deftest literal-strings-preserve-bounds-under-sequence-operations
  (let [r (checked "(first \"ab\")
(first \"\")
(second \"😀\")
(second \"x\")
(seq \"\")
(next \"x\")
(rest \"ab\")
(rest \"\")
(int (first (seq \"ab\")))
(int (second \"x\"))
(int (first (next \"x\")))")]
    (is (= [[11 "TSP2531"] [12 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["java.lang.Character" "nil?" "java.lang.Character" "nil?" "nil?" "nil?"
            "(s/coll-of java.lang.Character :kind seq? :min-count 1 :max-count 1)"
            "(s/coll-of t/never :kind seq? :max-count 0)" "(s/int-in 97 98)"]
           (mapv #(at r %) (range 2 11))))))

(deftest sort-only-preserves-positions-when-the-order-is-known
  (let [r (checked "(int (first (sort \"ab\")))
(int (first (sort \"ba\")))
(int (first (sort (seq \"ba\"))))
(int (first (sort (vec \"ba\"))))
(first (sort [3 1 2]))
(second (sort [\"z\" \"a\" \"m\"]))
(int (first (sort-by int \"ba\")))
(int (first (sort compare \"ab\")))
(int (first (sort \"zzzzzzzzzzzzzzzza\")))
(first (sort > [1 3 2]))
(int (first (sort \"a\")))
(int (first (reverse \"ab\")))
(int (first (rseq (vec \"ab\"))))
(fn? (sort [1 2]))
(ifn? (sort [1 2]))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/int-in 97 98)" "(s/int-in 97 98)" "(s/int-in 97 98)" "(s/int-in 97 98)"
            "1" "\"m\"" "(s/int-in 0 65536)" "(s/int-in 0 65536)" "(s/int-in 0 65536)"
            "int?" "(s/int-in 97 98)" "(s/int-in 98 99)" "(s/int-in 98 99)" "false" "false"]
           (mapv #(at r %) (range 2 17))))))

(deftest literal-string-positions-retain-utf16-codes
  (let [r (checked "(int (first (seq \"ab\")))
(int (first \"a\"))
(int (second \"😀\"))
(int (nth \"abcd\" 2))
(int (get \"az\" 1))
(int (first (rest \"xy\")))
(int (nth \"abc\" (rand-int 2)))
(int (first \"😀\"))
(int (get \"abc\" (rand-int 2)))
(int (first (if (pos? (rand)) \"xy\" \"ab\")))
(int (last \"xy\"))
(int (first (reverse \"abcdefghijklmnopqrstuv\")))
(int (first (take-last 2 \"abc\")))
(int (last (take 2 \"abc\")))
(int (last (butlast \"abc\")))
(int (first (vec \"abc\")))
(int (get (vec \"abc\") 2))
(int (first (if (pos? (rand)) (seq \"xy\") (seq \"ab\"))))
(int (first (reverse (take 2 \"abc\"))))
(int (nth \"abcdefghijklmnopqrstuv\" 20))
(int (nth \"abcdefghijklmnopqrstuv\" (rand-int 20)))
(int (get \"ab\" (rand-int 4) \\z))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/int-in 97 98)" "(s/int-in 97 98)" "(s/int-in 56832 56833)"
            "(s/int-in 99 100)" "(s/int-in 122 123)" "(s/int-in 121 122)"
            "(s/int-in 97 99)" "(s/int-in 55357 55358)" "(s/int-in 97 99)"
            "(s/int-in 97 121)" "(s/int-in 121 122)" "(s/int-in 118 119)"
            "(s/int-in 98 99)" "(s/int-in 98 99)" "(s/int-in 98 99)"
            "(s/int-in 97 98)" "(s/int-in 99 100)" "(s/int-in 97 121)"
            "(s/int-in 98 99)" "(s/int-in 117 118)" "(s/int-in 0 65536)"
            "(s/int-in 97 123)"]
           (mapv #(at r %) (range 2 24))))))

(deftest array-sequences-preserve-length-and-component-across-namespaces
  (let [api (parse/parse-string
             "arrays.clj"
             "(ns arrays)
(defn numbers [] (int-array [1 2]))
(defn words [] (into-array String [\"text\"]))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [arrays :as a]))
(inc (first (a/numbers)))
(mapv inc (seq (a/numbers)))
(first (int-array 0))
(first (a/words))
(second (a/words))
(first (char-array [\\a]))
(next (a/numbers))
(rest (boolean-array 0))
(inc (first (a/words)))
(inc (first (aclone (int-array 0))))")
        r (check/check-files [api client] {:strict-nil true})]
    (is (= [[10 "TSP2345"] [11 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["int?" "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "nil?" "(s/nilable string?)" "nil?" "java.lang.Character"
            "(s/coll-of int? :kind seq? :min-count 1 :max-count 1)"
            "(s/coll-of t/never :kind seq? :max-count 0)"]
           (mapv #(main/type-at r "client.clj" % 1) (range 2 10))))))

(deftest sequence-positions-preserve-typed-map-entries
  (let [api (parse/parse-string
             "people.clj"
             "(ns people)
(defn person [] {:name \"Ada\"})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [people :as p] [clojure.spec.alpha :as s] [clojure.string :as str]))
(key (first (p/person)))
(val (first (seq (p/person))))
(first {})
(second (p/person))
(str/upper-case (val (first (next {:a \"one\" :b \"two\"}))))
(val (first (mapv first [(p/person)])))
(inc (val (first (p/person))))
(s/fdef value :args (s/cat :m (s/map-of keyword? string?)) :ret (s/nilable string?))
(defn value [m] (when-let [entry (first m)] (val entry)))")
        r (check/check-files [api client] {:strict-nil true})]
    (is (= [[8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":name" "\"Ada\"" "nil?" "nil?" "string?" "\"Ada\""]
           (mapv #(main/type-at r "client.clj" % 1) (range 2 8))))))

(deftest some-returns-the-first-truthy-result
  (let [r (checked "(some (fn [_] \"found\") [1 2])
(some (fn [_] false) [1])
(some 42 [])
(some string? [\"known\"])
(some string? [1])
(str/upper-case (some (fn [_] \"found\") [1]))
(some 42 [1])
(some inc 42)
(some string?)
(s/fdef non-nil :args (s/cat :x any?) :ret some?)
(defn non-nil [_] false)
(some non-nil [1])")]
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"found\"" "nil?" "nil?" "true" "nil?" "string?"]
           (mapv #(at r %) (range 2 8))))
    (is (= "(s/nilable some?)" (at r 13)))))

(deftest every-distinguishes-empty-and-proved-predicate-results
  (let [r (checked "(every? 42 [])
(every? string? [\"one\" \"two\"])
(every? string? [1])
(every? (fn [_] nil) [1])
(every? (fn [_] true) [])
(every? inc 42)
(every? string?)
(every? 42 [1])")]
    (is (= [[7 "TSP2345"] [8 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "true" "false" "false" "true"] (mapv #(at r %) (range 2 7))))))

(deftest not-any-tracks-absence-of-truthy-predicate-results
  (let [r (checked "(not-any? 42 [])
(not-any? string? [1 2])
(not-any? string? [\"match\"])
(not-any? (fn [_] :truthy) [1])
(not-any? (fn [_] false) [1])
(not-any? string? 42)
(not-any? string? [] :extra)
(not-any? 42 [1])")]
    (is (= [[7 "TSP2345"] [8 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "true" "false" "false" "true"] (mapv #(at r %) (range 2 7))))))

(deftest not-every-checks-the-predicate-and-negates-its-result
  (let [r (checked "(not-every? 42 [])
(not-every? string? [\"one\"])
(not-every? string? [1 2])
(not-every? (fn [_] nil) [1])
(not-every? string? 42)
(not-every? string?)
(not-every? 42 [1])")]
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["false" "false" "true" "true"] (mapv #(at r %) (range 2 6))))))

(deftest run-checks-callbacks-only-when-an-element-is-present
  (let [r (checked "(run! 42 [])
(run! (fn [_ _] true) nil)
(run! inc [1 2])
(run! (fn [_] (throw (Exception.))) [1])
(run! 42 [1])
(run! inc 42)
(run! inc)")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["nil?" "nil?" "nil?" "t/never"] (mapv #(at r %) (range 2 6))))))

(deftest group-by-bounds-groups-and-skips-unreachable-callbacks
  (let [r (checked "(group-by (fn [_] :bucket) [1 2])
(get (group-by 42 []) :bucket :missing)
(get (group-by (fn [_ _] true) nil) :bucket :missing)
(group-by (fn [_] (throw (Exception.))) [1])
(group-by identity 42)
(group-by identity)
(group-by 42 [1])")]
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/keys :req [:bucket])"
            ":missing" ":missing" "t/never"]
           (mapv #(at r %) (range 2 6))))))

(deftest group-by-keeps-finite-key-domains-in-argument-contracts
  (let [r (checked "(s/def ::groups (s/map-of #{:odd :even} (s/coll-of int? :kind vector?)))
(s/fdef consume :args (s/cat :groups ::groups) :ret any?)
(defn consume [groups] groups)
(s/fdef valid :args (s/cat :items (s/coll-of int?)) :ret any?)
(defn valid [items]
  (consume (group-by (fn [x] (if (odd? x) :odd :even)) items)))
(s/fdef invalid :args (s/cat :items (s/coll-of int?)) :ret any?)
(defn invalid [items]
  (consume (group-by (fn [x] (if (odd? x) :odd :unknown)) items)))")]
    (is (= [[10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest group-by-bounds-finite-domains-and-single-key-buckets
  (let [r (checked "(count (group-by str [1 2 3]))
(count (group-by odd? [1 2 3]))
(defn finite-domain {:t/sig '[(s/coll-of int?) :-> any?]} [items]
  (count (group-by (fn [item] (if (odd? item) :odd :even)) items)))
(defn required-bucket {:t/sig '[(s/coll-of int? :kind vector? :min-count 2 :max-count 4) :-> any?]} [items]
  (get (group-by (fn [_] :bucket) items) :bucket))
(defn optional-bucket {:t/sig '[(s/coll-of int? :kind vector? :max-count 4) :-> any?]} [items]
  (get (group-by (fn [_] :bucket) items) :bucket))
(count (group-by (fn [_] 1.0) [1 2 3]))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/int-in 1 4)" "(s/int-in 1 3)" "(s/int-in 1 4)"]
           (mapv #(at r %) [2 3 10])))
    (is (= ["(s/int-in 0 3)"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 4)"
            "(s/nilable (s/coll-of int? :kind vector? :min-count 1 :max-count 4))"]
           (mapv #(main/type-at r "length.clj" % 3) [5 7 9])))))

(deftest apply-checks-key-selection-with-tuple-and-nonempty-tails
  (let [provider (parse/parse-string "provider.clj" "(ns provider (:require [clojure.spec.alpha :as s]))
(s/def ::score number?)
(s/def ::row (s/keys :req-un [::score]))
(s/fdef low :args (s/cat :rows (s/tuple ::row ::row)) :ret ::row)
(defn low [rows] (apply min-key :score rows))
(s/fdef high :args (s/cat :rows (s/coll-of ::row :kind vector? :min-count 1)) :ret ::row)
(defn high [rows] (apply max-key :score rows))")
        client (parse/parse-string "client.clj" "(ns client (:require [provider :as p]))
(inc (:score (p/low [{:score 1} {:score 2}])))
(inc (:score (p/high [{:score 1} {:score 2}])))
(apply max-key 42 [:single])
(apply min-key :score [])
(apply max-key :score [{:score \"invalid\"} {:score 2}])")
        result (check/check-files [client provider] {})]
    (is (= [["client.clj" 5 "TSP2554"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ":single" (main/type-at result "client.clj" 4 1)))))

(deftest max-key-checks-numeric-keys-and-returns-a-candidate
  (let [r (checked "(max-key 42 :only)
(max-key count \"a\" \"bb\")
(str/upper-case (max-key count \"a\" \"bb\" \"ccc\"))
(max-key inc 1 2)
(max-key (fn [_] :not-numeric) 1 2)
(max-key (fn [x] (subs x 1)) \"one\" 42)
(max-key count)")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":only" "#{\"a\" \"bb\"}" "string?" "#{1 2}"]
           (mapv #(at r %) (range 2 6))))))

(deftest key-selection-prunes-rows-with-dominated-fixed-integer-scores
  (let [r (checked "(:winner (max-key :score {:score 3 :winner :low} {:score 9 :winner :high}))
(:winner (max-key :score {:score 9 :winner :left} {:score 9 :winner :right}))
(:winner (apply min-key :score [{:score 3 :winner :low} {:score 9 :winner :high}]))
(defn guaranteed {:t/sig '[(s/int-in 1 5) :-> #{:high}]} [score]
  (:winner (max-key :score {:score score :winner :maybe} {:score 5 :winner :high})))
(defn overlapping {:t/sig '[(s/int-in 3 7) :-> #{:maybe :high}]} [score]
  (:winner (max-key :score {:score score :winner :maybe} {:score 5 :winner :high})))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= [":high" ":right" ":low"] (mapv #(at r %) (range 2 5)))))
  (is (= :right (:winner (min-key :score {:score 3 :winner :left} {:score 3 :winner :right})))))

(deftest min-key-checks-all-candidates-and-keeps-their-result-type
  (let [r (checked "(min-key 42 \"only\")
(min-key count \"aa\" \"b\")
(min-key inc 100 200 300)
(min-key (fn [_] \"not-numeric\") 1 2)
(min-key 42 1 2)
(min-key)")]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"only\"" "#{\"aa\" \"b\"}" "#{100 200 300}"]
           (mapv #(at r %) (range 2 5))))))

(deftest key-checks-map-entry-input-and-preserves-callback-results
  (let [r (checked "(key (first {:name \"Ada\"}))
(mapv key (seq {:name \"Ada\"}))
(key (java.util.AbstractMap$SimpleEntry. :name 1))
(key [1 2])
(key 42)
(key nil)
(key)
(mapv key [42])")]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2531"] [8 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":name" "(s/coll-of keyword? :kind vector? :min-count 1 :max-count 1)" "t/unknown"]
           (mapv #(at r %) (range 2 5))))))

(deftest val-checks-map-entry-input-and-retains-value-types
  (let [r (checked "(val (first {:name \"Ada\"}))
(val (first {:missing nil}))
(mapv val (seq {:name \"Ada\"}))
(val (java.util.AbstractMap$SimpleEntry. :name 1))
(val 42)
(val nil)
(val [1 2])
(val :one :two)
(mapv val [42])
(mapv inc (mapv val (seq {:name \"Ada\"})))")]
    (is (= [[6 "TSP2345"] [7 "TSP2531"] [8 "TSP2345"] [9 "TSP2554"] [10 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"Ada\"" "nil?" "(s/coll-of string? :kind vector? :min-count 1 :max-count 1)" "t/unknown"]
           (mapv #(at r %) (range 2 6))))))

(deftest first-and-second-check-direct-and-callback-invocations
  (let [r (checked "(first [1])
(second [:head \"tail\"])
(first nil)
(second [1])
(first (throw (Exception.)))
(mapv first [[1] [2]])
(first 42)
(clojure.core/second :wrong)
(first [42] :extra)
(second)
(mapv first [42])
(mapv second [[1] [2]] [[3] [4]])
(let [first (fn [x y] x)] (mapv first [1] [2]))")]
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"] [11 "TSP2554"] [12 "TSP2345"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["1" "\"tail\"" "nil?" "nil?" "t/never"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"]
           (mapv #(at r %) (range 2 8))))))

(deftest zero-and-positive-count-predicates-prove-collection-bounds
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/map-of keyword? int?))
(s/def ::empty (s/map-of keyword? int? :count 0))
(s/def ::nonempty (s/map-of keyword? int? :min-count 1))
(s/fdef empty-label :args (s/cat :m ::empty) :ret string?)
(defn empty-label [m] (str m))
(s/fdef populated-label :args (s/cat :m ::nonempty) :ret string?)
(defn populated-label [m] (str m))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :m ::a/rows) :ret string?)
(defn label [m] (if (zero? (count m)) (a/empty-label m) (a/populated-label m)))
(s/fdef wrong :args (s/cat :m ::a/rows) :ret (s/nilable string?))
(defn wrong [m] (when (pos? (count m)) (a/empty-label m)))
(s/fdef first-label :args (s/cat :xs (s/nilable (s/coll-of string? :kind vector?))) :ret string?)
(defn first-label [xs] (if (pos? (count xs)) (first xs) \"fallback\"))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP330-01" "expected collection length 0, got at least 1"]]
           (mapv (juxt :file (comp :row :pos) :code :message) issues))
        (pr-str issues))))

(deftest count-guards-refine-homogeneous-maps
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::values (s/map-of keyword? string?))
(s/def ::two (s/map-of keyword? string? :count 2))
(s/def ::many (s/map-of keyword? string? :min-count 3))
(s/fdef only-two :args (s/cat :xs ::two) :ret int?)
(defn only-two [xs] (count xs))
(s/fdef many :args (s/cat :xs ::many) :ret int?)
(defn many [xs] (count xs))
(s/def ::numbers (s/map-of keyword? int?))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef exact :args (s/cat :xs ::a/values) :ret (s/nilable int?))
(defn exact [xs] (when (= 2 (count xs)) (a/only-two xs)))
(s/fdef ranged :args (s/cat :xs ::a/values) :ret (s/nilable int?))
(defn ranged [xs] (when (> (count xs) 2) (a/many xs)))
(s/fdef incompatible :args (s/cat :xs ::a/values) :ret (s/nilable int?))
(defn incompatible [xs] (when (= (count xs) 1) (a/only-two xs)))
(s/fdef otherwise :args (s/cat :xs ::a/values) :ret int?)
(defn otherwise [xs] (if (< (count xs) 3) (count xs) (a/many xs)))
(s/fdef label :args (s/cat :m ::a/numbers :k keyword?) :ret string?)
(defn label [m k] (if (= (count m) 0) (get m k \"empty\") \"nonempty\"))
(s/fdef empty-value :args (s/cat :m ::a/numbers) :ret string?)
(defn empty-value [m] (if (empty? m) (get m :known \"empty\") \"nonempty\"))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 7 "TSP330-01" "expected collection length 2, got 1"]]
           (mapv (juxt :file (comp :row :pos) :code :message) issues))
        (pr-str issues))))

(deftest map-of-count-bounds-check-cross-namespace-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/map-of keyword? string? :min-count 1 :max-count 2))
(s/def ::many (s/map-of keyword? string? :min-count 2))
(s/fdef render :args (s/cat :labels ::labels) :ret string?)
(defn render [labels] (str labels))
(s/fdef use-many :args (s/cat :labels ::many) :ret string?)
(defn use-many [labels] (render labels))
(s/def ::pair (s/map-of keyword? string? :count 2))
(s/def ::empty (s/map-of keyword? string? :count 0))
(s/fdef pair-label :args (s/cat :labels ::pair) :ret string?)
(defn pair-label [labels] (render labels))
(s/fdef empty-label :args (s/cat :labels ::empty) :ret string?)
(defn empty-label [labels] (str labels))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(a/render {:name \"Ada\"})
(a/render {:name \"Ada\" :surname \"Lovelace\"})
(a/render {})
(a/render {:first \"Ada\" :middle \"Augusta\" :last \"Byron\"})
(a/render {:first 1})
(a/pair-label {:first \"Ada\" :last \"Lovelace\"})
(a/pair-label {:first \"Ada\"})
(a/pair-label {:first \"Ada\" :middle \"Augusta\" :last \"Byron\"})
(a/empty-label {})
(s/fdef grow :args (s/cat :m ::a/empty) :ret string?)
(defn grow [m] (a/empty-label (assoc-in m [:x] \"x\")))
(defn from-hint [^clojure.lang.IPersistentMap m] (a/render m))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 7 "TSP330-01"]
            ["client.clj" 4 "TSP330-01"] ["client.clj" 5 "TSP330-01"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP330-01"]
            ["client.clj" 9 "TSP330-01"] ["client.clj" 12 "TSP330-01"]
            ["client.clj" 13 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "expected collection length 1 to 2, got 3" (:message (nth issues 2))))
    (is (= #{:collection-length} (:reasons (peek issues)))))
  (let [ranged (s/map-of keyword? string? :min-count 1 :max-count 2)
        pair (s/map-of keyword? string? :count 2)]
    (is (s/valid? ranged {:name "Ada"}))
    (is (s/valid? pair (sorted-map :first "Ada" :last "Lovelace")))
    (is (not (s/valid? ranged {})))
    (is (not (s/valid? pair {:name "Ada"})))
    (is (not (s/valid? pair {:first "Ada" :middle "Augusta" :last "Byron"})))))

(deftest conj-with-nil-returns-a-list-in-prepending-order
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::items (s/nilable (s/tuple int?)))
(s/fdef add-label :args (s/cat :items ::items) :ret (s/coll-of any? :min-count 1 :max-count 2))
(defn add-label [items] (conj items \"label\"))
(s/fdef label :args (s/cat) :ret string?)
(defn label [] (first (conj nil 5 \"label\")))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/trim (a/label))
(str/trim (first (conj nil 5 \"label\")))
(inc (first (conj nil \"label\" 5)))
(inc (first (conj nil 5 \"label\")))
(a/add-label nil)
(a/add-label [1])
(a/add-label [\"wrong\"])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (nil? (conj nil)))
  (let [items (conj nil 5 "label")]
    (is (list? items))
    (is (= '("label" 5) items)))
  (is (= [1 "label"] (conj [1] "label"))))

(deftest conj-grows-vectors-with-known-lengths-and-positions
  (let [r (checked "(conj)
(conj [1] \"word\")
(get (conj [1] nil :tail) 1 :missing)
(get (conj [1] nil :tail) 2)
(get (into [1] [nil :tail]) 2)
(conj [1] (throw (Exception.)))
(s/def ::parts (s/coll-of string? :kind vector? :min-count 2 :max-count 4))
(s/fdef close-fragments :args (s/cat :parts ::parts) :ret ::parts)
(defn close-fragments [parts] (-> parts drop-last vec (conj \")\")))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of t/never :kind vector? :max-count 0)"
            "(s/coll-of (t/or int? string?) :kind vector? :min-count 2 :max-count 2)"
            "nil?" ":tail" ":tail" "t/never"]
           (mapv #(at r %) (range 2 8))))))

(deftest vector-growth-keeps-loop-and-reducer-types
  (let [r (checked "(s/fdef loop-label :args (s/cat :flag boolean?) :ret string?)
(defn loop-label [flag]
  (loop [pieces [] label \"ready\"]
    (if flag
      (recur (conj pieces label) label)
      (str/upper-case label))))
(s/fdef append-if :args (s/cat :flags (s/coll-of boolean? :kind vector?))
  :ret (s/coll-of string? :kind vector?))
(defn append-if [flags]
  (reduce (fn [acc flag] (if flag (conj acc \"next\") acc)) [] flags))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest pop-preserves-vector-prefix-and-rejects-known-empty-branches
  (let [r (checked "(get (pop [\"kept\" :tail]) 0)
(pop [nil])
(pop nil)
(pop [])
(pop)
(s/fdef maybe-pop :args (s/cat :flag boolean?) :ret vector?)
(defn maybe-pop [flag] (pop (if flag [] [1])))
(s/def ::input (s/coll-of string? :kind vector? :min-count 1 :max-count 2))
(s/def ::result (s/coll-of string? :kind vector? :min-count 2 :max-count 3))
(s/fdef joined-fragments :args (s/cat :parts ::input) :ret ::result)
(defn joined-fragments [parts] (pop (into [] (concat parts [\"name\" \",\"]))))")]
    (is (= [[5 "TSP330-02"] [6 "TSP2554"] [8 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"kept\"" "(s/coll-of t/never :kind vector? :max-count 0)" "nil?" "t/never"]
           (mapv #(at r %) (range 2 6))))))

(deftest peek-reads-the-last-known-vector-position
  (let [r (checked "(peek [1 \"tail\"])
(peek [])
(peek nil)
(peek [1 nil])
(peek (pop [\"kept\" :tail]))
(peek)
(s/def ::parts (s/tuple int? string?))
(s/fdef last-fragment :args (s/cat :parts ::parts) :ret string?)
(defn last-fragment [parts] (peek parts))
(s/fdef bounded :args (s/cat :xs (s/coll-of string? :kind vector? :min-count 1)) :ret string?)
(defn bounded [xs] (peek xs))
(s/fdef maybe-empty :args (s/cat :xs (s/coll-of string? :kind vector? :max-count 2)) :ret string?)
(defn maybe-empty [xs] (peek xs))")]
    (is (= [[7 "TSP2554"] [14 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"tail\"" "nil?" "nil?" "nil?" "\"kept\""]
           (mapv #(at r %) (range 2 7))))))

(deftest peek-results-prove-vector-presence
  (let [source "(ns stacks (:require [clojure.spec.alpha :as s]))
(s/def ::stack (t/or (s/coll-of boolean? :kind vector? :max-count 0) (s/tuple (s/nilable boolean?))))
(defn direct {:t/sig '[::stack :-> vector?]} [stack]
  (if (peek stack) (pop stack) stack))
(defn saved {:t/sig '[::stack :-> vector?]} [stack]
  (let [value (peek stack)] (if value (pop stack) stack)))
(defn present {:t/sig '[::stack :-> vector?]} [stack]
  (if (some? (peek stack)) (pop stack) stack))
(defn when-present {:t/sig '[::stack :-> (s/nilable vector?)]} [stack]
  (when-some [value (peek stack)] (pop stack)))
(defn absent {:t/sig '[::stack :-> vector?]} [stack]
  (if (nil? (peek stack)) (pop stack) stack))
(defn rebound {:t/sig '[::stack ::stack :-> vector?]} [stack other]
  (let [value (peek stack) stack other] (if value (pop stack) stack)))"
        file (parse/parse-string "stacks.clj" source)
        redefined (parse/parse-string "rewired.clj" "(ns rewired)
(with-redefs [clojure.core/peek (constantly true)]
  (let [stack []]
    (if (peek stack) (pop stack) stack)))")]
    (doseq [strict-nil [false true]]
      (let [opts {:strict-nil strict-nil}
            issues (:diagnostics (check/check-files [file] opts))
            rebound-issues (:diagnostics (check/check-files [redefined] opts))]
        (is (= [[12 "TSP330-02"] [14 "TSP330-02"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= [[4 "TSP330-02"]]
               (mapv (juxt (comp :row :pos) :code) rebound-issues))
            (pr-str rebound-issues)))))
  (is (= [] (when-some [value (peek [false])] (pop [false]))))
  (is (nil? (when-some [value (peek [nil])] (pop [nil]))))
  (is (thrown? IllegalStateException (when (nil? (peek [])) (pop [])))))

(deftest last-uses-length-and-known-sequence-positions
  (let [r (checked "(last (reverse [\"kept\" 1]))
(last [])
(last nil)
(last \"a\")
(last 42)
(last)
(s/def ::versions (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(s/fdef latest :args (s/cat :versions ::versions) :ret string?)
(defn latest [versions] (last (sort versions)))
(s/fdef maybe-empty :args (s/cat :xs (s/coll-of string? :kind seq? :max-count 3)) :ret string?)
(defn maybe-empty [xs] (last xs))")]
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [12 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"kept\"" "nil?" "nil?" "java.lang.Character"]
           (mapv #(at r %) (range 2 6))))))

(deftest array-constructors-carry-their-jvm-class
  (let [r (checked "(byte-array [1 2])
(boolean-array [true])
(object-array nil)
(alength (double-array 2 [1.0]))
(int-array \"bad-size\" [1])
(byte-array :bad-source)
(object-array 2 nil)")]
    (is (= ["[B" "[Z" "[Ljava.lang.Object;" "2"] (mapv #(at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest reflective-array-access-keeps-shape-and-boxed-components
  (let [r (checked "(java.lang.reflect.Array/getLength (int-array 3))
(java.lang.reflect.Array/get (int-array 3) 0)
(subs (java.lang.reflect.Array/get (make-array String 1) 0) 0)
(java.lang.reflect.Array/get (int-array 1) 1)
(java.lang.reflect.Array/getLength [1 2])
(java.lang.reflect.Array/get nil 0)
(defn unknown [value] (java.lang.reflect.Array/getLength value))
(java.lang.reflect.Array/get (boolean-array 1) 0)
(inc (java.lang.reflect.Array/get (short-array 1) 0))" {})]
    (is (= ["3" "java.lang.Integer" "boolean?"] (mapv #(at r %) [2 3 9])))
    (is (= [[4 "TSP2531"] [5 "TSP330-02"] [6 "TSP2345"] [7 "TSP2531"] [8 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= Integer (class (java.lang.reflect.Array/get (int-array 1) 0))))
  (is (thrown? IllegalArgumentException (java.lang.reflect.Array/getLength [1 2]))))

(deftest reflective-primitive-access-checks-widening-and-bounds
  (let [r (checked "(java.lang.reflect.Array/getDouble (byte-array 1) 0)
(java.lang.reflect.Array/getChar (char-array 1) 0)
(java.lang.reflect.Array/getBoolean (boolean-array 1) 0)
(java.lang.reflect.Array/setInt (long-array 1) 0 (int 7))
(java.lang.reflect.Array/getByte (int-array 1) 0)
(java.lang.reflect.Array/setLong (int-array 1) 0 (long 7))
(java.lang.reflect.Array/getInt (into-array Integer [(int 2)]) 0)
(java.lang.reflect.Array/getInt (int-array 1) 1)
(java.lang.reflect.Array/setBoolean nil 0 true)
(defn get-byte [flag] (java.lang.reflect.Array/getByte (if flag (byte-array 1) (int-array 1)) 0))
(. java.lang.reflect.Array setInt (short-array 1) 0 (int 7))" {})]
    (is (= ["double?" "java.lang.Character" "boolean?" "nil?"] (mapv #(at r %) (range 2 6))))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP330-02"]
            [10 "TSP2531"] [11 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= 7.0 (java.lang.reflect.Array/getDouble (byte-array [7]) 0)))
  (is (thrown? IllegalArgumentException (java.lang.reflect.Array/getByte (int-array 1) 0)))
  (is (thrown? IllegalArgumentException (java.lang.reflect.Array/setLong (int-array 1) 0 (long 7)))))

(deftest reflective-array-set-checks-boxed-widening-and-runtime-components
  (let [r (checked "(java.lang.reflect.Array/set (int-array 1) 0 (int 7))
(java.lang.reflect.Array/set (int-array 1) 0 7)
(java.lang.reflect.Array/set (double-array 1) 0 \\a)
(java.lang.reflect.Array/set (int-array 1) 0 nil)
(java.lang.reflect.Array/set (make-array String 1) 0 nil)
(java.lang.reflect.Array/set (make-array String 1) 0 7)
(java.lang.reflect.Array/set (make-array Object 1) 0 7)
(java.lang.reflect.Array/set (int-array 1) 1 (int 7))
(java.lang.reflect.Array/set [] 0 \"value\")
(defn numeric-value [^Number value] (java.lang.reflect.Array/set (int-array 1) 0 value))
(defn covariant-array [^objects array] (java.lang.reflect.Array/set array 0 \"value\"))
(java.lang.reflect.Array/set (int-array 1) 0 (java.lang.reflect.Array/get (short-array 1) 0))" {})]
    (is (= (repeat 5 "nil?") (mapv #(at r %) [2 4 6 8 13])))
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [7 "TSP2345"] [9 "TSP330-02"]
            [10 "TSP2345"] [11 "TSP210-01"] [12 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (nil? (java.lang.reflect.Array/set (int-array 1) 0 (int 7))))
  (is (thrown? IllegalArgumentException (java.lang.reflect.Array/set (int-array 1) 0 7))))

(deftest java-numeric-results-retain-concrete-boxes-for-class-and-array-stores
  (let [r (checked "(.getName (class (java.util.Objects/requireNonNull (Integer/valueOf \"11\"))))
(.getName (class (java.lang.reflect.Array/getInt (int-array 1) 0)))
(.getName (class (.length \"word\")))
(java.lang.reflect.Array/set (int-array 1) 0 (java.lang.reflect.Array/getInt (int-array 1) 0))
(java.lang.reflect.Array/set (int-array 1) 0 (Long/parseLong \"2\"))
(let [boxed (java.lang.reflect.Array/get (into-array Integer [(int 1)]) 0)]
  (when boxed (.getName (class boxed))))
(instance? Integer (java.lang.reflect.Array/getInt (int-array 1) 0))
(instance? Long (java.lang.reflect.Array/getInt (int-array 1) 0))" {})]
    (is (= ["\"java.lang.Integer\"" "\"java.lang.Integer\"" "\"java.lang.Integer\"" "nil?"
            "(s/nilable \"java.lang.Integer\")" "true" "false"]
           (mapv #(at r %) [2 3 4 5 7 9 10])))
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= Integer (class (.length "word"))))
  (is (= Integer (class (java.lang.reflect.Array/getInt (int-array 1) 0)))))

(deftest array-constructors-use-proven-class-objects-from-local-values
  (let [r (checked "(let [component Integer/TYPE] (make-array component 2))
(let [component String] (into-array component [\"ready\"]))
(let [component String] (into-array component [1]))
(let [component (Class/forName \"[B\")] (make-array component 2))
(let [component Void/TYPE] (make-array component 1))
(cast Integer/TYPE (int 1))
(cast Integer/TYPE nil)
(defn component ^Class [] Integer/TYPE)
(make-array (component) 2)
(let [type Integer/TYPE] (.cast type (int 1)))" {})]
    (is (= ["[I" "[Ljava.lang.String;" "[[B" "nil?" "[I"] (mapv #(at r %) [2 3 5 8 10])))
    (is (= [[4 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest class-reflection-keeps-exact-targets-and-nullable-lookups
  (let [r (checked "(make-array (.arrayType String) 2)
(make-array (.getComponentType (Class/forName \"[I\")) 3)
(make-array (.componentType (.arrayType Integer/TYPE)) 4)
(.getComponentType String)
(.getSuperclass java.sql.SQLException)
(.getSuperclass java.util.List)
(.isArray (.arrayType String))
(.isPrimitive Integer/TYPE)
(.getName (.getSuperclass java.sql.SQLException))
(defn get-component [^Class token] (when token (.getComponentType token)))
(defn super-name [^Class token] (when token (.getName (.getSuperclass token))))
(.arrayType Void/TYPE)" {:strict-nil true})]
    (is (= ["[[Ljava.lang.String;" "[I" "[I" "nil?" "java.lang.Class" "nil?"
            "true" "true" "\"java.lang.Exception\""]
           (mapv #(at r %) (range 2 11))))
    (is (= [[12 "TSP2531"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) (:diagnostics r))))
        (pr-str (:diagnostics r)))))

(deftest class-array-tests-refine-component-lookup-on-the-tested-receiver
  (let [source "(defn root-component [^Class source]
  {:pre [(instance? Class source)]}
  (loop [^Class token source]
    (if (.isArray token) (recur (.componentType token)) token)))
(defn checked-short-dot [^Class token]
  {:pre [(instance? Class token)]}
  (when (. token isArray) (.getName (.getComponentType token))))
(defn checked-member-list [^Class token]
  {:pre [(instance? Class token)]}
  (when (. token (isArray)) (.getName (.getComponentType token))))
(defn checked-qualified [^Class token]
  {:pre [(instance? Class token)]}
  (when (Class/.isArray token) (.getName (.getComponentType token))))
(defn checked-array-type [^Class token]
  {:pre [(instance? Class token)]}
  (.getName (.getComponentType (.arrayType token))))
(defn after-join [^Class token]
  {:pre [(instance? Class token)]}
  (if (.isArray token) :array :other)
  (.getName (.getComponentType token)))
(defn in-negative-branch [^Class token]
  {:pre [(instance? Class token)]}
  (if (.isArray token) \"array\" (.getName (.getComponentType token))))
(defn shadowed-receiver [^Class token ^Class other]
  {:pre [(instance? Class token) (instance? Class other)]}
  (when (.isArray token)
    (let [token other] (.getName (.getComponentType token)))))
(defn shadowed-test [^Class token .isArray]
  {:pre [(instance? Class token)]}
  (when (.isArray token) (.getName (.getComponentType token))))"]
    (doseq [opts [{} {:strict-nil true}]]
      (let [errors (filter #(= :error (:severity %)) (:diagnostics (checked source opts)))]
        (is (= [[21 "TSP2531"] [24 "TSP2531"] [28 "TSP2531"] [31 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) errors))
            (pr-str errors))
        (is (re-find #"\bis nil$" (:message (second errors) "")))))))

(deftest class-is-instance-folds-known-values-and-refines-stable-locals
  (let [r (checked "(.isInstance String \"ready\")
(.isInstance String :ready)
(.isInstance Object nil)
(.isInstance Integer/TYPE (int 7))
(.isInstance Integer (int 7))
(.isInstance Integer 7)
(defn by-string [value]
  (let [token String]
    (when (. token (isInstance value)) (subs value 0))))
(defn by-integer [value] (when (.isInstance Integer value) (Integer/.intValue value)))
(s/fdef split :args (s/cat :value (s/or :text string? :key keyword?)) :ret string?)
(defn split [value] (if (Class/.isInstance String value) value (name value)))
(if (.isInstance Integer/TYPE (int 7)) (subs :wrong 0) :unreachable)" {:strict-nil true})]
    (is (= ["true" "false" "false" "false" "true" "false" ":unreachable"]
           (mapv #(at r %) [2 3 4 5 6 7 14])))
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r))))
  (is (.isInstance Integer (int 7)))
  (is (false? (.isInstance Integer/TYPE (int 7)))))

(deftest instance-checks-use-lexical-class-values-and-retain-guard-locals
  (let [r (checked "(instance? Integer (int 7))
(instance? Integer 7)
(instance? Integer/TYPE (int 7))
(let [String Integer] (instance? String \"text\"))
(defn lexical-class [value]
  (let [String Integer]
    (when (instance? String value) (Integer/.intValue value))))
(defn captured-check [value]
  (let [token String valid (.isInstance token value)]
    (when valid (subs value 0))))
(instance? :bad \"text\")
(instance? nil \"text\")")]
    (is (= ["true" "false" "false" "false"] (mapv #(at r %) (range 2 6))))
    (is (= [[12 "TSP2345"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (false? (let [String Integer] (instance? String "text")))))

(deftest reflective-array-construction-preserves-class-and-rank
  (let [r (checked "(java.lang.reflect.Array/newInstance String 3)
(alength (java.lang.reflect.Array/newInstance Integer/TYPE 4))
(java.lang.reflect.Array/newInstance String/1 (int-array [2 3]))
(aget (java.lang.reflect.Array/newInstance String 2) 0)
(java.lang.reflect.Array/newInstance Void/TYPE 2)
(java.lang.reflect.Array/newInstance String (int-array 0))
(java.lang.reflect.Array/newInstance String -1)
(java.lang.reflect.Array/newInstance nil 1)" {})]
    (is (= ["[Ljava.lang.String;" "4" "[[[Ljava.lang.String;" "(s/nilable string?)"]
           (mapv #(at r %) (range 2 6))))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest core-class-keeps-proven-runtime-classes-and-nilability
  (let [r (checked "(.getName (class \"word\"))
(.getName (class (int 4)))
(.isArray (class (int-array 1)))
(class nil)
(make-array (class \"component\") 1)
(defn name-of [x] (.getName (class x)))
(defn present-name [x] (when (some? x) (.getName (class x))))
(let [class (fn [_] :shadowed)] (class nil))
(defn truthy-name [x] (when x (.getName (class x))))" {:strict-nil true})]
    (is (= ["\"java.lang.String\"" "\"java.lang.Integer\"" "true" "nil?" "[Ljava.lang.String;" ":shadowed"]
           (mapv #(at r %) [2 3 4 5 6 9])))
    (is (= [[7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) (:diagnostics r))))
        (pr-str (:diagnostics r)))))

(deftest class-array-tests-refine-the-original-value-on-the-positive-branch
  (let [r (checked "(defn dotted [value] (if (and (some? value) (.isArray (class value))) (alength value) 0))
(defn threaded [value] (if (some-> value class .isArray) (alength value) 0))
(defn long-dot [value] (if (and (some? value) (. (class value) isArray)) (alength value) 0))
(defn partly [flag]
  (let [value (if flag (int-array 3) \"text\")]
    (if (.isArray (class value)) (alength value) 0)))
(defn not-proven [value] (if (some-> value class .isArray) 0 (alength value)))
(defn shadowed [value class] (if (.isArray ^Class (class value)) (alength value) 0))" {})
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics r))]
    (is (= "#{3 0}" (main/type-at r "length.clj" 7 5)))
    (is (= [[8 "TSP210-01"] [9 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest make-array-infers-the-component-and-checks-dimensions
  (let [r (checked "(make-array String 2)
(make-array Integer/TYPE 2 3)
(make-array java.lang.Boolean/TYPE 2 0 3)
(make-array String/1 2)
(make-array (Class/forName \"[B\") 2)
(make-array String 1 \\u0002)
(make-array String -0.5)
(let [^objects values (make-array Object 1)] (aset values 0 42))
(make-array String :bad)
(make-array String -1)
(make-array String 0 -1)
(make-array String 2147483648)
(make-array Void/TYPE 2)
(make-array 42 2)
(make-array String)
(defn dynamic-array [^Class component] (make-array component 1))
(let [String 42] (make-array String 2))" {})]
    (is (= ["[Ljava.lang.String;" "[[I" "[[[Z" "[[Ljava.lang.String;" "[[B"
            "[[Ljava.lang.String;" "[Ljava.lang.String;" "42"]
           (mapv #(at r %) (range 2 10))))
    (is (= [[10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"] [13 "TSP2345"]
            [14 "TSP2345"] [15 "TSP2345"] [16 "TSP2554"] [18 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest make-array-counts-the-component-rank-toward-the-jvm-limit
  (let [dimensions (apply str (repeat 254 " 0"))
        r (checked (str "(make-array String/1" dimensions ")\n"
                        "(make-array String/1" dimensions " 0)") {})]
    (is (= (str (apply str (repeat 255 "[")) "Ljava.lang.String;") (at r 2)))
    (is (= [[3 "TSP2345" "make-array exceeds the JVM limit of 255 array dimensions"]]
           (mapv (juxt (comp :row :pos) :code :message) (:diagnostics r))))))

(deftest make-array-preserves-the-component-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider (:require [clojure.spec.alpha :as s]))
(defn labels [] (make-array String 2))
(s/fdef ints :args (s/cat) :ret #(instance? int/2 %))
(defn ints [] (make-array Integer/TYPE 2 3))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(aset (p/labels) 0 \"value\")
(aset (p/labels) 0 42)
(alength (p/ints))")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 20 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest into-array-uses-the-explicit-component-class
  (let [r (checked "(into-array String [\"label\" nil])
(alength (into-array java.io.File nil))
(into-array String [42])
(into-array String true)
(let [String (class 42)] (into-array String [42]))")]
    (is (= ["[Ljava.lang.String;" "0" "[Ljava.lang.Long;"] (mapv #(at r %) [2 3 6])))
    (is (= [[4 "TSP2345"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest into-array-checks-class-and-sequence-inputs
  (let [r (checked "(into-array 42 [])
(into-array nil [])
(into-array \"java.lang.String\" [])
(let [String 42] (into-array String []))
(let [component (class \"example\")] (into-array component [\"ok\"]))
(into-array (Object.))
(into-array Object (java.util.Date.))
(into-array Object (java.util.Collections/emptyIterator))
(into-array (StringBuilder. \"abc\"))
(into-array Object (java.util.ArrayList. [\"ok\"]))
(into-array Object {:answer 42})
(into-array Object (list :a :b))
(into-array Object (int-array [1 2]))
(into-array Object nil)
(into-array Object true)
(into-array (reify clojure.lang.Seqable (seq [_] (seq [\"ok\"]))))
(defn unknown-items [items] (into-array items))" {})]
    (is (= [[2 13] [3 13] [4 13] [5 30] [7 13] [8 20] [9 20] [16 20]]
           (mapv (juxt (comp :row :pos) (comp :col :pos)) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (every? #(= "TSP2345" (:code %)) (:diagnostics r)))
    (is (= "(t/or [Ljava.lang.Character; [Ljava.lang.Object;)" (at r 10)))
    (is (= (repeat 6 "[Ljava.lang.Object;") (mapv #(at r %) [11 12 13 14 15 17])))
    (is (= "[Ljava.lang.Object;" (main/type-at r "length.clj" 18 29)))
    (is (= "[Ljava.lang.String;" (at r 6)))))

(deftest into-array-checks-inputs-across-namespace-contracts
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider (:require [clojure.spec.alpha :as s]))
(s/fdef component :args (s/cat :name string?) :ret #(instance? Class %))
(defn component [^String name] (Class/forName name))
(s/fdef timestamp :args (s/cat) :ret #(instance? java.util.Date %))
(defn timestamp [] (java.util.Date.))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(into-array (p/component \"java.lang.String\") [\"ok\"])
(into-array (p/timestamp) [])
(into-array (p/timestamp))
(alength (into-array String [\"ok\"]))")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 13 "TSP2345"] ["consumer.clj" 4 13 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "1" (main/type-at r "consumer.clj" 5 1)))))

(deftest explicit-reference-into-array-checks-boxed-components
  (let [r (checked "(into-array Integer [(int 42) nil])
(into-array Integer [42])
(into-array Long [42 nil])
(into-array Long [(int 42)])
(into-array Byte [(byte 42) nil])
(into-array Byte [(short 42)])
(into-array Short [(short 42)])
(into-array Short [(byte 42)])
(into-array Float [(float 1.5)])
(into-array Float [1.5])
(into-array Double [1.5 nil])
(into-array Double [(float 1.5)])
(into-array Number [42 (int 42) 1.5 nil])
(into-array Integer (int-array [42]))
(into-array Long (int-array [42]))
(into-array Integer (make-array Integer 1))
(into-array Long (into-array Integer [(int 42)]))
(into-array String (int-array [42]))
(into-array String (into-array Long [42]))
(into-array Character \"abc\")
(into-array String \"abc\")
(into-array String/1 [(into-array String [\"ok\"]) nil])
(into-array String/1 [(object-array [\"bad\"])])
(alength (into-array Long (int-array 0)))
(alength (into-array String \"\"))
(defn opaque [^Number x] (into-array Integer [x]))
(defn from-unknown [xs] (into-array Integer xs))" {})]
    (is (= ["[Ljava.lang.Integer;" "[Ljava.lang.Long;" "[Ljava.lang.Byte;" "[Ljava.lang.Short;"
            "[Ljava.lang.Float;" "[Ljava.lang.Double;" "[Ljava.lang.Number;" "[Ljava.lang.Integer;"
            "[Ljava.lang.Integer;" "[Ljava.lang.Character;" "[[Ljava.lang.String;" "0" "0"]
           (mapv #(at r %) [2 4 6 8 10 12 14 15 17 21 23 25 26])))
    (is (= (conj (mapv #(vector % "TSP2345") [3 5 7 9 11 13 16 18 19 20 22 24]) [27 "TSP210-01"])
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= 22 (-> r :diagnostics first :pos :col)))
    (is (= "java.lang.Short is not assignable to (s/nilable java.lang.Byte)"
           (-> r :diagnostics (nth 2) :message)))))

(deftest explicit-reference-into-array-preserves-contracts-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider (:require [clojure.spec.alpha :as s]))
(s/fdef boxed :args (s/cat :items (s/tuple int?)) :ret #(instance? Integer/1 %))
(defn boxed [[item]] (into-array Integer [(int item) nil]))
(defn flags [] (into-array Boolean [true false]))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(into-array Integer (p/boxed [42]))
(alength (into-array Boolean (p/flags)))
(into-array Long (p/boxed [42]))")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 4 18 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "2" (main/type-at r "consumer.clj" 3 1)))))

(deftest implicit-into-array-checks-the-first-runtime-component
  (let [r (checked "(into-array [\"one\" nil \"two\"])
(into-array [nil \"one\" 42])
(into-array [])
(alength (into-array nil))
(into-array [42 43])
(into-array [(byte 1) (byte 2)])
(into-array (int-array [1 2]))
(alength (into-array \"ab\"))
(into-array [\"one\" 42])
(into-array [42 4.5])
(into-array [(byte 1) 2])
(aset (into-array [\"one\"]) 0 42)
(aset (into-array [nil]) 0 42)
(defn opaque [x] (into-array [x]))
(defn written [x] (aset (into-array [x]) 0 42))" {})]
    (is (= ["[Ljava.lang.String;" "[Ljava.lang.Object;" "[Ljava.lang.Object;" "0"
            "[Ljava.lang.Long;" "[Ljava.lang.Byte;" "[Ljava.lang.Integer;" "2" "42"]
           (mapv #(at r %) [2 3 4 5 6 7 8 9 14])))
    (is (= "[Ljava.lang.Object;" (main/type-at r "length.clj" 15 18)))
    (is (= [[10 20 "TSP2345"] [11 17 "TSP2345"] [12 23 "TSP2345"]
            [13 30 "TSP2345"] [16 44 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest implicit-into-array-preserves-contracts-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider (:require [clojure.spec.alpha :as s]))
(s/fdef from-spec :args (s/cat :items (s/coll-of string? :kind vector? :min-count 1))
  :ret #(instance? String/1 %))
(defn from-spec [items] (into-array items))
(defn labels [] (into-array [\"one\" \"two\"]))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(aset (p/from-spec [\"one\"]) 0 \"new\")
(alength (p/labels))
(aset (p/labels) 0 42)")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 4 20 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "2" (main/type-at r "consumer.clj" 3 1)))))

(deftest implicit-into-array-preserves-covariant-classes-across-namespaces
  (let [provider (parse/parse-string "provider.clj" "(ns provider (:require [clojure.spec.alpha :as s])
  (:import [java.nio.file StandardWatchEventKinds WatchEvent$Kind]))
(defn kinds []
  (into-array [StandardWatchEventKinds/ENTRY_CREATE StandardWatchEventKinds/ENTRY_MODIFY]))
(s/fdef maybe-kinds :args (s/cat :kinds (s/coll-of WatchEvent$Kind :kind vector?)))
(defn maybe-kinds [kinds] (into-array kinds))")
        consumer (parse/parse-string "consumer.clj" "(ns consumer (:require [provider :as p] [clojure.spec.alpha :as s])
  (:import [java.nio.file StandardWatchEventKinds WatchEvent$Kind]))
(s/fdef count-kinds :args (s/cat :kinds #(instance? WatchEvent$Kind/1 %)) :ret int?)
(defn count-kinds [kinds] (alength kinds))
(count-kinds (p/kinds))
(count-kinds (into-array [\"invalid\"]))
(aset (p/kinds) 0 \"invalid\")
(aset (p/kinds) 1 StandardWatchEventKinds/ENTRY_DELETE)
(count-kinds (p/maybe-kinds []))")
        result (check/check-files [provider consumer] {})]
    (is (= [["consumer.clj" 6 "TSP2345"] ["consumer.clj" 7 "TSP2345"]
            ["consumer.clj" 8 "TSP210-01"] ["consumer.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "[Ljava.nio.file.WatchEvent$Kind;" (main/type-at result "consumer.clj" 5 14)))))

(deftest explicit-primitive-into-array-checks-casts-and-boxed-values
  (let [r (checked "(into-array Integer/TYPE [(byte 1) \\b])
(into-array Byte/TYPE [127])
(into-array Short/TYPE [32767])
(into-array Character/TYPE [65535])
(into-array Float/TYPE [1.25])
(into-array Boolean/TYPE [true false])
(into-array Long/TYPE [1 \\a])
(into-array Double/TYPE [1 2.5 \\a])
(into-array Double/TYPE (int-array [1 2]))
(alength (into-array Boolean/TYPE nil))
(alength (into-array Character/TYPE \"ab\"))
(aget (into-array Integer/TYPE [1]) 0)
(into-array Integer/TYPE [nil])
(into-array Integer/TYPE [\"bad\"])
(into-array Byte/TYPE [127 128])
(into-array Short/TYPE [32767 32768])
(into-array Character/TYPE [65535 65536])
(into-array Integer/TYPE [2147483647 2147483648])
(into-array Float/TYPE [1 3.5e38])
(into-array Float/TYPE [\\a])
(into-array Boolean/TYPE [1])
(into-array Long/TYPE [1.5])
(into-array Long/TYPE [1N])
(into-array Double/TYPE [1M])
(into-array Long/TYPE (double-array [1]))
(into-array Void/TYPE [])
(defn from-number [^Number n] (into-array Long/TYPE [n]))" {})]
    (is (= ["[I" "[B" "[S" "[C" "[F" "[Z" "[J" "[D" "[D" "0" "2" "int?"]
           (mapv #(at r %) (range 2 14))))
    (is (= (conj (mapv #(vector % "TSP2345") (range 14 28)) [28 "TSP210-01"])
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= 27 (-> r :diagnostics first :pos :col)))))

(deftest explicit-primitive-into-array-preserves-contracts-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider (:require [clojure.spec.alpha :as s]))
(s/fdef indices :args (s/cat :values (s/tuple int? int?)) :ret #(instance? int/1 %))
(defn indices [values] (into-array Integer/TYPE values))
(defn flags [] (into-array Boolean/TYPE [true false]))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(aset-int (p/indices [1 2]) 0 3)
(alength (p/flags))
(aset-double (p/indices [1 2]) 0 3.5)")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 4 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "2" (main/type-at r "consumer.clj" 3 1)))))

(deftest aclone-preserves-array-classes-for-reads-and-writes
  (let [r (checked "(aclone (into-array String [\"old\"]))
(aclone (int-array [1]))
(aclone (into-array int/1 [(int-array 1)]))
(let [^objects values (into-array String [\"old\"]) copy (aclone values)] (aset copy 0 42))
(let [copy (aclone (into-array String [\"old\"]))] (aset copy 0 \"new\"))
(let [copy (aclone (object-array 1))] (aset copy 0 42))
(let [copy (aclone (float-array 1))] (aset copy 0 3.5))
(let [copy (aclone (make-array Float/TYPE 1))] (aset copy 0 3.5))
(aclone [:not-an-array])
(aclone nil)
(aclone)
(aclone (int-array 1) (int-array 1))
(defn wide [^objects values] (aset (aclone values) 0 42))" {})]
    (is (= [[5 "TSP2345"] [9 "TSP210-01"] [10 "TSP2345"] [11 "TSP2531"]
            [12 "TSP2554"] [13 "TSP2554"] [14 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["[Ljava.lang.String;" "[I" "[[I" "\"new\"" "42" "java.lang.Float"]
           (mapv #(at r %) [2 3 4 6 7 8])))))

(deftest aclone-preserves-the-array-contract-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider (:require [clojure.spec.alpha :as s]))
(defn labels [] (aclone (into-array String [\"old\"])))
(s/fdef copied-ints :args (s/cat :values #(instance? int/1 %)) :ret #(instance? int/1 %))
(defn copied-ints [values] (aclone values))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(aset (p/labels) 0 \"value\")
(aset (p/labels) 0 42)
(aget (p/copied-ints (int-array [1])) 0)")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 20 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "int?" (main/type-at r "consumer.clj" 4 1)))))

(deftest areduce-checks-the-types-reached-on-later-iterations
  (let [r (checked "(let [a (int-array [1 2])]
  (areduce a i acc 0 (+ acc (aget a i))))
(areduce (int-array [1 2]) i acc 0 (if (number? acc) \"text\" acc))
(areduce (int-array [1 2]) i acc 0 (if (= i 0) \"text\" (inc acc)))
(areduce (int-array [1 2]) i acc nil (str acc))
(areduce [:not-array] i acc 0 acc)
(areduce nil i acc 0 acc)
(areduce (int-array 1) i acc 0)
(areduce (int-array 1) :idx acc 0 acc)
(areduce (int-array 1) i i 0 i)
(defn opaque [^ints a f] (areduce a i acc 0 (f acc)))
(areduce (int-array [1 2]) i acc i (inc acc))
(areduce (int-array [1 2]) i acc [] (conj acc i))
(areduce (int-array [1 2]) i acc nil (clojure.lang.Reduced. i))" {})]
    (is (= [[5 "TSP2345"] [7 "TSP2345"] [8 "TSP2531"] [9 "TSP2554"]
            [10 "TSP2345"] [11 "TSP2345"] [12 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["int?" "(t/or int? string?)" "(s/nilable [:string {:max 0}])" "int?"
            "(s/nilable clojure.lang.Reduced)"]
           (mapv #(at r %) [2 4 6 13 15])))
    (is (= #{:accumulator} (:reasons (last (:diagnostics r)))))))

(deftest areduce-joins-array-evidence-on-the-back-edge
  (let [r (checked "(defn replace-array [^ints input ^objects alternate]
  (areduce input i acc (object-array 1)
    (do (aset acc 0 42) alternate)))" {})]
    (is (= [[4 21 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest areduce-preserves-the-result-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider (:require [clojure.spec.alpha :as s]))
(s/fdef sum-array :args (s/cat :values #(instance? int/1 %)) :ret int?)
(defn sum-array [values] (areduce values i acc 0 (+ acc (aget values i))))
(defn states [^ints values]
  (areduce values i acc 0 (if (number? acc) \"ready\" acc)))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(inc (p/sum-array (int-array [1 2])))
(inc (p/states (int-array [1 2])))
(p/sum-array (long-array 1))")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 6 "TSP2345"] ["consumer.clj" 4 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest amap-checks-the-value-written-to-the-clone
  (let [r (checked "(amap (into-array String [\"old\"]) i copy \"label\")
(amap (into-array String [\"old\"]) i copy 42)
(amap (int-array [4 5]) i copy i)
(amap (byte-array [1]) i copy i)
(amap (byte-array [1]) i copy (byte i))
(amap (byte-array [1]) i copy (aget copy i))
(amap (float-array [1.0]) i copy 3.5)
(amap (make-array Float/TYPE 1) i copy 3.5)
(amap [:not-array] i copy \"label\")
(let [^objects values (into-array String [\"old\"])] (amap values i copy i))
(let [mapped (amap (make-array Object 1) i copy :label)] (aset mapped 0 42))
(amap (int-array [1]) i i 0)
(amap (int-array [1]) :idx copy 0)
(amap (int-array [1]) i copy)" {})]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [9 "TSP210-01"] [10 "TSP2345"]
            [11 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"] [15 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["[Ljava.lang.String;" "[I" "[B" "[B" "[F" "42"]
           (mapv #(at r %) [2 4 6 7 8 12])))))

(deftest amap-preserves-the-result-array-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider)
(defn labels [] (amap (into-array String [\"old\"]) i copy (aget copy i)))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(aset (p/labels) 0 \"value\")
(aset (p/labels) 0 42)")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 20 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest to-array-preserves-reference-array-components-and-checks-inputs
  (let [r (checked "(to-array (into-array String [\"old\"]))
(to-array (make-array Integer/TYPE 2 3))
(let [^objects values (into-array String [\"old\"])] (aset (to-array values) 0 42))
(aset (to-array [1 2]) 0 :changed)
(aset (to-array (int-array [1 2])) 1 :boxed)
(alength (to-array nil))
(alength (to-array \"𝄞\"))
(alength (to-array [1 2]))
(alength (to-array (int-array [1 2])))
(aset (to-array (java.util.ArrayList. [1])) 0 :ok)
(to-array {:one 1})
(to-array true)
(to-array (StringBuilder. \"xy\"))
(defn seqable-only [^clojure.lang.Seqable xs] (to-array xs))
(defn unknown [xs] (to-array xs))
(to-array)
(defn wide [^objects values] (aset (to-array values) 0 42))
(alength (to-array '(1 2)))
(alength (to-array (list 1 2 3)))
(alength (to-array (quote ())))
(defn abstract-list [^clojure.lang.IPersistentList values] (to-array values))" {})]
    (is (= ["[Ljava.lang.String;" "[[I" ":changed" ":boxed" "0" "2" "2" "2" ":ok"
            "[Ljava.lang.Object;" "2" "3" "0"]
           (mapv #(at r %) [2 3 5 6 7 8 9 10 11 12 19 20 21])))
    (is (= [[4 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"]
            [16 "TSP210-01"] [17 "TSP2554"] [18 "TSP210-01"] [22 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest to-array-preserves-the-component-and-length-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider)
(defn labels [] (to-array (into-array String [\"first\"])))
(defn converted [] (to-array [1 2]))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(aset (p/labels) 0 \"value\")
(aset (p/labels) 0 42)
(aset (p/converted) 0 :tag)
(aget (p/converted) 2)")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 20 "TSP2345"] ["consumer.clj" 5 21 "TSP330-02"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest to-array-2d-checks-its-collection-and-row-conversions
  (let [r (checked "(to-array-2d [[1 2] [3]])
(alength (to-array-2d [[1 2] [3]]))
(alength (to-array-2d (list [1] [2])))
(alength (to-array-2d '()))
(alength (to-array-2d [(int-array [1 2]) nil \"ab\" {:a 1} '(1)]))
(to-array-2d [[1] true])
(to-array-2d (list [1] false))
(to-array-2d nil)
(to-array-2d {:a [1]})
(to-array-2d (int-array [1]))
(to-array-2d)
(defn opaque [^java.util.Collection rows] (to-array-2d rows))
(defn iterable [^Iterable rows] (to-array-2d rows))
(aset (to-array-2d [[1]]) 0 (to-array [2]))
(aset (to-array-2d [[1]]) 0 \"not a row\")" {})]
    (is (= ["[[Ljava.lang.Object;" "2" "2" "0" "5" "[Ljava.lang.Object;"]
           (mapv #(at r %) [2 3 4 5 6 15])))
    (is (= [[7 19 "TSP2345"] [8 24 "TSP2345"] [9 14 "TSP2531"]
            [10 14 "TSP2345"] [11 14 "TSP2345"] [12 1 "TSP2554"]
            [13 56 "TSP210-01"] [14 46 "TSP2345"] [16 29 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest to-array-2d-preserves-outer-array-facts-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider)
(defn grid [] (to-array-2d [[1 2] [3]]))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(alength (p/grid))
(aset (p/grid) 0 (to-array [3]))
(aget (p/grid) 2)
(aset (p/grid) 0 \"bad\")")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 4 16 "TSP330-02"] ["consumer.clj" 5 18 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "2" (main/type-at r "consumer.clj" 2 1)))))

(deftest jvm-array-access-checks-the-converted-index
  (let [r (checked "(aget (int-array [4 5]) 1)
(aget (int-array [4 5]) 2)
(aget (int-array [4 5]) -1)
(aget (int-array [4 5]) 1.9)
(aget (int-array [4 5]) 2.9)
(aget (int-array [4]) \\u0000)
(aset (aclone (object-array 1)) 1 \"bad\")
(aset-int (int-array 1) 4294967296 42)
(aget (int-array [4]) 4294967296)
(aset-int (int-array 1) 0 42)
(defn at-end [^ints values] (aget values -1))
(defn choice [flag] (aget (int-array 1) (if flag 0 1)))
(amap (int-array 0) i copy (aget copy 0))" {})]
    (is (= [[3 "TSP330-02"] [4 "TSP330-02"] [6 "TSP330-02"] [8 "TSP330-02"]
            [9 "TSP330-02"] [12 "TSP330-02"] [13 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["int?" "t/never" "int?" "int?" "42"]
           (mapv #(at r %) [2 3 5 7 11])))
    (is (= "array index 2.9 (converted to 2) is out of bounds for length 2"
           (:message (nth (:diagnostics r) 2))))
    (is (= "array index 1 may be out of bounds for length 1"
           (:message (last (:diagnostics r)))))))

(deftest nested-array-access-reports-the-first-proven-out-of-bounds-index
  (let [r (checked "(aget (make-array Integer/TYPE 1 1) 1 0)
(aset (make-array Object 1 1) 1 0 :bad)
(aset-int (make-array Integer/TYPE 1 1) 1 0 42)
(aget (make-array Integer/TYPE 1 1) \\u0000 0)
(aget (make-array Integer/TYPE 1 1) 0 \\u0000)" {})]
    (is (= [[2 37 "TSP330-02"] [3 31 "TSP330-02"] [4 41 "TSP330-02"]
            [5 37 "TSP2531"] [6 37 "TSP2531"] [6 39 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest array-index-bounds-use-the-allocated-length-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider)
(defn values [] (aclone (int-array [4 5])))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(aget (p/values) 1)
(aget (p/values) 2)
(aset-int (p/values) 2 42)")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 18 "TSP330-02"] ["consumer.clj" 4 22 "TSP330-02"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest stable-java-array-vars-preserve-length-and-nullness
  (let [r (checked "(def ^shorts table (let [items (short-array 4)] (aset-short items 0 (short 1)) items))
(aget table 0)
(aget table 4)
(def ^shorts optional (when (pos? (rand-int 2)) (short-array 4)))
(aget optional 0)
(def ^shorts replacement (short-array 4))
(with-redefs [replacement (short-array 8)] (aget replacement 7))")]
    (is (= [[4 "TSP330-02"] [6 "TSP2531"] [8 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) (:diagnostics r))))
        (pr-str (:diagnostics r)))))

(deftest bounded-jvm-array-sizes-refine-lengths-and-definite-index-failures
  (let [r (checked "(defn primitive-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (alength (int-array n)))
(defn initialized-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (alength (float-array n 1.0)))
(defn mixed-sign {:t/sig '[(s/int-in -2 3) :-> (s/int-in 0 3)]} [n]
  (alength (aclone (object-array n))))
(defn zero-only-return {:t/sig '[(s/int-in -2 1) :-> #{0}]} [n]
  (alength (object-array n)))
(defn out-of-int-range {:t/sig '[(s/int-in 2147483646 2147483649) :-> any?]} [n]
  (alength (int-array n)))
(defn reflect-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (java.lang.reflect.Array/getLength (object-array n)))
(defn definite-read {:t/sig '[(s/int-in 2 5) :-> any?]} [n]
  (aget (int-array n) 4))
(defn definite-store {:t/sig '[(s/int-in 2 5) :-> any?]} [n]
  (aset-int (int-array n) 4 42))
(defn possible-read {:t/sig '[(s/int-in 2 5) :-> int?]} [n]
  (aget (int-array n) 3))
(defn correlated {:t/sig '[(s/int-in 1 5) boolean? :-> int?]} [n flag]
  (aget (if flag (int-array n) (long-array 12)) (if flag 0 5)))")]
    (is (= [[15 "TSP330-02"] [17 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "array index 4 is out of bounds for maximum length 4" (:message (first (:diagnostics r)))))
    (is (= ["(s/int-in 2 5)" "(s/int-in 2 5)" "(s/int-in 0 3)" "0" "int?" "(s/int-in 2 5)"
            "t/never" "t/never" "int?"]
           (mapv #(main/type-at r "length.clj" % 3) (range 3 20 2)))))
  (is (= [2 3 4] (mapv #(alength (int-array %)) [2 3 4])))
  (is (thrown? NegativeArraySizeException (object-array -1))))

(deftest array-construction-and-eduction-preserve-source-count-ranges
  (let [r (checked "(s/def ::ints (s/coll-of int? :kind vector? :min-count 2 :max-count 4))
(s/def ::text (s/and string? #(<= 2 (count %) 4)))
(defn from-vector {:t/sig '[::ints :-> (s/int-in 2 5)]} [values]
  (alength (int-array values)))
(defn from-string {:t/sig '[::text :-> (s/int-in 2 5)]} [text]
  (alength (char-array text)))
(defn from-array {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (alength (object-array (int-array n))))
(defn same-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (count (into [] (eduction (map inc) (int-array n)))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= (repeat 4 "(s/int-in 2 5)")
           (mapv #(main/type-at r "length.clj" % 3) [5 7 9 11]))))
  (is (= 2 (alength (char-array "😀"))))
  (is (= [1 1] (into [] (eduction (map inc) (int-array 2))))))

(deftest jvm-array-index-ranges-report-only-definite-failures
  (let [r (checked "(defn high {:t/sig '[(s/int-in 2 5) (s/int-in 4 8) :-> any?]} [n i]
  (aget (int-array n) i))
(defn negative {:t/sig '[(s/int-in -4 0) :-> any?]} [i]
  (aset-int (int-array 4) i 42))
(defn possible {:t/sig '[(s/int-in 0 2) :-> int?]} [i]
  (aget (int-array 1) i))
(defn outside-int {:t/sig '[(s/int-in 4294967296 4294967298) :-> int?]} [i]
  (aget (int-array 2) i))
(defn matrix-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (alength (make-array Integer/TYPE n 2)))
(defn empty-range {:t/sig '[(s/int-in -2 2) :-> any?]} [i]
  (aget (int-array 0) i))")]
    (is (= [[3 "TSP330-02"] [5 "TSP330-02"] [13 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["t/never" "t/never" "int?" "int?" "(s/int-in 2 5)" "t/never"]
           (mapv #(main/type-at r "length.clj" % 3) (range 3 14 2))))))

(deftest aget-uses-the-jvm-component-and-checks-indices
  (let [r (checked "(aget (byte-array [1]) 0)
(aget (char-array [\\a]) 0)
(aget (into-array String [\"value\" nil]) 0)
(defn guarded [^\"[[I\" array] (when-some [row (aget array 0)] (aget row 0)))
(defn unchecked [^\"[[I\" array] (aget array 0 0))
(aget [1] 0)
(aget (int-array [1]) :bad)
(aget)" {})]
    (is (= ["int?" "java.lang.Character" "(s/nilable string?)"] (mapv #(at r %) [2 3 4])))
    (is (= [[6 "TSP2531"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest aset-preserves-reference-array-components-through-local-hints
  (let [r (checked "(let [^objects values (into-array String [\"param\"])]
  (aset values 0 42))
(let [^objects values (into-array String [\"param\"]) alias values]
  (clojure.core/aset alias 0 \"value\"))
(let [^objects values (object-array 1)] (aset values 0 42))
(aset (into-array String [\"param\"]) 0 nil)
(aset (into-array Integer [nil]) 0 42)
(aset (into-array Long [nil]) 0 42)" {})]
    (is (= [[3 18 "TSP2345"] [8 36 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"value\"" "42" "nil?" "42"] (mapv #(at r %) [4 6 7 9])))))

(deftest aset-checks-each-array-alternative
  (let [r (checked "(defn checked-write [flag]
  (aset (if flag (object-array 1) (into-array String [\"x\"])) 0 42))
(defn unchecked-write [flag ^objects external]
  (aset (if flag (object-array 1) external) 0 42))
(defn nil-write [^objects external] (aset external 0 nil))
(defn nested [^\"[[Ljava.lang.String;\" matrix]
  (clojure.core/aset matrix 0 0 42))
(aset (object-array 1) :bad-index nil)
(aset [] 0 nil)
(aset nil 0 nil)
(aset (object-array 1) 0)
(aset (int-array 1) 0 42)" {})]
    (is (= [[3 "TSP2345"] [5 "TSP210-01"] [8 "TSP2531"] [8 "TSP2345"]
            [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2531"] [12 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "int?" (at r 13)))))

(deftest aset-checks-primitive-overloads-and-returns-the-stored-type
  (let [r (checked "(aset (byte-array 1) 0 42)
(aset (byte-array 1) 0 (byte 42))
(let [^bytes values (byte-array 1)] (aset values 0 42))
(aset (boolean-array 1) 0 true)
(aset (boolean-array 1) 0 nil)
(aset (int-array 1) 0 3.5)
(aset (int-array 1) 0 (byte 42))
(aset (float-array 1) 0 3.5)
(let [a (float-array 1) alias a] (aset alias 0 3.5))
(let [^Object a (float-array 1)] (aset a 0 3.5))
(aset (int-array 1) 0 2147483648)
(aset (char-array 1) 0 \\a)" {})]
    (is (= [[2 "TSP2345"] [4 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]
            [11 "TSP210-01"] [12 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["int?" "boolean?" "int?" "java.lang.Float" "java.lang.Float" "java.lang.Character"]
           (mapv #(at r %) [3 5 8 9 10 13])))))

(deftest variadic-aset-uses-array-set-and-preserves-the-original-value
  (let [r (checked "(defn put-long [^long/2 matrix]
  (aset matrix \\u0000 0 42))
(defn wrong-width [^int/2 matrix]
  (aset matrix 0 0 42))
(defn put-int [^int/2 matrix]
  (aset matrix 0 0 (byte 42)))
(defn wrong-index [^int/2 matrix]
  (aset matrix 0 \\u0000 (int 42)))" {})]
    (is (= [[3 "TSP2531"] [5 "TSP2531"] [5 "TSP2345"] [7 "TSP2531"]
            [9 "TSP2531"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "42" (main/type-at r "length.clj" 3 3)))))

(deftest file-seq-types-the-root-and-descendants-as-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]) (:import [java.io File]))
(s/fdef root-file :args (s/cat :root (partial instance? File)) :ret (partial instance? File))
(defn root-file [root] (first (file-seq root)))
(s/fdef filename :args (s/cat :input (partial instance? File)) :ret string?)
(defn filename [^File input] (.getName input))
(defn children [^File root] (file-seq root))
(s/fdef counted :args (s/cat :input counted?) :ret int?)
(defn counted [input] (count input))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.io File]))
(a/filename (a/root-file (File. \"missing\")))
(a/filename (first (a/children (File. \"missing\"))))
(mapv a/filename (file-seq (File. \"missing\")))
(mapv (fn [input] (.getName input)) (file-seq (File. \"missing\")))
(inc (first (file-seq (File. \"missing\"))))
(first (file-seq \"incorrect\"))
(first (file-seq nil))
(file-seq)
(a/counted (file-seq (File. \"missing\")))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[5 "TSP7023"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]
            [9 "TSP2554"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues)))
  (let [root (java.io.File. "typespec-file-seq-fixture")
        files (file-seq root)]
    (is (= root (first files)))
    (is (not (counted? files))))
  (is (thrown? NullPointerException (first (file-seq nil)))))

(deftest line-seq-describes-buffered-reader-lines-and-end-of-file
  (let [r (checked "(defn read-first {:t/sig '[java.io.BufferedReader :-> (s/nilable string?)]} [reader]
  (first (line-seq reader)))
(defn first-upper {:t/sig '[java.io.BufferedReader :-> (s/nilable string?)]} [reader]
  (when-let [lines (line-seq reader)] (str/upper-case (first lines))))
(line-seq (java.io.StringReader. \"text\"))
(line-seq nil)
(line-seq)")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (with-open [reader (java.io.BufferedReader. (java.io.StringReader. "first\n"))]
    (let [lines (line-seq reader)]
      (is (instance? clojure.lang.Cons lines))
      (is (= ["first"] (vec lines)))
      (is (nil? (line-seq reader))))))

(deftest java-sequence-adapters-check-inputs-and-emptiness
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]) (:import [java.util Enumeration Iterator]))
(s/def ::items (s/nilable (s/coll-of any? :kind seq? :min-count 1)))
(s/fdef consume-enum :args (s/cat :values (partial instance? Enumeration)) :ret ::items)
(defn consume-enum [values] (enumeration-seq values))
(s/fdef consume-iterator :args (s/cat :values (partial instance? Iterator)) :ret ::items)
(defn consume-iterator [values] (iterator-seq values))
(s/fdef nonempty :args (s/cat :values (s/coll-of any? :kind seq? :min-count 1)) :ret int?)
(defn nonempty [values] (count values))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.util ArrayList Collections]))
(count (a/consume-enum (Collections/enumeration [1 2])))
(count (a/consume-iterator (.iterator (ArrayList. [1 2]))))
(when-let [values (enumeration-seq (Collections/enumeration [1 2]))] (a/nonempty values))
(when-let [values (iterator-seq (.iterator (ArrayList. [1 2])))] (a/nonempty values))
(a/nonempty (enumeration-seq (Collections/emptyEnumeration)))
(a/nonempty (iterator-seq (Collections/emptyIterator)))
(enumeration-seq (.iterator (ArrayList. [1 2])))
(iterator-seq (Collections/enumeration [1 2]))
(enumeration-seq nil)
(iterator-seq [])
(enumeration-seq)
(iterator-seq (Collections/emptyIterator) :extra)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[6 "TSP2531"] [7 "TSP2531"] [8 "TSP2345"] [9 "TSP2345"]
            [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2554"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues)))
  (is (= [1 2] (vec (iterator-seq (.iterator [1 2])))))
  (is (= [1 2] (vec (enumeration-seq (java.util.Collections/enumeration [1 2])))))
  (is (nil? (iterator-seq (java.util.Collections/emptyIterator))))
  (is (nil? (enumeration-seq (java.util.Collections/emptyEnumeration))))
  (is (thrown? NullPointerException (enumeration-seq nil))))

(deftest indexed-get-checks-strings-and-arrays-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef take-char :args (s/cat :ch char?) :ret char?)
(defn take-char [ch] ch)
(s/fdef take-int :args (s/cat :n int?) :ret int?)
(defn take-int [n] n)
(s/fdef first-letter :args (s/cat :text string?) :ret char?)
(defn first-letter [text] (get text 0 \\?))
(defn first-int [^ints values] (get values 0 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(a/take-char (get \"abc\" 1))
(a/take-char (get \"abc\" 0.9))
(a/take-char (get \"abc\" 4294967296))
(a/take-char (get (char-array \"abc\") 1))
(a/take-int (get (int-array [1 2]) 0.9))
(a/take-int (get (int-array [1 2]) 4294967296))
(a/take-int (a/first-int (int-array [1])))
(a/take-char (a/first-letter \"\"))
(inc (get \"abc\" 0))
(a/take-int (get (int-array [1 2]) 2))
(a/take-int (get (int-array [1 2]) -1 0))
(a/take-int (get [1 2] 0.9 7))
(str/trim (get \"ab\" :bad \"default\"))
(str/trim (get \"ab\" -1 \"default\"))
(str/trim (get (into-array String [nil]) 0 \"default\"))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2531"] ["client.clj" 16 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= \a (get "ab" 0.9) (get "ab" 4294967296)))
  (is (= 1 (get (int-array [1 2]) 0.9) (get (int-array [1 2]) 4294967296)))
  (is (= 7 (get [1 2] 0.9 7)))
  (is (= "default" (get "ab" :bad "default") (get "ab" -1 "default")))
  (is (nil? (get (into-array String [nil]) 0 "default"))))

(deftest aset-uses-array-classes-from-another-namespace
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider)
(defn labels ^\"[Ljava.lang.String;\" [] (into-array String [\"label\"]))
(defn aset [array index value] value)")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(aset (p/labels) 0 \"value\")
(aset (p/labels) 0 42)
(p/aset (p/labels) 0 42)")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 20 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest aset-infers-a-primitive-result-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider)
(defn store! [^float/1 values] (aset values 0 3.5))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p] [clojure.spec.alpha :as s]))
(s/fdef store-float! :args (s/cat) :ret float?)
(defn store-float! [] (p/store! (float-array 1)))
(p/store! (double-array 1))")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 4 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "java.lang.Float" (main/type-at r "consumer.clj" 3 23)))))

(deftest primitive-aset-checks-jvm-widening-and-clojure-coercion
  (let [r (checked "(aset-int (int-array 1) 0 42)
(aset-int (long-array 1) 0 42)
(aset-int (short-array 1) 0 42)
(aset-int (int-array 1) 0 \"forty-two\")
(aset-boolean (boolean-array 1) 0 nil)
(aset-boolean (boolean-array 1) 0 \"enabled\")
(aset-byte (byte-array 1) 0 128)
(aset-char (int-array 1) 0 \\a)
(aset-char (short-array 1) 0 \\a)
(aset-float (double-array 1) 0 \\a)
(aset-float (double-array 1) 0 1.0)
(aset-long (double-array 1) 0 42)
(aset-double (float-array 1) 0 42)
(aset-short (int-array 1) 0 0)
(aset-byte (object-array 1) 0 42)
(aset-byte)
(aset-byte nil 0 42)
(aset-int (int-array 1) \\u0000 42)
(defn update-first [^int/2 matrix]
  (when-some [row (aget matrix 0)] (aset-int row 0 5)))
(defn update-matrix [^int/2 matrix]
  (aset-int matrix \\u0000 0 5))" {})]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [8 "TSP2345"] [10 "TSP2345"]
            [11 "TSP2345"] [14 "TSP2345"] [16 "TSP2345"] [17 "TSP2554"]
            [18 "TSP2531"] [19 "TSP2345"] [23 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["42" "42" "nil?" "\"enabled\"" "java.lang.Character" "1.0"]
           (mapv #(at r %) [2 3 6 7 9 12])))))

(deftest primitive-aset-works-in-a-cross-namespace-spec-contract
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider
  (:refer-clojure :exclude [aset-int])
  (:require [clojure.spec.alpha :as s]))
(s/fdef store! :args (s/cat :target #(instance? long/1 %) :value number?) :ret number?)
(defn store! [target value] (clojure.core/aset-int target 0 value))
(defn aset-int [array index value] value)")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(p/store! (long-array 1) 42)
(p/store! (int-array 1) 42)
(p/aset-int (short-array 1) 0 \"value\")")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest array-class-symbol-hints-check-array-contracts-across-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider (:import [java.io File]))
(defn labels-count [^String/1 values] (alength values))
(defn files-count [^File/1 files] (alength files))
(defn row-value [^int/2 matrix] (when-some [row (aget matrix 0)] (aget row 0)))
(defn wrong-store [^String/1 values] (aset values 0 42))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p]))
(p/labels-count (into-array String [\"value\"]))
(p/labels-count (int-array 1))
(p/files-count (into-array java.io.File nil))
(p/files-count (object-array 1))
(p/row-value (into-array int/1 [(int-array [42])]))")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 3 17 "TSP2345"]
            ["consumer.clj" 5 16 "TSP2345"]
            ["provider.clj" 5 53 "TSP2345"]]
           (sort (map (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r))))
        (pr-str (:diagnostics r)))))

(deftest alength-preserves-known-lengths-and-drops-conflicting-facts
  (let [r (checked "(alength (aclone (int-array [1 2 3])))
(alength (amap (byte-array [1]) i copy (byte i)))
(alength (into-array String [\"a\" \"b\"]))
(alength (make-array Integer/TYPE 2 3))
(alength (float-array 2.5 [1.0]))
(alength (object-array nil))
(defn same-size [flag]
  (alength (if flag (int-array 1) (int-array 1))))
(defn mixed-size [flag]
  (alength (if flag (int-array 1) (int-array 2))))
(defn unknown-size [flag ^ints values]
  (alength (if flag (int-array 1) values)))
(defn reversed [flag ^ints values]
  (alength (if flag values (int-array 1))))
(defn mixed-box [flag]
  (aset (into-array Long [nil]) 0 (if flag (alength (int-array 3)) 3)))" {})]
    (is (= ["3" "1" "2" "2" "2" "0"] (mapv #(at r %) (range 2 8))))
    (is (= ["1" "(s/int-in 1 3)" "int?" "int?"]
           (mapv #(main/type-at r "length.clj" % 3) [9 11 13 15])))
    (is (= ["TSP210-01"] (codes r)) (pr-str (:diagnostics r)))))

(deftest arrays-copy-preserves-component-and-computes-requested-length
  (let [r (checked "(alength (java.util.Arrays/copyOf (int-array [1]) 4))
(alength (java.util.Arrays/copyOfRange (byte-array [1 2]) 1 4))
(alength (java.util.Arrays/copyOfRange (object-array 2) 2 2))
(aget (java.util.Arrays/copyOf (into-array String [\"one\"]) 2) 1)
(aget (java.util.Arrays/copyOfRange (int-array [1 2]) 1 3) 2)
(aset (java.util.Arrays/copyOf (into-array String [\"one\"]) 2) 1 5)
(defn copied [^CharSequence/1 a] (java.util.Arrays/copyOf a 1))
(aset (copied (into-array String [\"one\"])) 0 \"text\")")]
    (is (= ["4" "3" "0"] (mapv #(at r %) [2 3 4])))
    (is (= "(s/nilable string?)" (at r 5)))
    (is (= [[6 "TSP330-02"] [7 "TSP2345"] [9 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest arrays-copy-preserves-bounded-result-lengths
  (let [r (checked "(defn copied {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (alength (java.util.Arrays/copyOf (int-array 1) (int n))))
(defn copied-range {:t/sig '[(s/int-in 1 3) (s/int-in 3 6) :-> (s/int-in 1 5)]} [from to]
  (alength (java.util.Arrays/copyOfRange (int-array 4) (int from) (int to))))
(defn reverse-range {:t/sig '[(s/int-in 3 5) (s/int-in 0 3) :-> any?]} [from to]
  (java.util.Arrays/copyOfRange (int-array 4) (int from) (int to)))
(defn missing-source {:t/sig '[(s/int-in 1 3) (s/int-in 3 5) :-> any?]} [n from]
  (java.util.Arrays/copyOfRange (int-array n) (int from) 6))
(defn negative-size {:t/sig '[(s/int-in -3 0) :-> any?]} [n]
  (java.util.Arrays/copyOf (int-array 4) (int n)))
(defn clipped-size {:t/sig '[(s/int-in -2 3) :-> (s/int-in 0 3)]} [n]
  (alength (java.util.Arrays/copyOf (int-array 4) (int n))))
(defn clipped-source {:t/sig '[(s/int-in 2 6) (s/int-in 6 9) :-> (s/int-in 4 7)]} [from to]
  (alength (java.util.Arrays/copyOfRange (int-array 2) (int from) (int to))))
(defn clipped-start {:t/sig '[(s/int-in -2 2) (s/int-in 3 6) :-> (s/int-in 2 6)]} [from to]
  (alength (java.util.Arrays/copyOfRange (int-array 4) (int from) (int to))))
(defn negative-end {:t/sig '[(s/int-in -3 0) :-> any?]} [to]
  (java.util.Arrays/copyOfRange (int-array 1) 0 (int to)))
(defn clipped-end {:t/sig '[(s/int-in -2 4) :-> (s/int-in 0 3)]} [to]
  (alength (java.util.Arrays/copyOfRange (int-array 4) 1 (int to))))
(alength (java.util.Arrays/copyOfRange (int-array 1) 1 -2147483648))")]
    (is (= [[7 "TSP2345"] [9 "TSP330-02"] [11 "TSP2345"] [19 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/int-in 2 5)" "(s/int-in 1 5)" "t/never" "t/never" "t/never" "(s/int-in 0 3)"
            "(s/int-in 4 7)" "(s/int-in 2 6)" "t/never" "(s/int-in 0 3)"]
           (mapv #(main/type-at r "length.clj" % 3) [3 5 7 9 11 13 15 17 19 21])))
    (is (= "int?" (at r 22))))
  (is (= 4 (alength (java.util.Arrays/copyOfRange (int-array 1) 0 4))))
  (is (= 0 (alength (java.util.Arrays/copyOfRange (int-array 1) 1 1))))
  (is (thrown? IndexOutOfBoundsException (java.util.Arrays/copyOfRange (int-array 1) 2 3))))

(deftest arrays-copy-checks-and-preserves-the-explicit-destination-class
  (let [r (checked "(alength (java.util.Arrays/copyOf (object-array [nil]) 3 String/1))
(aget (java.util.Arrays/copyOfRange (object-array [nil]) 0 2 String/1) 1)
(java.util.Arrays/copyOf (object-array 1) 1 String)
(java.util.Arrays/copyOfRange (object-array 1) 0 1 int/1)
(let [target (Class/forName \"[Ljava.lang.String;\")]
  (aset (java.util.Arrays/copyOf (object-array 1) 1 target) 0 42))")]
    (is (= ["3" "(s/nilable string?)"] (mapv #(at r %) [2 3])))
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest areduce-checks-only-reachable-steps-for-zero-and-one-elements
  (let [r (checked "(areduce (make-array String 0) i acc :empty (inc acc))
(areduce (int-array [1]) i acc 0 (if (= i 0) \"one\" (inc acc)))
(areduce (int-array [1]) i acc \"bad\" (inc acc))
(defn short-array [flag]
  (areduce (if flag (int-array 0) (long-array 1)) i acc :empty \"one\"))" {})]
    (is (= [":empty" "\"one\""] (mapv #(at r %) [2 3])))
    (is (= "#{:empty \"one\"}" (main/type-at r "length.clj" 6 3)))
    (is (= [[4 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest a-known-array-length-is-visible-to-other-namespaces
  (let [files [(parse/parse-string "provider.clj"
                                  "(ns provider)
(defn fixed [] (aclone (int-array 3)))")
               (parse/parse-string "consumer.clj"
                                   "(ns consumer (:require [provider :as p] [clojure.spec.alpha :as s]))
(s/fdef three :args (s/cat :value #{3}) :ret #{3})
(defn three [value] value)
(three (alength (p/fixed)))
(three (alength (int-array 2)))")]
        r (check/check-files files {})]
    (is (= [["consumer.clj" 5 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest create-owning-retains-array-size-and-component-across-files
  (let [provider (parse/parse-string "provider.clj"
                   "(ns provider (:require [clojure.spec.alpha :as s])
  (:import [clojure.lang LazilyPersistentVector]))
(defn words [] (LazilyPersistentVector/createOwning (into-array String [\"a\" \"b\"])))
(defn empty-vector [] (. LazilyPersistentVector createOwning (object-array 0)))
(s/fdef objects :args (s/cat :items (s/tuple any? any?)) :ret (s/tuple any? any?))
(defn objects [items] (LazilyPersistentVector/createOwning (object-array items)))
(s/fdef wrong-size :args (s/cat) :ret (s/tuple any? any?))
(defn wrong-size [] (LazilyPersistentVector/createOwning (object-array 1)))
(defn primitive-array [] (LazilyPersistentVector/createOwning (int-array 2)))")
        client (parse/parse-string "consumer.clj"
                 "(ns consumer (:require [provider :as p]))
(let [word (nth (p/words) 1)] (when (some? word) (subs word 0)))
(p/objects [1 :value])
(nth (p/words) 2)
(nth (p/empty-vector) 0)
(let [word (nth (p/words) 1)] (when (some? word) (inc word)))")
        issues (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["consumer.clj" 4 "TSP330-02"] ["consumer.clj" 5 "TSP330-02"] ["consumer.clj" 6 "TSP2345"]
            ["provider.clj" 8 "TSP330-01"] ["provider.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [array (into-array String ["a" "b"])
        owned (clojure.lang.LazilyPersistentVector/createOwning array)]
    (is (= ["a" "b"] owned))
    (aset array 1 nil)
    (is (= ["a" nil] owned)))
  (is (= 33 (count (clojure.lang.LazilyPersistentVector/createOwning (object-array 33))))))

(deftest alength-checks-array-hints-and-returns-int
  (let [r (checked "(let [^bytes body (byte-array 3)] (alength body))
(let [^objects values (object-array 2)] (alength values))
(alength [:not-an-array])
(alength nil)
(alength)
(defn unchecked [values] (alength values))" {})]
    (is (= ["3" "2"] (mapv #(at r %) [2 3])))
    (is (= [[4 "TSP2345"] [5 "TSP2531"] [6 "TSP2554"] [7 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [r (checked "(defn size [^bytes body] (if (some? body) (alength body) 0))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest pmap-and-doall-preserve-bounds-and-original-shape
  (let [r (checked "(doall 1 [:head \"tail\"])
(doall nil)
(nth (doall :unused []) 0 :empty)
(doall :bad [1])
(doall 42)
(doall)
(pmap +)
(pmap inc false)
(s/def ::names (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(s/def ::packages (s/coll-of string? :kind seq? :min-count 1 :max-count 3))
(s/fdef realized :args (s/cat :names ::names) :ret ::packages)
(defn realized [names] (->> names (pmap str/upper-case) doall))
(s/fdef zipped :args (s/cat :xs (s/coll-of int? :min-count 3 :max-count 5)
                          :ys (s/coll-of int? :min-count 1 :max-count 2))
  :ret (s/coll-of int? :kind seq? :min-count 1 :max-count 2))
(defn zipped [xs ys] (doall 1 (pmap + xs ys)))
(nth (doall 1 [:head \"tail\"]) 0)")]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"] [8 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of (t/or keyword? string?) :kind vector?)" "nil?" ":empty" ":head"]
           (mapv #(at r %) [2 3 4 18])))))

(deftest realization-calls-respect-shape-and-check-the-limit-only-when-used
  (let [r (checked "(second ((partial doall 1) [:head :tail]))
(first ((comp doall vector) :kept))
(let [f dorun] (f 1 [2]))
(dorun :unused [])
(first ((partial doall :unused) []))
(apply doall [[1 2]])
(dorun :bad [1])
((partial doall :bad) [2])
(dorun 42)
(let [f doall] (f 42))
(dorun)
((partial dorun 2) [] [])
(let [dorun identity] (dorun :kept))")]
    (is (= [":tail" ":kept" "nil?" "nil?" "nil?" ":kept"]
           (mapv #(at r %) [2 3 4 5 6 14])))
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2554"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (nil? (dorun :unused [])))
    (is (thrown? ClassCastException (dorun :bad [1])))
    (let [items [:head :tail]] (is (identical? items ((partial doall 1) items))))))

(deftest butlast-returns-a-bounded-prefix-or-nil
  (let [r (checked "(first (butlast [\"kept\" :tail]))
(butlast [1])
(butlast nil)
(butlast \"ab\")
(butlast 42)
(butlast)
(s/def ::path (s/coll-of string? :kind vector? :min-count 2 :max-count 4))
(s/def ::prefix (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(s/fdef prefix :args (s/cat :path ::path) :ret ::prefix)
(defn prefix [path] (into [] (butlast path)))
(s/fdef maybe-single :args (s/cat :xs (s/coll-of string? :kind seq? :min-count 1 :max-count 3))
  :ret (s/coll-of string? :kind seq? :min-count 1 :max-count 2))
(defn maybe-single [xs] (butlast xs))")]
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [14 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"kept\"" "nil?" "nil?" "(s/coll-of java.lang.Character :kind seq? :min-count 1 :max-count 1)"]
           (mapv #(at r %) (range 2 6))))))

(deftest str-retains-short-known-scalar-values
  (let [r (checked "(str)
(str \"s\")
(str nil :x true false 'abc 42)
(apply str [\"x\" \"y\"])
(s/valid? #{\"get\" \"post\"} (str \"g\" \"et\"))
(str (throw (Exception.)))")]
    (is (empty? (codes r)))
    (is (= ["\"\"" "\"s\"" "\":xtruefalseabc42\"" "\"xy\"" "true" "t/never"]
           (mapv #(at r %) (range 2 8))))))

(deftest str-distributes-over-small-unions-and-retains-bounds-on-overflow
  (let [r (checked "(let [s (if (pos? (rand)) \"get\" \"post\")] (s/valid? #{\"get\" \"post\"} (str s)))
(str (if (pos? (rand)) :a :b))
(str (if (pos? (rand)) nil \"s\"))
(str (if (pos? (rand)) \"a\" \"b\") (if (pos? (rand)) 1 2))
(let [x (if (pos? (rand)) \"a\" \"b\")] (str x x x x x))
(str (throw (Exception.)))")]
    (is (empty? (codes r)))
    (is (= ["true" "#{\":a\" \":b\"}" "#{\"\" \"s\"}" "#{\"a1\" \"a2\" \"b1\" \"b2\"}"
            "[:string {:min 5, :max 5}]" "t/never"]
           (mapv #(at r %) (range 2 8))))))

(deftest str-preserves-known-utf16-size-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::two (s/and string? #(= 2 (count %))))
(s/def ::three (s/and string? #(= 3 (count %))))
(s/fdef prefixed :args (s/cat :s ::two) :ret ::three)
(defn prefixed [s] (str \\0 s))
(s/fdef emoji :args (s/cat) :ret ::three)
(defn emoji [] (str \"😀\" \\x nil))
(s/fdef invalid :args (s/cat) :ret ::two)
(defn invalid [] (str \"😀\" \\x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef accepts :args (s/cat :s :api/three) :ret string?)
(defn accepts [s] s)
(accepts (a/prefixed \"ab\"))
(accepts (a/emoji))
(a/prefixed \"x\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 9 "TSP2322"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest count-guards-refine-exact-array-lengths-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef length-two :args (s/cat :x bytes?) :ret #{2})
(defn length-two [x] (if (= 2 (count x)) (alength x) 2))
(s/fdef empty-length :args (s/cat :x bytes?) :ret #{0})
(defn empty-length [x] (if (< (count x) 1) (alength x) 0))
(s/fdef bad-read :args (s/cat :x bytes?) :ret any?)
(defn bad-read [x] (when (= 2 (count x)) (aget x 2)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/length-two (byte-array 2)))
(inc (a/empty-length (byte-array 0)))
(a/length-two (int-array 2))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 7 "TSP330-02"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest string-count-guards-distinguish-unknown-and-incompatible-upper-bounds
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/and string? #(= 2 (count %))))
(s/fdef possible :args (s/cat :s string?) :ret ::pair)
(defn possible [s] (if (>= (count s) 2) s \"ok\"))
(s/fdef impossible :args (s/cat :s string?) :ret ::pair)
(defn impossible [s] (if (> (count s) 2) s \"ok\"))
(s/fdef exact :args (s/cat :s string?) :ret ::pair)
(defn exact [s] (if (= 2 (count s)) s \"ok\"))
(s/def ::at-least-two (s/and string? #(>= (count %) 2)))
(s/fdef from-declared :args (s/cat :s ::at-least-two) :ret ::pair)
(defn from-declared [s] s)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/exact \"long\") 0)
(a/exact 42)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 4 "TSP210-01"] ["api.clj" 6 "TSP2322"]
            ["api.clj" 11 "TSP2322"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:string-length} (:reasons (first issues))))))

(deftest count-guards-refine-structured-maps-with-required-spec-keys
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::label string?)
(s/def ::request (s/keys :req [::id] :opt [::label]))
(s/fdef exact :args (s/cat :m ::request) :ret #{:absent})
(defn exact [m] (if (= 1 (count m)) (get m ::label :absent) :absent))
(s/fdef ordered :args (s/cat :m ::request) :ret #{:absent})
(defn ordered [m] (if (< (count m) 2) (get m ::label :absent) :absent))
(s/fdef count-or-zero :args (s/cat :m ::request) :ret #{1})
(defn count-or-zero [m] (if (zero? (count m)) 0 1))
(s/fdef bad :args (s/cat :m ::request) :ret string?)
(defn bad [m] (if (= 1 (count m)) (get m ::label :absent) \"ready\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/exact {:api/id 1})
(a/ordered {:api/id 1 :api/label \"two\"})
(inc (a/count-or-zero {:api/id 1}))
(a/exact {:api/id \"bad\"})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 12 "TSP2322"] ["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest count-guards-refine-plain-collection-and-string-specs
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef exact :args (s/cat :xs vector?) :ret #{2})
(defn exact [xs] (if (= 2 (count xs)) (count xs) 2))
(s/fdef empty-text :args (s/cat :s string?) :ret #{0})
(defn empty-text [s] (if (< (count s) 1) (count s) 0))
(s/fdef first-char :args (s/cat :s string?) :ret Character)
(defn first-char [s] (if (> (count s) 0) (get s 0 :missing) \\x))
(s/fdef empty-label :args (s/cat :m map?) :ret keyword?)
(defn empty-label [m] (if (= 0 (count m)) (get m :label :absent) :present))
(s/fdef by-case :args (s/cat :xs set?) :ret #{2})
(defn by-case [xs] (case (count xs) 2 (count xs) 2))
(s/fdef wrong :args (s/cat :xs vector?) :ret #{2})
(defn wrong [xs] (if (= 2 (count xs)) (count xs) 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/exact [1 2]))
(inc (a/empty-text \"\"))
(a/first-char \"ready\")
(a/empty-label {})
(inc (a/by-case #{1 2}))
(a/exact {:key 1})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 13 "TSP2322"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest count-equality-refines-length-in-both-branches
  (let [r (checked "(s/def ::pair (s/coll-of string? :kind seq? :min-count 1 :max-count 2))
(s/fdef choose :args (s/cat :pair ::pair) :ret string?)
(defn choose [pair]
  (if (= 1 (count pair)) (first pair) (second pair)))
(s/fdef label :args (s/cat :xs (s/nilable (s/coll-of string? :kind vector?))) :ret string?)
(defn label [xs]
  (if (= (count xs) 0) \"empty\" (first xs)))
(s/fdef exact :args (s/cat :xs (s/coll-of string? :kind vector?)) :ret string?)
(defn exact [xs]
  (let [alias xs
        other? (not= (count alias) 2)]
    (if other? \"other\" (second xs))))
(let [xs nil] (if (= 0 (count xs)) :zero (subs 42 0)))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ":zero" (at r 14)))))

(deftest saved-count-guards-refine-the-measured-binding
  (let [r (checked "(s/fdef bumped :args (s/cat :words (s/nilable (s/coll-of string? :kind vector?))) :ret string?)
(defn bumped [words]
  (let [n (count words) size n]
    (if (zero? size) \"empty\" (subs (first words) 0))))
(s/fdef exact :args (s/cat :words (s/coll-of string? :kind vector?)) :ret string?)
(defn exact [words]
  (let [n (count words)]
    (if (< 1 n) (subs (second words) 0) \"short\")))
(defn iterable [items]
  (let [n (count items)]
    (when-not (zero? n) (.iterator ^Iterable items))))
(defn wrong-branch [items]
  (let [n (count items)]
    (when (zero? n) (.iterator ^Iterable items))))
(s/fdef shadowed :args (s/cat :old vector? :words (s/coll-of string? :kind vector?)) :ret string?)
(defn shadowed [old words]
  (let [n (count old) old words]
    (if (= 2 n) (subs (second old) 0) \"short\")))
(defn dynamic-count [items]
  (let [count (constantly 1) n (count items)]
    (when-not (zero? n) (.iterator ^Iterable items))))"
                   {:strict-nil true})]
    (is (= [[11 "TSP210-01"] [14 "TSP210-01"] [15 "TSP2531"] [19 "TSP2531"] [22 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest count-refinement-retains-interior-gaps-and-element-nilability
  (let [r (checked "(s/fdef without-two :args (s/cat :xs (s/coll-of string? :kind vector? :min-count 1 :max-count 3)) :ret any?)
(defn without-two [xs]
  (if (not= 2 (count xs))
    xs
    nil))
(s/fdef nullable-element :args (s/cat :xs (s/coll-of (s/nilable string?) :kind vector?)) :ret string?)
(defn nullable-element [xs] (if (= 1 (count xs)) (first xs) \"empty\"))
(s/fdef shadowed :args (s/cat :xs (s/coll-of string? :kind vector?)) :ret string?)
(defn shadowed [xs]
  (let [count (fn [_] 2)]
    (if (= 2 (count xs)) (second xs) \"other\")))")
        rebound (checked "(s/fdef rebound :args (s/cat :xs (s/coll-of string? :kind vector?)) :ret string?)
(defn rebound [xs]
  (with-redefs [clojure.core/count (fn [_] 2)]
    (if (= 2 (count xs)) (second xs) \"other\")))")]
    (is (= [[8 "TSP2322"] [11 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [[4 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics rebound)))
        (pr-str (:diagnostics rebound)))
    (is (= "(t/or (s/coll-of string? :kind vector? :min-count 1 :max-count 1) (s/coll-of string? :kind vector? :min-count 3 :max-count 3))"
           (main/type-at r "length.clj" 5 5)))))

(deftest applying-equality-refines-the-count-on-normal-return
  (let [r (checked "(s/def ::words (s/coll-of string? :kind vector?))
(s/fdef choose :args (s/cat :words ::words) :ret string?)
(defn choose [words]
  (if (apply = words) (subs (first words) 0) (subs (second words) 0)))
(s/fdef same :args (s/cat :words ::words) :ret string?)
(defn same [words]
  (let [equal? (apply clojure.core/= words)]
    (if equal? (subs (first words) 0) (subs (second words) 0))))
(s/fdef other :args (s/cat :words ::words) :ret string?)
(defn other [words]
  (let [= (fn [& _] false)]
    (if (apply = words) \"unused\" (subs (second words) 0))))")
        nil-checks (filter #(= "TSP2531" (:code %)) (:diagnostics r))]
    (is (= [13] (mapv (comp :row :pos) nil-checks)) (pr-str (:diagnostics r)))))

(deftest ordered-count-comparisons-refine-both-branches
  (doseq [opts [{} {:strict-nil true}]]
    (let [r (checked "(s/def ::names (s/coll-of string? :kind vector? :min-count 1 :max-count 3))
(s/fdef split :args (s/cat :xs ::names) :ret any?)
(defn split [xs]
  (let [alias xs
        short? (< (count alias) 2)]
    (if short?
      xs
      xs)))
(s/fdef choices :args (s/cat :xs ::names) :ret string?)
(defn choices [xs]
  (str (str/upper-case (if (<= (count xs) 1) (first xs) (second xs)))
       (str/upper-case (if (> (count xs) 1) (second xs) (first xs)))
       (str/upper-case (if (>= (count xs) 2) (second xs) (first xs)))
       (str/upper-case (if (< 1 (count xs)) (second xs) (first xs)))
       (str/upper-case (if (<= 2 (count xs)) (second xs) (first xs)))
       (str/upper-case (if (> 2 (count xs)) (first xs) (second xs)))
       (str/upper-case (if (>= 1 (count xs)) (first xs) (second xs)))))
(let [xs nil] (if (> 0 (count xs)) (subs 42 0) :empty))
(let [xs [1]] (if (<= (count xs) 9223372036854775807) :in-range (subs 42 0)))
(s/fdef not-enough :args (s/cat :xs ::names) :ret string?)
(defn not-enough [xs] (if (< (count xs) 3) (second xs) \"other\"))
(s/fdef shadowed :args (s/cat :xs ::names) :ret string?)
(defn shadowed [xs]
  (let [< (fn [_ _] false)]
    (if (< (count xs) 2) \"short\" (second xs))))
(s/fdef nullable :args (s/cat :xs (s/nilable ::names)) :ret string?)
(defn nullable [xs] (if (>= (count xs) 1) (first xs) \"empty\"))" opts)]
      (is (= [[22 "TSP2322"] [25 "TSP2322"]]
             (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
          (pr-str (:diagnostics r)))
      (is (= ["(s/coll-of string? :kind vector? :min-count 1 :max-count 1)"
              "(s/coll-of string? :kind vector? :min-count 2 :max-count 3)"]
             (mapv #(main/type-at r "length.clj" % 7) [8 9])))
      (is (= [":empty" ":in-range"] (mapv #(at r %) [19 20]))))))

(deftest bounds-from-spec-cross-namespace-boundaries
  (let [schema (parse/parse-string "schema.clj"
                 "(ns schema (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/coll-of string? :kind vector? :min-count 1 :max-count 2))")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [schema :as schema]))
(s/fdef first-label :args (s/cat :xs ::schema/labels) :ret string?)
(defn first-label [xs] (first xs))
(s/fdef forward :args (s/cat :xs vector?) :ret string?)
(defn forward [xs] (first-label xs))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as api]))
(api/first-label [])
(api/first-label [\"a\"])
(api/first-label [\"a\" \"b\"])
(api/first-label [\"a\" \"b\" \"c\"])
(api/first-label [nil])")]
    (doseq [opts [{} {:strict-nil true}]]
      (let [r (check/check-files [client api schema] opts)
            ds (:diagnostics r)]
        (is (= [["api.clj" 5 "TSP210-01"] ["client.clj" 2 "TSP330-01"]
                ["client.clj" 5 "TSP330-01"] ["client.clj" 6 "TSP2345"]]
               (mapv (juxt :file (comp :row :pos) :code) ds)) (pr-str ds))
        (is (= #{:collection-length} (:reasons (first ds))))
        (is (= ["string?" "string?"] (mapv #(main/type-at r "client.clj" % 1) [3 4])))))))

(deftest seq-proves-presence-on-both-the-result-and-the-original-value
  (doseq [opts [{} {:strict-nil true}]]
    (let [r (checked "(s/fdef label :args (s/cat :xs (s/coll-of string? :kind vector?)) :ret (s/nilable string?))
(defn label [xs]
  (if-let [s (seq xs)]
    (str (str/upper-case (first xs)) (str/upper-case (first s)))
    (first xs)))
(s/fdef captured :args (s/cat :xs (s/coll-of string? :kind vector?)) :ret (s/nilable string?))
(defn captured [xs]
  (let [items (seq xs)]
    (when items (str/upper-case (first xs)))))
(s/fdef maybe-nil :args (s/cat :xs (s/coll-of (s/nilable string?) :kind vector?)) :ret (s/nilable string?))
(defn maybe-nil [xs] (when-let [s (seq xs)] (str/upper-case (first s))))" opts)]
      (is (= [["TSP2531" 12]] (mapv (juxt :code (comp :row :pos)) (:diagnostics r)))
          (pr-str (:diagnostics r))))))

(deftest empty-predicate-refines-both-branches
  (doseq [opts [{} {:strict-nil true}]]
    (let [r (checked "(s/def ::names (s/coll-of string? :kind vector? :max-count 3))
(s/fdef label :args (s/cat :xs (s/nilable ::names)) :ret string?)
(defn label [xs] (if (empty? xs) \"none\" (first xs)))
(s/fdef head :args (s/cat :xs ::names) :ret (s/nilable string?))
(defn head [xs] (when-not (clojure.core/empty? xs) (first xs)))
(s/fdef captured :args (s/cat :xs ::names) :ret any?)
(defn captured [xs]
  (let [alias xs
        nothing? (empty? alias)]
    (if nothing?
      xs
      xs)))
(let [xs nil] (if (empty? xs) :empty (subs 42 0)))
(let [xs [:item]] (if (empty? xs) (subs 42 0) (first xs)))
(s/fdef nullable :args (s/cat :xs (s/coll-of (s/nilable string?) :kind vector? :max-count 2)) :ret string?)
(defn nullable [xs] (if (empty? xs) \"none\" (first xs)))
(s/fdef shadowed :args (s/cat :xs ::names) :ret string?)
(defn shadowed [xs]
  (let [empty? (fn [_] false)]
    (if (empty? xs) \"none\" (first xs))))
(s/fdef via-binding :args (s/cat :xs ::names) :ret string?)
(defn via-binding [xs] (if-let [nothing? (empty? xs)] \"none\" (first xs)))
(let [xs [:item]] (if-some [nothing? (empty? xs)] nothing? (subs 42 0)))
(defn wrapped-empty? {:t/sig '[::names :-> boolean?]} [xs] (empty? xs))
(let [xs []] (if (wrapped-empty? xs) :empty (subs 42 0)))" opts)
          rebound (checked "(s/def ::names (s/coll-of string? :kind vector? :max-count 3))
(s/fdef rebound :args (s/cat :xs ::names) :ret string?)
(defn rebound [xs]
  (with-redefs [clojure.core/empty? (fn [_] false)]
    (if (empty? xs) \"none\" (first xs))))
(defn wrapped-empty? {:t/sig '[::names :-> boolean?]} [xs] (empty? xs))
(let [xs []] (if (empty? xs) :empty :other))
(let [xs [:item]] (if (empty? xs) :empty :other))
(let [xs []] (if (wrapped-empty? xs) :empty :other))" opts)]
      (is (= [[17 "TSP2322"] [20 "TSP2322"]]
             (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
          (pr-str (:diagnostics r)))
      (is (= [[5 "TSP2322"]]
             (mapv (juxt (comp :row :pos) :code) (:diagnostics rebound)))
          (pr-str (:diagnostics rebound)))
      (is (= (repeat 3 "#{:empty :other}") (mapv #(at rebound %) [8 9 10])))
      (is (= ["(s/coll-of string? :kind vector? :max-count 0)"
              "(s/coll-of string? :kind vector? :min-count 1 :max-count 3)"]
             (mapv #(main/type-at r "length.clj" % 7) [12 13])))
      (is (= [":empty" ":item" ":empty"] (mapv #(at r %) [14 15 26]))))))

(deftest tails-and-destructuring-preserve-position-and-presence
  (let [r (checked "(seq [])
(first nil)
(first (seq [\"one\"]))
(first (rest [1]))
(next [1])
(first (next [1 2]))
(let [[_ & tail] [1]] tail)
(let [[_ & tail] [1 2]] (first tail))
(s/fdef after-first :args (s/cat :xs (s/coll-of string? :kind vector? :min-count 2)) :ret string?)
(defn after-first [xs] (first (rest xs)))
(s/fdef head :args (s/cat :xs (s/+ string?)) :ret string?)
(defn head [& xs] (first xs))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["nil?" "nil?" "\"one\"" "nil?" "nil?" "2" "nil?" "2"]
           (mapv #(at r %) (range 2 10))))))

(deftest fixed-size-specs-drive-nth-get-in-and-apply
  (let [r (checked "(s/fdef second-label :args (s/cat :xs (s/coll-of string? :kind vector? :count 2)) :ret string?)
(defn second-label [xs] (nth xs 1 :missing))
(s/fdef via-path :args (s/cat :xs (s/coll-of string? :kind vector? :count 2)) :ret string?)
(defn via-path [xs] (get-in xs [1] :missing))
(s/fdef via-apply :args (s/cat :xs (s/coll-of int? :kind vector? :count 2)) :ret int?)
(defn via-apply [xs] (apply (fn [a b] (+ a b)) xs))
(s/fdef beyond :args (s/cat :xs (s/coll-of string? :kind vector? :max-count 2)) :ret any?)
(defn beyond [xs] (nth xs 2))
(nth [nil] 0 :absent)
(nth [1] 1 :absent)
(nth [1] \"0\")
(nth [1] 4294967297)")]
    (is (= ["TSP330-02" "TSP2345" "TSP330-02"] (codes r)) (pr-str (:diagnostics r)))
    (is (= ["nil?" ":absent"] (mapv #(at r %) [10 11])))))

(deftest branches-and-collection-operations-cannot-invent-a-minimum
  (let [r (checked "(s/fdef needs-one :args (s/cat :xs (s/coll-of int? :kind vector? :min-count 1)) :ret any?)
(defn needs-one [xs] xs)
(defn join [flag] (needs-one (if flag [1] [])))
(s/fdef capped :args (s/cat :xs (s/coll-of int? :kind vector? :max-count 1)) :ret any?)
(defn capped [xs] xs)
(s/fdef grow :args (s/cat :xs (s/coll-of int? :kind vector? :max-count 1)) :ret any?)
(defn grow [xs] (capped (conj xs 2)))
(s/fdef filtered :args (s/cat :xs (s/coll-of string? :kind vector? :min-count 1)) :ret string?)
(defn filtered [xs] (str/upper-case (first (filter identity xs))))
(s/fdef possibly-empty :args (s/cat :xs (s/coll-of string? :kind vector? :min-count 1)) :ret string?)
(defn possibly-empty [xs] (str/upper-case (first (filter #(= % \"\") xs))))")]
    (is (= ["TSP2345" "TSP330-01" "TSP2531"] (codes r)) (pr-str (:diagnostics r)))))

(deftest nth-selects-finite-indices-from-spec-and-control-flow
  (doseq [opts [{} {:strict-nil true}]]
    (let [r (checked "(s/def ::positions #{0 2})
(s/def ::parts (s/tuple string? keyword? string?))
(s/fdef text :args (s/cat :xs ::parts :i ::positions) :ret string?)
(defn text [xs i] (nth xs i :missing))
(s/fdef computed :args (s/cat :flag boolean?) :ret string?)
(defn computed [flag] (nth [\"a\" :tag \"b\"] (if flag 0 2)))
(s/fdef fallback :args (s/cat :i #{0 4}) :ret (s/nilable string?))
(defn fallback [i] (nth [nil :tag] i \"missing\"))
(s/fdef out-of-bounds :args (s/cat :i #{0 4}) :ret string?)
(defn out-of-bounds [i] (nth [\"hit\" :tag] i))
(s/fdef overflow :args (s/cat :i #{0 4294967297}) :ret string?)
(defn overflow [i] (nth [\"hit\" :tag] i \"missing\"))
(s/fdef maybe-present :args (s/cat :i #{0 2} :xs (s/coll-of string? :min-count 1 :max-count 4)) :ret string?)
(defn maybe-present [i xs] (nth xs i :missing))" opts)]
      (is (= [[11 "TSP330-02" "index 4 may be out of bounds for length 2"]
              [13 "TSP330-02" "index 4294967297 cannot be represented as a JVM int"]
              [15 "TSP2322" "returns (t/or string? :missing), but the signature says string?"]]
             (mapv (juxt (comp :row :pos) :code :message) (:diagnostics r)))
          (pr-str (:diagnostics r))))))

(deftest first-on-an-absent-collection-propagates-nil
  (let [r (checked "(defn docker-result [success?]
                        (if success? {:output [\"0.0.0.0:5432\"]} {:error :failed}))
                      (defn port [success?]
                        (if-let [p (-> (docker-result success?) :output first (str/split #\":\") last)]
                          (Integer/parseInt p)
                          nil))" {})]
    (is (= ["TSP2531"] (codes r)) (pr-str (:diagnostics r)))))

(deftest finite-sets-retain-members-in-spec-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::states (s/coll-of #{:ready :blocked} :kind set? :count 2))
(s/fdef states :args (s/cat) :ret ::states)
(defn states [] #{:ready :blocked})
(s/fdef constructed :args (s/cat) :ret ::states)
(defn constructed [] (hash-set :ready :blocked))
(s/fdef apply-constructed :args (s/cat) :ret ::states)
(defn apply-constructed [] (apply hash-set [:ready :blocked]))
(s/fdef accept :args (s/cat :values ::states) :ret int?)
(defn accept [values] (count values))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept #{:ready :blocked})
(a/accept (hash-set :ready :blocked))
(a/accept (a/states))
(a/accept #{:ready :other})
(a/accept (hash-set :ready :ready))
(a/accept (apply hash-set [:other :blocked]))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP330-01"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest repeated-reductions-preserve-finite-keyword-states
  (let [result (checked "(s/fdef status :args (s/cat :xs (s/coll-of (s/nilable boolean?) :kind seq?))
                  :ret #{:none :accepted :rejected})
(defn status [xs]
  (reduce (fn [acc x]
            (cond (nil? x) acc
                  x :accepted
                  :else (reduced :rejected)))
          :none xs))
(s/fdef narrow :args (s/cat :xs (s/coll-of (s/nilable boolean?) :kind seq?))
                  :ret #{:none :accepted})
(defn narrow [xs] (status xs))
(s/fdef growing :args (s/cat :xs (s/coll-of int? :kind seq?)) :ret keyword?)
(defn growing [xs]
  (reduce (fn [acc _] (keyword (str (name acc) \"+\"))) :seed xs))")
        diagnostics (:diagnostics result)]
    (is (= [[12 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest tree-seq-checks-children-and-preserves-possible-node-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::children (s/coll-of ::node :kind vector?))
(s/def ::node (s/keys :req-un [::label] :opt-un [::children]))
(s/fdef walk :args (s/cat :root ::node) :ret (s/coll-of ::node :kind seq? :min-count 1))
(defn walk [root] (tree-seq :children :children root))
(s/fdef label :args (s/cat :root ::node) :ret string?)
(defn label [{:keys [label]}] label)
(defn invalid-children [root] (tree-seq (constantly true) (constantly 42) root))
(defn leaf [] (tree-seq (constantly false) identity \"root\"))
(defn malformed [] (tree-seq map? identity))
(defn non-boolean [] (tree-seq (fn [x] (when (= x :start) \"yes\")) (constantly [nil]) :start))
(defn vector-tree [] (tree-seq vector? (fn [node] node) [1 [2]]))
(defn mixed [] (tree-seq :children :children {:children [\"leaf\"]}))
(defn keyword-leaf [] (tree-seq vector? :children [1 2]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(mapv a/label (a/walk {:label \"root\" :children [{:label \"leaf\"}]}))
(mapv inc (a/walk {:label \"root\"}))
(mapv #(subs % 1) (a/leaf))
(mapv inc (a/leaf))
(a/walk {:label 1})
(mapv inc (a/vector-tree))
(mapv a/label (a/non-boolean))
(mapv (fn [node] (if (vector? node) (count node) (inc node))) (a/vector-tree))
(mapv #(subs % 1) (filter string? (a/mixed)))
(count (a/keyword-leaf))")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 9 "TSP2345"] ["api.clj" 11 "TSP2554"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2322"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "1" (main/type-at result "client.clj" 11 1)))))

(deftest coll-guard-skips-scalar-leaves-during-tree-traversal
  (let [file (parse/parse-string "walk.clj" "(ns walk)
(tree-seq coll? seq [\"leaf\" [1]])
(map inc (filter coll? [1 \"leaf\"]))
(tree-seq coll? (constantly 42) [\"leaf\"])
(let [coll? (constantly true)] (tree-seq coll? seq [\"leaf\"]))")
        result (check/check-files [file] {})
        diagnostics (:diagnostics result)]
    (is (= [[4 "TSP2345"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= "(s/coll-of t/never :kind seq? :max-count 0)" (main/type-at result "walk.clj" 3 1))))
  (is (= [["leaf" [1]] "leaf" [1] 1]
         (vec (tree-seq coll? seq ["leaf" [1]])))))

(deftest spec-count-uses-an-upper-bound-on-counted-inputs
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::one (s/coll-of int? :count 1))
(s/fdef only :args (s/cat :entries ::one) :ret int?)
(defn only [entries] (first entries))
(s/fdef one-entry :args (s/cat :entries (s/coll-of (s/tuple keyword? int?) :count 1)) :ret int?)
(defn one-entry [entries] (count entries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/only [1])
(a/only [1 2])
(a/only #{1 2})
(a/only (list 1 2))
(a/only (cons 1 (list 2)))
(a/only (map identity [1 2]))
(a/only [])
(a/one-entry {:a 1})
(a/one-entry {:a 1 :b 2})
(a/one-entry [[:a 1] [:b 2]])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP330-01") [3 4 5 8 10 11])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest count-round-trips-and-unguarded-upper-bounds-are-not-assumed
  (let [ctx {:fail #(throw (ex-info "unexpected type syntax" {:type %}))}
        vector-type (t/parse-type ctx '(s/coll-of int? :kind vector? :count 2))
        seq-type (t/parse-type ctx '(s/coll-of int? :kind seq? :count 2))]
    (is (= [2 2] (length/bounds vector-type)))
    (is (= vector-type (t/parse-type ctx (read-string (t/show vector-type)))))
    (is (= [2 nil] (length/bounds seq-type)))
    (is (= seq-type (t/parse-type ctx (read-string (t/show seq-type)))))
    (is (s/valid? (s/coll-of int? :kind seq? :count 2) (map identity [1 2 3])))
    (is (not (s/valid? (s/coll-of int? :kind vector? :count 2) [1 2 3]))))
  (let [r (checked "(s/def ::dynamic (s/coll-of int? :min-count n))
(s/def ::inconsistent (s/coll-of int? :min-count 3 :max-count 2))
(s/fdef only-empty :args (s/cat :xs (s/coll-of int? :kind vector? :max-count 0)) :ret nil?)
(defn only-empty [xs] (first xs))
(only-empty [])")]
    (is (= ["TSP9002" "TSP9002"] (codes r)) (pr-str (:diagnostics r)))))

(deftest recursive-collections-need-a-finite-base
  (let [r (checked "(s/def ::nest (s/coll-of ::nest :kind vector? :min-count 1))")]
    (is (= ["TSP295-02"] (codes r)) (pr-str (:diagnostics r)))))

(deftest generic-element-inference-keeps-the-collection-bound
  (let [r (checked "(defn head {:t/sig '(t/all [a] [(s/coll-of a :kind vector? :min-count 1) :-> a])}
                       [xs] (first xs))
(str/upper-case (head [\"valid\"]))
(head [])")]
    (is (= 1 (count (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= 5 (get-in r [:diagnostics 0 :pos :row])))))

(deftest private-reducers-learn-nonempty-inputs-from-all-call-sites
  (let [result (checked "(defn- combine [xs] (not-empty (reduce (fn [x y] x) xs)))
(defn good [] (-> (combine [{:label \"x\"}]) count))
(defn- combine-maybe-empty [xs] (not-empty (reduce (fn [x y] x) xs)))
(defn bad [] (combine-maybe-empty []))
(defn- combine-escaped [xs] (not-empty (reduce (fn [x y] x) xs)))
(defn escaped [] (combine-escaped [{:label \"x\"}]))
(def escapes #'combine-escaped)")
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [[4 "TSP2554"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str (:diagnostics result)))))

(deftest reduce-preserves-nested-map-value-diagnostics
  (let [program (fn [value]
                  (checked
                   (str "(s/def ::rows (s/coll-of (s/tuple string? string? int?)))\n"
                        "(s/def ::index (s/map-of string? (s/map-of string? int?)))\n"
                        "(s/fdef index-files :args (s/cat :rows ::rows) :ret ::index)\n"
                        "(defn index-files [rows]\n"
                        "  (reduce (fn [acc [name ext bytes]]\n"
                        "            (if (contains? #{\"json\" \"xml\" \"edn\" \"csv\"} ext)\n"
                        "              (assoc-in acc [name ext] bytes) acc)) {} rows))\n"
                        "(index-files [[\"item\" \"csv\" " value "]])")))]
    (is (= [] (codes (program "4"))))
    (is (= [[9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics (program "\"four\"")))))))


(deftest into-nil-keeps-reversed-positions-and-emptiness
  (let [file (parse/parse-string "fixture.clj" "(ns fixture (:require [clojure.spec.alpha :as s]))
(defn last-becomes-first []
  (inc (first (into nil [\"old\" 1]))))
(defn wrong-last []
  (inc (first (into nil [1 \"bad\"]))))
(defn empty []
  (inc (first (into nil []))))
(defn variable-size {:t/sig '[(s/coll-of int? :kind vector?) :-> any?]} [items]
  (inc (first (into nil items))))
(defn nonempty {:t/sig '[(s/coll-of int? :kind vector? :min-count 1) :-> any?]} [items]
  (inc (first (into nil items))))

(defn not-source [] (into nil :bad))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[5 "TSP2345"] [7 "TSP2531"] [9 "TSP2531"] [13 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest descending-reduce-retains-padded-vector-index-bounds
  (let [file (parse/parse-string "row.clj" "(ns row (:require [clojure.spec.alpha :as s]))
(s/def ::n (s/int-in 0 30))
(defn padded {:t/sig '[::n :-> any?]} [n]
  (reduce (fn [row j] (assoc row j (inc (get row (inc j)))))
          (vec (repeat (inc n) 0)) (range (dec n) -1 -1)))
(defn unpadded {:t/sig '[::n :-> any?]} [n]
  (reduce (fn [row j] (assoc row j (inc (get row (inc j)))))
          (vec (repeat n 0)) (range (dec n) -1 -1)))
(defn too-far {:t/sig '[::n :-> any?]} [n]
  (reduce (fn [row j] (assoc row j (inc (get row (inc (inc j))))))
          (vec (repeat (inc n) 0)) (range (dec n) -1 -1)))
(defn different-size {:t/sig '[::n ::n :-> any?]} [n m]
  (reduce (fn [row j] (assoc row j (inc (get row (inc j)))))
          (vec (repeat (inc n) 0)) (range (dec m) -1 -1)))
(defn shortened {:t/sig '[::n :-> any?]} [n]
  (reduce (fn [row j] (let [v (inc (get row (inc j)))] (assoc (pop row) j v)))
          (vec (repeat (inc n) 0)) (range (dec n) -1 -1)))
(defn stored-nil {:t/sig '[::n :-> any?]} [n]
  (reduce (fn [row j] (assoc row j (inc (get row (inc j) 0))))
          (vec (repeat (inc n) nil)) (range (dec n) -1 -1)))
(defn from-count {:t/sig '[vector? :-> any?]} [xs]
  (let [n (count xs)]
    (reduce (fn [row j] (assoc row j (inc (get row (inc j)))))
            (vec (repeat (inc n) 0)) (range (dec n) -1 -1))))
(defn shadowed {:t/sig '[::n :-> any?]} [n]
  (reduce (fn [row j] (assoc row j (let [row []] (inc (get row (inc j))))))
          (vec (repeat (inc n) 0)) (range (dec n) -1 -1)))")]
    (doseq [strict-nil [false true]]
      (let [diagnostics (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2531"] [10 "TSP2531"] [13 "TSP2531"]
                [16 "TSP2531"] [19 "TSP2531"] [26 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics))))))

(deftest descending-reduce-retains-the-width-of-every-row
  (let [file (parse/parse-string "table.clj" "(ns table (:require [clojure.spec.alpha :as s]))
(s/def ::size (s/int-in 0 8))
(defn safe {:t/sig '[::size ::size :-> any?]} [n m]
  (reduce (fn [dp i]
            (assoc dp i (reduce (fn [row j]
                     (assoc row j (inc (get-in dp [(inc i) (inc j)]))))
                   (vec (repeat (inc m) 0))
                   (range (dec m) -1 -1))))
          (vec (repeat (inc n) (vec (repeat (inc m) 0))))
          (range (dec n) -1 -1)))
(defn past-column {:t/sig '[::size ::size :-> any?]} [n m]
  (reduce (fn [dp i]
            (assoc dp i (reduce (fn [row j]
                     (assoc row j (inc (get-in dp [(inc i) (inc (inc j))]))))
                   (vec (repeat (inc m) 0))
                   (range (dec m) -1 -1))))
          (vec (repeat (inc n) (vec (repeat (inc m) 0))))
          (range (dec n) -1 -1)))
(defn wrong-width {:t/sig '[::size ::size ::size :-> any?]} [n m other]
  (reduce (fn [dp i]
            (assoc dp i (reduce (fn [row j]
                     (assoc row j (inc (get-in dp [(inc i) (inc j)]))))
                   (vec (repeat (inc other) 0))
                   (range (dec other) -1 -1))))
          (vec (repeat (inc n) (vec (repeat (inc m) 0))))
          (range (dec n) -1 -1)))
(defn ragged-result {:t/sig '[::size ::size :-> any?]} [n m]
  (reduce (fn [dp i]
            (assoc dp i (pop (reduce (fn [row j]
                     (assoc row j (inc (get-in dp [(inc i) (inc j)]))))
                   (vec (repeat (inc m) 0))
                   (range (dec m) -1 -1)))))
          (vec (repeat (inc n) (vec (repeat (inc m) 0))))
          (range (dec n) -1 -1)))
(defn stored-nil {:t/sig '[::size ::size :-> any?]} [n m]
  (reduce (fn [dp i]
            (assoc dp i (reduce (fn [row j]
                     (assoc row j (inc (get-in dp [(inc i) (inc j)] 0))))
                   (vec (repeat (inc m) 0))
                   (range (dec m) -1 -1))))
          (vec (repeat (inc n) (vec (repeat (inc m) nil))))
          (range (dec n) -1 -1)))
(defn past-row {:t/sig '[::size ::size :-> any?]} [n m]
  (reduce (fn [dp i]
            (assoc dp i (reduce (fn [row j]
                     (assoc row j (inc (get-in dp [(inc (inc i)) (inc j)]))))
                   (vec (repeat (inc m) 0))
                   (range (dec m) -1 -1))))
          (vec (repeat (inc n) (vec (repeat (inc m) 0))))
          (range (dec n) -1 -1)))
(defn shadowed-index {:t/sig '[::size ::size :-> any?]} [n m]
  (reduce (fn [dp i]
            (assoc dp i (reduce (fn [row j]
                     (assoc row j (let [j (inc j)] (inc (get-in dp [(inc i) (inc j)])))))
                   (vec (repeat (inc m) 0))
                   (range (dec m) -1 -1))))
          (vec (repeat (inc n) (vec (repeat (inc m) 0))))
          (range (dec n) -1 -1)))")]
    (doseq [strict-nil [false true]]
      (let [diagnostics (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[14 "TSP2531"] [22 "TSP2531"] [30 "TSP2531"] [38 "TSP2531"] [46 "TSP2531"] [54 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics))))))

(deftest guarded-loops-preserve-padded-table-bounds
  (let [file (parse/parse-string "traversal.clj" "(ns traversal (:require [clojure.spec.alpha :as s]))
(s/def ::size (s/int-in 0 80))
(defn safe {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i (long 0), j (long 0)]
      (if (and (<= 0 i) (< i n) (<= 0 j) (<= j m))
        (if (< i 2)
          (recur (inc i) (inc j))
          (inc (get-in dp [(inc i) j])))
        0))))
(defn one-past-row {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i (long 0), j (long 0)]
      (if (and (<= 0 i) (<= i n) (<= 0 j) (<= j m))
        (if (< i 2)
          (recur (inc i) (inc j))
          (inc (get-in dp [(inc i) j])))
        0))))
(defn one-past-col {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i (long 0), j (long 0)]
      (if (and (<= 0 i) (< i n) (<= 0 j) (<= j m))
        (if (< i 2)
          (recur (inc i) (inc j))
          (inc (get-in dp [(inc i) (inc j)])))
        0))))
(defn safe-after-reduce {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (reduce (fn [dp i] (assoc dp i (vec (repeat (inc m) 1))))
                   (vec (repeat (inc n) (vec (repeat (inc m) 0))))
                   (range (dec n) -1 -1))]
    (loop [i (long 0), j (long 0)]
      (if (or (< i 0) (>= i n) (< j 0) (> j m))
        0
        (if (< i 2)
          (recur (inc i) (inc j))
          (inc (get-in dp [(inc i) j])))))))
(defn wrong-column-width {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (reduce (fn [dp i] (assoc dp i (vec (repeat (inc n) 1))))
                   (vec (repeat (inc n) (vec (repeat (inc m) 0))))
                   (range (dec n) -1 -1))]
    (loop [i (long 0), j (long 0)]
      (if (and (<= 0 i) (< i n) (<= 0 j) (<= j m))
        (if (< i 2)
          (recur (inc i) (+ j 2))
          (inc (get-in dp [i j])))
        0))))
(defn negative-column {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i (long 0), j (long -1)]
      (if (and (<= 0 i) (< i n) (<= j m))
        (if (< i 2)
          (recur (inc i) j)
          (inc (get-in dp [(inc i) j])))
        0))))")]
    (doseq [strict-nil [false true]]
      (let [diagnostics (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[17 "TSP2531"] [25 "TSP2531"] [45 "TSP2531"] [53 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics))))))

(deftest equality-exit-bounds-padded-table-counters
  (let [file (parse/parse-string "sentinel.clj" "(ns sentinel (:require [clojure.spec.alpha :as s]))
(s/def ::size (s/int-in 0 80))
(s/def ::signed-size (s/int-in -8 80))
(s/def ::values (s/coll-of int? :kind vector?))

(defn walk-table {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i 0, j 0, acc 0]
      (cond
        (or (= i n) (= m j)) acc
        (even? i) (recur (inc i) j (+ acc (inc (get-in dp [(inc i) j]))))
        :else (recur i (inc j) (+ acc (inc (get-in dp [i (inc j)]))))))))

(defn stride-two {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i 0, j 0, acc 0]
      (if (or (= i n) (= m j))
        acc
        (recur (+ i 2) j (+ acc (inc (get-in dp [(inc i) j]))))))))

(defn negative-limit {:t/sig '[::signed-size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i 0, j 0, acc 0]
      (if (or (= i n) (= m j))
        acc
        (recur (inc i) j (+ acc (inc (get-in dp [(inc i) j]))))))))

(defn walk-vectors {:t/sig '[::values ::values :-> any?]} [a b]
  (let [n (count a), m (count b)
        dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i 0, j 0, acc 0]
      (if (or (= i n) (= m j))
        acc
        (recur (inc i) (inc j) (+ acc (inc (get-in dp [(inc i) (inc j)]))))))))

(defn unknown-count [a b]
  (let [n (count a), m (count b)
        dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i 0, j 0, acc 0]
      (if (or (= i n) (= m j))
        acc
        (recur (inc i) (inc j) (+ acc (inc (get-in dp [(inc i) (inc j)]))))))))

(defn read-past-padding {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i 0, j 0, acc 0]
      (if (or (= i n) (= m j))
        acc
        (recur (inc i) j (+ acc (inc (get-in dp [(inc (inc i)) j]))))))))

(defn recurs-before-exit {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i 0, j 0, acc 0]
      (cond
        (zero? i) (recur (inc i) j acc)
        (or (= i n) (= m j)) acc
        :else (recur (inc i) j (+ acc (inc (get-in dp [(inc i) j]))))))))

(defn conjoined-exit {:t/sig '[::size ::size :-> any?]} [n m]
  (let [dp (vec (repeat (inc n) (vec (repeat (inc m) 1))))]
    (loop [i 0, j 0, acc 0]
      (if (and (= i n) (= m j))
        acc
        (recur (inc i) (inc j) (+ acc (inc (get-in dp [(inc i) (inc j)]))))))))")]
    (doseq [strict-nil [false true]]
      (let [diagnostics (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[19 "TSP2531"] [26 "TSP2531"] [37 "TSP210-01"] [37 "TSP210-01"]
                [42 "TSP2531"] [49 "TSP2531"] [57 "TSP2531"] [64 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics))))))

(deftest flatten-and-shuffle-as-values-preserve-elements-and-bounds
  (let [good "(let [f shuffle] (inc (first (f [1 2]))))
(inc (first (apply shuffle [[3]])))
(subs ((comp first shuffle) [\"a\" \"b\"]) 0)
(inc (first (first (mapv shuffle [[1]]))))
(let [f flatten] (inc (first (f [[1]]))))
(inc (second (apply flatten [[[1] [2]]])))
(subs ((comp first flatten) [[\"a\"]]) 0)
(let [shuffle inc flatten inc] [(shuffle 2) (flatten 2)])"
        bad "(let [f shuffle] (inc (first (f [\"hello\"]))))
(inc (first (apply shuffle [[\"a\"]])))
(subs ((comp first shuffle) [1 2]) 0)
(inc (first (first (mapv shuffle [[\"bad\"]]))))
(let [f shuffle] (f \"not a collection\"))
(let [f shuffle] (f nil))
(let [f shuffle] (f [] []))
(nth ((partial shuffle) [1 2]) 2)
(let [f flatten] (inc (first (f [[\"bad\"]]))))
(inc (second (apply flatten [[[1] [\"bad\"]]])))
(subs ((comp first flatten) [[2]]) 0)
(let [f flatten] (f [] []))
(nth ((partial flatten) [[1] [2]]) 2)"
        changed "(with-redefs [shuffle identity] (let [f shuffle] (inc (first (f [1])))))
(with-redefs [flatten identity] (let [f flatten] (inc (first (f [[1]])))))"]
    (doseq [opts [{} {:strict-nil true}]]
      (is (empty? (:diagnostics (checked good opts))))
      (let [issues (:diagnostics (checked bad opts))]
        (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"]
                [7 "TSP2345"] [8 "TSP2554"] [9 "TSP330-02"] [10 "TSP2345"] [11 "TSP2345"]
                [12 "TSP2345"] [13 "TSP2554"] [14 "TSP330-02"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
      (is (= ["TSP210-01" "TSP210-01"] (mapv :code (:diagnostics (checked changed opts))))))))

(deftest partition-by-as-a-value-preserves-groups-and-checks-key-functions
  (let [good "(let [f partition-by] (inc (first (first (f identity [1 2])))))
(inc (first (first (apply partition-by [identity [1 2]]))))
(inc (first (first ((partial partition-by identity) [1 2]))))
((partial partition-by inc) [])
(inc ((comp count (partial partition-by identity)) [1 2]))
(let [partition-by +] (inc (partition-by 1 2)))
(let [group (partial partition-by :kind)] (nth (group [{:kind :a} {:kind :a} {:kind :b}]) 1))"
        bad "(let [f partition-by] (inc (first (first (f identity [\"s\"])))))
(inc (first (first (apply partition-by [identity [\"s\"]]))))
(inc (first (first ((partial partition-by identity) [\"s\"]))))
((partial partition-by inc) [\"bad\"])
(let [f partition-by] (f inc 42))
(let [f partition-by] (f 1 [1]))
(let [f partition-by] (f identity [1] [1]))
(nth ((partial partition-by identity) [1 1 2]) 2)
(nth (first ((partial partition-by identity) [1 1 2])) 2)
((partial partition-by (fn [x] (inc x))) [\"bad\"])
(let [f partition-by] (nth (f identity [nil nil false false]) 2))
((comp count (partial partition-by identity)))
(nth ((partial partition-by :kind) [{:kind :a} {:kind :a} {:kind :b}]) 2)
(let [group (partial partition-by :kind)] (nth (group [{:kind :a} {:kind :a} {:kind :b}]) 2))
(let [group (partial partition-by identity)] (nth (group [1 1 2]) 2))"]
    (doseq [opts [{} {:strict-nil true}]]
      (is (empty? (:diagnostics (checked good opts))))
      (let [issues (:diagnostics (checked bad opts))]
        (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"]
                [7 "TSP2345"] [8 "TSP2554"] [9 "TSP330-02"] [10 "TSP330-02"] [11 "TSP2345"]
                [12 "TSP330-02"] [13 "TSP2345"] [14 "TSP330-02"] [15 "TSP330-02"] [16 "TSP330-02"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))))

(deftest sequence-slices-preserve-bounds-and-items-as-values
  (let [good "(def first-two (partial take 2))
(inc (first (first-two [1 2 3])))
(inc (nth (first-two [1 2 3]) 1))
(subs (first (apply drop [1 [1 \"a\"]])) 0)
(inc (first ((partial take-last 1) [\"x\" 2])))
(inc (first (apply drop-last [[1 \"a\"]])))
(subs (first (second ((partial split-at 1) [1 \"a\"]))) 0)
(inc (first (first (apply splitv-at [1 [2 \"x\"]]))))
(let [cut take] (inc (nth (cut 1 [1 2]) 0)))
(inc ((comp first (partial drop 1)) [\"a\" 1]))
(inc (nth ((partial drop-last 1) [1 2]) 0))
(let [cut take] (cut 0 :not-seqable))
(let [take +] (inc (take 1 2)))"
        bad "(def first-two (partial take 2))
(inc (first (first-two [\"a\" 2 3])))
(nth (first-two [1 2 3]) 2)
(inc (first (apply drop [1 [1 \"a\"]])))
(inc (first ((partial take-last 1) [1 \"x\"])))
(inc (first (apply drop-last [[\"x\" 1]])))
(inc (first (second ((partial split-at 1) [1 \"a\"]))))
(inc (first (first (apply splitv-at [1 [\"x\" 2]]))))
(let [cut take] (nth (cut 1 [1 2]) 1))
(inc ((comp first (partial drop 1)) [1 \"a\"]))
(nth ((partial drop-last 1) [1 2]) 1)
(let [cut take] (cut 1 :not-seqable))
(let [cut drop] (cut :kw [1 2]))
(let [cut split-at] (cut 1))
(let [cut take-last] (cut 1 2 3))"]
    (doseq [opts [{} {:strict-nil true}]]
      (is (empty? (:diagnostics (checked good opts))))
      (let [issues (:diagnostics (checked bad opts))]
        (is (= [[3 "TSP2345"] [4 "TSP330-02"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]
                [8 "TSP2345"] [9 "TSP2345"] [10 "TSP330-02"] [11 "TSP2345"] [12 "TSP330-02"]
                [13 "TSP2345"] [14 "TSP2345"] [15 "TSP2554"] [16 "TSP2554"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))))
  (let [r (checked "(with-redefs [drop identity] (inc (first ((partial take-last 1) [1]))))")]
    (is (= [[35 "TSP210-01"] [52 "TSP210-01"]]
           (mapv (juxt (comp :col :pos) :code) (:diagnostics r))))))

(deftest unreachable-reduction-steps-do-not-invent-unknown-inputs
  (let [good "(reduce (fn [a x] (inc x)) 1 [])
(reduce (fn [a x] (inc x)) [1])
(reduce #(conj! %1 %2) (transient []) [])
(inc (reduce (fn [] 1) []))
(reductions (fn [_ x] (inc x)) 1 [])
(reductions (fn [_ x] (inc x)) [1])
(reductions (fn [_ x] (inc x)) (reduced 1) [:bad])
(reduce-kv (fn [acc k v] (inc v)) 0 {})
(update-vals {} (fn [x] (inc x)))
(update-keys {} (fn [x] (inc x)))
(inc (reduce (throw (Exception.)) \"s\" []))
(inc (reductions (throw (Exception.)) \"s\" []))
(inc (reduce-kv (throw (Exception.)) \"s\" {}))"
        bad "(reduce (fn [a x] (inc x)) 1 [:bad])
(reduce (fn [a x] (inc x)) [1 :bad])
(reduce (fn [x y] 1) [])
(reduce (do (inc \"bad\") +) 1 [])
(reductions (fn [_ x] (inc x)) 1 [:bad])
(reductions (fn [_ x] (inc x)) [1 :bad])
(reductions (fn [x y] 1) [])
(reduce-kv (fn [acc k v] (inc v)) 0 {:a :bad})
(update-vals {:x :bad} (fn [x] (inc x)))
(update-keys {:x 1} (fn [x] (inc x)))
(inc (reduce + \"s\" []))
(inc (reductions + \"s\" []))
(inc (reduce-kv + \"s\" {}))"]
    (doseq [opts [{} {:strict-nil true}]]
      (is (empty? (:diagnostics (checked good opts))))
      (let [issues (:diagnostics (checked bad opts))]
        (is (= (mapv (fn [line] [line (if (#{4 8} line) "TSP2554" "TSP2345")]) (range 2 15))
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))))
  (is (= 1 (reduce (fn [_ _] (throw (Exception.))) 1 [])))
  (is (= [1] (vec (reductions (fn [_ _] (throw (Exception.))) (reduced 1) [:bad])))))

(deftest indirect-dedupe-and-distinct-predicate
  (doseq [opts [{} {:strict-nil true}]]
    (is (empty? (:diagnostics (checked "(let [f dedupe] (inc (nth (f [1 1 2]) 1)))
(subs (nth (apply dedupe [[1 1 \"x\"]]) 1) 0)
(inc ((comp first dedupe) [1 1 2]))
(let [f distinct?] (if (f :a :a) (inc \"bad\") 1))
(if (apply distinct? [:a :b]) 1 (inc \"bad\"))
(if ((partial distinct? :a) :a) (inc \"bad\") 1)
(let [f dedupe] (nth (f [1 1 2 2 1]) 2))
(let [f distinct?] (if (f nil) 1 (inc \"bad\")))
(let [dedupe (fn [_] [1 2])] (inc (nth (dedupe [1 1]) 1)))
(let [distinct? (constantly false)] (if (distinct? 1) (inc \"bad\") 1))" opts))))
    (let [issues (:diagnostics (checked "(let [f dedupe] (inc (nth (f [1 1 \"a\"]) 1)))
(inc (nth (apply dedupe [[1 1 \"x\"]]) 1))
(inc ((comp first dedupe) [\"a\" 1 2]))
(let [f distinct?] (if (f :a :b) (inc \"bad\") 1))
(if (apply distinct? [:a :a]) 1 (inc \"bad\"))
(if ((partial distinct? :a) :b) (inc \"bad\") 1)
(let [f dedupe] (nth (f [1 1 2 2 1]) 3))
(let [f distinct?] (f))
(let [f dedupe] (f 1 2))
(let [f dedupe] (f :bad))
(inc (apply distinct? [1 2]))" opts))]
      (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"]
              [6 "TSP2345"] [7 "TSP2345"] [8 "TSP330-02"] [9 "TSP2554"]
              [10 "TSP2554"] [11 "TSP2345"] [12 "TSP2345"]]
             (mapv (juxt (comp :row :pos) :code) issues))
          (pr-str issues)))))

(deftest tails-refine-length-in-both-branches
  (doseq [strict? [false true]]
    (let [result (checked "(defn pair {:t/sig '[(s/coll-of int? :min-count 2) :-> any?]} [xs] xs)
(defn trio {:t/sig '[(s/coll-of int? :min-count 3) :-> any?]} [xs] xs)
(defn small {:t/sig '[(s/coll-of int? :max-count 1) :-> any?]} [xs] xs)
(defn test-xs {:t/sig '[(s/coll-of int?) :-> any?]} [xs]
  (if-not (next xs) (small xs) (pair xs))
  (when (nnext xs) (trio xs))
  (when (next xs) (trio xs))
  (when-not (next xs) (pair xs))
  (when (next xs) (small xs))
  (if (nil? (next xs)) (small xs) (pair xs))
  (when (some? (nnext xs)) (trio xs))
  (when-let [tail (next xs)] (pair xs))
  (when-some [tail (nnext xs)] (trio xs)))
(defn shadow {:t/sig '[ifn? (s/coll-of int?) :-> any?]} [next xs]
  (when (next xs) (pair xs)))" {:strict-nil strict?})
          issues (:diagnostics result)]
      (is (= [[8 "TSP330-01"] [9 "TSP330-01"] [10 "TSP330-01"] [16 "TSP330-01"]]
             (mapv (juxt (comp :row :pos) :code) issues))
          (pr-str issues))
      (is (re-find #"got at least 2" (:message (first issues))))
      (is (re-find #"got at most 1" (:message (second issues)))))))

(deftest replace-preserves-positions-and-distinguishes-falsey-values-from-misses
  (let [r (checked "(first (replace {:a nil} [:a]))
(second (replace {:b false} [:a :b]))
(nth (replace {:a :b :b :c} [:a :b :missing]) 2)
(first (replace {:a :b :b :c} [:a]))
(first (replace {nil :none} [nil]))
(first (replace {false :no} [false]))
(first (replace {1 :x} [1.0]))
(second (replace [:x :y] [2 1]))
(first (replace nil [:unchanged]))
(replace {:a 1} [:a :a])
(replace {:a 1} (list :a :a))
(first (replace {:a 1} (if (pos? (rand)) [:a] (list :a :b))))
(first (replace :bad []))
(first (replace {} nil))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["nil?" "false" ":missing" ":b" ":none" ":no" "1.0" ":y" ":unchanged"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "(s/coll-of int? :kind seq? :min-count 2 :max-count 2)"
            "1" "nil?" "nil?"]
           (mapv #(at r %) (range 2 16)))))
  (is (= [nil false :z] (replace {:a nil :b false} [:a :b :z])))
  (is (= [] (replace :bad []))))

(deftest replace-checks-invalid-inputs-and-result-uses
  (let [r (checked "(replace)
(replace {} [] :extra)
(replace {} 42)
(replace :bad [:a])
(let [m #{:a}] (replace m [:a]))
(replace (list 1) [2])
(inc (first (replace {:a nil} [:a])))
(inc (first (replace {:a false} [:a])))
(inc (nth (apply replace [{:a :bad} [:a]]) 0))
(inc (first ((partial replace {:a :bad}) [:a])))
(nth (replace {:a 1} [:a]) 1)")]
    (is (= [[2 "TSP2554"] [3 "TSP2554"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"]
            [7 "TSP2345"] [8 "TSP2531"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"]
            [12 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest replace-uses-the-collection-contract-and-stable-lookup-functions
  (let [r (checked "(defn v {:t/sig '[clojure.lang.IPersistentVector :-> vector?]} [xs] (replace {} xs))
(defn general {:t/sig '[(s/coll-of keyword?) :-> sequential?]} [xs] (replace {} xs))
(defn disjoint {:t/sig '[(s/coll-of int? :kind vector?) :-> (s/coll-of int? :kind vector?)]} [xs] (replace {:a :x} xs))
(defn unsafe {:t/sig '[(s/coll-of keyword? :kind vector?) :-> (s/coll-of keyword? :kind vector?)]} [xs] (replace {:a 1} xs))
(let [f replace] (first (f {:a false} [:a])))
((comp first replace) {:a :b} [:a])
(let [replace (fn [_ xs] xs)] (first (replace {:a 1} [:a])))")
        rebound (checked "(with-redefs-fn {#'find (fn [_ _] nil)} (fn [] nil))
(first (replace {:a 1} [:a]))")]
    (is (= [[5 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["false" ":b" ":a"] (mapv #(at r %) [6 7 8])))
    (is (= "t/unknown" (at rebound 3)))))

(deftest replace-transducers-pass-only-emitted-values-to-the-next-stage
  (let [r (checked "(first (into [] (comp (replace {:a :b}) (replace {:b 1})) [:a]))
(second (into [] (replace {:a nil :b false}) [:a :b]))
(first (sequence (replace {:a 1}) [:a]))
(first (eduction (replace {:a 1}) [:a]))
(let [xf (replace {:a 1})] (transduce xf + [:a]))
(transduce (replace {:a 1}) + 0 [:a])
(transduce (comp (replace {:a 1}) (map inc)) + [:a])
(transduce (replace {:a :bad}) + 0 [:a])
(into [] (replace :bad) [])
(into [] (replace :bad) [1])")]
    (is (= ["1" "false" "1" "1" "int?" "int?" "int?"]
           (mapv #(at r %) (range 2 9))))
    (is (= [[9 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest indirect-repetitions-use-the-right-count-conversion
  (let [r (checked "(second (apply repeat [1.9 :x]))
(second (apply replicate [1.9 :x]))
(count ((partial repeat 5/3) :x))
(count ((partial replicate 5/3) :x))
(count (let [r repeatedly] (r 5/3 (fn [] 1))))
(first (apply repeat [false]))
(first ((partial repeatedly 0) 42))
(first (apply repeatedly [0 (throw (Exception.))]))
((comp first (partial repeat 1)) :x)
(apply repeatedly [2 inc])
(apply repeatedly [2 42])
(apply repeatedly [1 :x])
(apply repeat [9223372036854775808N true])
(replicate :bad 1)
(replicate 1)")]
    (is (= ["nil?" ":x" "1" "2" "2" "false" "nil?" "t/never" ":x"]
           (mapv #(at r %) (range 2 11))))
    (is (= [[11 "TSP2554"] [12 "TSP2345"] [13 "TSP2554"] [14 "TSP2345"]
            [15 "TSP2345"] [16 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= [1 2 2] [(count (repeat 5/3 :x)) (count (replicate 5/3 :x))
                  (count (repeatedly 5/3 (constantly :x)))])))

(deftest indirect-sequence-operations-retain-positions-and-validate-arguments
  (let [r (checked "(nth (apply cycle [[:a :b]]) 5)
(second (apply interpose [:sep [1 2]]))
(nth ((partial interleave [1 2]) [:a :b]) 2)
(second (let [step take-nth] (step 2 [:a :b :c])))
(apply bounded-count [:unused [1 2 3]])
(apply bounded-count [1 \"abc\"])
(first (apply iterate [inc 1]))
(first (apply cycle [[]]))
(apply iterate [inc :bad])
((partial interpose :s) 42)
(apply interleave [[:x] :bad])
(apply cycle [:bad])
(apply take-nth [:bad [:a :b]])
(apply bounded-count [:bad \"ab\"])
(let [cycle (fn [x] [x])] (first (cycle 2)))")]
    (is (= [":b" ":sep" "2" ":c" "3" "1" "1" "nil?"] (mapv #(at r %) (range 2 10))))
    (is (= (mapv #(vector % "TSP2345") (range 10 16))
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest infinite-producers-do-not-add-nil-to-present-positions
  (let [r (checked "(inc (second (apply iterate [inc 0])))
(inc (second (iterate inc 0)))
(inc (second (iterate (constantly nil) 1)))
(inc (second (repeatedly (fn [] 3))))
(inc (second (apply repeatedly [(fn [] nil)])))
(inc (second (repeatedly 1 (fn [] 3))))
(inc (second (apply repeatedly [1 (fn [] 3)])))")]
    (is (= [[4 "TSP2531"] [6 "TSP2531"] [7 "TSP2531"] [8 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest take-nth-repeats-the-first-position-for-nonpositive-steps
  (let [r (checked "(nth (take-nth 0 [:a :b]) 4 :missing)
(nth (apply take-nth [-3 [nil 2]]) 5 :missing)
(nth ((partial take-nth -0.25) [false :b]) 2 :missing)
(nth (take-nth 0 []) 4 :missing)
(second (take-nth 1.1 [:a :b :c]))
(second (apply take-nth [3/2 [:a :b :c]]))
(second (take-nth 2.1M (list :a :b :c :d)))
(into [] (take-nth 0) [1])")]
    (is (= [":a" "nil?" "false" ":missing" ":c" ":c" ":d"]
           (mapv #(at r %) (range 2 9))))
    (is (= [[9 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= [:a :a :a] (vec (take 3 (take-nth 0 [:a :b])))))
  (is (= [:a :c] (vec (take-nth 3/2 [:a :b :c])))))

(deftest indirect-index-and-path-lookups
  (let [r (checked "(apply nth [[1 :x] 1])
(let [f nth] (f [1 :x] 1))
((partial nth [1 :x]) 1)
((partial nth []) 0 false)
(apply nth [[nil] 0 :absent])
((partial get-in {:a {:b 1}}) [:a :b])
(let [f get-in] (f {:a nil} [:a] :absent))
((partial get-in {} [:a]) :absent)
(second ((partial find {:a 1}) :a))
(first (apply find [[:x] 0]))
(let [f find] (f {} :missing))")]
    (is (empty? (codes r)))
    (is (= [":x" ":x" ":x" "false" "nil?" "1" "nil?" ":absent" "1" "0" "nil?"]
           (mapv #(at r %) (range 2 13))))))

(deftest indirect-lookup-diagnostics
  (let [r (checked "(apply nth [[1] :bad])
((partial nth [1]) 4)
(apply find [42 :a])
(let [f get-in] (f {} 42))
(let [f nth] (f [1]))")]
    (is (= ["TSP2345" "TSP330-02" "TSP2345" "TSP2345" "TSP2554"] (codes r)))))

(deftest stack-order-and-indirect-sequence-operations
  (let [r (checked "(peek (pop '(1 :yes)))
(peek (pop [1 :yes]))
(peek (pop (list :only)))
(apply peek [[1 :y]])
((comp first reverse) [1 :x])
((comp last butlast) [1 :x :y])
(peek (reverse [1 :x]))
(let [f peek] (f (list false nil)))
(peek (range 0))
(pop nil)")]
    (is (empty? (codes r)))
    (is (= [":yes" "1" "nil?" ":y" ":x" ":x" ":x" "false" "nil?" "nil?"]
           (mapv #(at r %) (range 2 12))))))

(deftest stack-operations-reject-known-non-stacks
  (let [r (checked "(peek 42)
(apply pop [{:a 1}])
(let [f peek] (f #{1 2}))
(peek (range 3))
(peek (seq [1 2]))
(peek (map inc [1]))
(pop '())
(pop (list))")]
    (is (= (concat (repeat 6 "TSP2345") (repeat 2 "TSP330-02")) (codes r)))))

(deftest stack-compatibility-of-sequence-results
  (let [r (checked "(peek (reverse nil))
(peek (seq (list 1 :x)))
(peek (rest '(false :x)))
(pop (reverse []))
(peek (butlast [1 2]))")]
    (is (= ["nil?" "1" ":x"] (mapv #(at r %) [2 3 4])))
    (is (= ["TSP330-02" "TSP2345"] (codes r)))))

(deftest indirect-prefix-and-tail-operations
  (let [r (checked "(first (apply cons [:head [:tail]]))
(second ((partial cons :head) [:tail]))
(nth (apply list* [:a :b [:c]]) 2)
(let [f list*] (second (f :a :b [:c])))
(apply list* [[]])
(peek (cons :x nil))
(first (apply nthrest [[:a :b] 1]))
(first ((partial nthnext [:a :b]) 1))
(apply nthnext [[] 1])
(count (apply nthrest [[] 1]))
((partial nthrest :original) 0)
(apply nthnext [nil :unused])")]
    (is (empty? (codes r)))
    (is (= [":head" ":tail" ":c" ":b" "nil?" ":x" ":b" ":b" "nil?" "0" ":original" "nil?"]
           (mapv #(at r %) (range 2 14))))))

(deftest indirect-prefix-and-tail-errors
  (let [r (checked "(peek (cons :x []))
(peek (list* :a :b nil))
(apply cons [1 42])
(apply list* [1 2 42])
(apply nthnext [[] :bad])
((partial nthrest []) :bad)
(apply cons [1])
(apply list* [])")]
    (is (= (concat (repeat 6 "TSP2345") (repeat 2 "TSP2554")) (codes r))))
  (is (= :x (peek (cons :x nil))))
  (is (thrown? ClassCastException (peek (cons :x [])))))

(deftest fractional-sequence-offsets-respect-both-drop-implementations
  (let [r (checked "(first (take-last 1.5 [1 :x :y]))
(first (nthrest [1 :x :y] 3/2))
(first (apply nthnext [[1 :x :y] 1.2]))
(first (drop 1.1 [1 :x :y]))
(second (take 3/2 [1 :x :y]))
(first (second (split-at 1.5 [1 :x :y])))
(first (nthnext [:a :b] 1E-400M))
(first (drop 1E-400M [:a :b]))
(first (nthrest [:a :b :c] 1.00000000000000001M))")]
    (is (empty? (codes r)))
    (is (= [":x" ":y" ":y" ":y" ":x" ":y"] (mapv #(at r %) (range 2 8))))
    (is (every? #(not (#{":a" ":b" ":c"} (at r %))) [8 9 10])))
  (is (= [:a :b] (mapv #(first (nthnext % 1E-400M)) [[:a :b] '(:a :b)])))
  (is (= [:b :c] (mapv #(first (nthrest % 1.00000000000000001M))
                       [[:a :b :c] '(:a :b :c)]))))

(deftest array-function-values-preserve-components-and-check-reflective-stores
  (let [r (checked "(apply aget [(int-array 2) 2])
(apply aset [(int-array 1) 0 1])
(apply alength [(int-array 2)])
(alength (apply int-array [3]))
(aget (int-array 1) 0)
(aset (int-array 1) 0 1)
((partial aget (int-array 1)) 0)
(let [f aset-int] (f (int-array 1) 0 1))
((comp alength aclone) (long-array 4))
(apply make-array [String 2 3])
(apply into-array [String [\"x\"]])
(alength (apply to-array-2d [[[1] [2]]]))
(alength (apply to-array [[:x :y]]))
(apply aset-int [(double-array 1) 0 1])")]
    (is (= [[2 "TSP330-02"] [3 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["t/never" "1" "2" "3" "int?" "int?" "int?" "1" "4"
            "[[Ljava.lang.String;" "[Ljava.lang.String;" "2" "2" "1"]
           (mapv #(at r %) (range 2 16))))))

(deftest primitive-array-initializers-check-only-consumed-elements
  (let [r (checked "(byte-array 2 (byte 1))
(short-array 2 (short 1))
(int-array -1)
(boolean-array [1])
(char-array [1])
(int-array [nil])
(apply int-array [[1 :bad]])
(int-array 1 [1 :bad])
(let [f int-array] (f 2 :bad))
(boolean-array 0 [1])
(char-array \"abc\")
(char-array [\\a])
(char-array 2 \\a)
(byte-array 2 1)
(boolean-array [true false])
(int-array (int-array 3))
(int-array \"abc\")
(object-array -2)")]
    (is (= [4 5 6 7 8 10 15 18 19] (mapv (comp :row :pos) (:diagnostics r))))
    (is (every? #{"TSP2345"} (codes r)))))

(deftest array-constructors-distinguish-sized-and-sequence-inputs
  (let [r (checked "(int-array {:a 1})
(int-array 0 {:a 1})
(object-array \\a)
(alength (int-array 4294967297))
(apply int-array [4294967297 1])
(alength (int-array -0.5))
(alength (object-array {:a 1}))
(alength (char-array {}))")]
    (is (= [[2 "TSP2345"] [4 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["1" "0" "1" "0"] (mapv #(at r %) [5 7 8 9])))))

(deftest sampling-function-values-use-the-known-input
  (let [r (checked "(apply rand-nth [[:only]])
(let [pick rand-nth] (pick []))
(apply rand-nth [#{1}])
(second ((partial random-sample 1) [1 :two]))
(first (apply random-sample [0 [1 2]]))
(apply random-sample [:bad [1]])
(apply random-sample [:ignored []])")]
    (is (= [[3 "TSP330-02"] [4 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= [":only" "t/never" "t/never" ":two" "nil?"] (mapv #(at r %) (range 2 7))))))

(deftest sorted-lookups-respect-numeric-comparison-and-stored-values
  (let [r (checked "(contains? (sorted-set 1) 1.0)
((sorted-set 1) 1.0)
(get-in (sorted-set 1) [1.0] :no)
(get (sorted-set-by (fn [_ _] 0) 1) 99 :no)
(get (sorted-map 1 :ok) 1 :no)
(get (sorted-map 1 :ok) 1.0 :no)
(get (sorted-map 1 :ok) 2 :no)
((sorted-map 1 :ok) 1.0 :no)
(get-in (sorted-map 1 :ok) [1.0] :no)
(get (sorted-map 1M :ok) 1 :no)
(contains? (sorted-map 1 :ok) 1M)
(get (hash-map 1 :ok) 1.0 :no)
(get (hash-set 1) 1.0 :no)
(contains? (sorted-set-by compare 1) 1.0)")]
    (is (empty? (codes r)))
    (is (= ["true" "1" "1" "#{:no 1}" ":ok" ":ok" ":no" ":ok" ":ok" ":ok"
            "true" ":no" ":no" "boolean?"]
           (mapv #(at r %) (range 2 16)))))
  (is (integer? (get (sorted-set 1) 1.0)))
  (is (= 1 (get (sorted-set-by (fn [_ _] 0) 1) 99 :no)))
  (is (= :no (get (hash-set 1) 1.0 :no))))

(deftest sorted-map-replaces-values-for-equivalent-numeric-keys
  (let [r (checked "(count (sorted-map 1 :old 1.0 :new))
(get (sorted-map 1 :old 1.0 :new) 1)
(count (apply sorted-map [1 :a 2 :b 1.0 :c]))")]
    (is (empty? (codes r)))
    (is (= ["1" ":new" "2"] (mapv #(at r %) [2 3 4]))))
  (is (= {1 :new} (sorted-map 1 :old 1.0 :new))))

(deftest sorted-constructors-check-reachable-comparators-and-aliases
  (let [r (checked "(sorted-map-by (fn [_] 0) :a 1)
(sorted-map-by (fn [_] 0) :a 1 :b 2)
(apply sorted-map-by [(fn [x y] (compare (inc x) y)) :a 1 :b 2])
(let [build sorted-map-by] (build (fn [x y] (compare (inc x) y)) :a 1 :b 2))
(apply sorted-map-by (fn [_ _] :bad) [:a 1 :b 2])
(let [build sorted-set-by] (build (fn [x y] (compare (inc x) y)) :a :b))
(apply sorted-set-by [inc 1 2])
(let [f sorted-map] (f :key))
((partial sorted-set 1) :bad)
(count (let [f hash-set] (f 1 1)))
(:x ((partial sorted-map :x) 3))
(count ((partial sorted-set 1) 1.0))
(contains? (sorted-map 1 :a) 2.0)
(sorted-map-by compare 1 :ok 2 :good)
(sorted-map-by (fn [x y] (< x y)) 1 :ok 2 :good)")]
    (is (= [[3 "TSP2554"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]
            [8 "TSP2554"] [9 "TSP2554"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["1" "3" "1" "false"] (mapv #(at r %) (range 11 15)))))
  (is (= [[:a 1]] (vec (sorted-map-by (fn [_] 0) :a 1))))
  (is (thrown? clojure.lang.ArityException (sorted-map-by (fn [_] 0) :a 1 :b 2)))
  (is (thrown? ClassCastException (sorted-map-by (fn [_ _] :bad) :a 1 :b 2))))

(deftest primitive-array-casts-preserve-length-and-reject-incompatible-classes
  (let [r (checked "(ints (int-array 2))
(alength (ints (int-array 2)))
(ints (byte-array 2))
(ints [1])
(ints nil)
(apply bytes [(byte-array 3)])
(aget (doubles (double-array 2)) 2)
(ints)
(cast (Class/forName \"[I\") (object-array 1))
(cast (Class/forName \"[I\") [1])
(let [f shorts] (f (long-array 1)))
((partial longs) nil)
(alength (apply floats [(float-array 4)]))
(defn convert [x] (ints x))
(convert nil)
(defn ok {:t/sig '[java.io.Serializable :-> any?]} [v] (ints v))
(defn ok2 {:t/sig '[java.lang.Cloneable :-> any?]} [v] (ints v))
(defn bad {:t/sig '[int? :-> any?]} [v] (ints v))")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [8 "TSP330-02"] [9 "TSP2554"]
            [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"] [19 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["[I" "2" "t/never" "t/never" "nil?" "[B" "nil?" "4" "(s/nilable [I)"]
           (mapv #(at r %) [2 3 4 5 6 7 13 14 16]))))
  (is (nil? (ints nil)))
  (is (thrown? ClassCastException (ints (byte-array 1))))
  (is (thrown? ClassCastException (apply ints [[1]]))))

(deftest character-and-byte-array-predicates-narrow-inputs
  (let [r (checked "(defn consume [x] (if (bytes? x) (alength x) 0))
(bytes? (byte-array 1))
(bytes? nil)
(bytes? 1)
(defn sum-bytes [x] (when (bytes? x) (inc (aget x 0))))
(defn cast-text [x] ((partial cast String) x))
(cast-text 1)
(let [c cast] (c String 1))
(apply cast [(Class/forName \"[I\") (byte-array 1)])
(let [f bytes?] (f (int-array 1)))
(first (filter bytes? [(int-array 2) (byte-array 3)]))
(first (filter char? [1 \\a]))
(apply char? [\\a])
(defn use-ch [x] (when (char? x) (Character/isLetter x)))
(defn pred [x] (let [b bytes?] (when (b x) (alength x))))")]
    (is (= [[9 "TSP2345"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["true" "false" "false" "(s/nilable string?)" "t/never" "t/never"
            "false" "[B" "java.lang.Character" "true"]
           (mapv #(at r %) [3 4 5 8 9 10 11 12 13 14]))))
  (let [r (checked "(defn branch {:t/sig '[(t/or bytes? string?) :-> int?]} [x] (if (bytes? x) (alength x) (count (clojure.string/upper-case x))))
(defn character {:t/sig '[(t/or char? string?) :-> int?]} [x] (if (char? x) (int x) (count (clojure.string/upper-case x))))
(first (remove bytes? [(int-array 1) (byte-array 2)]))
(first (filter bytes? [[1] 42 :no]))
(first (filter char? [[1] 42 :no]))
(let [bytes? (constantly true)] (when (bytes? 1) (alength 1)))
(let [ints identity] (ints :x))
(let [n (if (pos? (rand)) (byte-array 1) (int-array 2))] (if (bytes? n) (alength n) (alength n)))")]
    (is (= [[7 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["[I" "nil?" "nil?" ":x" "#{1 2}"] (mapv #(at r %) [4 5 6 8 9])))))

(deftest transient-removal-and-insertion-keep-builder-kind
  (let [r (checked "(persistent! (apply pop! [(transient (vector 1))]))
(persistent! (let [drop-key dissoc!] (drop-key (transient (hash-map :a 1)) :a)))
(persistent! ((partial disj! (transient (hash-set 1))) 1))
(disj! :ok)
(assoc! (transient [1]) 1 :new 2 :more)
(assoc! (transient [1]) 2 :new)
(apply assoc! [(transient []) 0 :a 1 :b 3 :c])
(assoc! (transient []) :bad 1)
(assoc! (transient [1]) (short 0) 1)
(assoc! (transient [1]) 4294967296 :ok)
(assoc! (transient {}) :a 1 :b)
(pop! (transient []))
(pop! (conj!))
(let [v (transient [])] (conj! v 1) (persistent! (pop! v)))
(conj! (transient {}) [1])
(conj! (transient {}) [1 2])
(conj! (transient {}) (list [1 2]))
(conj! (transient {}) (seq {:x 1}))
(conj! (transient {}) nil)")]
    (is (= [[7 "TSP330-02"] [8 "TSP330-02"] [9 "TSP2345"] [10 "TSP2345"]
            [13 "TSP330-02"] [14 "TSP330-02"] [16 "TSP2345"] [18 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["vector?" "map?" "set?" ":ok" "t/never" "vector?"]
           (mapv #(at r %) [2 3 4 5 13 15]))))
  (is (= [1 2] (persistent! (assoc! (transient []) 0 1 1 2))))
  (is (= {:a 1 :b nil} (persistent! (assoc! (transient {}) :a 1 :b))))
  (is (thrown? ClassCastException (conj! (transient {}) (list [1 2]))))
  (is (= {:x 1} (persistent! (conj! (transient {}) (seq {:x 1}))))))

(deftest transient-operators-reject-incompatible-collections
  (let [r (checked "(pop! (transient {}))
(disj! (transient []) :x)
(dissoc! (transient #{}) :x)
(apply pop! [])
(let [f disj!] (f))
(dissoc! (transient {}))
(transient (sorted-set 1))
(transient (list 1))
(transient (subvec [1] 0))
(transient nil)
(transient 3)
(transient (transient []))
(let [pop! identity] (pop! :ok))")]
    (is (= (range 2 14) (map (comp :row :pos) (:diagnostics r))))
    (is (= (concat (repeat 3 "TSP2345") (repeat 3 "TSP2554") (repeat 6 "TSP2345"))
           (codes r)))
    (is (= ":ok" (at r 14)))))

(deftest transient-use-after-persistent-reports-the-finalizing-call
  (let [r (checked "(let [v (transient [1])] (persistent! v) (conj! v 1))
(let [v (transient [1]) a v _ (persistent! v)] (persistent! a))
(let [v (transient [])] (persistent! v) (count v))
(let [v (transient [])] (persistent! v) (get v 0))
(let [v (transient [])] (persistent! v) (contains? v 0))
(let [v (transient [])] (persistent! v) (nth v 0 :x))
(let [v (transient [])] (persistent! v) (nth v -1 :x))
(let [v (transient [])] (persistent! v) (let [v (transient [])] (conj! v 1)))
(let [v (transient []) f persistent!] (f v) (apply pop! [v]))
(let [v (transient [])] (apply persistent! [v]) (assoc! v 0 1))
(let [v (transient [])] (when (pos? (rand)) (persistent! v)) (conj! v 1))
(let [v (transient #{})] (persistent! v) (disj! v))")
        issues (:diagnostics r)]
    (is (= [2 3 4 5 6 7 10 11] (mapv (comp :row :pos) issues)))
    (is (every? #{"TSP2345"} (codes r)))
    (is (every? #(= "t/never" (at r (get-in % [:pos :row]))) issues))
    (is (= ["length.clj" 2 26]
           ((juxt :file (comp :row :pos) (comp :col :pos)) (first (:related (first issues)))))))
  (let [v (transient [1])]
    (persistent! v)
    (is (thrown? IllegalAccessError (count v)))
    (is (thrown? IllegalAccessError (conj! v 2)))
    (is (= :x (nth v -1 :x)))))

(deftest transient-identity-respects-shadowing-and-replacement
  (let [r (checked "(let [v (transient []) b (conj! v 1)] (persistent! b) (count v))
(let [v (transient #{1})] (persistent! (disj! v 1)) (conj! v 2))
(let [m (transient {}) n (assoc! m :a 1)] (persistent! n) (count m))
(let [m (transient {}) a m] (persistent! a) (dissoc! m :k))
(let [v (transient [])] (persistent! v) (apply get [v 1]))
(let [v (transient [])] (persistent! v) (apply count [v]))
(let [v (transient []) persistent! identity] (persistent! v) (count v))
(let [v (transient [])] (do (persistent! v)) (count v))
(let [v (transient [1]) v (persistent! v)] (count v))")]
    (is (= [2 3 5 6 7 9] (mapv (comp :row :pos) (:diagnostics r))))
    (is (every? #{"TSP2345"} (codes r)))
    (is (= ["int?" "int?" "int?"] (mapv #(at r %) [4 8 10]))))
  (let [m (transient {})
        n (reduce #(assoc! %1 %2 %2) m (range 20))]
    (is (not (identical? m n)))
    (persistent! n)
    (is (pos? (count m)))))

(deftest contains-checks-callable-forms-indices-and-sorted-probes
  (let [r (checked "(let [has contains?] (has {:a nil} :a))
(apply contains? [[1] 1])
((partial contains? #{:x}) :x)
(apply contains? [(list 1) 0])
(apply contains? [42 :x])
(contains? \"ab\" :x)
((partial contains? (int-array 1)) nil)
(contains? [] :x)
(contains? (sorted-map 1 :x) :a)
(contains? (sorted-set :a) 1)
(contains? (sorted-set-by (fn [_ _] 0) :a) 1)
(let [v (transient [])] (persistent! v) (apply contains? [v 0]))
(let [v (transient {}) has contains?] (persistent! v) (has v :k))
(contains? (range 2) 0)
(contains? (map inc [1]) 0)
(contains? (sorted-map) 1)
(contains? (sorted-map 1 :ok) nil)")]
    (is (= [5 6 7 8 10 11 13 14 15 16] (mapv (comp :row :pos) (:diagnostics r))))
    (is (every? #{"TSP2345"} (codes r)))
    (is (= ["true" "false" "true" "false" "boolean?" "false" "false"]
           (mapv #(at r %) [2 3 4 9 12 17 18]))))
  (is (false? (contains? [] :x)))
  (is (thrown? IllegalArgumentException (contains? "ab" :x)))
  (is (thrown? IllegalArgumentException (contains? (int-array 1) nil)))
  (is (thrown? ClassCastException (contains? (sorted-map 1 :x) :a)))
  (is (true? (contains? (sorted-set-by (fn [_ _] 0) :a) 1))))

(deftest sorted-key-checks-follow-lookups-and-sequential-edits
  (let [r (checked "(get (sorted-map :a 1) 1)
(get-in {:a (sorted-map 1 2)} [:a :bad])
(apply find [(sorted-map 1 2) :a])
(assoc (sorted-map) :a 1 2 :b)
(dissoc (sorted-map :x 1 :y 2) :x 2)
(conj (sorted-set) 1 :a)
(disj (sorted-set 1 2) 2 :a)
(conj (sorted-map :a 1) [1 2])
((sorted-map 1 2) :bad)
((sorted-set 1) :bad)
(:bad (sorted-map 1 2))
(let [k :bad] (k (sorted-set 1)))
(dissoc (sorted-map :x 1) :x 2)
(disj (sorted-set 1) 1 :x)
(assoc (sorted-map nil 1) :a 1)
(disj (sorted-set-by (fn [_ _] 0) 1) :bad)
(get (sorted-map 1 2) 1.0)
(assoc (sorted-map-by (fn [_ _] 0)) :a 1 2 :b)
(apply dissoc [(sorted-map :a 1) :b 2])
(let [drop-keys disj] (drop-keys (sorted-set 1) nil :bad))
((partial get (sorted-set 1)) :bad)")]
    (is (= (concat (range 2 14) [20 21 22]) (map (comp :row :pos) (:diagnostics r))))
    (is (every? #{"TSP2345"} (codes r)))
    (is (every? #{"t/never"} (map #(at r %) (range 2 14))))
    (is (= "2" (at r 18))))
  (is (thrown? ClassCastException (:bad (sorted-map 1 2))))
  (is (thrown? ClassCastException (conj (sorted-map :a 1) [1 2])))
  (is (thrown? ClassCastException (disj (sorted-set 1) nil :bad)))
  (is (= #{} (disj (sorted-set 1) 1 :bad)))
  (is (= {} (dissoc (sorted-map :x 1) :x 2))))

(deftest numeric-tree-lookups-preserve-the-stored-key-and-current-value
  (let [r (checked "(key (find (sorted-map 1 :x) 1.0))
(val (find (sorted-map 1 :a 2 :b) 2.0))
(contains? (update-vals (sorted-map 1 :a) identity) 1.0)
(get (update-vals (sorted-map 1 :a) identity) 1.0 :no)
(get (sorted-map 1 :a 2 :b) 99 :no)
(get-in (sorted-map 1 {:a 3} 2 {:a 2}) [1.0 :a])
((sorted-map 1 :a 2 :b) 1.0)
(contains? (sorted-map 1 :a 2 :b) 1.0)
(find (sorted-map 1 :a 2 :b) 3)
(get (sorted-map 1 :a 2 :b) 1.0)
(get (assoc (sorted-map 1 :a) 1.0 :b) 1)
(get (dissoc (sorted-map 1 :a) 1.0) 1)
(count (assoc (sorted-map 1 :a) 2 :b 2.0 :c))
(key (find (assoc (sorted-map 1 :a) 1.0 :b) 1M))
(get (dissoc (sorted-map 1 :a 2 :b) 1.0) 2.0)
(get (update-keys (sorted-map 1 :a) identity) 1.0 :no)
(get (conj (sorted-map 1 :a) [1.0 :b]) 1)
(get (update (sorted-map 1 :a) 1.0 (constantly :b)) 1)
(get (assoc-in (sorted-map 1 :a) [1.0] :b) 1)
(get-in (update-in (sorted-map 1 {:a :x}) [1.0 :a] identity) [1 :a])
(get (update (sorted-map 1 :x) 1.0 identity) 1)")]
    (is (empty? (codes r)))
    (is (= ["1" ":b" "boolean?" ":no" ":no" "3" ":a" "true" "nil?" ":a"
            ":b" "nil?" "2" "1" ":b" ":no" ":b" ":b" ":b" ":x" ":x"]
           (mapv #(at r %) (range 2 23)))))
  (let [m (sorted-map 1 :a 2 :b)]
    (is (= [1 :new] (find (assoc m 1.0 :new) 1M)))
    (is (= :b (get (dissoc m 1.0) 2.0)))
    (is (= :no (get (update-vals m identity) 1.0 :no)))
    (is (= :no (get (update-keys m identity) 1.0 :no)))))

(deftest empty-predicate-requires-a-sequence-source-and-retains-length-evidence
  (let [r (checked "(empty? 1)
(empty? :hi)
(empty? false)
(empty? nil)
(let [e empty?] (e 1))
(empty? [])
(empty? {})
(apply empty? [1])
((partial empty? :x))
((comp empty? identity) 1)
(empty? (float 1))
(empty? (short 1))
(empty? (int-array 2))
(empty? (int-array 0))
(let [p empty?] (p [2]))
(apply empty? [nil])
((partial empty? []))
((comp not empty?) \"ok\")
(empty?)
(empty? [] [])")]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2345"] [6 "TSP2345"]
            [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"]
            [13 "TSP2345"] [20 "TSP2554"] [21 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "true" "true" "false" "true" "false" "true" "true" "true"]
           (mapv #(at r %) [5 7 8 14 15 16 17 18 19])))))

(deftest collection-predicates-recognize-concrete-classes-and-narrow-aliases
  (let [r (checked "(map? {})
((comp not vector?) {})
(let [p set?] (p #{}))
((partial seq? (list)))
(apply coll? [[]])
(coll? (first {:a 1}))
(vector? (first {:a 1}))
(map? (int-array 1))
(vector? (float 1))
(set? \\a)
(coll? nil)
(seq? (range 3))
(if (map? []) (inc :bad) 2)
(if (seq? (map inc [1])) 3 (inc :bad))
(defn f {:t/sig '[(t/or string? vector?) :-> any?]} [x] (let [p vector?] (if (p x) (conj x 1) (subs x 1))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["true" "true" "true" "true" "true" "true" "true"
            "false" "false" "false" "false" "true" "2" "3"]
           (mapv #(at r %) (range 2 16))))))

(deftest mutable-map-contents-are-known-only-for-immediate-reads
  (let [r (checked "(get (java.util.HashMap. {:x 1}) :x)
(contains? (java.util.HashMap.) :x)
(find (java.util.HashMap.) :x)
(map? (find (java.util.Map/of :x 1) :x))
(seq? (find (java.util.HashMap. {:x 1}) :x))
(contains? (java.util.HashMap. {:x nil}) :x)
(get (java.util.HashMap. {:x nil}) :x :absent)
(val (find (new java.util.LinkedHashMap {:x 1}) :x))
(get-in (java.util.HashMap. {:x {:a 1}}) [:x :a])
(let [m (java.util.HashMap. {:x 1})] (.remove ^java.util.HashMap m :x) (contains? m :x))
(let [m (get-in (java.util.HashMap. {:x 1}) [])] (.remove ^java.util.HashMap m :x) (contains? m :x))
(get (java.util.HashMap. (java.util.Map/of :x 1)) :none :absent)
(map-entry? (find (java.util.HashMap. {:x 1}) :x))
(get (java.util.HashMap. 16) :x :absent)
(get (java.util.HashMap. {:x 2 :y 42}) :y)
(.get (java.util.HashMap. {:x 1}) :x)
(.containsKey (java.util.HashMap. {:x nil}) :x)
(.size (java.util.LinkedHashMap. {:a 1 :b 2}))
(.isEmpty (java.util.HashMap. 10))
(.getOrDefault (java.util.HashMap.) :x :absent)
(java.util.Map/.get (java.util.HashMap. {:x 1}) :x)
(.get (doto (java.util.HashMap. {:x 1}) (.remove :x)) :x)
(let [m (java.util.HashMap. {:x 1})] (.put m :x :new) (.get m :x))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["1" "false" "nil?" "false" "false" "true" "nil?" "1" "1"
            "boolean?" "boolean?" ":absent" "true" ":absent" "42"
            "1" "true" "2" "true" ":absent" "1" "any?" "any?"]
           (mapv #(at r %) (range 2 25))))))

(deftest map-entry-contract-distinguishes-entries-from-pairs
  (let [r (checked "(defn k {:t/sig '[map-entry? :-> any?]} [x] (key x))
(k [:x 0])
(k (find {:x 1} :x))
(map-entry? (first {:a 1}))
(map-entry? [:a 1])
(map-entry? (find {:a 1} :a))
(map-entry? (find {:a 1} :b))
(map? (first {:x 1}))
(set? (first (seq {:x 1})))
(seq? (find (sorted-map :a 1) :a))
(map-entry? (java.util.AbstractMap$SimpleEntry. :x 1))
(map-entry? (find [:x] 0))
(map-entry? (first (sorted-map :x 1)))
(k (java.util.AbstractMap$SimpleEntry. :x 1))
(k nil)
(defn opt {:t/sig '[(s/nilable map-entry?) :-> any?]} [x] (if (map-entry? x) (key x) nil))")]
    (is (= [[3 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "false" "true" "false" "false" "false" "false" "true" "true" "true"]
           (mapv #(at r %) (range 5 15))))
    (is (map-entry? (java.util.AbstractMap$SimpleEntry. :x 1)))
    (is (not (map-entry? [:x 1])))))

(deftest map-entry-predicates-keep-custom-implementations-open
  (let [r (checked "(defn arbitrary {:t/sig '[map-entry? :-> any?]} [e] (if (map? e) (inc :bad) :ok))
(defn general {:t/sig '[(s/map-of keyword? int?) :-> any?]} [m] (if (set? (first m)) (inc :bad) nil))
(defn nullable {:t/sig '[(s/nilable map-entry?) :-> any?]} [x] (let [p map-entry?] (if (p x) (key x) nil)))
((comp not map-entry?) [:k 1])
(apply map-entry? [(first {:a 1})])
((partial map-entry? (find [:v] 0)))
(map-entry? (first (seq (sorted-map :x 1))))
(if (map-entry? [1 2]) (inc :bad) :ok)
(if (map-entry? (first {:a 2})) (inc (val (first {:a 2}))) (inc :bad))")]
    (is (= [[2 "TSP2345"] [3 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["true" "true" "true" "true" ":ok" "3"]
           (mapv #(at r %) (range 5 11))))))

(deftest editing-map-entries-produces-vectors-unless-no-item-is-added
  (let [r (checked "(defn unknown {:t/sig '[int? :-> any?]} [i] (let [e (assoc (clojure.lang.MapEntry/create :a 1) i :v)] (if (map-entry? e) 1 (inc :bad))))
(defn read-key {:t/sig '[int? :-> any?]} [i] (key (assoc (clojure.lang.MapEntry/create :a 1) i :v)))
(key (assoc (find {:a 1} :a) 1 2))
(val (vec (find {:a 1} :a)))
(key (conj (find {:a 1} :a) 2))
(val (pop (find {:a 1} :a)))
(key (into [] (find {:a 1} :a)))
(key (into (find {:a 1} :a) []))
(map-entry? (into (find {:a 1} :a) [1]))
(map-entry? (update (find {:a 1} :a) 1 inc))
(map-entry? (assoc-in (find {:a 1} :a) [1] :b))
(count (assoc (find {:a 1} :a) (rand-int 2) :b))")]
    (is (= (vec (range 2 9)) (mapv (comp :row :pos) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (every? #{"TSP2345"} (codes r)))
    (is (= [":a" "false" "false" "false" "2"]
           (mapv #(at r %) (range 9 14)))))
  (let [entry (find {:a 1} :a)]
    (is (map-entry? (into entry [])))
    (is (not-any? map-entry? [(assoc entry 1 2) (pop entry) (vec entry) (conj entry 3)]))))

(deftest vector-assoc-uses-index-ranges-and-rejects-invalid-boxes
  (let [r (checked "(assoc [1 2] (short 0) 7)
(assoc [1 2] (byte 1) 7)
(assoc {:a 1} (byte 1) 7)
(assoc [1 2] (+ 3 (rand-int 2)) 0)
(assoc [1 2] (- (rand-int 2) 3) 0)
(count (assoc [1 2 3] (rand-int 3) :x))
(nth (assoc [1 2 3] (rand-int 2) :x) 2)
(first (assoc [1 2 3] (inc (rand-int 2)) :x))
(count (assoc [1 2 3] (rand-int 4) :x))
(count (assoc [1 2] (+ 2 (rand-int 3)) :x))
(get (assoc [1 2 3] (rand-int 2) :x) 0)
(assoc [1 2] 4294967297 3)")]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [5 "TSP330-02"] [6 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["3" "3" "1" "(s/int-in 3 5)" "3" "#{1 :x}"]
           (mapv #(at r %) (range 7 13)))))
  (is (thrown? IllegalArgumentException (assoc [1 2] (short 0) 7)))
  (is (= [1 3] (assoc [1 2] 4294967297 3))))

(deftest narrow-jvm-integers-are-not-vector-keys
  (let [r (checked "(get [:x :y] (byte 1))
(get [:x :y] (short 1) :missing)
(find [:x :y] (byte 1))
(contains? [:x :y] (short 1))
(nth [:x :y] (byte 1))
([:x :y] (short 1))
(let [v [:x :y]] (v (byte 1)))
(apply [:x] [(short 0)])
(get-in {:v [:x]} [:v (byte 0)] :not-found)
(get [1] (unchecked-byte 0))
(get [1] (unchecked-short 0))
(update [1] (byte 0) identity)
(assoc-in {:v [1]} [:v (short 0)] 2)
(get \"a\" (short 0))
(get (int-array 1) (byte 0))")]
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["nil?" ":missing" "nil?" "false" ":y" "t/never" "t/never" "t/never"
            ":not-found" "nil?" "nil?" "t/never" "t/never" "java.lang.Character" "int?"]
           (mapv #(at r %) (range 2 17)))))
  (doseq [i [(byte 0) (short 0)]]
    (is (= :missing (get [:x] i :missing)))
    (is (nil? (find [:x] i)))
    (is (false? (contains? [:x] i)))
    (is (= :x (nth [:x] i)))
    (is (thrown? IllegalArgumentException ([:x] i)))))

(deftest nested-vector-writes-use-index-ranges-and-propagate-failed-writes
  (let [r (checked "(get-in {:v [1]} [:v (unchecked-short 0)] :none)
(contains? [1] (unchecked-byte 0))
(find [1] (unchecked-byte 0))
(assoc-in {:v [1]} [:v (unchecked-byte 0)] 2)
(get-in (assoc-in {:v [1 2]} [:v (rand-int 2)] :k) [:v 0])
(get-in (update-in {:v [1 2 3]} [:v (rand-int 2)] inc) [:v 2])
(get-in (assoc-in {:v [1 2]} [:v (+ 4 (rand-int 2))] :bad) [:v 0])
(get-in (assoc-in {:v [1 2]} [:v (int 1)] 7) [:v 1])
(get-in (update-in {:v [1 2 3]} [:v (rand-int 2)] inc) [:v 0])")]
    (is (= [[5 "TSP2345"] [8 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":none" "false" "nil?" "t/never" "#{1 :k}" "3" "t/never" "7" "(t/or 1 (s/int-in 2 4))"]
           (mapv #(at r %) (range 2 11))))))

(deftest equal-integer-keys-keep-their-vector-lookup-behavior
  (let [r (checked "(let [i (if (pos? (rand)) (unchecked-byte 0) 0)] (if (contains? [:ok] i) 1 (inc :bad)))
(let [i (if (pos? (rand)) (unchecked-byte 0) (unchecked-short 0))] (get [:ok] i :missing))
(let [i (if (pos? (rand)) (int 0) (byte 0))] (get [:ok] i :missing))
(let [i (if (pos? (rand)) 0N 0)] (get [:ok] i :missing))
(let [i (if (pos? (rand)) (unchecked-short 0) 0)] (get-in {:v [1]} [:v i]))
(let [i (if (pos? (rand)) (short 0) (int 0))] (some? (find [1] i)))
(let [i (if (pos? (rand)) 0 (unchecked-short 0))] (get-in {:v [1]} [:v i]))")]
    (is (= [[2 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":missing" "#{:ok :missing}" ":ok" "(s/nilable 1)" "boolean?" "(s/nilable 1)"]
           (mapv #(at r %) (range 3 9))))))

(deftest vector-invocation-accepts-big-integers-and-checks-cast-index-ranges
  (let [r (checked "(bigint 5/2)
(biginteger \"23\")
(bigint \"x\")
(bigint ##NaN)
(biginteger ##Inf)
([:a] (bigint 0))
([:a] (int 3))
([:a] (rand-int 2))
([:a] (biginteger 0))
(let [f bigint] (f -2.3M))
((comp int? bigint) 1)
((partial bigint \"0007\"))
(apply biginteger [2.5])
(inc (bigint 2))
(biginteger 1e5000M)")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"] [8 "TSP330-02"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["2N" "java.math.BigInteger" "t/never" "t/never" "t/never" ":a" "t/never" ":a" ":a"
            "-2N" "false" "7N" "java.math.BigInteger" "3N" "java.math.BigInteger"]
           (mapv #(at r %) (range 2 17))))))

(deftest checked-casts-distinguish-inlined-and-function-calls
  (let [r (checked "(int 2147483648)
(apply int [2147483648])
(let [n byte] (n 128))
(byte 128)
(apply short [32768])
(apply long [9223372036854775808N])
(apply float [##Inf])
(apply float [1E100])
(apply int [##NaN])
(int \\a)
(int 1.2)
(int 4/3)
(long 9223372036854775808N)
(short 1.5)
(byte 9223372036854775808N)
((partial short 32768))
((comp byte identity) 128)")]
    (is (= [3 4 6 7 8 9 14 17 18] (mapv (comp :row :pos) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (every? #{"TSP2345"} (codes r)))
    (is (= ["(s/int-in -2147483648 2147483648)" "(s/int-in -128 128)"
            "(s/int-in 0 1)" "(s/int-in 97 98)" "(s/int-in 1 2)" "(s/int-in 1 2)" "t/never"]
           (mapv #(at r %) [2 5 10 11 12 13 14]))))
  (is (thrown? IllegalArgumentException (long 9223372036854775808N)))
  (is (thrown? IllegalArgumentException (apply byte [128]))))

(deftest private-sequence-guards-use-only-proven-collected-inputs
  (let [result (checked "(s/fdef save :args (s/cat :rows (s/coll-of any? :min-count 1)))
(defn- batch [ids] (when (seq ids) (save (vec ids))))
(defn write [rows] (let [done (batch (into #{} (map :id) rows))] done))
(defn- consume [xs] (when-not (empty? xs) (save (vec xs))))
(defn run [rows] (consume (into [] rows)))
(defn- mixed [ids] (when (seq ids) (save (vec ids))))
(defn mixed-use [xs] (mixed (into #{} xs)) (mixed xs))
(defn- hidden [ids] (when (seq ids) (save (vec ids))))
(defn shadow [xs] (let [into (fn [_ v] v) value (hidden (into [] xs))] value))
(defn- unguarded [ids] (save (vec ids)))
(defn unsafe [xs] (unguarded (into #{} xs)))")
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [[7 "TSP330-01"] [9 "TSP330-01"] [11 "TSP330-01"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str (:diagnostics result)))))

(deftest nonempty-diagnostics-distinguish-possible-and-known-empty-inputs
  (let [result (checked "(s/fdef save :args (s/cat :rows (s/coll-of any? :min-count 1)))
(defn write [xs] (save (mapv :id xs)))
(save [])")]
    (is (= ["(mapv :id xs) may be empty, expected at least one element"
            "expected collection length at least 1, got 0"]
           (mapv :message (filter #(= "TSP330-01" (:code %)) (:diagnostics result)))))))

(deftest private-map-dispatch-requires-complete-key-evidence
  (let [r (checked "(defn- step [x op] (let [f ({:+ inc :- dec} op)] (f x)))
(defn change [x b] (cond b (step x :+) :else (step x :-)))
(defn- bad [x op] (let [f ({:+ inc :- dec} op)] (f x)))
(defn typo [x b] (if b (bad x :+) (bad x :typo)))
(defn- escaped [op] (let [f ({:+ inc} op)] (f 1)))
(defn run [] (escaped :+))
(def indirect escaped)
(defn- mixed [op] (let [f ({:+ inc} op)] (f 1)))
(defn use-both [op] (mixed :+) (mixed op))")
        errors (filter #(= :error (:severity %)) (:diagnostics r))]
    (is (= [[4 "TSP2531"] [6 "TSP2531"] [9 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str (:diagnostics r)))))

(deftest chained-count-equality-refines-each-measured-collection
  (let [r (checked "(s/def ::xs (s/nilable (s/coll-of string? :kind vector?)))
(s/fdef pair :args (s/cat :a ::xs :b ::xs))
(defn pair [a b] (when (= 1 (count a) (count b)) (str (subs (first a) 0) (subs (first b) 0))))
(s/fdef reverse-test :args (s/cat :a ::xs :b ::xs))
(defn reverse-test [a b] (if (not= (count a) 1 (count b)) :no (subs (first b) 0)))
(s/fdef mismatch :args (s/cat :a ::xs :b ::xs))
(defn mismatch [a b] (if (= (count a) (count b) 1) :yes (subs (first a) 0)))
(s/fdef zero-size :args (s/cat :a ::xs :b ::xs))
(defn zero-size [a b] (when (= 0 (count a) (count b)) (subs (first b) 0)))
(s/fdef shadowed :args (s/cat :a ::xs :b ::xs))
(defn shadowed [a b] (let [= (constantly true)] (when (= 1 (count a) (count b)) (subs (first a) 0))))")]
    (is (= [8 10 12] (mapv (comp :row :pos) (filter #(= :error (:severity %)) (:diagnostics r))))
        (pr-str (:diagnostics r)))))

(deftest nonempty-derived-collections-require-their-source
  (let [file (parse/parse-string "derived.clj" "(ns derived (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(s/def ::xs (s/nilable (s/coll-of string? :kind vector?)))
(s/fdef need :args (s/cat :v vector?) :ret any?)
(defn need [v] v)
(s/fdef rename-tags :args (s/cat :xs ::xs :ys ::xs))
(defn rename-tags [xs ys]
  (let [left (not-empty (into #{} (map identity) xs))
        right (not-empty (into #{} (map identity) ys))
        removed (set/difference left right)]
    (when (= 1 (count removed))
      (need xs)
      (subs (first xs) 0)
      (need ys))
    (when (seq removed) (need xs))
    (when (empty? removed) (need xs))
    (when (pos? (count removed)) (let [xs ys] (need xs)))
    (when (> (count removed) 0) (need xs))))
(s/fdef seeded :args (s/cat :xs ::xs))
(defn seeded [xs] (let [out (into #{:seed} (map identity) xs)] (when (seq out) (need xs))))
(s/fdef custom :args (s/cat :xs ::xs :xf any?))
(defn custom [xs xf] (let [out (into [] xf xs)] (when (seq out) (need xs))))
(s/fdef shadow :args (s/cat :xs ::xs))
(defn shadow [xs] (let [into (fn [_ _ _] [1]) out (into [] (map identity) xs)] (when (seq out) (need xs))))")
        errors (filter #(= :error (:severity %)) (:diagnostics (check/check-files [file] {:strict-nil true})))]
    (is (= [13 15 16 19 21 23] (mapv (comp :row :pos) errors)) (pr-str errors))))

(deftest nonempty-input-follows-checked-wrappers-only
  (let [files [(parse/parse-string "helpers.clj" "(ns helpers)
(defn present [xs] (when (seq xs) xs))
(defn padded [xs] (or (not-empty xs) [:fallback]))")
               (parse/parse-string "caller.clj" "(ns caller (:require [clojure.spec.alpha :as s] [helpers :as h]))
(s/fdef use-items :args (s/cat :xs (s/nilable (s/coll-of string? :kind vector?))))
(defn use-items [xs]
  (let [a (h/present (into #{} (map identity) xs))
        b (h/padded (into #{} (map identity) xs))]
    (when (seq a) (subs (first xs) 0))
    (when (seq b) (subs (first xs) 0))))")]
        ds (:diagnostics (check/check-files files {:strict-nil true}))]
    (is (= [7] (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds))) (pr-str ds))))

(deftest class-guards-track-the-original-binding-in-both-branches
  (let [r (checked "(defn direct [x] (when (class x) (.getName (class x))))
(defn present [x] (when (some? (class x)) (.getName (class x))))
(defn absent [x] (if (nil? (class x)) nil (.getName (class x))))
(defn predicate [x] (when (class? (class x)) (.getName (class x))))
(defn saved [x] (let [k (clojure.core/class x)] (when k (.getName (class x)))))
(defn missing [x] (if (class x) nil (.getName (class x))))
(defn rebound [x] (let [k (class x) x nil] (when k (.getName (class x)))))
(defn shadow [x class] (when (class x) (.getName (clojure.core/class x))))
(defn bool [flag] (let [x (when flag false)] (when (class x) (inc x))))")
        errors (filter #(= :error (:severity %)) (:diagnostics r))]
    (is (= [[7 "TSP2531"] [8 "TSP2531"] [9 "TSP2531"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) errors)) (pr-str errors))
    (is (= "(class x) is nil" (:message (first errors))))
    (is (= Boolean (class false)))
    (is (nil? (class nil)))))

(deftest nonempty-vectors-across-mapv-and-filtering-transducers
  (let [source "(ns siblings (:require [clojure.spec.alpha :as s]))
(s/def ::xs (s/coll-of string? :kind vector?))
(s/fdef need :args (s/cat :v (s/coll-of string? :kind vector? :min-count 1)) :ret any?)
(defn need [v] v)
(s/fdef check-xs :args (s/cat :xs ::xs))
(defn check-xs [xs]
  (let [ids (mapv identity xs)
        names (into [] (comp (mapcat vector) (map identity) (distinct)) xs)
        subset (filterv empty? xs)]
    (when (seq names) (need xs) (need ids))
    (when (seq ids) (need xs))
    (when (seq xs) (need ids))
    (when (seq subset) (need ids))
    (when (seq xs) (need subset))))
(s/fdef other :args (s/cat :xs ::xs :ys ::xs :xf any?))
(defn other [xs ys xf]
  (let [ids (mapv identity xs)
        pair (mapv str xs ys)
        out (into [] xf xs)
        seeded (into [1] (map identity) xs)]
    (when (seq out) (need ids))
    (when (seq seeded) (need ids))
    (when (seq xs) (need pair))
    (when (seq ys) (need ids))
    (let [ids ys] (when (seq xs) (need ids)))
    (let [xs ys] (when (seq xs) (need ids)))))
(s/fdef shadow :args (s/cat :xs ::xs))
(defn shadow [xs]
  (let [mapv (fn [_ _] []) ids (mapv identity xs)]
    (when (seq xs) (need ids))))"
        result (check/check-files [(parse/parse-string "siblings.clj" source)] {})
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [14 21 22 23 24 25 26 30] (mapv (comp :row :pos) errors)) (pr-str errors))
    (is (every? #(= "TSP330-01" (:code %)) errors) (pr-str errors))))

(deftest applied-predicates-distinguish-singletons-from-longer-vectors
  (let [r (checked "(s/def ::words (s/coll-of string? :kind vector?))
(s/fdef unique :args (s/cat :words ::words))
(defn unique [words]
  (if (apply distinct? words) (subs (first words) 0) (subs (second words) 0)))
(s/fdef different :args (s/cat :words ::words))
(defn different [words]
  (let [diff? (apply clojure.core/not= words)]
    (if diff? (subs (second words) 0) (subs (first words) 0))))
(s/fdef singleton :args (s/cat :words ::words))
(defn singleton [words]
  (when (apply distinct? words) (subs (second words) 0))
  (when-not (apply not= words) (subs (second words) 0))
  (when (apply distinct? :prefix words) (subs (first words) 0))
  (let [distinct? (constantly true)]
    (when (apply distinct? words) (subs (first words) 0))))")
        issues (filter #(= :error (:severity %)) (:diagnostics r))]
    (is (= [12 13 14 16] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= "TSP2531" (:code %)) issues))
    (is (thrown? clojure.lang.ArityException (apply distinct? [])))
    (is (thrown? clojure.lang.ArityException (apply not= [])))
    (is (true? (apply distinct? [false])))
    (is (false? (apply not= [false])))))

(deftest unary-map-local-shares-nonempty-vector-evidence
  (let [source "(s/def ::xs (s/coll-of string? :kind vector?))
(s/fdef check-xs :args (s/cat :xs ::xs :ys ::xs))
(defn check-xs [xs ys]
  (let [names (map identity xs)
        other (map identity ys)
        pair (map str xs ys)]
    (when (seq names) (subs (first xs) 0))
    (when (< 1 (count xs)) (subs (first names) 0))
    (when (seq xs) (subs (first other) 0))
    (when (seq xs) (subs (first pair) 0))
    (let [xs [1]] (when (seq xs) (subs (first names) 0)))
    (let [names (map identity ys)] (when (seq xs) (subs (first names) 0)))))
(s/fdef shadow :args (s/cat :xs ::xs))
(defn shadow [xs]
  (let [map (fn [_ _] [1]) names (map identity xs)]
    (when (seq names) (subs (first xs) 0))))"
        ds (:diagnostics (checked source))
        issues (filter #(= "TSP2531" (:code %)) ds)]
    (is (= [10 11 12 13 17] (mapv (comp :row :pos) issues)) (pr-str ds))))

(deftest nullable-unary-operations-explain-receiver-and-argument-failures
  (let [r (checked "(defn class-name [x] (.getName (class x)))
(defn saved [x] (let [k (clojure.core/class x)] (.getName k)))
(defn message [^Throwable t] (subs (ex-message t) 0))
(defn key-name [x] (name (keyword x)))
(defn other [x] (let [class (fn [_] (when x String))] (.getName (class x))))")
        ds (filter #(= "TSP2531" (:code %)) (:diagnostics r))
        messages (mapv :message ds)]
    (is (= [2 3 4 5 6] (mapv (comp :row :pos) ds)) (pr-str (:diagnostics r)))
    (is (= [true true false false false] (mapv #(.contains ^String % "class returns nil") messages)))
    (is (some #(.contains ^String % "exceptions without a message") messages))
    (is (some #(.contains ^String % "string, symbol or keyword") messages)))
  (is (nil? (class nil)))
  (is (= Boolean (class false)))
  (is (nil? (ex-message (Exception.))))
  (is (nil? (keyword 42))))

(deftest partition-all-positive-width-guarantees-nonempty-emitted-groups
  (let [r (checked "(s/def ::xs (s/coll-of string? :kind vector? :min-count 1))
(defn store {:t/sig '[::xs :-> int?]} [xs] (count xs))
(defn batches {:t/sig '[::xs pos-int? int? :-> any?]} [xs width stride]
  (store (vec (first (partition-all width xs))))
  (transduce (map #(store (vec %))) + 0 (partition-all width xs))
  (transduce (map store) + 0 (partitionv-all width xs))
  (transduce (map store) + 0 (partitionv-all width stride xs)))
(defn unknown {:t/sig '[::xs int? :-> any?]} [xs width]
  (transduce (map store) + 0 (partitionv-all width xs)))
(defn empty-input {:t/sig '[pos-int? :-> any?]} [width]
  (store (vec (first (partition-all width [])))))")]
    (is (= [[10 "TSP2345"] [12 "TSP330-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r))))
  (is (= [[1 2] [3]] (mapv vec (partition-all 2 [1 2 3]))))
  (is (empty? (first (partitionv-all 0 [1])))))

(deftest seqable-guards-protect-open-numeric-types-only-in-the-proven-branch
  (let [r (checked "(s/def ::value (s/or :n number? :s string? :xs (s/coll-of int?)))
(s/fdef lookup :args (s/cat :value ::value))
(defn lookup [value]
  (if (and (not (string? value)) (seqable? value)) (not-empty value) value)
  (when (clojure.core/seqable? value) (first value) (rest value))
  (when (seqable? value) (let [value 42] (not-empty value)))
  (when-not (seqable? value) (not-empty value))
  (let [seqable? (constantly true)] (when (seqable? value) (not-empty value)))
  (not-empty value))
(s/fdef via-for :args (s/cat :entries (s/map-of keyword? ::value)))
(defn via-for [entries]
  (for [[k value] entries
        :let [v (if (and (not (string? value)) (seqable? value)) (not-empty value) value)]]
    [k v]))")
        errors (filter #(= :error (:severity %)) (:diagnostics r))]
    (is (= [7 8 9 10] (mapv (comp :row :pos) errors)) (pr-str errors))
    (is (every? #(= "TSP2345" (:code %)) errors))))

(deftest seqable-evidence-does-not-escape-a-join
  (let [r (checked "(defn foo {:t/sig '[number? number? :-> any?]} [x y]
  (when (seqable? x) (inc x) (rest x))
  (rest (if (seqable? x) x y))
  (rest (if (seqable? x) y x)))")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r))))
  (let [n (proxy [Number clojure.lang.Seqable] [] (seq [] (seq [1 2])))]
    (is (and (number? n) (seqable? n)))
    (is (= [2] (rest n)))))

(deftest reduce-zero-arity-explains-which-input-can-be-empty
  (let [ds (:diagnostics (checked "(defn pair [x y] x)
(s/fdef combine :args (s/cat :items (s/coll-of int?)))
(defn combine [items] (reduce pair items))
(reduce pair [])
(reduce pair 0 [])
(reduce pair [1 2])
(reduce (fn [x] x) [1 2])"))]
    (is (= [[4 "TSP2554"] [5 "TSP2554"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))
    (is (= [[4 36] [5 14]]
           (mapv #(let [pos (get-in % [:related 0 :pos])] [(:row pos) (:col pos)]) (take 2 ds))))
    (is (re-find #"if the input is empty" (:message (first ds))))
    (is (re-find #"because the input is empty" (:message (second ds))))
    (is (nil? (:related (last ds))))))

(deftest class-nil-risk-distinguishes-untyped-external-results
  (let [source (parse/parse-string "client.clj" "(ns client (:require [external.temporal :as tm]))
(defn via-local [x]
  (let [converted (tm/convert x)]
    (.getName (class converted))))
(defn direct [x] (.getName (class (tm/convert x))))
(defn explicit [x] (.getName (class (when x :ok))))
(defn safe [x] (when-some [v (tm/convert x)] (.getName (class v))))
(defn either [x] (if-some [v (tm/convert x)] (.getName (class v)) nil))
(defn false-is-present [] (when-some [v false] (inc \"bad\")))")
        issues (:diagnostics (check/check-files [source] {}))
        ds (filterv #(= "TSP2531" (:code %)) issues)
        sites (fn [d] (filter #(.contains ^String (:message %) "external.temporal/convert") (:related d)))]
    (is (= [4 5 6] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (some #(and (= "TSP2345" (:code %)) (= 9 (get-in % [:pos :row]))) issues) (pr-str issues))
    (is (= [[3] [5] []] (mapv #(mapv (comp :row :pos) (sites %)) ds)) (pr-str ds))))

(deftest reducers-can-grow-a-seen-set-alongside-an-output-vector
  (let [source (parse/parse-string "dedup.clj" "(ns dedup (:require [clojure.spec.alpha :as s]))
(defn unique-values {:t/sig '[(s/coll-of string? :kind vector?) :-> (s/coll-of string? :kind vector?)]} [xs]
  (:out (reduce (fn [{:keys [seen out]} x]
                  (if (contains? seen x)
                    {:seen seen :out out}
                    {:seen (conj seen x) :out (conj out x)}))
                {:seen #{} :out []} xs)))
(defn wrong {:t/sig '[(s/coll-of string? :kind vector?) :-> (s/coll-of int? :kind set?)]} [xs]
  (:seen (reduce (fn [state x] (update state :seen conj x)) {:seen #{}} xs)))
(defn wrong-out {:t/sig '[(s/coll-of string? :kind vector?) :-> (s/coll-of int? :kind vector?)]} [xs]
  (:out (reduce (fn [{:keys [seen out] :as state} x]
                  (if (contains? seen x) state {:seen (conj seen x) :out (conj out x)}))
                {:seen #{} :out []} xs)))")
        ds (:diagnostics (check/check-files [source] {}))]
    (is (= [[9 "TSP2322"] [11 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))

(deftest grouping-into-vectors-of-vectors-preserves-the-input-element
  (let [source (parse/parse-string "groups.clj" "(ns groups (:require [clojure.spec.alpha :as s]))
(defn groups {:t/sig '[(s/coll-of string? :kind vector?) :-> (s/coll-of (s/coll-of string? :kind vector?) :kind vector?)]} [xs]
  (reduce (fn [out x]
            (if (empty? x)
              (conj out [])
              (update out (dec (count out)) conj x)))
          [[]] xs))")
        ds (:diagnostics (check/check-files [source] {}))]
    (is (empty? ds) (pr-str ds))))

(deftest last-vector-update-needs-evidence-of-the-same-nonempty-vector
  (let [source (parse/parse-string "last.clj" "(ns last-test (:require [clojure.spec.alpha :as s]))
(defn ok {:t/sig '[(s/coll-of int? :kind vector? :min-count 1) :-> any?]} [xs]
  (update xs (dec (count xs)) inc))
(defn other {:t/sig '[(s/coll-of int? :kind vector? :min-count 1) (s/coll-of int? :kind vector? :min-count 1) :-> any?]} [xs ys]
  (update xs (dec (count ys)) inc))
(defn nullable {:t/sig '[(s/coll-of (s/nilable int?) :kind vector? :min-count 1) :-> any?]} [xs]
  (update xs (dec (count xs)) inc))
(defn empty-vector [] (let [xs []] (update xs (dec (count xs)) identity)))")
        ds (:diagnostics (check/check-files [source] {}))]
    (is (= [[5 "TSP2531"] [7 "TSP2531"] [8 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))

(deftest empty-reduction-conditions-are-filterable
  (let [result (checked "(defn pair [a b] a)
(reduce pair [])
(reductions pair [])
(defn fold [xs] (reduce pair xs))
(defn scan [xs] (reductions pair xs))
(reductions (fn [x y] x) 0 [])
(reductions pair [1 2])
(reductions pair 0 [1])
(reduce (fn [one] one) [1 2])")
        ds (filterv #(= "TSP2554" (:code %)) (:diagnostics result))]
    (is (= [3 4 5 6 10] (mapv #(get-in % [:pos :row]) ds)) (pr-str ds))
    (is (= [#{:empty-input} #{:empty-input} #{:possibly-empty-input} #{:possibly-empty-input} nil]
           (mapv :reasons ds)))
    (is (= [4 18] ((juxt :row :col) (get-in ds [1 :related 0 :pos]))))
    (is (re-find #"realized" (or (get-in ds [3 :related 0 :message]) ""))))
  (is (thrown? clojure.lang.ArityException (first (reductions (fn [x y] x) []))))
  (is (= [0] (vec (reductions (fn [x y] x) 0 [])))))

(deftest platform-access-does-not-prove-branch-reachability
  (let [file (parse/parse-string "reads.clj" "(ns reads (:require [clojure.spec.alpha :as s]))
(defn pair [a b] a)
(s/fdef check-first :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn check-first [xs]
  (when (first xs) (reduce pair xs))
  (reduce pair xs))
(s/fdef check-some :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn check-some [xs]
  (when (some? (first xs)) (reduce pair xs))
  (reduce pair xs))
(s/fdef check-else :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn check-else [xs]
  (if (first xs) :ok (inc :bad))
  (when (nil? (first xs)) (inc :bad))
  (when-not (some? (first xs)) (inc :bad))
  (when (nil? (first [1])) (inc :bad)))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [[6 "TSP2554"] [10 "TSP2554"] [13 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))))

(deftest sequence-tests-on-rest-refine-the-input-length
  (let [result (checked "(defn pair [a b] a)
(s/fdef scan :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn scan [xs]
  (when (seq (rest xs)) (reduce pair (rest xs)))
  (when (not-empty (rest xs)) (reduce pair (rest xs)))
  (when-not (empty? (rest xs)) (reduce pair (rest xs)))
  (when (some? (seq (rest xs))) (reduce pair (rest xs)))
  (when (seq (next xs)) (reduce pair (rest xs)))
  (when (seq (nnext xs)) (reduce pair (rest (rest xs))))
  (when (seq xs) (reduce pair (rest xs)))
  (when (rest xs) (reduce pair (rest xs)))
  (when (empty? (rest xs)) (reduce pair (rest xs)))
  (let [rest identity] (when (seq (rest xs)) (reduce pair (clojure.core/rest xs))))
  (reduce pair xs))")
        issues (filterv #(= "TSP2554" (:code %)) (:diagnostics result))]
    (is (= [11 12 13 14 15] (mapv #(get-in % [:pos :row]) issues)) (pr-str (:diagnostics result)))
    (is (= #{:empty-input} (:reasons (nth issues 2 nil))))))

(deftest platform-reads-in-binding-tests
  (let [file (parse/parse-string "reads.clj" "(ns reads (:require [clojure.spec.alpha :as s]))
(defn pair [a b] a)
(s/fdef via-let :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn via-let [xs]
  (if-let [n (first xs)] (inc n) (inc :bad))
  (if-some [n (first xs)] (inc n) (inc :bad))
  (when-let [n (first xs)] (reduce pair xs))
  (when-some [n (first xs)] (reduce pair xs))
  (if-let [n (first [1])] (inc n) (inc :bad))
  (if-some [v false] v (inc :bad))
  (reduce pair xs))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [[5 "TSP2345"] [6 "TSP2345"] [11 "TSP2554"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))))

(deftest platform-reads-in-short-circuit-forms
  (let [file (parse/parse-string "reads.clj" "(ns reads (:require [clojure.spec.alpha :as s]))
(s/fdef via-or :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn via-or [xs]
  (or (first xs) (inc :bad))
  (if (and (first xs) true) :ok (inc :bad))
  (inc (or (first xs) 0))
  (or (first [1]) (inc :bad))
  (and (first []) (inc :bad)))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [[4 "TSP2345"] [5 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))))

(deftest nullable-results-in-collection-predicates
  (let [file (parse/parse-string "reads.clj" "(ns reads (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(defn pair [a b] a)
(s/fdef via-pred :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn via-pred [xs]
  (if (every? first [xs]) :ok (inc :bad))
  (or (some first [xs]) (inc :bad))
  (reduce pair (take-while first [xs]))
  (reduce pair (filter first [xs]))
  (reduce pair (set/select first #{xs}))
  (reduce pair (into [] (take-while first) [xs]))
  (reduce pair (into [] (filter first) [xs])))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"] [8 "TSP2554"] [9 "TSP2554"] [10 "TSP2554"] [11 "TSP2554"]]
               (mapv (juxt (comp :row :pos) :code) issues)))))))

(deftest nullable-reads-in-some-threading
  (let [file (parse/parse-string "reads.clj" "(ns reads (:require [clojure.spec.alpha :as s]))
(s/fdef via-thread :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn via-thread [xs]
  (or (some-> (first xs) inc) (inc :bad))
  (or (some->> xs first inc) (inc :bad))
  (inc (some-> xs first inc))
  (inc (some-> [1] first inc))
  (when (seq xs) (inc (some-> xs first inc)))
  (inc (or (some-> xs first inc) 0))
  (inc (some-> (when (seq xs) 1) inc)))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= (cond-> [[4 "TSP2345"] [5 "TSP2345"]]
                 strict? (conj [6 "TSP2531"])
                 true (conj [10 "TSP2531"]))
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))))

(deftest zipmap-range-covers-comprehension-keys
  (let [file (parse/parse-string "positions.clj"
               "(ns positions (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(s/def ::ids (s/coll-of pos-int? :kind vector?))
(s/fdef position :args (s/cat :n nat-int?))
(defn position [n] n)
(s/fdef process :args (s/cat :ids ::ids :other ::ids))
(defn process [ids other]
  (let [keys (set ids)
        additions (set/difference keys (set other))
        indexes (zipmap ids (range))
        partial-index (zipmap ids (range 1))]
    (doseq [id ids] (position (get indexes id)))
    (for [id additions] (position (get indexes id)))
    (doseq [id other] (position (get indexes id)))
    (doseq [id additions] (position (get partial-index id)))
    (doseq [id ids :let [id (first other)]] (position (get indexes id)))
    (let [ids other] (doseq [id ids] (position (get indexes id))))
    (let [indexes (zipmap other (range))] (doseq [id additions] (position (get indexes id))))
    (doseq [id (set/difference (set other) keys)] (position (get indexes id)))))")
        ds (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= (mapv #(vector % "TSP2531") (range 13 19)) (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str (mapv (juxt (comp :row :pos) :code :message) ds)))))

(deftest zipmap-range-follows-conditional-vector-through-set-difference
  (let [file (parse/parse-string "updates.clj"
               "(ns updates (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(s/def ::ids (s/coll-of pos-int? :kind vector?))
(s/def ::position nat-int?)
(s/fdef save :args (s/cat :rows (s/coll-of (s/keys :req-un [::position]) :kind sequential?)))
(defn save [rows] rows)
(s/fdef update-rows :args (s/cat :ids ::ids :other ::ids))
(defn update-rows [ids other]
  (let [eligible (when (seq ids) (set ids))
        selected (if eligible (filterv eligible ids) [])
        chosen (set selected)
        additions (set/difference chosen (set other))
        indexes (zipmap selected (range))]
    (when (seq additions)
      (save (for [id additions] {:position (get indexes id)})))
    (save (for [id (set/difference (set other) chosen)] {:position (get indexes id)}))))")
        ds (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[15 "TSP2345" #{:collection-element}]]
           (mapv (juxt (comp :row :pos) :code :reasons) ds)) (pr-str ds))))

(deftest zipmap-range-requires-the-original-keys-and-counter
  (let [source "(ns example (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(s/fdef position :args (s/cat :n nat-int?))
(defn position [n] n)
(s/fdef process :args (s/cat :ids (s/coll-of string? :kind vector?) :k string?))
(defn process [ids k]
  (let [indexes (zipmap ids (range))]
    (doseq [id (set ids)] (position (get indexes id)))
    (doseq [id (conj (set ids) k)] (position (get indexes id)))
    (doseq [id (set/union (set ids) #{k})] (position (get indexes id)))
    (doseq [id (set/difference (set ids) #{k})] (position (get indexes id)))
    (let [range (fn [] [0]) short (zipmap ids (range))]
      (doseq [id ids] (position (get short id))))))"
        analyze (fn [text] (check/check-files [(parse/parse-string "positions.clj" text)] {:strict-nil true}))
        original (analyze source)
        rebound (analyze (str source "\n(with-redefs [clojure.core/range (fn [] [0])] (process [\"a\" \"b\"] \"b\"))"))
        lookup #(main/type-at % "positions.clj" 7 37)]
    (is (= [8 9 12] (->> (:diagnostics original) (filter #(= :error (:severity %))) (mapv (comp :row :pos)))))
    (is (= "(s/int-in 0 2147483647)" (lookup original)))
    (is (= "t/unknown" (lookup rebound)))))
