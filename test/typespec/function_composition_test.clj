(ns typespec.function-composition-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]))

(defn- checked [source]
  (check/check-files [(parse/parse-string "composition.clj"
                                         (str "(ns sample (:require [clojure.string :as str] [clojure.spec.alpha :as s]))\n" source))]
                     {:strict-nil true}))

(defn- codes [result] (mapv :code (:diagnostics result)))

(deftest transducer-values-expect-one-reducer
  (let [r (checked "(map inc)
(filter pos?)
(take 1)
(partition-all 3)
(comp (map inc) (filter pos?))
((map inc))
((map inc) +)
((filter int?) + +)
(let [xf (map inc)] (xf))
(let [xf (map inc)] (xf +))
(fn? (map inc))
(fn? (let [xf (map inc)] xf))
(fn? (apply map [inc]))
(fn? ((partial map inc)))
(fn? (completing +))
(fn? (bound-fn* :a))
(ifn? (bound-fn* :a))
(fn? (map inc (throw (Exception.))))")]
    (is (= [[7 "TSP2554"] [9 "TSP2554"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= (concat (repeat 5 "[any? :-> fn?]") (repeat 5 "fn?") (repeat 7 "true") ["t/never"])
           (mapv #(main/type-at r "composition.clj" % 1) (range 2 20))))))

(deftest fn-marker-is-independent-of-ifn
  (let [r (checked "(fn? :x)
(fn? 'x)
(fn? {})
(fn? [])
(fn? #{})
(fn? inc)
(fn? (fn [x] x))
(fn? (partial inc 2))
(fn? (partial :a))
(fn? (comp :a))
(fn? (comp inc dec))
(fn? #'inc)
(fn? (promise))
(fn? print-method)
(fn? (reify clojure.lang.IFn (invoke [_ x] x)))
(fn? (reify clojure.lang.Fn))
(ifn? (reify clojure.lang.Fn))
(fn? (reify clojure.lang.IFn (invoke [_ x] x) clojure.lang.Fn))
(let [f (if (pos? (rand)) inc :x)] (when (fn? f) (f 1)))
(let [f (if (pos? (rand)) inc :x)] (when-not (fn? f) (f {:x 3})))
((comp not fn?) [])
(let [p fn?] (p inc))
(apply fn? [inc])
((partial fn? inc))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["false" "false" "false" "false" "false" "true" "true" "true"
            "false" "false" "true" "false" "false" "false" "false" "true" "false" "true"
            "(s/nilable 2)" "(s/nilable 3)" "true" "true" "true" "true"]
           (mapv #(main/type-at r "composition.clj" % 1) (range 2 26))))))

(deftest fn-contract-requires-the-marker
  (let [r (checked "(s/fdef consume :args (s/cat :f fn?) :ret any?)
(defn consume [f] f)
(consume :x)
(consume (promise))
(consume (reify clojure.lang.IFn (invoke [_ x] x)))
(consume (reify clojure.lang.Fn))
(consume inc)
(consume (fn [x] x))
(consume (comp))
(consume (comp :x))
(consume (partial :x {}))")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest indirect-constructors-preserve-function-identity-and-captures
  (let [r (checked "(fn? (comp))
(ifn? (comp))
(fn? (apply comp [inc dec]))
(fn? (apply partial [inc 1]))
(fn? (apply juxt [inc dec]))
(fn? (apply constantly [1]))
((apply constantly [42]) 1)
((let [k constantly] (k :a)) 1)
((partial constantly 42))
((constantly nil))
(constantly)
(constantly 1 2)")]
    (is (= [[12 "TSP2554"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= ["true" "true" "true" "true" "true" "true" "42" ":a" "[& any? :-> 42]" "nil?"]
           (mapv #(main/type-at r "composition.clj" % 1) (range 2 12))))))

(deftest ifn-contract-accepts-callable-data-and-user-implementations
  (let [r (checked "(s/fdef take-f :args (s/cat :f ifn?) :ret any?)
(defn take-f [f] f)
(take-f :x)
(take-f 'a)
(take-f {})
(take-f [])
(take-f #{})
(take-f (list 1 2))
(take-f inc)
(take-f (reify clojure.lang.IFn (invoke [_ x] x)))
(take-f 1)
(take-f nil)
(take-f (java.util.HashMap.))
(take-f (atom 1))
(take-f (first {:x 1}))
(take-f (promise))")]
    (is (= [9 12 13 14 15] (mapv (comp :row :pos) (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= (repeat 5 "TSP2345") (codes r)))))

(deftest ifn-predicate-distinguishes-functions-data-and-jvm-values
  (let [r (checked "(ifn? (list 1 2))
(ifn? (range 3))
(ifn? (Object.))
(ifn? (int-array 1))
(ifn? (java.util.HashMap.))
(ifn? (java.util.Map/of :x 1))
(ifn? (atom 1))
(ifn? (delay 1))
(ifn? (promise))
(ifn? (future 1))
(ifn? (lazy-seq [1]))
(ifn? (first \"a\"))
(ifn? (rand-int 42))
(ifn? (inc 4))
(ifn? (reify clojure.lang.IFn (invoke [_ x] x)))
(ifn? :x)
(ifn? 'a)
(ifn? {})
(ifn? [])
(ifn? #{})
(ifn? inc)
(ifn? identity)
(ifn? (fn [x] x))
(ifn? (if (pos? (rand)) inc nil))
(let [f ifn?] (f []))
(apply ifn? [{}])
((partial ifn? 1))
((comp not ifn?) #{})
(let [f (if (pos? (rand)) inc 1)] (when (ifn? f) (f 2)))
(ifn? (java.util.Map/entry :a 2))
(ifn? (seq \"a\"))
(ifn? (seq {:x 1}))
(ifn? (vec \"x\"))
(ifn? (set [1 2]))
(ifn? (assoc {} :k 1))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= (concat (repeat 8 "false") ["true"] (repeat 5 "false") (repeat 9 "true")
                   ["boolean?" "true" "true" "false" "false" "(s/nilable 3)"]
                   (repeat 3 "false") (repeat 3 "true"))
           (mapv #(main/type-at r "composition.clj" % 1) (range 2 37))))))

(deftest invocation-rejects-known-noncallable-values
  (let [r (checked "(1 2)
(nil 1)
(\"bad\" 1)
(\\a 0)
(let [x 3] (x 1))
(let [x true] (x 1))
(let [x nil] (x 1))
((if (pos? (rand)) 1 2) 1)
((if (pos? (rand)) nil 2) 1)
(let [x (list 1 2)] (x 0))
(let [x (range 3)] (x 0))
((Object.) 1)
((int-array 1) 1)
((java.util.HashMap.) :x)
((java.util.ArrayList.) 1)
((atom 1) :k)
((delay 1) 1)
((java.util.Map/of :x 1) :x)
(let [f (if (pos? (rand)) inc 1)] (when-not (ifn? f) (f 2)))
((promise) 1)
(let [f (reify clojure.lang.IFn (invoke [_ x] x))] (f 1))")]
    (is (= (range 2 21) (mapv (comp :row :pos) (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= (repeat 19 "TSP2345") (codes r)))
    (is (= (repeat 18 "t/never") (mapv #(main/type-at r "composition.clj" % 1) (range 2 20))))))

(deftest conditional-callees-union-all-reachable-results
  (let [r (checked "((if (pos? (rand)) inc dec) 1)
((if (pos? (rand)) (constantly :a) (constantly :b)))
(let [f (if (pos? (rand)) inc dec)] (f 1))
((if (pos? (rand)) (partial + 1) (partial + 2)) 3)
((if (pos? (rand)) :a :b) {:a 1 :b 2})
((if (pos? (rand)) [1] {:x 1}) 0)
(apply (if (pos? (rand)) inc dec) [1])
(map (if (pos? (rand)) inc dec) [1])
(let [f (if (pos? (rand)) inc nil)] (when f (f 1)))
((if (pos? (rand)) inc dec) (throw (Exception.)))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["#{2 0}" "#{:a :b}" "#{2 0}" "#{4 5}" "#{1 2}" "(s/nilable 1)" "#{2 0}"
            "(s/coll-of int? :kind seq? :min-count 1 :max-count 1)" "(s/nilable 2)" "t/never"]
           (mapv #(main/type-at r "composition.clj" % 1) (range 2 12))))))

(deftest conditional-callees-must-each-accept-the-arguments
  (let [r (checked "((if (pos? (rand)) inc dec) :bad)
((if (pos? (rand)) inc str) :bad)
((if (pos? (rand)) inc +) 1 2)
(let [f (if (pos? (rand)) inc nil)] (f 1))
((if (pos? (rand)) inc 1) 2)
(apply (if (pos? (rand)) inc dec) [:bad])
(map (if (pos? (rand)) inc dec) [:bad])
((if (pos? (rand)) inc dec) (inc :bad))")]
    (is (= [[2 29 "TSP2345"] [3 29 "TSP2345"] [4 1 "TSP2554"] [5 38 "TSP2531"]
            [6 2 "TSP2345"] [7 36 "TSP2345"] [8 6 "TSP2345"] [9 34 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest equal-function-signatures-merge-character-codes-from-both-branches
  (let [r (checked "(int ((if (pos? (rand)) (constantly \\a) (constantly \\b))))
((if (pos? (rand)) (partial int \\a) (partial int \\b)))
((if (pos? (rand)) (fnil int \\a) (fnil int \\b)) nil)
((if (pos? (rand)) (partial int \\b) (partial int \\a)))
(int ((if (pos? (rand)) (fn [] \\a) (fn [] \\b))))
((if (pos? (rand)) (partial (comp int identity) \\a) (partial (comp int identity) \\b)))
(int (get ((if (pos? (rand)) (constantly {:x \\a}) (constantly {:x \\b}))) :x))
(int ((if (pos? (rand)) (constantly \\a) (constantly (char (rand-int 1000))))))
(int ((if (pos? (rand)) (constantly (char (rand-int 1000))) (constantly \\a))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= (repeat 7 "(s/int-in 97 99)")
           (mapv #(main/type-at r "composition.clj" % 1) (range 2 9))))
    (is (= (repeat 2 "(s/int-in 0 65536)")
           (mapv #(main/type-at r "composition.clj" % 1) [9 10])))))

(deftest inferred-results-follow-fixed-arity-delegation-in-either-order
  (let [r (checked "(defn code ([] (code 1)) ([x] (code x 2)) ([x y] 42))
(defn label ([x] :ok) ([] (sample/label nil)))
(defn items ([xs] (items xs 1)) ([xs n] (for [x xs] [x n])))
(code)
(label)
(comp doall items)
(inc (code))
(subs (code) 0)
(inc (label))
(inc (items [1]))")]
    (is (= ["int?" "simple-keyword?"] (mapv #(main/type-at r "composition.clj" % 1) [5 6])))
    (is (= [[9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest delegation-skips-shadowed-calls-cycles-and-rebound-vars
  (doseq [source ["(defn f ([f] (f 1 2)) ([x y] :keyword)) (inc (f +))"
                  "(defn f ([] (f nil)) ([x] (f))) (inc (f))"
                  "(defn f ([] (f nil)) ([x] :keyword)) (with-redefs [f (constantly 1)] (inc (f)))"
                  "(defn f ([] (f 1)) ([x] (first [x]))) (inc (f))"]]
    (let [r (checked source)]
      (is (not-any? #{"TSP2345"} (codes r)) (pr-str (:diagnostics r))))))

(deftest stable-keyword-case-results-preserve-the-selected-branch
  (let [r (checked "(defn bound [v op]
  (case op (:> :>=) {:start v} (:< :<=) {:end v} := {:start v :end v}))
(defn span ([v] (span v v)) ([x y] (merge (bound x :>=) (bound y :<=))))
(s/def ::start any?)
(s/def ::end any?)
(s/def ::range (s/keys :req-un [::start ::end]))
(defn consume {:t/sig '[::range :-> any?]} [m] m)
(consume (span 42))
(consume (bound 1 :=))
(consume (bound 1 :>=))
(consume ((partial bound 1) :<))
(defn scalar [k] (case k :n 2 :s \"s\" false))
(inc (scalar :n))
(inc (scalar :s))
(subs (apply scalar [:s]) 0)
(let [k :s] (inc (scalar k)))")]
    (is (= [[11 "TSP2741"] [12 "TSP2741"] [15 "TSP2345"] [17 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (re-find #"required key :end" (:message (first (:diagnostics r)))))))

(deftest case-results-do-not-assume-a-branch-after-recur-or-shadowing
  (let [r (checked "(defn looped [k] (case k :start (recur :end) :end 1))
(inc (looped :start))
(defn shadowed [k] (let [k :end] (case k :start :wrong :end 1)))
(inc (shadowed :start))
(defn opaque [k] (case k :a :wrong :b 1))
(defn unknown [k] (opaque k))")]
    (is (not-any? #{"TSP2345"} (codes r)) (pr-str (:diagnostics r)))
    (is (= "#{:wrong 1}" (main/type-at r "composition.clj" 7 19)))))

(deftest inline-partials-report-the-captured-argument-when-visible
  (let [r (checked "((partial doall :unused) [])
((partial doall :bad) [1])
((partial assoc [1] 2) 2)
((partial conj 42) 1)
((partial dorun :bad) [2])
((partial ffirst [42]))
((partial distinct #{1}))
((partial (partial assoc [1]) 2) 0)
(let [f (partial doall :bad)] (f [1]))
(let [partial (fn [f n] (clojure.core/partial f :bad))] ((partial doall 2) [1]))")]
    (is (= [[3 17 "TSP2345"] [4 21 "TSP330-02"] [5 16 "TSP2345"]
            [6 17 "TSP2345"] [7 18 "TSP2345"] [8 20 "TSP2345"]
            [9 31 "TSP330-02"] [10 31 "TSP2345"] [11 57 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest identity-retains-the-passed-type-through-function-values
  (let [file (parse/parse-string "identity_calls.clj" "(ns identity-calls)
(defn kept []
  (let [keep-type identity] (subs (keep-type \"abc\") 1)))
(defn composed []
  (subs ((comp identity identity) \"abc\") 1))
(defn wrong []
  (let [keep-type identity] (subs (keep-type :wrong) 0)))
(defn opaque [x]
  (inc ((comp identity identity) x)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2345"] [9 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= [:untyped-parameter "x"]
               ((juxt :reason :symbol) (:unknown-origin (second issues))))))))
  (is (= :value ((comp identity identity) :value))))

(deftest first-class-not-empty-retains-nonempty-collections
  (let [file (parse/parse-string "not_empty.clj" "(ns present-collections (:require [clojure.spec.alpha :as s] [external.data :as ext]))
(s/def ::number-vector (s/coll-of int? :kind vector?))
(defn proven {:t/sig '[::number-vector :-> any?]} [values]
  (let [present not-empty]
    (when-let [found (present values)] (inc (first found)))))
(defn composed [] (inc ((comp first not-empty) [1 2])))
(defn wrong-input [] (let [present not-empty] (present 42)))
(defn known-empty [] ((comp inc first not-empty) []))
(defn opaque [] (let [present not-empty] (inc (present (ext/value)))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= [:missing-extern "external.data/value"]
               ((juxt :reason :symbol) (:unknown-origin (last issues))))))))
  (let [file (parse/parse-string "rebound.clj" "(ns rebound-not-empty)
(with-redefs [clojure.core/seq (constantly nil)]
  (when-let [found (not-empty [1])]
    (inc (first found))))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[4 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= 2 ((comp inc first not-empty) [1])))
  (is (nil? ((comp not-empty vec) []))))

(deftest true-and-false-predicates-have-callable-contracts
  (let [file (parse/parse-string "boolean_predicates.clj" "(ns boolean-predicates)
(defn direct {:t/sig '[:-> boolean?]} [] (false? nil))
(defn indirect {:t/sig '[:-> boolean?]} []
  (let [predicate true?] (predicate :any-value)))
(defn composed {:t/sig '[:-> boolean?]} [] ((comp false? :flag) {:flag false}))
(defn wrong-return [] (inc ((comp true? identity) true)))
(defn wrong-arity [] (let [predicate false?] (predicate)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[6 "TSP2345"] [7 "TSP2554"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest unary-when-wrappers-retain-the-result-for-truthy-arguments
  (let [result (checked "(defn cast-char [value] (when value (char value)))
(defn wrapped [value] (cast-char value))
(int (wrapped 65))
(cast-char 65)
(cast-char false)
(apply cast-char [nil])")]
    (is (empty? (filter #(<= 4 (get-in % [:pos :row])) (:diagnostics result))) (pr-str (:diagnostics result)))
    (is (= ["java.lang.Character" "nil?" "nil?"]
           (mapv #(main/type-at result "composition.clj" % 1) [5 6 7]))))
  (let [result (checked "(defn cast-char [value] (when value (char value)))
(alter-var-root #'cast-char (constantly (constantly nil)))
(int (cast-char 65))")]
    (is (some #(and (= 4 (get-in % [:pos :row])) (= "TSP2531" (:code %))) (:diagnostics result))
        (pr-str (:diagnostics result)))))

(deftest returned-callbacks-use-their-contracts-in-logical-forms
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::formatter (s/fspec :args (s/cat :text string?) :ret string?))
(s/fdef pick :args (s/cat :configured (s/nilable ::formatter)) :ret ::formatter)
(defn pick [configured] (or configured #(subs % 0)))
(s/fdef guarded :args (s/cat :enabled boolean?) :ret (s/nilable ::formatter))
(defn guarded [enabled] (and (when enabled :ready) (fn [text] (subs text 0))))
(s/fdef bad :args (s/cat :configured (s/nilable ::formatter)) :ret ::formatter)
(defn bad [configured] (or configured #(inc %)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
((a/pick nil) \"text\")
((a/pick nil) :error)
(a/guarded false)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2322"] ["api.clj" 8 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest returned-local-functions-use-the-expected-callback-signature
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::formatter (s/fspec :args (s/cat :text string?) :ret string?))
(s/fdef factory :args (s/cat) :ret ::formatter)
(defn factory []
  (let [f (fn [text] (subs text 0))]
    f))
(s/fdef named :args (s/cat) :ret ::formatter)
(defn named []
  (letfn [(format-it [text] (subs text 0))]
    format-it))
(s/fdef broken :args (s/cat) :ret ::formatter)
(defn broken []
  (let [f (fn [text] (inc text))]
    f))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
((a/factory) \"text\")
((a/named) \"text\")
((a/named) :invalid)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 13 "TSP2322"] ["api.clj" 13 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest callback-result-context-reaches-the-tail-of-letfn
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labeler (s/fspec :args (s/cat :text string?) :ret string?))
(s/fdef factory :args (s/cat) :ret ::labeler)
(defn factory []
  (letfn [(prefix [] \"L:\")]
    (fn [label] (str (prefix) (subs label 0)))))
(s/fdef broken :args (s/cat) :ret ::labeler)
(defn broken []
  (letfn [(initial [] 1)]
    (fn [label] (+ (initial) (inc label)))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
((a/factory) \"text\")
((a/factory) :invalid)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 9 "TSP2322"] ["api.clj" 10 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest local-calls-keep-literal-identifiers-in-context
  (let [api (parse/parse-string "options.clj" "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef mode-label :args (s/cat :mode #{::current ::previous}) :ret string?)
(defn mode-label [mode] (name mode))
(s/fdef flag-label :args (s/cat :flag #{'ready 'stopped}) :ret string?)
(defn flag-label [flag] (name flag))")
        client (parse/parse-string "client.clj" "(ns client (:require [options :as o]))
(defn current [] (letfn [(label [mode] (o/mode-label mode))] (label ::o/current)))
(defn saved [] (let [label (fn [mode] (o/mode-label mode))] (label ::o/previous)))
(defn flag [] (letfn [(label [flag] (o/flag-label flag))] (label 'ready)))
(defn invalid [] (letfn [(label [mode] (o/mode-label mode))] (label ::o/invalid)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #":options/invalid" (:message (first issues))))))

(deftest nested-callback-results-receive-their-own-contracts
  (let [provider (parse/parse-string "render.clj" "(ns render (:require [clojure.spec.alpha :as s]))
(s/def ::renderer (s/fspec :args (s/cat :text string?) :ret string?))
(s/def ::factory (s/fspec :args (s/cat :n nat-int?) :ret ::renderer))
(s/fdef valid :args (s/cat) :ret ::factory)
(defn valid [] (fn [n] (let [start n] (fn [text] (subs text start)))))
(s/fdef marked :args (s/cat) :ret ::factory)
(defn marked [] (fn [n] (if (zero? n) #(subs % 0) #(subs % n))))
(s/fdef broken :args (s/cat) :ret ::factory)
(defn broken [] (fn [n] (fn [text] (inc text))))")
        client (parse/parse-string "client.clj" "(ns client (:require [render :as r]))
(((r/valid) 1) \"text\")
(((r/marked) 0) \"text\")
(((r/valid) 1) :invalid)")
        issues (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["render.clj" 9 "TSP2322"] ["render.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"string\? is not assignable to number\?" (:message (last issues))))))

(deftest inferred-case-results-preserve-keyword-alternatives-across-files
  (let [provider (parse/parse-string "dialect.clj" "(ns dialect)
(defn style [db] (case db :postgres :ansi :h2 :h2 :mysql :mysql))
(defn other-style [db] (case db :postgres :postgres :h2 :h2 :mysql :mysql))
(defn optional-style [db] (case db :postgres :ansi :mysql :mysql nil))
(defn display
  ([^String label] (display (style :postgres) label))
  ([style ^String label] {:pre [(#{:ansi :h2 :mysql} style)]} label))")
        client (parse/parse-string "client.clj" "(ns client (:require [dialect :as d]))
(d/display (d/style :postgres) \"column\")
(d/display (d/other-style :postgres) \"column\")
(d/display (d/optional-style :unknown) \"column\")
(defn display-column [db]
  (let [quote-fn (partial d/display (d/style db))]
    (quote-fn \"column\")))")
        issues (:diagnostics (check/check-files [client provider] {:strict-nil true}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest callback-return-context-reaches-conditional-branches
  (let [provider (parse/parse-string "renderer.clj" "(ns renderer (:require [clojure.spec.alpha :as s]))
(s/def ::formatter (s/fspec :args (s/cat :text string?) :ret string?))
(s/fdef choose :args (s/cat :flag boolean?) :ret ::formatter)
(defn choose [flag] (if flag #(subs % 0) (let [prefix \":\"] #(str prefix (subs % 0)))))
(s/fdef variant :args (s/cat :kind #{:left :right}) :ret ::formatter)
(defn variant [kind] (case kind :left #(subs % 0) :right (fn [text] (subs text 0))))
(s/fdef optional :args (s/cat :prefix (s/nilable string?)) :ret (s/nilable ::formatter))
(defn optional [prefix] (when-some [p prefix] (fn [text] (str p (subs text 0)))))
(s/fdef label :args (s/cat :prefix (s/nilable string?)) :ret ::formatter)
(defn label [prefix] (if-some [p prefix] #(str p (subs % 0)) #(subs % 0)))
(s/fdef fallback :args (s/cat) :ret ::formatter)
(defn fallback [] (cond (some? (fn [^long n] (inc n))) #(subs % 0)))
(s/fdef broken :args (s/cat :flag boolean?) :ret (s/fspec :args (s/cat :text string?) :ret number?))
(defn broken [flag] (if-not flag (fn [text] (inc text)) (fn [text] (inc (count text)))))")
        client (parse/parse-string "client.clj" "(ns client (:require [renderer :as r]))
(subs ((r/choose true) \"value\") 0)
((r/choose false) 7)
(subs ((r/variant :left) \"value\") 0)
(subs ((r/label nil) \"value\") 0)
(subs ((r/fallback) \"value\") 0)")
        result (check/check-files [provider client] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 3 "TSP2345"] ["renderer.clj" 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest callback-return-context-reaches-the-tail-of-let-and-do
  (let [provider (parse/parse-string "renderer.clj" "(ns renderer (:require [clojure.spec.alpha :as s]))
(s/fdef make-renderer :args (s/cat :prefix string?) :ret (s/fspec :args (s/cat :title string?) :ret string?))
(defn make-renderer [prefix]
  (let [prefix (str prefix \": \") unused (fn [^long n] (inc n))]
    (do (fn [^long n] (inc n))
        (fn [title] (str prefix (subs title 0))))))
(s/fdef broken :args (s/cat) :ret (s/fspec :args (s/cat :title string?) :ret number?))
(defn broken [] (do 1 (let [padding 0] (fn [title] (+ (inc title) padding)))))")
        client (parse/parse-string "client.clj" "(ns client (:require [renderer :as r]))
(subs ((r/make-renderer \"head\") \"value\") 0)
((r/make-renderer \"head\") 7)")
        result (check/check-files [client provider] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 3 "TSP2345"] ["renderer.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest declared-callback-results-contextualize-returned-function-bodies
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::entry (s/tuple string? int?))
(s/fdef renderer :args (s/cat) :ret (s/fspec :args (s/cat :entry ::entry) :ret string?))
(defn renderer [] (fn [[label amount]] (str (subs label 0) (inc amount))))
(s/fdef invalid :args (s/cat) :ret (s/fspec :args (s/cat :text string?) :ret number?))
(defn invalid [] #(inc %))
(s/fdef clipper :args (s/cat) :ret (s/fspec :args (s/alt :full (s/cat :label string?)
                                                      :offset (s/cat :label string? :index int?)) :ret string?))
(defn clipper [] (fn ([label] (subs label 0)) ([label index] (subs label index))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs ((a/renderer) [\"text\" 1]) 0)
((a/renderer) [1 \"text\"])
(subs ((a/clipper) \"text\" 1) 0)
((a/clipper) \"text\" :offset)")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest indirect-some-fn-preserves-order-and-short-circuits
  (let [good (checked "(defn pick {:t/sig '[:-> int?]} [] ((apply some-fn [:a :b]) {:b 2}))
(defn pick2 {:t/sig '[:-> string?]} [] (((partial some-fn :x) :y) {:x \"hi\"}))
(defn pick3 {:t/sig '[:-> string?]} [] (let [f some-fn] ((f :x inc) {:x \"hello\"})))
((apply some-fn [:a :b]) {:b false})
((apply some-fn [:a :b :c :d]) {:d false})
((apply some-fn [:a :b]) {:b :first-arg} {:a :first-pred})
((apply some-fn [:a :b]) {} {} {} {:b :first-arg} {:a :first-pred})
((apply some-fn [:a :b :c :d]) {} {} {} {:b :first-arg} {:a :first-pred})")
        bad (checked "(defn pick {:t/sig '[:-> keyword?]} [] ((apply some-fn [:a :b]) {:b 2}))
(defn pick2 {:t/sig '[:-> keyword?]} [] (((partial some-fn :x) :y) {:x \"hi\"}))
(defn pick3 {:t/sig '[:-> keyword?]} [] (let [f some-fn] ((f :x inc) {:x \"hello\"})))
(let [f some-fn] (f))
(let [f some-fn] (f 42))
((apply some-fn [:x inc]) {})")]
    (is (empty? (codes good)))
    (is (= ["false" "nil?" ":first-pred" ":first-arg" ":first-pred"]
           (mapv #(main/type-at good "composition.clj" % 1) (range 5 10))))
    (is (= ["TSP2322" "TSP2322" "TSP2322" "TSP2554" "TSP2345" "TSP2345"]
           (codes bad)))))

(deftest some-fn-checks-reachable-callbacks-in-clojure-order
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::first-label (s/nilable string?))
(s/def ::other-label string?)
(s/fdef title :args (s/cat :input (s/keys :req-un [::other-label] :opt-un [::first-label])) :ret string?)
(defn title [input] ((some-fn :first-label :other-label) input))
(defn picker [] (some-fn :one :two))
(defn guarded [] ((some-fn :first inc) {:first \"label\"}))
(defn invalid [] ((some-fn :first inc) {}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/title {:other-label \"label\"}) 0)
(inc (a/title {:other-label \"label\"}))
(subs (a/guarded) 0)
(inc (first (mapv (a/picker) [{:two 4}])))
(inc (apply (a/picker) [{:two 4}]))
((a/picker) {:two :earlier-argument} {:one :earlier-function})
((a/picker) {} {} {} {:two :earlier-argument} {:one :earlier-function})
((some-fn :one :two :three :four) {} {} {} {:two :earlier-argument} {:one :earlier-function})
((a/picker) {:two false})
((some-fn :one :two :three :four) {:four false})
((a/picker))
(some-fn)")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 8 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 13 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= [":earlier-function" ":earlier-argument" ":earlier-function" "false" "nil?" "nil?"]
           (mapv #(main/type-at result "client.clj" % 1) (range 7 13)))))
  (is (= [:earlier-function :earlier-argument :earlier-function false nil]
         [((some-fn :one :two) {:two :earlier-argument} {:one :earlier-function})
          ((some-fn :one :two) {} {} {} {:two :earlier-argument} {:one :earlier-function})
          ((some-fn :one :two :three :four) {} {} {} {:two :earlier-argument} {:one :earlier-function})
          ((some-fn :one :two) {:two false})
          ((some-fn :one :two :three :four) {:four false})])))

(deftest captured-position-callbacks-use-invocation-types-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::row (s/tuple string? int?))
(s/fdef reorder :args (s/cat :row ::row) :ret (s/tuple int? string?))
(defn reorder [row] ((juxt second first) row))
(defn values [] (juxt first second))
(defn pair [] (juxt key val))
(defn fallback [] (fnil second [\"none\" 0]))
(defn custom [] (let [first (fn [_] \"shadowed\")] (juxt first second)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(let [[text n] ((a/values) [\"x\" 42])] (+ (count text) (inc n)))
(let [[label n] ((a/pair) (find {:x 42} :x))] (str (name label) (inc n)))
(inc ((a/fallback) nil))
(inc (second ((a/custom) [nil 42])))
(inc (second (a/reorder [\"x\" 42])))
(subs (second ((a/values) [\"x\" 42])) 0)
((a/values) :invalid)
((a/values) [\"x\" 42] 1)
((a/pair) 42)
((a/pair) nil)
(inc (second ((a/values) [\"x\"])))
(a/reorder [42 \"x\"])
(subs (first ((a/custom) [nil 42])) 0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [8 "TSP2345"]
            [9 "TSP2554"] [9 "TSP2554"] [10 "TSP2345"] [10 "TSP2345"]
            [11 "TSP2531"] [11 "TSP2531"] [12 "TSP2531"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))))

(deftest fnil-substitutes-defaults-when-the-call-can-use-them
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::count int?)
(s/def ::optional (s/keys :opt-un [::count]))
(s/def ::required (s/keys :req-un [::count]))
(s/fdef bump :args (s/cat :row ::optional) :ret ::required)
(defn bump [row] (update row :count (fnil inc 0)))
(s/fdef bad-default :args (s/cat :row ::optional) :ret map?)
(defn bad-default [row] (update row :count (fnil inc \"bad\")))
(s/fdef unused-default :args (s/cat :row ::required) :ret ::required)
(defn unused-default [row] (update row :count (fnil inc \"unused\")))
(defn operation [] (fnil inc 0))
(defn three-defaults [] (fnil + 1 2 3))
(defn captured [] (partial (fnil + 1 2) nil))
(defn composed [] (comp inc (fnil inc 0)))
(defn malformed [] (fnil inc))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (:count (a/bump {})))
(a/bump {:count \"bad\"})
(inc ((a/operation) nil))
(inc ((a/operation) 42))
((a/operation) false)
(subs ((a/operation) nil) 1)
(inc ((a/three-defaults) nil nil))
((a/three-defaults) nil)
(inc ((a/captured) nil))
(inc ((a/composed) nil))
(inc (second ((fnil (juxt + *) 1 2) nil nil)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["api.clj" 15 "TSP2554"] ["client.clj" 3 "TSP2322"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"gets false" (:message (nth issues 3))))))

(deftest juxt-checks-components-and-keeps-result-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::label string?)
(s/def ::row (s/keys :req-un [::id ::label]))
(s/def ::pair (s/tuple string? int?))
(s/fdef pair :args (s/cat :row ::row) :ret ::pair)
(defn pair [row] ((juxt :label :id) row))
(s/fdef pair-all :args (s/cat :rows (s/coll-of ::row :kind vector?))
                :ret (s/coll-of ::pair :kind vector?))
(defn pair-all [rows] (mapv (juxt :label :id) rows))
(defn projector [] (juxt :label :id))
(defn variadic [] (juxt + *))
(defn captured [] (partial (juxt + *) 2))
(defn composed [] (comp second (juxt :label :id)))
(defn malformed [] (juxt))
(defn bad-stage [] (juxt inc 42))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/pair {:label \"ok\" :id 1})
(a/pair {:label \"ok\" :id \"wrong\"})
(a/pair-all [{:label \"ok\" :id 1}])
(subs (first ((a/projector) {:label \"ok\" :id 1})) 1)
(inc (first ((a/projector) {:label \"ok\" :id 1})))
(inc (second ((a/projector) {:label \"ok\" :id 1})))
(inc (second ((a/variadic) 2 3 4)))
(subs (second ((a/variadic) 2 3 4)) 1)
(inc (second ((a/captured) 3 4)))
(inc ((a/composed) {:label \"ok\" :id 1}))
((juxt inc dec) 1 2)
(inc (second ((a/variadic))))
(inc (second (apply (a/variadic) [1 1 1])))
(subs (second ((a/projector) {:label \"ok\"} \"missing\")) 0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 15 "TSP2554"] ["api.clj" 16 "TSP2345"] ["client.clj" 3 "TSP2322"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 12 "TSP2554"] ["client.clj" 12 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest constantly-retains-a-captured-value-through-rest-calls
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::value (s/tuple string? int?))
(s/fdef callback :args (s/cat :value ::value) :ret (s/fspec :args (s/cat :ignored (s/* any?)) :ret ::value))
(defn callback [value] (constantly value))
(defn ready-fn [] (constantly \"ready\"))
(defn invalid [] (constantly 1 2))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs ((a/ready-fn)) 1)
(subs ((a/ready-fn) nil 1 :other) 1)
(inc ((a/ready-fn) :ignored))
(mapv (a/ready-fn) [1 2])
(mapv (fn [[label n]] (str label (inc n))) (mapv (a/callback [\"ready\" 1]) [1 2]))
(a/callback [\"ready\" \"wrong\"])
((constantly nil))
(if ((constantly false)) (inc \"dead\") :ok)
(constantly (throw (Exception.)))")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 6 "TSP2554"] ["client.clj" 4 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["nil?" ":ok" "t/never"]
           (mapv #(main/type-at result "client.clj" % 1) [8 9 10])))))

(deftest callable-collections-retain-mapped-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef pick :args (s/cat :values (s/tuple int? int?)) :ret int?)
(defn pick [[a b]] (+ a b))
(s/fdef pick-maybe :args (s/cat :values (s/tuple int? (s/nilable int?))) :ret int?)
(defn pick-maybe [[a b]] (+ a (or b 0)))
(s/fdef palette :args (s/cat) :ret (s/tuple string? string?))
(defn palette [] [\"cold\" \"warm\"])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(a/pick (mapv [10 20] [0 1]))
(a/pick (mapv [\"wrong\" \"also\"] [0 1]))
(mapv [10 20] [\"zero\"])
(mapv [10 20] [2])
(mapv [10 20] [0] [1])
(mapv [10 20] [])
(mapv str/trim (mapv (a/palette) [0 1]))
(a/pick (mapv {:one 1 :two 2} [:one :two]))
(a/pick-maybe (mapv {:one 1} [:one :missing]))
(a/pick (mapv {:one 1} [:one :missing]))
(mapv {:one 1} [:missing] [0])
(mapv [10 20] [0] [])
(inc (first (map [10 20] [0 1])))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP330-02"] ["client.clj" 6 "TSP2554"]
            ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= [10 20] (mapv [10 20] [0 1])))
  (is (= [] (mapv [10 20] [0] [])))
  (is (= [1 nil] (mapv {:one 1} [:one :missing])))
  (is (= [0] (mapv {:one 1} [:missing] [0])))
  (is (thrown? IllegalArgumentException (mapv [10 20] ["zero"])))
  (is (thrown? IndexOutOfBoundsException (mapv [10 20] [2]))))

(deftest partial-keeps-remaining-parameters-when-the-prefix-is-unproved
  (let [provider (parse/parse-string "format.clj" "(ns format)
(defn combine
  ([value] (str value))
  ([^String prefix ^String value] (str (.substring prefix 0) (.substring value 0))))")
        client (parse/parse-string "client.clj" "(ns client (:require [format :as f]))
(defn format-with [prefix]
  (let [render (partial f/combine prefix)]
    (subs (render) 0)
    (render \"valid\")
    (render :wrong)
    (render \"extra\" \"argument\")
    (inc (render \"valid\"))))")
        issues (:diagnostics (check/check-files [client provider] {}))]
    (is (= [["client.clj" 3 "TSP210-01"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2554"] ["client.clj" 8 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest partial-keeps-a-return-only-function-spec
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defmulti render (fn [tag & _] tag))
(defmethod render :label [_ x] (str x))
(s/fdef render :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(let [label (partial a/render :label)]
  (str/upper-case (label 1)))
(let [label (partial a/render :label)]
  (inc (apply label [1])))
(str/upper-case (first (mapv (partial a/render :label) [1])))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest comp-keeps-results-when-a-stage-has-no-argument-spec
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defmulti render class)
(defmethod render java.lang.Number [x] (str x))
(s/fdef render :ret string?)
(defmulti size class)
(defmethod size java.lang.String [x] (count x))
(s/fdef size :ret int?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case ((comp a/render inc) 1))
(inc ((comp a/render inc) 1))
(inc ((comp inc a/size) \"x\"))
(comp name a/size)
(str/upper-case ((comp a/render a/size) \"x\"))
((comp a/render inc) \"x\")
(inc ((comp #(inc %) a/size) \"x\"))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest composition-transfers-inputs-and-returns
  (let [result (checked "(comp inc count)
                         ((comp inc count) \"abc\")
                         ((comp subs str/trim) \" abc \" 1)
                         (mapv inc (map (comp byte int) \"abc\"))
                         (let [next-size (comp #(inc %) count)] (next-size \"a\"))
                         ((comp) 42)
                         (let [same (comp str/trim)] (same \" a \"))")]
    ;; The rightmost function takes every supplied argument.
    (is (= ["TSP2554"] (codes result)) (pr-str (:diagnostics result)))
    (is (= "[t/count-input :-> int?]" (main/type-at result "composition.clj" 2 1)))
    (is (= "4" (main/type-at result "composition.clj" 3 26))))
  (let [result (checked "(defn parse-and-slice {:t/sig '[string? int? :-> string?]}
                           [s n] (subs s n))
                         ((comp str/trim parse-and-slice) \" test \" 1)
                         (let [f (comp inc count)] (mapv f [\"a\" \"bc\"]))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))))

(deftest composition-diagnoses-links-and-keeps-overload-results
  (let [result (checked "(comp inc str)
                         (comp subs str)
                         (comp 42 count)
                         (defn either {:t/sig '[int? :-> (t/or string? int?)]} [x] (if (= x 0) \"bad\" x))
                         (comp inc either)")]
    (is (= ["TSP2345" "TSP2554" "TSP2345" "TSP2345"] (codes result)) (pr-str (:diagnostics result)))
    (is (= [2 3 4 6] (mapv #(get-in % [:pos :row]) (:diagnostics result))))
    (is (= 7 (get-in result [:diagnostics 0 :pos :col]))))
  (let [result (checked "(defn select-ret {:t/sig '(t/fn ([int? :-> string?] [number? :-> int?]))}
                           [x] (throw (Exception.)))
                         (defn numbers {:t/sig '[number? :-> number?]} [x] x)
                         (let [f (comp select-ret numbers)] (str/trim (f 1.5)))")]
    (is (= ["TSP2345"] (codes result)) (pr-str (:diagnostics result)))))

(deftest composition-keeps-only-map-shapes-that-reach-the-result
  (let [api (parse/parse-string
             "records.clj"
             "(ns records (:require [clojure.spec.alpha :as s]))
(s/def ::name string?)
(s/def ::person (s/keys :req-un [::name]))
(s/def ::seen boolean?)
(s/def ::marker (s/keys :req-un [::seen]))
(s/fdef person :args (s/cat) :ret ::person)
(defn person [] {:name \"Ada\"})
(s/fdef touch :args (s/cat :m map?) :ret map?)
(defn touch [m] (assoc m :seen true))
(s/fdef marker :args (s/cat :m map?) :ret ::marker)
(defn marker [_] {:seen true})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [records :as r] [clojure.string :as str]))
(str/upper-case (:name ((comp r/touch r/person))))
(inc (:name ((comp r/touch r/person))))
(:seen ((comp r/marker r/touch) {:name \"Ada\"}))
(:name ((comp r/marker r/touch) {:name \"Ada\"}))")
        r (check/check-files [api client] {})]
    (is (= [[3 "TSP2345"] [5 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ":records/seen" (main/type-at r "client.clj" 4 1)))))

(deftest composition-projects-known-keys-and-tuple-positions
  (let [r (checked "(s/def ::name string?)
(s/def ::age int?)
(s/fdef person :args (s/cat) :ret (s/keys :req-un [::name] :opt-un [::age]))
(defn person [] {:name \"Ada\"})
(s/fdef pair :args (s/cat) :ret (s/tuple string? int?))
(defn pair [] [\"Ada\" 42])
((comp str/upper-case :name person))
((comp inc :name person))
((comp inc :nickname person))
((comp :age person))
((comp inc clojure.core/second pair))
((comp inc first pair))
(comp first number?)
(let [first (fn [x] 42)] ((comp inc first pair)))")]
    (is (= [[9 "TSP2345"] [10 "TSP2339"] [13 "TSP2345"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "(s/nilable ::age)" (main/type-at r "composition.clj" 11 1)))))

(deftest composition-instantiates-intermediate-generic-contracts
  (let [api (parse/parse-string
             "generic.clj"
             "(ns generic)
(defn wrap {:t/sig '(t/all [a] [a :-> (s/tuple a)])} [x] [x])
(defn bounded {:t/sig '(t/all [(a :< number?)] [a :-> a])} [x] x)
(defn with-prefix {:t/sig '(t/all [a] [string? a :-> (s/tuple a)])} [_ x] [x])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [generic :as g] [clojure.string :as str]))
(defn value [] 42)
(mapv (comp g/wrap inc) [1 2])
((comp first (partial g/with-prefix \"prefix\") value))
(str/trim ((comp first g/wrap value)))
(comp inc g/bounded str)
(comp g/with-prefix value)
(g/bounded java.math.BigInteger/ONE)
(g/bounded \"wrong\")")
        r (check/check-files [api client] {})]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/coll-of (s/tuple int?) :kind vector? :min-count 2 :max-count 2)"
            "int?" "java.math.BigInteger"]
           (mapv #(main/type-at r "client.clj" % 1) [3 4 8])))))

(deftest composition-uses-the-values-and-misses-of-a-literal-set
  (let [r (checked "(s/fdef format-json :args (s/cat) :ret #{:json})
(defn format-json [] :json)
(s/fdef format-xml :args (s/cat) :ret #{:xml})
(defn format-xml [] :xml)
((comp name #{:json :charset} format-json))
((comp #{:json :charset} format-xml))
((comp name #{:json :charset} format-xml))
((comp #{false} (fn [] false)))
((comp #{} format-json))")]
    (is (= [[8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["\"json\"" "nil?" "false" "nil?"]
           (mapv #(main/type-at r "composition.clj" % 1) [6 7 9 10])))))

(deftest composition-specializes-a-rightmost-position-at-direct-and-callback-calls
  (let [api (parse/parse-string
             "formatter.clj"
             "(ns formatter)
(defn category [] (comp #{:json :charset} first))
(defn next-first [] (comp inc first))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [formatter :as f]))
(group-by (f/category) [[:json \"a\"] [:xml \"b\"] [:charset \"c\"]])
(let [step (f/next-first)] (step [42 \"a\"]))
(let [step (f/next-first)] (step [\"abc\" 42]))
((f/next-first) 42)
((f/next-first))
(mapv (f/next-first) [[1] [2]])
((comp inc (comp second)) [\"a\" 1])
((partial (f/next-first) [42]))
(partial (f/next-first) [\"abc\"])
(let [first (fn [] 1)] ((comp inc first)))
((f/category) [:json \"a\"])
((f/category) [:xml \"b\"])
((f/category) [])")
        r (check/check-files [api client] {})
        ds (:diagnostics r)]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (re-find #"^\(s/map-of \(s/nilable #\{:json :charset\}\)" (main/type-at r "client.clj" 2 1)))
    (is (= ["43"
            "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "2" "43" "2" ":json" "nil?" "nil?"]
           (mapv #(main/type-at r "client.clj" % 1) [3 7 8 9 11 12 13 14])))))

(deftest composition-instantiates-a-rightmost-generic-with-the-actual-arguments
  (let [api (parse/parse-string
             "items.clj"
             "(ns items)
(defn pack {:t/sig '(t/all [a] [a :-> (s/tuple a)])} [x] [x])
(defn prefixed {:t/sig '(t/all [a] [string? a :-> (s/tuple a)])} [_ x] [x])
(defn next-item [] (comp inc first pack))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [items :as i]))
((i/next-item) 42)
((i/next-item) \"abc\")
(mapv (i/next-item) [1 2])
(apply (i/next-item) [3])
((comp inc (comp first i/pack)) 42)
((partial (comp inc first i/prefixed) \"label\") 1)
((partial (comp inc first i/prefixed) \"label\") \"abc\")
((comp first (partial i/prefixed \"label\")) :item)
((comp inc first i/prefixed) false 1)
((comp inc first i/prefixed) \"label\")")
        r (check/check-files [api client] {})]
    (is (= [[3 "TSP2345"] [8 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["43" "(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "4" "43" "2" ":item"]
           (mapv #(main/type-at r "client.clj" % 1) [2 4 5 6 7 9])))))

(deftest composition-looks-up-a-rightmost-key-with-an-optional-default
  (let [api (parse/parse-string
             "values.clj"
             "(ns values)
(defn next-value [] (comp inc :value))
(defn lookup [] (comp :value))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [values :as v]))
((v/next-value) {:value 41})
((v/next-value) {} 41)
((v/next-value) {:value \"bad\"})
((v/next-value) {:value nil} 41)
((v/next-value) {} 41 :extra)
(let [lookup (partial (v/next-value) {})] (lookup 41))
(let [lookup (partial (v/next-value) {})] (lookup))
((partial (partial (v/next-value) {}) 41))
(apply (v/next-value) [{} 41])
((v/lookup) nil \"default\")
((v/lookup) {:value nil} \"default\")
(mapv (v/lookup) [{:value :one} {:value :two}])")
        r (check/check-files [api client] {})]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["42" "42" "42" "42" "42" "\"default\"" "nil?"]
           (mapv #(main/type-at r "client.clj" % 1) [2 3 7 9 10 11 12])))))

(deftest composition-uses-callable-sets-at-entry-and-through-local-bindings
  (let [api (parse/parse-string
             "formats.clj"
             "(ns formats (:require [clojure.spec.alpha :as s]))
(s/fdef formats :args (s/cat) :ret (s/coll-of keyword? :kind set?))
(defn formats [] #{:json :charset})
(defn allowed [] (let [allowed (formats)] (comp allowed first)))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [formats :as f]))
((comp #{:json :charset}) :json)
((comp #{:json :charset}) :xml)
((comp #{:json :charset}) :json :extra)
((f/allowed) [:json \"a\"])
((f/allowed) [42 \"a\"])
(inc ((f/allowed) [:json \"a\"]))
(let [allowed (f/formats)] ((comp allowed) :json))
(let [allowed (f/formats)] ((comp allowed) true))
(let [allowed (f/formats)] (mapv (comp allowed) [:json]))")
        r (check/check-files [api client] {})]
    (is (= [[4 "TSP2554"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [":json" "nil?" "(s/nilable keyword?)" "nil?" "(s/nilable keyword?)" "nil?"
            "(s/coll-of (s/nilable keyword?) :kind vector? :min-count 1 :max-count 1)"]
           (mapv #(main/type-at r "client.clj" % 1) [2 3 5 6 8 9 10])))))

(deftest composition-checks-known-stage-arities-before-the-first-call
  (let [r (checked "(defn fixed {:t/sig '(t/all [a] [string? a :-> a])} [_ x] x)
(comp subs first)
(comp fixed :value)
(comp subs #{:json})
(comp (fn [] 0) first)
((comp (partial subs \"abc\") first) [1])
((comp (partial fixed \"label\") :value) {:value 42})
((comp subs) \"abc\" 1)")]
    (is (= [[3 7 "TSP2554"] [4 7 "TSP2554"] [5 7 "TSP2554"] [6 7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["string?" "42" "string?"]
           (mapv #(main/type-at r "composition.clj" % 1) [7 8 9])))))

(deftest partial-checks-prefix-and-preserves-arities
  (let [result (checked "(partial subs \"abc\")
                         ((partial subs \"abc\") 1)
                         ((clojure.core/partial subs \"abc\") 1 2)
                         ((partial subs \"abc\" 1))
                         (let [f (partial + 1 2)] (f 3 4))
                         (mapv (partial subs \"abc\") [0 1])
                         (let [f (partial subs)] (f \"abc\" 1))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))
    (is (= "([int? :-> string?] [int? int? :-> string?])"
           (main/type-at result "composition.clj" 2 1))))
  (let [result (checked "(partial)
                         (partial subs 42)
                         (partial subs \"abc\" 0 1 2)
                         ((partial subs \"abc\") 0 1 2)
                         ((partial subs \"abc\") \"x\")")]
    (is (= ["TSP2554" "TSP2345" "TSP2554" "TSP2554" "TSP2345"] (codes result))
        (pr-str (:diagnostics result))))
  (let [result (checked "(defn consume {:t/sig '[[string? :-> string?] string? :-> string?]}
                            [f x] (f x))
                          (let [f (partial consume #(str/upper-case %))] (f \"name\"))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))))

(deftest partial-preserves-recursive-callback-arities
  (let [result (checked "(letfn [(walk [depth children]
                           (if (vector? children)
                             (mapv (partial walk (inc depth)) children)
                             depth))]
                   (walk 0 [[0] 0]))
                 (letfn [(walk [depth children]
                           (if (vector? children)
                             (mapv (partial walk (inc depth) :extra) children)
                             depth))]
                   (walk 0 [[0] 0]))
                 (letfn [(walk ([children] (walk 0 children))
                               ([depth children]
                                (if (vector? children)
                                  (let [step (partial walk (inc depth))]
                                    (mapv step children))
                                  depth)))]
                   (walk [[0] 0]))")
        arity-issues (filter #(= "TSP2554" (:code %)) (:diagnostics result))]
    (is (= [9] (mapv (comp :row :pos) arity-issues)) (pr-str (:diagnostics result)))))

(deftest partial-preserves-the-shape-of-a-captured-map-across-namespaces
  (let [api (parse/parse-string
             "records.clj"
             "(ns records (:require [clojure.spec.alpha :as s]))
(s/fdef touch :args (s/cat :m map?) :ret map?)
(defn touch [m] (assoc m :seen true))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [records :as r] [clojure.spec.alpha :as s]))
(s/fdef original :args (s/cat) :ret string?)
(defn original [] (subs (:name ((partial r/touch {:name \"Ada\"}))) 1))
(let [f (partial r/touch {:name \"Ada\"})] (:seen (f)))
(inc (:name ((partial r/touch {:name \"Ada\"}))))")
        r (check/check-files [api client] {:strict true})]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "boolean?" (main/type-at r "client.clj" 4 1)))))

(deftest partial-retains-generic-constraints-until-the-call
  (let [api (parse/parse-string
             "select.clj"
             "(ns selection)
(defn choose {:t/sig '(t/all [a] [string? int? a :-> a])}
  [text offset x] (subs text offset) x)
(defn either {:t/sig '(t/all [a] [a a :-> a])} [x _] x)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [selection :as s]))
(let [f (partial (partial s/choose \"title\") 1)] (mapv f [1 2]))
(let [f (partial s/either :first)] (f \"second\"))
((partial s/choose 42 1) \"text\")
((partial s/choose \"title\") \"wrong\" 1)
((partial s/choose \"title\" 1))
(partial s/choose \"title\" 1 2 3)")
        r (check/check-files [api client] {})
        ds (:diagnostics r)]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2554"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(s/coll-of int? :kind vector? :min-count 2 :max-count 2)"
            "#{\"second\" :first}"]
           (mapv #(main/type-at r "client.clj" % 1) [2 3])))))

(deftest partial-checks-captured-generic-callbacks-once
  (let [r (checked "(defn run-with {:t/sig '(t/all [a b] [a (t/fn [a :-> b]) int? :-> b])}
  [x f _] (f x))
(let [f (partial run-with #_(t/cast string?) \"title\" #(subs % 1))]
  [(f 1) (f 2)])
(partial run-with \"title\" #(inc %))")]
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= 1 (get-in r [:trust :cast])))))

(deftest opaque-or-shadowed-functions-stay-conservative
  (let [result (checked "(defn no-proof [f x] (comp inc f) (partial subs x))
                         (let [comp (fn [x] x) partial (fn [x] x)]
                           (comp 1) (partial 2))")]
    (is (= ["TSP210-01" "TSP210-01"] (codes result)) (pr-str (:diagnostics result))))
  (let [result (checked "(defn comp [x] x)
                         (comp 42)
                         (inc ((clojure.core/comp inc count) \"x\"))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))))

(deftest partial-respects-a-fixed-arity-that-shadows-the-variadic-minimum
  (let [r (checked "(let [f (fn ([^String x] :fixed) ([^Long x & more] :rest))
      p (partial f 42)]
  (p :more))
(let [f (fn ([^String x] :fixed) ([^Long x & more] :rest))
      p (partial f 42)]
  (p))")]
    (is (= [[7 "TSP2554" "p expects 1+ argument(s), got 0"]]
           (mapv (juxt (comp :row :pos) :code :message) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ":rest" (main/type-at r "composition.clj" 4 3))))
  (let [f (fn ([^String x] (.length x)) ([^Long x & _] x))
        p (partial f 42)]
    (is (= 42 (p :more)))
    (is (thrown? ClassCastException (p)))))


(deftest disj-tracks-set-results-when-called-as-a-value
  (let [file (parse/parse-string "fixture.clj" "(ns fixture (:require [clojure.spec.alpha :as s]))
(defn direct []
  (inc (first (disj #{1 2} 2))))
(defn by-alias []
  (let [drop-key disj]
    (inc (first (drop-key #{1 2} 2)))))
(defn nil-source []
  (nil? (disj nil :missing)))
(defn identity-arity []
  (inc (disj 42)))
(defn wrong-receiver []
  (disj [:a :b] :a))
(defn remove-last []
  (inc (first (disj #{1} 1))))
(defn too-few []
  (disj))
(defn by-reduce []
  (let [values (reduce disj #{1 2 3} [3])]
    (inc (first values))))
(defn java-set []
  (disj (java.util.HashSet.) :missing))
(defn preserves-optional-source {:t/sig '[(s/nilable (s/coll-of int? :kind set?)) :-> any?]} [values]
  (inc (first (disj values :missing))))
(defn known-spread []
  (inc (first (apply disj #{1 2} [2]))))
(defn unknown-spread {:t/sig '[(s/coll-of int?) :-> any?]} [keys]
  (inc (first (apply disj #{1 2} 2 keys))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[12 "TSP2345"] [14 "TSP2531"] [16 "TSP2554"]
                [21 "TSP2345"] [23 "TSP2531"] [27 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest dissoc-as-a-value-preserves-remaining-fields
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn preserve []
  (let [drop-key dissoc]
    (inc (:left (drop-key {:left 1 :right \"bad\"} :right)))))
(defn remove []
  (let [drop-key dissoc]
    (inc (:left (drop-key {:left 1 :right \"bad\"} :left)))))
(defn via-partial []
  (let [drop-key (partial dissoc {:left 1 :right \"bad\"})]
    (inc (:left (drop-key :right)))))
(defn via-apply []
  (let [drop-key dissoc]
    (inc (:left (apply drop-key {:left 1 :right \"bad\"} [:right])))))
(defn wrong-target []
  (let [drop-key dissoc]
    (drop-key [:left :right] :left)))
(defn no-target []
  (let [drop-key dissoc] (drop-key)))
(defn identity-arity []
  (let [drop-key dissoc] (inc (drop-key 1))))
(defn nil-target []
  (let [drop-key dissoc] (nil? (drop-key nil :left))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2531"] [16 "TSP2345"] [18 "TSP2554"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest sequence-readers-preserve-positions-through-function-values
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn tail-ok []
  ((comp inc first rest) [\"start\" 1]))
(defn tail-wrong []
  ((comp inc first rest) [1 \"wrong\"]))
(defn next-ok []
  (let [tail next]
    (inc (first (tail [\"start\" 1])))))
(defn next-empty []
  (let [tail next]
    (inc (first (tail [1])))))
(defn last-ok []
  (let [pick last]
    (inc (pick [\"start\" 1]))))
(defn last-wrong []
  (let [pick last]
    (inc (pick [1 \"wrong\"]))))
(defn tail-wrong-source []
  (let [tail rest]
    (tail 1)))
(defn last-wrong-source []
  (let [pick last]
    (pick 1)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[5 "TSP2345"] [11 "TSP2531"] [17 "TSP2345"]
                [20 "TSP2345"] [23 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))


(deftest into-as-a-value-checks-ordinary-calls
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn append-good []
  (let [append into]
    (inc (nth (append [1] [2]) 1))))
(defn append-bad []
  (let [append into]
    (inc (nth (append [1] [\"bad\"]) 1))))
(defn map-good []
  (let [entries (partial into {})]
    (inc (:count (entries [[:count 1]])))))
(defn map-bad []
  (let [entries (partial into {})]
    (inc (:count (entries [[:count \"bad\"]])))))
(defn source-bad []
  (let [append into] (append [1] 42)))
(defn identity-arity []
  (let [append into] [(inc (append 42)) (empty? (append))]))
(defn indirect-transform []
  (let [append into]
    (inc (first (append [] (map inc) [1])))))
(defn nil-target []
  (let [append into]
    (inc (first (append nil [\"before\" 2])))))
(defn explicit-spread []
  (inc (nth (apply into [[1] [2]]) 1)))
(defn opaque-transform [xf]
  (let [append into]
    (inc (first (append [] xf [1])))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2345" nil] [13 "TSP2345" nil] [15 "TSP2345" nil]
                [20 "TSP210-01" :unchecked-transducer-invocation] [28 "TSP210-01" :untyped-parameter]]
               (mapv (juxt (comp :row :pos) :code #(get-in % [:unknown-origin :reason])) issues))
            (pr-str issues))))))


(deftest update-values-check-the-previous-and-replacement-types
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn good-key []
  (let [change update]
    (inc (:n (change {:n 1} :n inc)))))
(defn bad-key []
  (let [change update]
    (inc (:n (change {:n 1} :n str)))))
(defn good-position []
  (let [change update]
    (inc (nth (change [\"label\" 1] 1 inc) 1))))
(defn bad-position []
  (let [change update]
    (inc (nth (change [1 \"label\"] 1 inc) 1))))
(defn good-path []
  (let [change (partial update-in {:nested {:n 1}})]
    (inc (get-in (change [:nested :n] + 3) [:nested :n]))))
(defn bad-path []
  (let [change (partial update-in {:nested {:n 1}})]
    (inc (get-in (change [:nested :n] str) [:nested :n]))))
(defn bad-callback []
  (let [change update] (change {:n 1} :n 2)))
(defn bad-arity []
  (let [change update] (change {:n 1} :n)))
(defn retains-map {:t/sig '[map? :-> map?]} [m]
  (let [change update] (change m :n identity)))
(defn map-is-not-number {:t/sig '[map? :-> any?]} [m]
  (let [change update] (inc (change m :n identity))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[7 "TSP2345"] [13 "TSP210-01"] [13 "TSP2345"]
                [19 "TSP2345"] [21 "TSP2345"] [23 "TSP2554"] [27 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (some #(re-find #"callback takes number" (:message %)) issues))))))

(deftest pop-values-retain-the-vector-prefix
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn safe []
  ((comp inc first pop) [1 \"discarded\"]))
(defn wrong []
  ((comp inc first pop) [\"retained\" 1]))
(defn empty-pop []
  (let [remove-last pop] (remove-last [])))
(defn nil-pop {:t/sig '[:-> nil?]} []
  (let [remove-last pop] (remove-last nil)))
(defn scoped [flag]
  (let [remove-last pop items (if flag [1] [])]
    (if (peek items) (remove-last items) [])))
(defn unrelated [flag]
  (let [remove-last pop items (if flag [1] [])]
    (if (peek [2]) (remove-last items) [])))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[5 "TSP2345"] [7 "TSP330-02"] [15 "TSP330-02"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest literal-case-follows-closed-inputs-and-an-explicit-default
  (let [r (checked "(defn choose [k] (case k (:a :b) 1 :text \"ok\" false))
(defn good [flag] (inc (choose (if flag :a :b))))
(defn bad [flag] (inc (choose (if flag :text :b))))
(inc (choose :other))
(defn read-value [k] (case k \"key\" 1 nil 2 false 3 \"unknown\"))
(inc (read-value nil))
(inc (read-value false))
(inc (apply read-value [\"key\"]))
(subs (read-value \"other\") 0)
(inc (read-value \"other\"))
(defn opaque [k x] (case k :x x 1))
(inc (opaque :x 1))
(inc (opaque :y 1))")]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [11 "TSP2345"] [13 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest stable-fnil-roots-preserve-defaults-across-files
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(def bump (clojure.core/fnil clojure.core/inc 0))
(def smaller (fnil min Long/MAX_VALUE Long/MAX_VALUE))
(def append (fnil conj []))
(def suffix (fnil subs \"\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [provider :as p]))
(inc (p/bump nil))
(inc (p/smaller 2 nil))
(inc (first (p/append nil 3)))
(subs (p/suffix nil 0) 0)
(inc (:n (update {} :n p/bump)))
(p/bump \"bad\")
(subs (p/smaller 2 nil) 0)
(inc (first (p/append nil \"bad\")))
(p/suffix nil)
(subs (:n (update {} :n p/bump)) 0)")]
    (doseq [files [[client provider] [provider client]] strict? [false true]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil strict?}))]
        (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP2554"] [11 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
        (is (every? #(= "client.clj" (:file %)) issues))))))

(deftest unstable-fnil-roots-do-not-prove-a-result
  (doseq [source ["(def ^:dynamic *f* (fnil inc 0)) (subs (*f* nil) 0)"
                  "(def f (fnil inc 0)) (def f str) (subs (f nil) 0)"
                  "(def f (fnil inc 0)) (alter-var-root #'f (constantly str)) (subs (f nil) 0)"
                  "(def f (fnil inc 0)) (with-redefs [f str] (subs (f nil) 0))"
                  "(def f (fnil inc 0)) (with-redefs [fnil str] (subs (f nil) 0))"
                  "(def f (fnil inc 0)) (with-redefs [inc str] (subs (f nil) 0))"
                  "(def f (fnil inc (rand-int 1))) (subs (f nil) 0)"]]
    (is (= ["TSP210-01"] (codes (checked source))) source)))

(deftest callback-results-keep-a-single-proved-cause
  (let [issues (:diagnostics (checked "(def bump (fnil inc 0))
(defn f [x] (inc (bump x)))
(inc (bump \"bad\"))
(inc (bump nil))
(inc ((fnil inc \"bad\") nil))
(inc ((fnil + 0 0) a b))
(inc ((fnil + 0 0) 1 b))
((partial (fnil + 0 0) 1) \"bad\")"))
        summary (mapv (fn [{:keys [pos code unknown-origin]}]
                        [(:row pos) (:col pos) code (:reason unknown-origin) (get-in unknown-origin [:pos :col])])
                      issues)]
    (is (= [[3 18 "TSP210-01" :untyped-parameter 10]
            [3 24 "TSP210-01" :untyped-parameter 10]
            [4 6 "TSP210-01" :callback-argument-mismatch 12]
            [4 12 "TSP2345" nil nil]
            [6 6 "TSP210-01" :callback-argument-mismatch 6]
            [6 6 "TSP2345" nil nil]
            [7 6 "TSP210-01" nil nil]
            [7 20 "TSP210-01" :unresolved-value 20]
            [7 22 "TSP210-01" :unresolved-value 22]
            [8 6 "TSP210-01" :unresolved-value 22]
            [8 22 "TSP210-01" :unresolved-value 22]
            [9 27 "TSP2345" nil nil]]
           summary))))

(deftest fnil-checks-later-arguments-after-an-unproved-input
  (let [result (checked "(def choose (fnil min 0 0))
(defn f [a b] (inc (choose a b)))
(defn g [a] (choose a \"oops\"))
(defn h [a] (inc (choose a a)))
(choose \"a\" \"b\")
(choose nil 2)
((fnil + 0 0) 1 \"bad\" :bad)")
        rows (group-by (comp :row :pos) (:diagnostics result))]
    (is (= [nil "a" "b"] (mapv #(get-in % [:unknown-origin :symbol]) (rows 3))))
    (is (= ["TSP210-01" "TSP2345"] (mapv :code (rows 4))))
    (is (= ["a" "a" "a"] (mapv #(get-in % [:unknown-origin :symbol]) (rows 5))))
    (is (= [9 13] (mapv (comp :col :pos) (rows 6))))
    (is (nil? (rows 7)))
    (is (= [17 23] (mapv (comp :col :pos) (rows 8))))))

(deftest stable-combinators-preserve-projections-and-captures-across-files
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(def source-node (comp :table :lhs))
(def add-slot (partial assoc {} :n))
(def bump-count (clojure.core/comp clojure.core/inc count))
(def suffix (partial subs \"hello\"))
(def section (partial get {:id 1 :name \"a\"}))
(def fallback (partial :key {}))")
        client (parse/parse-string "client.clj" "(ns client (:require [provider :as p]))
(inc (p/source-node {:lhs {:table 1}}))
(inc (:n (p/add-slot 2)))
(inc (p/bump-count [1 2]))
(subs (p/suffix 1) 0)
(inc (p/section :id))
(inc (p/fallback 2))
(inc (apply p/source-node [{:lhs {:table \"a\"}}]))
(inc (:n (p/add-slot \"x\")))
(subs (p/bump-count [1 2]) 0)
(p/suffix :kw)
(inc (p/section :name))
(inc (p/fallback \"bad\"))
(p/suffix)")]
    (doseq [files [[client provider] [provider client]] strict? [false true]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil strict?}))]
        (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"]
                [12 "TSP2345"] [13 "TSP2345"] [14 "TSP2554"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
        (is (every? #(= "client.clj" (:file %)) issues))
        (is (= 11 (get-in issues [3 :pos :col])))))))

(deftest unstable-combinators-cannot-prove-a-call
  (let [issues (:diagnostics (checked "(def f (comp inc count)) (with-redefs [count str] (subs (f []) 0))"))]
    (is (= [[18 "TSP210-01"] [57 "TSP210-01"]] (mapv (juxt (comp :col :pos) :code) issues))))
  (doseq [source ["(def ^:dynamic *f* (comp inc count)) (subs (*f* []) 0)"
                  "(def f (partial + 1)) (def f str) (subs (f 2) 0)"
                  "(def f (partial + 1)) (with-redefs [+ str] (subs (f 2) 0))"
                  "(def f (partial + 1)) (with-redefs [partial str] (subs (f 2) 0))"
                  "(def f (partial subs \"abc\")) (with-redefs [subs count] (inc (f 2)))"
                  "(def f (comp inc count)) (with-redefs [comp str] (subs (f []) 0))"
                  "(def f (partial + (rand-int 1))) (subs (f 1) 0)"]]
    (is (= ["TSP210-01"] (codes (checked source))) source)))

(deftest unhinted-parameter-returns-follow-the-actual-argument
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(defn pass [x] x)
(defn choose ([x] x) ([_ x] x))
(defn ^:dynamic maybe [x] x)
(defn replaced [x] x)
(defn unpack [[x]] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [provider :as p]))
(inc (p/pass 5))
(inc (p/choose :a 5))
(inc (apply p/choose [:a 5]))
(inc ((partial p/choose :a) 5))
(inc ((comp p/pass inc) 5))
(inc (:n (p/pass {:n 5})))
(if (p/pass false) (inc :bad) 1)
(inc (p/choose \"bad\"))
(inc (p/choose 5 \"bad\"))
(inc (apply p/choose [5 \"bad\"]))
(inc ((partial p/choose 5) \"bad\"))
(inc ((comp p/pass str) 5))
(inc (:n (p/pass {:n \"bad\"})))
(nth (p/pass [1 2]) 2)
(inc (p/maybe \"bad\"))
(with-redefs [p/replaced (constantly 1)] (inc (p/replaced \"bad\")))
(inc (p/unpack [5]))
(inc (p/unpack [\"bad\"]))")]
    (doseq [files [[provider client] [client provider]] strict? [false true]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil strict?}))]
        (is (= [[9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"]
                [13 "TSP2345"] [14 "TSP2345"] [15 "TSP330-02"]
                [16 "TSP210-01"] [17 "TSP210-01"] [19 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest guarded-parameter-returns-preserve-values-and-falsy-branches
  (let [good (parse/parse-string "ok.clj" "(ns ok)
(defn some-id [x] (when (some? x) x))
(defn unless-nil [x] (when-not (nil? x) x))
(defn truthy [x] (when x x))
(defn items [xs] (when (seq xs) xs))
(defn filled [xs] (when-not (empty? xs) xs))
(inc (some-id 1))
(inc (unless-nil 1))
(inc (truthy 1))
(inc (first (items [1])))
(inc (first (filled [1])))
(if (nil? (some-id false)) (inc \"bad\") 1)
(if (nil? (unless-nil false)) (inc \"bad\") 1)
(if (nil? (truthy false)) 1 (inc \"bad\"))
(if (nil? (filled [])) 1 (inc \"bad\"))
(if (nil? (items [])) 1 (inc \"bad\"))
(inc ((comp first filled) [2]))
(defn only-strings [x] (when (string? x) x))
(when-some [s (only-strings 1)] (subs s 0))
(defn constant [x] (when false x))
(if (nil? (constant 1)) 1 (inc :bad))")
        bad (parse/parse-string "bad.clj" "(ns bad)
(defn some-id [x] (when (some? x) x))
(defn unless-nil [x] (when-not (nil? x) x))
(defn truthy [x] (when x x))
(defn items [xs] (when (seq xs) xs))
(defn filled [xs] (when-not (empty? xs) xs))
(inc (some-id \"a\"))
(inc (unless-nil \"a\"))
(inc (truthy \"a\"))
(inc (first (items [\"a\"])))
(inc (first (filled [\"a\"])))
(if (nil? (some-id false)) 1 (inc \"bad\"))
(if (nil? (unless-nil false)) 1 (inc \"bad\"))
(if (nil? (truthy false)) (inc \"bad\") 1)
(if (nil? (filled [])) (inc \"bad\") 1)
(if (nil? (items [])) (inc \"bad\") 1)
(inc ((comp first filled) [\"s\"]))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [good bad] {:strict-nil strict?}))]
        (is (= (mapv #(vector "bad.clj" % "TSP2345") (range 7 18))
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest opaque-conditions-do-not-turn-unreachable-values-into-errors
  (let [file (parse/parse-string "opaque.clj" "(ns opaque)
(defn shadow [empty? x] (when-not (empty? x) x))
(defn optional [pred x] (when (pred x) x))
(when-some [v (shadow (constantly true) [\"a\"])] (inc (first v)))
(when-some [v (optional number? \"a\")] (inc v))")]
    (doseq [strict? [false true]]
      (is (= [[4 "TSP210-01"] [5 "TSP210-01"]]
             (mapv (juxt (comp :row :pos) :code)
                   (:diagnostics (check/check-files [file] {:strict-nil strict?}))))))))

(deftest checked-emptiness-predicates-preserve-caller-collections
  (let [file (parse/parse-string "items.clj" "(ns items (:import [java.util List]))
(defn vacant [xs] (if (instance? List xs) (.isEmpty ^List xs) (= (count xs) 0)))
(defn items [xs] (when-not (vacant xs) xs))
(defn zero-size [xs] (zero? (count xs)))
(defn filled [xs] (when-not (zero-size xs) xs))
(inc (first (items [1])))
(inc (first (items [\"s\"])))
(if (nil? (items [])) 1 (inc :bad))
(if (nil? (items [])) (inc :bad) 1)
(inc ((comp first filled) [1]))
(inc ((comp first filled) [\"s\"]))
(if (nil? (filled nil)) 1 (inc :bad))
(if (nil? (filled nil)) (inc :bad) 1)
(defn anything [xs] (some? xs))
(defn other [xs] (when-not (anything xs) xs))
(when-some [v (other [\"s\"])] (inc (first v)))
(defn present [xs] (when (seq xs) xs))
(present 42)")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [[2 "TSP210-01"] [4 "TSP210-01"]
                [7 "TSP2345"] [9 "TSP2345"] [11 "TSP2345"] [13 "TSP2345"]
                [18 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (re-find #"items/present cannot sequence 42" (:message (last issues))))))))

(deftest parameter-lookups-preserve-keys-paths-and-defaults
  (let [lib (parse/parse-string "lib.clj" "(ns lib)
(defn read-id [row] (:id row))
(defn read-value [_ row] (get row :value))
(defn nested [row] (:id (:user row)))
(defn path [row k fallback] (get-in row [:user k] fallback))
(defn label [row] (get row :label \"Unknown\"))
(defn second-item [items] (get items 1))
(defn by-key [row k] (get row k))
(defn threaded [row] (-> row :user :id))
(defn default-id [row fallback] (:id row fallback))")
        app (parse/parse-string "app.clj" "(ns app (:require [lib :as l]))
(inc (l/read-id {:id 5}))
(inc (l/read-id {:id \"bad\"}))
(inc ((partial l/read-value nil) {:value 5}))
(inc ((partial l/read-value nil) {:value \"bad\"}))
(inc (l/nested {:user {:id 5}}))
(inc (l/nested {:user {:id \"bad\"}}))
(inc (l/path {} :id 1))
(inc (l/path {:user {:id nil}} :id 1))
(subs (l/label {}) 0)
(subs (l/label {:label 5}) 0)
(inc (l/second-item [\"s\" 1]))
(inc (l/second-item [1 \"s\"]))
(inc (l/by-key {:a 1} :a))
(inc (l/by-key {:a \"s\"} :a))
(inc (l/threaded {:user {:id 5}}))
(inc (l/threaded {:user {:id \"bad\"}}))
(inc (apply l/read-id [{:id 1}]))
(inc (apply l/read-id [{}]))
(inc ((comp l/read-id :user) {:user {:id 1}}))
(inc ((comp l/read-id :user) {:user {:id \"s\"}}))
(inc (l/default-id {} 1))
(inc (l/default-id {:id false} 1))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [app lib] {:strict-nil strict?}))]
        (is (= (mapv #(vector "app.clj" % (if (#{9 19} %) "TSP2531" "TSP2345")) (range 3 24 2))
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest parameter-lookups-require-stable-unhinted-definitions
  (let [file (parse/parse-string "reject.clj" "(ns reject)
(defn shadow [get row] (get row :id))
(defn changed [row] (:id row))
(defn declared {:t/sig '[any? :-> t/unknown]} [row] (:id row))
(defn ^:dynamic *read-id* [row] (:id row))
(inc (shadow (constantly 1) {:id \"s\"}))
(with-redefs [changed (constantly 1)] (inc (changed {:id \"s\"})))
(inc (declared {:id \"s\"}))
(inc (*read-id* {:id \"s\"}))")]
    (is (= (mapv #(vector % "TSP210-01") (range 6 10))
           (mapv (juxt (comp :row :pos) :code) (:diagnostics (check/check-files [file] {})))))))

(deftest literal-map-wrappers-retain-argument-types
  (let [lib (parse/parse-string "lib.clj" "(ns lib)
(defn box [x] {:value x})
(defn named [n x] {:name n :value x :kind :example})
(defn twice [x] {:left x :right x})
(defn flipped [x y] {:left y :right x})")
        app (parse/parse-string "app.clj" "(ns app (:require [lib :as l]))
(inc (:value (l/box 1)))
(inc (:value (l/box \"s\")))
(inc (:left (l/flipped \"s\" 1)))
(inc (:right (l/flipped \"s\" 1)))
(inc (:left (l/twice 1)))
(inc (:right (l/twice \"s\")))
(inc ((comp :value l/box) 1))
(inc ((comp :value l/box) \"s\"))
(inc (:value (apply l/box [1])))
(inc (:value (apply l/box [nil])))
(inc (:value ((partial l/named \"s\") 1)))
(inc (:value ((partial l/named 1) \"s\")))
(inc (:value (:value (l/box (l/box 1)))))
(inc (:value (:value (l/box (l/box \"s\")))))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [app lib] {:strict-nil strict?}))]
        (is (= (mapv #(vector "app.clj" % (if (= 11 %) "TSP2531" "TSP2345")) (range 3 16 2))
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest map-wrappers-fall-back-for-indirect-and-unstable-values
  (is (= (repeat 4 "TSP210-01")
         (codes (checked "(defn indirect [{:keys [x]}] {:value x})
(defn changed [x] {:value x})
(defn ^:dynamic *dynamic-box* [x] {:value x})
(defn qualified [x] {::value x})
(inc (:value (indirect {:x \"s\"})))
(with-redefs [changed (constantly {:value 1})] (inc (:value (changed \"s\"))))
(inc (:value (*dynamic-box* \"s\")))
(inc (::value (qualified \"s\")))")))))

(deftest vector-wrappers-preserve-individual-slots-and-element-type
  (let [lib (parse/parse-string "lib.clj" "(ns lib)
(defn box [x] [x])
(defn named [n x] [:ok n x])
(defn twice [x] [x x])
(defn flipped [x y] [y x])")
        app (parse/parse-string "app.clj" "(ns app (:require [lib :as l]))
(inc (first (l/box 1)))
(inc (first (l/box \"s\")))
(inc (first (l/flipped \"s\" 1)))
(inc (second (l/flipped \"s\" 1)))
(inc (last (l/twice 1)))
(inc (last (l/twice nil)))
(inc ((comp first l/box) 1))
(inc ((comp first l/box) \"s\"))
(inc (first (apply l/box [1])))
(inc (first (apply l/box [nil])))
(inc (nth ((partial l/named \"s\") 1) 2))
(inc (nth ((partial l/named 1) \"s\") 2))
(let [[a b] (l/flipped \"s\" 1)] (inc a))
(let [[a b] (l/flipped \"s\" 1)] (inc b))
(mapv inc (l/twice 1))
(mapv inc (l/twice \"s\"))")]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [app lib] {:strict-nil strict?}))]
        (is (= (mapv #(vector "app.clj" % (if (#{7 11} %) "TSP2531" "TSP2345")) (range 3 18 2))
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest vector-wrappers-skip-unstable-and-transformed-values
  (is (= (repeat 4 "TSP210-01")
         (codes (checked "(defn indirect [[x]] [x])
(defn changed [x] [x])
(defn ^:dynamic *dynamic-box* [x] [x])
(defn wide [x] [x x x x x x x x x])
(inc (first (indirect [\"s\"])))
(with-redefs [changed (constantly [1])] (inc (first (changed \"s\"))))
(inc (first (*dynamic-box* \"s\")))
(inc (first (wide \"s\")))")))))

(deftest directly-returned-destructured-fields-keep-the-callers-type
  (let [lib (parse/parse-string "lib.clj" "(ns lib)
(defn read-id [{:keys [id]}] id)
(defn renamed [{x :id}] x)
(defn qualified [{:user/keys [id]}] id)
(defn label [{:strs [label]}] label)
(defn again [p {:keys [id] :as m}] id)
(defn second-entry [[_ x]] x)
(defn defaulted [{:keys [id] :or {id 1}}] id)")
        app (parse/parse-string "app.clj" "(ns app (:require [lib :as l]))
(inc (l/read-id {:id 1}))
(inc (l/read-id {:id \"s\"}))
(inc (l/renamed {:id 1}))
(inc (l/renamed {:id \"s\"}))
(inc (l/qualified {:user/id 1}))
(inc (l/qualified {:user/id \"s\"}))
(inc (l/label {\"label\" 1}))
(inc (l/label {\"label\" \"s\"}))
(inc ((partial l/again nil) {:id 1}))
(inc ((partial l/again nil) {:id \"s\"}))
(inc (l/second-entry [\"s\" 1]))
(inc (l/second-entry [1 \"s\"]))
(inc (l/defaulted {}))
(inc (l/defaulted {:id nil}))
(inc (l/second-entry (list \"s\" 1)))
(inc (l/second-entry [1]))
(inc (apply l/read-id [{:id 1}]))
(inc (apply l/read-id [{}]))")]
    (doseq [strict? [false true] version ["1.12" "1.13.0-alpha11"]]
      (let [issues (:diagnostics (check/check-files [app lib] {:strict-nil strict? :clojure version}))]
        (is (= (mapv #(vector "app.clj" % (if (>= % 15) "TSP2531" "TSP2345")) (range 3 20 2))
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest destructured-results-require-unambiguous-inputs
  (is (= (repeat 4 "TSP210-01")
         (codes (checked "(defn calculated [{:keys [id] :or {id (identity 1)}}] id)
(defn changed [{:keys [id]}] id)
(defn ^:dynamic *read-id* [{:keys [id]}] id)
(defn rest-value [[x & more]] x)
(inc (calculated {}))
(with-redefs [changed (constantly 1)] (inc (changed {:id \"s\"})))
(inc (*read-id* {:id \"s\"}))
(inc (rest-value [\"s\"]))")))))

(deftest list-as-a-value-preserves-positions
  (let [source "(defn read-id [{:keys [id]}] id)
(inc ((comp read-id list) {:id 1}))
(inc ((comp read-id list) {:id \"s\"}))
(inc ((comp read-id list) :id 1))
(inc ((comp read-id list) :id \"s\"))
(inc ((comp first list) 1 \"tag\"))
(inc ((comp first list) \"s\" 1))
(inc (second ((partial list \"tag\") 1)))
(inc (second ((partial list \"tag\") nil)))
(let [make list] (inc (first (make 1))))
(let [make list] (inc (first (make \"s\"))))
(inc (apply (comp second list) [\"tag\" 1]))
(inc (apply (comp second list) [\"tag\" \"s\"]))
(inc (first ((comp list identity) 1)))
(inc (first ((comp list identity) \"s\")))"
        issues (:diagnostics (checked source))]
    (is (= (mapv #(vector % (if (= % 10) "TSP2531" "TSP2345")) (range 4 17 2))
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (empty? (codes (checked "(let [list (constantly [1])] (inc (first (list \"s\"))))")))))

(deftest mapping-constructors-retains-row-and-column-order
  (doseq [constructor ["list" "vector"]
          expression ["(map %s [1 \"s\"])" "(mapv %s [1 \"s\"])"
                      "(sequence (map %s) [1 \"s\"])" "(into [] (map %s) [1 \"s\"])"]]
    (let [rows (format expression constructor)
          issues (:diagnostics (checked (str "(inc (ffirst " rows "))\n(inc (first (second " rows ")))")))]
      (is (= [[3 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str [rows issues]))))
  (let [issues (:diagnostics (checked "(inc (second (first (mapv list [\"tag\" 1 2] [1 \"s\"]))))
(inc (second (second (mapv list [\"tag\" 1 2] [1 \"s\"]))))
(nth (mapv vector [1 2 3] [1 2]) 2)"))]
    (is (= [[3 "TSP2345"] [4 "TSP330-02"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest mapping-small-ordered-maps-preserves-each-field
  (doseq [f [":id" "read-id" "pick-id" "#(:id %)" "(comp :id identity)"]
          expression ["(map %s [{:id 1} {:id \"x\"}])" "(mapv %s [{:id 1} {:id \"x\"}])"
                      "(sequence (map %s) [{:id 1} {:id \"x\"}])" "(into [] (map %s) [{:id 1} {:id \"x\"}])"]]
    (let [items (format expression f)
          issues (:diagnostics (checked (str "(defn read-id [row] (:id row))\n"
                                             "(defn pick-id [{:keys [id]}] id)\n"
                                             "(inc (first " items "))\n(inc (second " items "))")))]
      (is (= [[5 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str [items issues]))
      (is (re-find #"\"x\"" (str (:message (first issues)))))))
  (let [issues (:diagnostics (checked "(inc (first (mapv :id [{:id 1} {}])))
(inc (second (mapv :id [{:id 1} {}])))
(inc (first (map :id [{:id nil} {:id 1}])))
(inc (second (map :id [{:id nil} {:id 1}])))"))]
    (is (= [3 4] (mapv (comp :row :pos) issues)) (pr-str issues))))

(deftest inferred-choices-select-arguments-and-literals-by-clojure-truth
  (let [lib (parse/parse-string "lib.clj" "(ns lib)
(defn choose [p x y] (if p x y))
(defn pick [p x] (if-not p x 1))
(defn alone [p x] (if p x))
(defn fallback [x] (if x x 1))
(defn label [p] (if p \"label\" 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [lib :as l]))
(inc (l/choose 0 2 :bad))
(inc (l/choose false 2 :bad))
(inc (apply l/choose [nil :bad 2]))
(inc (apply l/choose [[] :bad 2]))
(inc ((partial l/choose :yes) 1 :bad))
(inc ((partial l/choose nil) 1 :bad))
((comp inc l/choose) nil :bad 1)
((comp inc l/choose) {} :bad 1)
(inc (l/pick true nil))
(inc (l/pick false nil))
(inc (l/alone true 1))
(inc (l/alone nil 1))
(inc (l/fallback false))
(inc (l/fallback :bad))
(inc (l/label false))
(inc (l/label true))
(defn opaque [p] (inc (l/choose p 1 2)))
(defn partial-result [p] (inc (l/choose p 1 :bad)))")]
    (doseq [files [[lib client] [client lib]] strict? [false true]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil strict?}))]
        (is (= [[3 "TSP2345"] [5 "TSP2345"] [7 "TSP2345"] [9 "TSP2345"]
                [11 "TSP2531"] [13 "TSP2531"] [15 "TSP2345"] [17 "TSP2345"] [19 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest conditional-parameter-results-require-a-stable-definition-and-plain-operands
  (let [source "(defn ^:dynamic choose [p x y] (if p x y))
(defn changed [p x y] (if p x y))
(defn tested [f p x y] (if (f p) x y))
(defn nested [p x y] (if p (first x) (first y)))
(inc (choose true :bad 1))
(with-redefs [changed (constantly 1)] (inc (changed true :bad 1)))
(inc (tested not true :bad 1))
(inc (nested false [:bad] [1]))"
        issues (:diagnostics (checked source))]
    (is (= (repeat 4 "TSP210-01") (map :code issues)) (pr-str issues))))

(deftest and-or-helpers-return-the-first-stopping-value-or-the-last-operand
  (let [lib (parse/parse-string "lib.clj" "(ns lib)
(defn fallback [x] (or x 2))
(defn pick [x y z] (or x y z))
(defn gate [x y z] (and x y z))
(defn last-value [x] (or nil false x))")
        client (parse/parse-string "client.clj" "(ns client (:require [lib :as l]))
(inc (l/fallback false))
(inc (l/fallback \"\"))
(inc (l/pick 0 false nil))
(inc (l/pick [] 1 nil))
(inc (apply l/pick [false nil 2]))
(inc (apply l/pick [false nil nil]))
(inc ((partial l/gate {}) \"\" 1))
(inc ((partial l/gate {}) false 1))
((comp inc l/fallback) nil)
((comp inc l/fallback) :wrong)
(inc (l/gate [] 0 1))
(inc (l/gate nil 0 1))
(inc (l/last-value 1))
(inc (l/last-value :bad))
(defn caller [x] (inc (l/pick false x nil)))")]
    (doseq [files [[lib client] [client lib]] strict? [false true]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil strict?}))]
        (is (= [[3 "TSP2345"] [5 "TSP2345"] [7 "TSP2531"] [9 "TSP2345"] [11 "TSP2345"]
                [13 "TSP2531"] [15 "TSP2345"] [16 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
        (is (= {:reason :untyped-parameter :file "client.clj" :symbol "x"}
               (select-keys (:unknown-origin (last issues)) [:reason :file :symbol])))))))

(deftest short-circuit-helper-results-require-plain-values-and-stable-roots
  (let [source "(defn ^:dynamic fallback [x] (or x 1))
(defn replaced [x] (or x 1))
(defn through [f x] (or (f x) 1))
(defn gated [x] (and x (first x)))
(inc (fallback :wrong))
(with-redefs [replaced (constantly 1)] (inc (replaced :wrong)))
(inc (through (constantly 1) :wrong))
(inc (gated [1]))"]
    (is (= (repeat 4 "TSP210-01") (codes (checked source))))))

(deftest conditional-return-predicates-distinguish-nil-from-false
  (let [lib (parse/parse-string "lib.clj" "(ns lib)
(defn fallback [x d] (if (nil? x) d x))
(defn branch [p x y] (if (some? p) x y))
(defn num [x] (if-not (number? x) 0 x))
(defn text [x] (if (string? x) x 1))
(defn invert [p] (if-not (nil? p) :present 1))
(defn fixed [x] (if-not (some? x) 1 x))")
        app (parse/parse-string "app.clj" "(ns app (:require [lib :as l]))
(inc (l/fallback nil 1))
(inc (l/fallback false 1))
(inc (apply l/fallback [0 :no]))
(inc (apply l/fallback [nil :no]))
(inc ((partial l/branch nil) :no 1))
(inc ((partial l/branch false) :no 1))
((comp inc l/fixed) nil)
((comp inc l/fixed) false)
(inc (l/text :no))
(inc (l/text \"no\"))
(inc (l/invert nil))
(inc (l/invert false))
(defn from-number [v] (inc (l/num v)))
(defn maybe [v] (inc (l/fallback (when v 1) 2)))")]
    (doseq [files [[lib app] [app lib]] strict? [false true]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil strict?}))]
        (is (= (mapv #(vector % "TSP2345") [3 5 7 9 11 13])
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))))

(deftest conditional-return-predicates-skip-shadowed-and-rebound-operators
  (let [source "(defn shadowed [nil? x y] (if (nil? x) x y))
(defn rebound [x y] (if (some? x) x y))
(inc (shadowed (constantly false) nil 1))
(with-redefs [some? (constantly false)] (inc (rebound :bad 1)))"
        issues (:diagnostics (checked source))]
    (is (= ["TSP210-01" "TSP210-01"] (mapv :code issues)) (pr-str issues))))

(deftest predicate-choices-use-concrete-collection-and-integer-values
  (let [source "(defn by-map [x] (if (map? x) x 1))
(defn by-vector [x] (if (vector? x) x 1))
(defn by-integer [x] (if (integer? x) 1 :bad))
(inc (by-map []))
(inc (by-map {}))
(inc (apply by-vector [{}]))
(inc (apply by-vector [[]]))
((comp inc by-integer) 22N)
((comp inc by-integer) 1/2)
(inc (by-map #{:k}))
(inc (by-integer #{}))"
        issues (:diagnostics (checked source))]
    (is (= (mapv #(vector % "TSP2345") [6 8 10 12])
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest conditional-bindings-only-shadow-the-then-branch
  (let [source "(defn fallback [x d] (if-some [v x] v d))
(defn choose [x d] (if-let [v x] v d))
(defn shadow [x d] (if-let [d x] d d))
(defn present [x y] (when-some [k x] y))
(defn nonfalse [x] (when-let [k x] k))
(inc (fallback nil 1))
(inc (fallback false 1))
(inc (apply choose [false 2]))
(inc (apply choose [false :bad]))
(inc (shadow 1 :bad))
(inc (shadow :bad 1))
(inc (shadow nil 1))
(inc (shadow nil :bad))
(inc (present false 2))
(inc (present false :bad))
((comp inc nonfalse) 1)
(inc (nonfalse false))"
        issues (:diagnostics (checked source))]
    (is (= (conj (mapv #(vector % "TSP2345") [8 10 12 14 16]) [18 "TSP2531"])
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest binding-choices-reject-destructuring-and-shadowed-operators
  (let [source "(defn pick [x d] (if-let [[v] x] v d))
(defn with-shadow [if-some x] (if-some [x x] x 1))
(inc (pick [:bad] 1))
(inc (with-shadow (constantly 1) :bad))"
        issues (:diagnostics (checked source))]
    (is (= ["TSP210-01" "TSP210-01"] (mapv :code issues)) (pr-str issues))))

(deftest single-signature-calls-keep-errors-and-trust-at-their-sites
  (let [source "(defn twice {:t/sig '[int? :-> int?]} [x] (+ x x))
(inc (twice 2))
(inc (twice :wrong))
(inc (apply twice [1]))
(inc (apply twice [:wrong]))
((comp inc twice) 1)
((comp inc twice) :wrong)
(map twice [1 2])
(map twice [1 :wrong])
(twice #_(t/cast int?) :trusted)
(twice #_(t/any \"interop\") :unchecked)
(twice)"
        result (checked source)]
    (is (= (conj (mapv #(vector % "TSP2345") [4 6 8 10]) [13 "TSP2554"])
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result))))
    (is (= {:any 1 :cast 1 :ignore 0} (:trust result)))))

(deftest field-defaults-distinguish-absence-nil-false-and-zero
  (let [source "(defn fallback [r d] (or (:value r) d))
(defn some-value [r d] (if-some [v (get r :value)] v d))
(defn choose [r d] (if-let [v (get-in r [:inner :value])] v d))
(defn gated [r] (and (:enabled r) (:value r)))
(defn other [r] (or (:first r) (:second r) 0))
(defn original [r] (if-let [x (:value r)] r 1))
(inc (fallback {:value false} 1))
(inc (fallback {:value :bad} 1))
(inc (some-value {:value nil} 1))
(inc (some-value {:value false} 1))
(inc (apply choose [{:inner {:value 0}} :bad]))
(inc (apply choose [{:inner {:value false}} :bad]))
((comp inc gated) {:enabled 0 :value 1})
((comp inc gated) {:enabled false :value 1})
(inc (other {}))
(inc (other {:first nil :second :bad}))
(inc (original {:value false}))
(inc (original {:value 1}))"
        issues (:diagnostics (checked source))]
    (is (= (mapv #(vector % "TSP2345") [9 11 13 15 17 19])
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest conditional-reads-skip-shadowed-lookups-and-bodies-with-effects
  (let [source "(defn shadowed [get row] (or (get row :v) 0))
(defn changed [row] (if-let [x (get row :v)] x 0))
(defn noisy [row] (or (do (println row) (:v row)) 1))
(inc (shadowed (constantly :bad) {:v 1}))
(with-redefs [get (constantly :bad)] (inc (changed {:v 1})))
(inc (noisy {:v :bad}))"]
    (is (= ["TSP210-01" "TSP210-01" "TSP210-01"] (codes (checked source))))))

(deftest field-tests-and-branch-lookups-use-the-callers-arguments
  (let [lib (parse/parse-string "lib.clj" "(ns lib)
(defn choose [r] (if (:flag r) (:a r) (:b r)))
(defn prefer [r] (if-not (nil? (get r :a)) (get r :a) 0))
(defn suffix [r k] (if (integer? (get r k)) (get r k) (:default r)))
(defn enabled [r] (when (get-in r [:settings :enabled]) (-> r :settings :v)))
(defn absent [r] (when-not (:off r) (:v r)))
(defn either [p r] (if p (:x r) (:y r)))")
        client (parse/parse-string "client.clj" "(ns client (:require [lib :as l]))
(inc (l/choose {:flag 0 :a 1 :b :bad}))
(inc (l/choose {:flag nil :a 1 :b :bad}))
(inc (l/choose {:flag false :a :bad :b 2}))
(inc (l/choose {:flag 0 :a :bad :b 2}))
(inc (apply l/prefer [{:a nil}]))
(inc (apply l/prefer [{:a false}]))
((comp inc l/suffix) {:a false :default 1} :a)
((comp inc l/suffix) {:a false :default :bad} :a)
(inc ((partial l/suffix {:a 1 :default :bad}) :a))
(inc ((partial l/suffix {:a nil :default :bad}) :a))
(inc (l/enabled {:settings {:enabled true :v 1}}))
(inc (l/enabled {:settings {:enabled false :v 1}}))
(inc (l/absent {:off nil :v 1}))
(inc (l/absent {:off true :v 1}))
(inc (l/either true {:x 1 :y :bad}))
(inc (l/either false {:x 1 :y :bad}))")]
    (doseq [files [[lib client] [client lib]] strict? [false true]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil strict?}))]
        (is (= [[3 "TSP2345"] [5 "TSP2345"] [7 "TSP2345"] [9 "TSP2345"] [11 "TSP2345"]
                [13 "TSP2531"] [15 "TSP2531"] [17 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))))

(deftest field-choices-respect-shadowing-and-extra-body-forms
  (let [source "(defn shadow [get r] (if (get r :a) (:a r) (:b r)))
(defn hide [r] (if-let [r (:child r)] (:a r) 1))
(defn many [r] (when (:flag r) (:a r) (:b r)))
(defn changed [r] (if (:flag r) (get r :a) 0))
(inc (shadow (constantly false) {:a :bad :b 1}))
(inc (hide {:child {:a 1} :a :bad}))
(inc (many {:flag true :a :bad :b 1}))
(with-redefs [get (constantly 1)] (inc (changed {:flag true :a :bad})))"]
    (is (= (repeat 4 "TSP210-01") (codes (checked source))))))

(deftest nested-map-literals-are-not-integers
  (let [source "(defn choose [r] (if (integer? (:v r)) (:v r) (:fallback r)))
(inc (choose {:v {} :fallback 1}))
(inc (choose {:v {} :fallback :bad}))
(let [k :v] (inc (choose {k {} :fallback 1})))
(let [k :v] (inc (choose {k {} :fallback :bad})))"
        issues (:diagnostics (checked source))]
    (is (= [[4 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest projected-positions-keep-order-through-field-reads-and-calls
  (let [source "(defn head [xs] (first xs))
(defn tail-val [xs] (last xs))
(defn another [xs] (second xs))
(defn nested [r] (first (:items r)))
(defn amount [xs] (:count (first xs)))
(defn endpoint [xs] (peek xs))
(inc (head [1 :bad]))
(inc (head []))
(inc (apply tail-val [[:bad 1]]))
(inc (apply tail-val [[1 :bad]]))
((comp inc another) [:bad 1])
((comp inc another) [1 :bad])
(inc (nested {:items [1 :bad]}))
(inc (nested {:items [:bad 1]}))
(inc (amount [{:count 1} {:count :bad}]))
(inc (amount [{:count :bad} {:count 1}]))
(inc (endpoint [:bad 1]))
(inc (endpoint [1 :bad]))
(inc (endpoint (list 1 :bad)))
(inc (endpoint (list :bad 1)))
(inc (peek '(1 :bad)))
(inc (peek '(:bad 1)))
(inc ((partial another) '(0 1)))
(inc ((partial another) '(0)))"
        issues (:diagnostics (checked source))]
    (is (= (concat [[9 "TSP2531"]] (map #(vector % "TSP2345") [11 13 15 17 19 21 23]) [[25 "TSP2531"]])
           (map (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest projected-positions-need-stable-operators-and-known-order
  (let [source "(defn shadow [first xs] (first xs))
(defn head [xs] (first xs))
(defn tail-val [xs] (last xs))
(defn endpoint [xs] (peek xs))
(inc (shadow (constantly 0) [:bad]))
(inc (head #{1 :bad}))
(inc (endpoint (map identity [:bad 1])))
(with-redefs [next (constantly nil)] (inc (tail-val [1 :bad])))"
        issues (:diagnostics (checked source))]
    (is (= (repeat 4 "TSP210-01") (map :code issues)) (pr-str issues))))

(deftest nth-helpers-use-the-index-and-only-default-for-absent-slots
  (let [source "(defn selected [row i d] (nth (:items row) i d))
(defn amount [xs] (:value (nth xs 1 nil) 0))
(defn direct [xs] (nth xs 1))
(inc (selected {:items [1 :bad]} 0 :bad))
(inc (selected {:items [1 :bad]} 1 0))
(inc (selected {:items [nil]} 0 1))
(inc (apply selected [{:items []} 2 1]))
(inc (apply selected [{:items []} 2 :bad]))
(inc ((partial selected {:items nil}) 1 0))
(inc ((partial selected {:items nil}) 1 :bad))
((comp inc amount) [{}])
((comp inc amount) [{} {:value :bad}])
(inc (direct '(0 1)))
(inc (direct '(0 :bad)))
(inc (selected {:items [1]} -1 :bad))"
        issues (:diagnostics (checked source))]
    (is (= [[6 "TSP2345"] [7 "TSP2531"] [9 "TSP2345"] [11 "TSP2345"]
            [13 "TSP2345"] [15 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest nth-helpers-need-a-stable-call-and-a-known-valid-read
  (let [source "(defn shadow [nth xs] (nth xs 1 0))
(defn direct [xs] (nth xs 1))
(defn selected [xs i] (nth xs i 0))
(inc (shadow (constantly 0) [0 :bad]))
(inc (direct []))
(inc (selected #{:bad} 0))
(inc (selected [:bad] 999999999999))
(with-redefs [nth (constantly 0)] (inc (selected [:bad] 0)))"
        issues (:diagnostics (checked source))]
    (is (= (repeat 5 "TSP210-01") (map :code issues)) (pr-str issues))))

(deftest returning-one-let-binding-preserves-the-initializer-at-calls
  (let [source "(defn field [row] (let [v (:v row)] v))
(defn plain [x] (let [x x] x))
(defn selected [xs] (let [y (nth xs 1 0)] y))
(defn fallback [row] (let [n (or (:v row) 0)] n))
(defn nested [row] (let [row (get-in row [:user :id])] row))
(inc (field {:v 1}))
(inc (field {:v nil}))
(inc (plain 1))
(inc (plain :bad))
(inc (apply selected [[0]]))
(inc (apply selected [[0 :bad]]))
(inc ((partial fallback) {:v false}))
(inc ((partial fallback) {:v :bad}))
((comp inc nested) {:user {:id 1}})
((comp inc nested) {:user {:id :bad}})"
        issues (:diagnostics (checked source))]
    (is (= [[8 "TSP2531"] [10 "TSP2345"] [12 "TSP2345"] [14 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest a-let-projection-needs-an-unmodified-single-binding
  (let [source "(defn other [x y] (let [v x] y))
(defn later [x y] (let [v x v y] v))
(defn changed [x] (let [v x] (str v)))
(inc (other :bad 1))
(inc (later :bad 1))
(inc (changed 1))"
        issues (:diagnostics (checked source))]
    (is (= [[5 "TSP210-01"] [6 "TSP210-01"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest conditional-field-reads-use-the-actual-step-and-skipped-value
  (let [source "(defn amount [x] (cond-> x (map? x) :amount))
(defn pick [x flag] (cond-> x flag (get :v 0)))
(defn nested [x] (cond-> x (map? x) (get-in [:a :b] 1)))
(defn lookup [k m flag] (cond->> k flag (get m)))
(defn last-slot [x] (cond->> x (map? x) :v))
(inc (amount {:amount 1}))
(inc (amount {:amount :bad}))
(inc (amount 1))
(inc (amount :bad))
(inc (pick {} true))
(inc (pick {:v nil} true))
(inc (apply pick [1 false]))
(inc (apply pick [{:v 1} false]))
((comp inc nested) {:a {}})
((comp inc nested) {:a {:b :bad}})
(inc (lookup :v {:v 1} true))
(inc (lookup :v {:v 1} false))
(inc ((partial last-slot) {:v 1}))
(inc ((partial last-slot) {:v :bad}))"
        issues (:diagnostics (checked source))]
    (is (= [[8 "TSP2345"] [10 "TSP2345"] [12 "TSP2531"] [14 "TSP2345"]
            [16 "TSP2345"] [18 "TSP2345"] [20 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest conditional-field-reads-require-stable-operators-and-one-step
  (let [source "(defn shadow [get x p] (cond-> x p (get :v)))
(defn opaque [map? x] (cond-> x (map? x) :v))
(defn twice [x p q] (cond-> x p :v q :nested))
(inc (shadow (constantly 1) {:v :bad} true))
(inc (opaque (constantly false) 1))
(inc (twice {:v {:nested 1}} true true))"
        issues (:diagnostics (checked source))]
    (is (= (repeat 3 "TSP210-01") (map :code issues)) (pr-str issues))))

(deftest threaded-map-keys-miss-only-proven-keyword-fields
  (let [source "(defn lookup [k m flag] (cond->> k flag (get m)))
(inc (get {:v 1} {} 0))
(inc (get {:v 1} {} :bad))
(inc (lookup {} {:v 1} true))
(inc (lookup :v {:v 1} true))
(inc (lookup {} {{} 1} true))
(inc (lookup {:a nil} {{:a nil} 1} true))
(inc (lookup {:a nil} {{:a nil} :bad} true))
(inc (lookup {:a nil} {{:b nil} 1} true))"
        issues (:diagnostics (checked source))]
    (is (= [[4 "TSP2345"] [5 "TSP2531"] [9 "TSP2345"] [10 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest complement-checks-forwarded-arguments-and-reverses-filter-branches
  (let [r (checked "((complement :ok) {:ok false})
((complement :ok) {:ok 1})
(mapv inc (remove (complement number?) [1 :x]))
(mapv inc (filter (complement nil?) [1 nil]))
(mapv inc (filter (complement number?) [1 :x]))
((complement inc) :oops)
((complement inc))
((apply complement [inc]) :oops)
(let [negate complement] ((negate +) 1 2 :oops))
(inc ((complement nil?) 1))
(complement 42)
(let [complement constantly] ((complement 1) :x))")]
    (is (= ["true" "false"] (mapv #(main/type-at r "composition.clj" % 1) [2 3])))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"] [9 "TSP2345"]
            [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest every-pred-checks-only-reachable-calls-and-narrows-each-argument
  (let [r (checked "((every-pred inc))
((every-pred number? inc) :oops)
((every-pred :ok inc) {:ok false})
((every-pred number? pos?) 1 2 :oops)
(defn valid {:t/sig '[(s/nilable number?) :-> boolean?]} [x] ((every-pred some? pos?) x))
((every-pred inc) 1 :oops)
((apply every-pred [inc]) :oops)
(let [both every-pred] ((both some? inc) 1 2 3 :oops))
(every-pred 42)
(every-pred)
(inc ((every-pred string?) 1))")]
    (is (= ["true" "false" "false" "false"]
           (mapv #(main/type-at r "composition.clj" % 1) [2 3 4 5])))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"]
            [11 "TSP2554"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest composed-predicates-keep-branch-facts-through-local-bindings
  (let [r (checked "(defn direct {:t/sig '[(s/nilable number?) :-> number?]} [x]
  (if ((complement nil?) x) (inc x) 0))
(defn saved {:t/sig '[(s/nilable number?) :-> number?]} [x]
  (let [p (complement some?)] (if (p x) 0 (inc x))))
(let [p (complement nil?)] (mapv inc (filter p [1 nil])))
(let [p (every-pred some? number?)] (mapv inc (filter p [1 nil :oops])))
((every-pred (complement nil?) inc) nil)
(let [p (complement nil?)] (mapv inc (remove p [1 nil])))
(defn wrong {:t/sig '[(s/nilable number?) :-> number?]} [x]
  (let [p (complement some?)] (if (p x) (inc x) 0)))")]
    (is (= "false" (main/type-at r "composition.clj" 8 1)))
    (is (= [[9 "TSP2531"] [11 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest predicate-roots-preserve-results-and-refinements-across-files
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(def present? (clojure.core/complement nil?))
(def positive? (every-pred number? pos?))
(def pick (some-fn :a :b))")
        client (parse/parse-string "client.clj" "(ns client (:require [provider :as p] [clojure.spec.alpha :as s]))
(mapv inc (filter p/present? [nil 1]))
(mapv inc (filter p/positive? [1 :bad]))
(defn read-n {:t/sig '[(s/nilable number?) :-> number?]} [x]
  (if (p/present? x) (inc x) 0))
(inc (p/pick {:a 1 :b :bad}))
(inc (p/pick {:a false :b :bad}))
(inc (p/present? nil))
(inc (p/positive? 1))")]
    (doseq [files [[client provider] [provider client]]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil true}))]
        (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
        (is (every? #(= "client.clj" (:file %)) issues))))))

(deftest unstable-predicate-roots-do-not-prove-a-result
  (doseq [source ["(def ^:dynamic *p* (complement nil?)) (inc (*p* nil))"
                  "(def p (every-pred number? pos?)) (with-redefs [p identity] (inc (p 1)))"
                  "(def p (complement nil?)) (with-redefs [complement identity] (inc (p 1)))"
                  "(def p (some-fn :a :b)) (def p identity) (inc (p {:a :bad}))"]]
    (is (= ["TSP210-01"] (codes (checked source))) source)))

(deftest inline-predicates-short-circuit-before-incompatible-calls
  (let [r (checked "((every-pred #(number? %) inc) :x)
((every-pred (fn [x] (string? x)) inc) :x)
((complement (fn [x] (nil? x))) nil)
((every-pred #(keyword? %) inc) :x)")]
    (is (= ["false" "false" "false"] (mapv #(main/type-at r "composition.clj" % 1) [2 3 4])))
    (is (= [[5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest memoize-preserves-arguments-results-and-arities
  (let [r (checked "(inc ((memoize inc) 1))
((memoize inc) :bad)
((memoize inc))
(inc ((memoize str) 1))
((apply memoize [inc]) :bad)
(let [cache memoize] ((cache inc) :bad))
(mapv (memoize inc) [:bad])
((memoize :id) {} 1 2)
(memoize 42)
(memoize)
(memoize inc str)
(def label (memoize (fn [x y] (str x y))))
(inc (label 1 2))
(label 1)
(def join (memoize (fn [x & ys] (str x ys))))
(subs (join 1 2 3) 0)
(join)")]
    (is (= [[3 "TSP2345"] [4 "TSP2554"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]
            [8 "TSP2345"] [9 "TSP2554"] [10 "TSP2345"] [11 "TSP2554"] [12 "TSP2554"]
            [14 "TSP2345"] [15 "TSP2554"] [18 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest memoized-signatures-cross-namespace-boundaries
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(defn measure {:t/sig '[string? :-> int?]} [s] (count s))
(def size (memoize measure))
(def bump (clojure.core/memoize clojure.core/inc))
(def label (memoize (fn [^String s] (str s))))")
        client (parse/parse-string "client.clj" "(ns client (:require [provider :as p]))
(inc (p/size \"ok\"))
(inc (p/bump 1))
(subs (p/label \"ok\") 0)
(p/size 1)
(subs (p/size \"ok\") 0)
(p/bump nil)
(p/label :bad)
(apply p/size [1])
((partial p/size) :bad)")]
    (doseq [files [[client provider] [provider client]]]
      (let [issues (:diagnostics (check/check-files files {:strict-nil true}))]
        (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]
                [9 "TSP2345"] [10 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
        (is (every? #(= "client.clj" (:file %)) issues))))))

(deftest memoized-identity-does-not-assume-the-current-collection-representation
  (let [cached (memoize identity)
        r (checked "(def cached (memoize identity))
(cached '(1))
(cached [1])
(cached nil)
(cached false)
(inc (cached \"bad\"))
(inc (cached 1))")]
    (is (list? (cached '(1))))
    (is (list? (cached [1])))
    (is (= ["t/unknown" "nil?" "false"]
           (mapv #(main/type-at r "composition.clj" % 1) [4 5 6])))
    (is (= ["TSP2345"] (codes r)) (pr-str (:diagnostics r)))))

(deftest memoized-roots-respect-replacements
  (doseq [source ["(def p (memoize inc)) (with-redefs [inc str] (subs (p 1) 0))"
                  "(def p (memoize inc)) (with-redefs [memoize identity] (subs (p 1) 0))"
                  "(def p (memoize inc)) (def p str) (subs (p 1) 0)"
                  "(def ^:dynamic *p* (memoize inc)) (subs (*p* 1) 0)"]]
    (is (= ["TSP210-01"] (codes (checked source))) source)))

(deftest memoize-checks-inner-calls-after-defaults-and-predicate-guards
  (let [r (checked "(def bump (memoize (fnil inc 0)))
(inc (bump nil))
(bump :bad)
(bump)
((memoize (fnil inc 0)) \"bad\")
((memoize (complement inc)) \"bad\")
(def suffix (memoize (partial subs \"abc\")))
(inc (suffix 1))
(suffix :bad)
((memoize (every-pred number? inc)) :bad)
((memoize (every-pred inc number?)) :bad)")]
    (is (= [[4 "TSP2345"] [5 "TSP2554"] [6 "TSP2345"] [7 "TSP2345"]
            [9 "TSP2345"] [10 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest trampoline-checks-initial-arguments-and-zero-argument-continuations
  (let [r (checked "(trampoline inc :bad)
(trampoline inc)
(trampoline 42)
(trampoline)
(trampoline (fn [] inc))
(trampoline (fn [] (fn [x] x)))
(trampoline (fn [x] x))
(trampoline (fn [x] (fn [] (inc x))) :bad)
(inc (trampoline (fn [] (fn [] \"bad\"))))
(apply trampoline [inc :bad])
((partial trampoline inc) :bad)
(let [t trampoline] (t (fn [x] (fn [] (inc x))) :bad))")]
    (is (= [[2 "TSP2345"] [3 "TSP2554"] [4 "TSP2345"] [5 "TSP2554"]
            [6 "TSP2554"] [7 "TSP2554"] [8 "TSP2554"] [9 "TSP2345"]
            [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= 17 (get-in r [:diagnostics 0 :pos :col])))))

(deftest trampoline-returns-callable-data-and-combines-possible-exits
  (let [r (checked "(trampoline :id {:id 1})
(trampoline [42] 0)
(trampoline (fn [] nil))
(trampoline (fn [] false))
(trampoline (fn [x] (fn [] x)) :done)
(trampoline (fn [] (if (rand-nth [true false]) :stop (fn [] 42))))
(trampoline (if (rand-nth [true false]) (fn [] 1) (fn [] :ok)))
(inc (:id (trampoline (fn [] {:id 1}))))
(inc (first (trampoline (fn [] (fn [] [1 2])))))
(contains? (trampoline (fn [] #{:a})) :a)
(inc (apply trampoline [inc 3]))
(inc ((partial trampoline inc) 3))
(let [trampoline (fn [x] x)] (inc (trampoline 1)))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= ["1" "42" "nil?" "false" ":done" "#{:stop 42}" "#{1 :ok}"]
           (mapv #(main/type-at r "composition.clj" % 1) (range 2 9))))))

(deftest trampoline-follows-recursive-and-mutually-recursive-literal-exits
  (let [r (checked "(defn bounce [^long n] (if (zero? n) :done (fn [] (bounce (dec n)))))
(trampoline bounce 3)
(inc (trampoline bounce 3))
(declare odd-step)
(defn even-step [^long n] (if (zero? n) true #(odd-step (dec n))))
(defn odd-step [^long n] (if (zero? n) false #(even-step (dec n))))
(trampoline even-step 3)
(inc (trampoline odd-step 4))")]
    (is (= [":done" "#{true false}"] (mapv #(main/type-at r "composition.clj" % 1) [3 8])))
    (is (= [[4 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest trampoline-stops-at-unproven-or-replaced-steps
  (doseq [source ["(defn step [^long n] (if (zero? n) :ok #(step (dec n))))
(with-redefs [step str] (inc (trampoline step 1)))"
                  "(with-redefs [clojure.core/fn? identity] (inc (trampoline (fn [] :ok))))"
                  "(with-redefs [clojure.core/trampoline identity] (inc (trampoline (fn [] :ok))))"
                  "(defn step [step] (if step :ok #(step nil))) (inc (trampoline step nil))"
                  "(defn step [] #(step)) (inc (trampoline step))"]]
    (is (= ["TSP210-01"] (codes (checked source))) source)))

(deftest trampoline-propagates-inputs-through-fixed-apply-and-partial
  (let [r (checked "(apply trampoline [(fn [x] (fn [] (inc x))) 1])
(apply trampoline (fn [x] (fn [] (inc x))) [:bad])
((partial trampoline (fn [x] (fn [] (inc x)))) :bad)
(let [t (partial trampoline (fn [x] (fn [] (inc x))))] (t :bad))
(apply trampoline [(fn [] :ok)])
((partial trampoline (fn [] (fn [] 42))))
(apply trampoline [(fn [x] x)])")]
    (is (= ["2" ":ok" "42"] (mapv #(main/type-at r "composition.clj" % 1) [2 6 7])))
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest trampoline-limits-the-number-of-continuations
  (let [chain (fn [n] (str "(trampoline " (nth (iterate #(str "(fn [] " % ")") "42") n) ")"))
        r (checked (str (chain 32) "\n" (chain 33)))]
    (is (empty? (:diagnostics r)))
    (is (= ["42" "t/unknown"] (mapv #(main/type-at r "composition.clj" % 1) [2 3])))))

(deftest function-constructors-preserve-results-through-aliases-and-apply
  (let [r (checked "((comp inc count) [1 2])
(let [make comp] ((make inc count) [1 2]))
((apply comp [inc count]) [1 2])
((partial + 2) 3)
(let [make partial] ((make + 2) 3))
((apply partial [+ 2]) 3)
((fnil inc 0) nil)
(let [make fnil] ((make inc 0) nil))
((apply fnil [inc 0]) nil)
((juxt :a :b) {:a 1 :b 2})
(let [make juxt] ((make :a :b) {:a 1 :b 2}))
((apply juxt [:a :b]) {:a 1 :b 2})")]
    (is (empty? (codes r)))
    (is (= (concat ["3" "3" "3" "5" "5" "5" "1" "1" "1"] (repeat 3 "(s/coll-of int? :kind vector?)"))
           (mapv #(main/type-at r "composition.clj" % 1) (range 2 14))))))

(deftest indirect-constructors-check-the-resulting-function
  (let [r (checked "(defn lexical? {:t/sig '[string? string? :-> boolean?]} [a b] (neg? (compare a b)))
((apply comparator [lexical?]) 1 2)
((apply completing [+ str]) 1)
((apply completing [+ str]) 1 2)
((apply comp []) :x)
((apply partial [identity :key]))
((apply partial [nth [1 :two]]) 1)
((apply fnil [identity :default]) false)
((apply fnil [identity :default]) nil)
((apply juxt [inc dec]) :bad)
((apply comp [inc :a]) {:a :bad})
((apply partial [inc]) :bad)
((apply fnil [inc 0]) :bad)
((partial comp inc) count)
(((partial comp inc) count) [1])
((apply comp [(fn [x] (inc x)) count]) [1])
((comp (fn [x] (inc x)) count) [1])
(let [build comp] ((build (fn [x] (inc x)) count) []))
((apply partial [str :k]) 1)")]
    (is (= [[3 32] [3 34] [11 1] [11 1] [12 1] [13 24] [14 23]]
           (mapv (juxt (comp :row :pos) (comp :col :pos)) (:diagnostics r))))
    (is (every? #{"TSP2345"} (codes r)))
    (is (= ["string?" "3" ":x" ":key" ":two" "false" ":default"
            "2" "int?" "int?" "int?" "string?"]
           (mapv #(main/type-at r "composition.clj" % 1) [4 5 6 7 8 9 10 16 17 18 19 20])))))

(deftest indirect-composition-context-and-partial-captures
  (let [r (checked "(let [make comp] ((apply make [(fn [s] (inc s)) (fn [x] (inc x)) count]) []))
((apply comp (fn [s] (inc s)) [str]) :x)
((apply comp [(fn [x] (inc x)) str]) 1)
((apply comp [(fn [x] (inc x)) (fn [s] (count s)) str]) :x)
(let [make juxt] (first ((make :a :b) {:a 1 :b \"b\"})))
(let [make partial] ((make nth [1 \"b\"]) 1))
(let [make fnil] ((make identity :missing) false))
((apply partial [identity :a]) 2)
((apply partial [nth [1 2]]) 2)
((apply fnil [inc \"s\"]) nil)
(let [build completing] ((build + str) 1))
((apply comp [count str]) 1)
((apply comp [inc inc]) \"oops\")
((apply comp [inc]) \"oops\")
((apply comp [str inc]) \"oops\")")]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [9 "TSP2554"] [10 "TSP330-02"]
            [11 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["int?" "int?" "1" "\"b\"" "false" "t/never" "string?" "int?"]
           (mapv #(main/type-at r "composition.clj" % 1) [2 5 6 7 8 10 12 13])))))

(deftest spread-constructor-errors-identify-individual-callbacks
  (let [r (checked "(let [xs [identity first]] ((apply juxt xs)))
(let [xs [inc dec]] ((apply juxt xs) :bad))
(let [xs [inc nil]] (apply partial xs))
(first ((juxt first) 1))
(let [xs [first]] (first ((apply juxt xs) 1)))
((juxt first first) :bad)")
        issues (:diagnostics r)]
    (is (= [[2 "TSP2554"] [2 "TSP2554"] [3 "TSP2345"] [3 "TSP2345"]
            [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)))
    (is (= ["xs at index 0" "xs at index 1"]
           (mapv #(re-find #"xs at index [01]" (:message %)) (take 2 issues))))
    (is (= ["t/unknown" "t/unknown"] (mapv #(main/type-at r "composition.clj" % 1) [5 6])))))

(deftest arithmetic-compositions-select-overloads-at-the-call
  (let [r (checked "((comp inc +) 2 3)
((comp inc +) nil)
((comp inc inc) 3)
((comp inc /) 1 2)
((comp inc /) 1 0)
((comp numerator /) 1 2)
((comp numerator /) 2 2)
((comp str +) 2 3)
((partial (comp str inc) 3))
(comp name inc)
((comp inc (partial + 2)) 3)
((partial (comp inc +) 2) 3)
(apply (comp inc +) [1 2])
((comp inc inc +) 1 2)
((comp inc +) 1/3 1/3)
((comp inc +) 2.0 3)
((comp inc +))
((comp not <) 3 2 :skipped)
((comp not <) 1 2 :bad)
((comp inc (comp inc +)) 2 3)
((comp unchecked-inc-int inc) 2147483647)")]
    (is (= [3 6 8 11 20 22] (mapv (comp :row :pos) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (every? #{"TSP2345"} (codes r)))
    (is (= ["6" "5" "3/2" "t/never" "1" "string?" "string?" "6" "6" "4" "5"
            "5/3" "double?" "1" "true" "7" "t/never"]
           (mapv #(main/type-at r "composition.clj" % 1)
                 [2 4 5 6 7 9 10 12 13 14 15 16 17 18 19 21 22]))))
  (is (= 6 ((comp inc +) 2 3)))
  (is (= 1 ((comp numerator /) 1 2)))
  (is (thrown? ClassCastException ((comp numerator /) 2 2)))
  (is (thrown? ArithmeticException ((comp inc /) 1 0))))

(deftest boolean-stages-defer-only-value-dependent-checks
  (let [r (checked "(comp inc not number?)
(comp inc not)
(comp first not zero?)
(comp first boolean string?)
(comp inc (complement number?))
((comp first boolean string?) 1)
(comp inc string? identity)
(comp inc (comp not string?))
(defn only-true {:t/sig '[#{true} :-> any?]} [x] x)
((comp only-true number?) 1)
((comp only-true number?) :bad)")]
    (is (= [2 3 4 5 6 7 8 9 12] (mapv (comp :row :pos) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (every? #{"TSP2345"} (codes r)))
    (is (= "any?" (main/type-at r "composition.clj" 11 1)))
    (is (re-find #"false is not accepted" (:message (last (:diagnostics r)))))))
