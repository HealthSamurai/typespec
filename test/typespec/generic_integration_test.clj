(ns typespec.generic-integration-test
  "Acceptance tests for rank-1 contracts and calls."
  (:require [clojure.test :refer [deftest is testing]]
            [typespec.check :as check]
            [typespec.parse :as parse]
            [typespec.main :as main]
            [typespec.types :as t]))

(defn checked [source]
  (check/check-files [(parse/parse-string "generic.clj" (str "(ns generic)\n" source))] {}))
(defn codes [res] (mapv :code (:diagnostics res)))

(def identity-source
  "(defn identity-value {:t/sig '(t/all [a] [a :-> a])} [x] x)\n")

(deftest independent-generic-calls
  (doseq [bodies [["(defn text-value {:t/sig '[string? :-> string?]} [s] (identity-value s))"
                  "(defn number-value {:t/sig '[int? :-> int?]} [n] (identity-value n))"]
                 ["(defn number-value {:t/sig '[int? :-> int?]} [n] (identity-value n))"
                  "(defn text-value {:t/sig '[string? :-> string?]} [s] (identity-value s))"]]]
    (let [r (checked (apply str identity-source bodies))]
      (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
      (is (some #(re-find #"t/all" %) (main/sig-lines r 'generic))))))

(deftest generic-body-is-universal
  (let [r (checked "(defn bad-identity {:t/sig '(t/all [a] [a :-> a])} [x] 42)")]
    (is (some #{"TSP2322"} (codes r)) (pr-str (:diagnostics r)))
    (is (not-any? #{"TSP9001"} (codes r)))))

(deftest generic-dispatch-uses-fresh-relevant-binders-for-each-arity
  (let [result (checked "(defn pick {:t/sig '(t/all [a b] ([a :-> a] [a & b :-> b]))}
                   ([x] x)
                   ([x & more] (first more)))
(subs (pick \"text\") 0)
(inc (pick \"unused\" 42))
(subs (apply pick [42 \"tail\"]) 0)
((comp inc pick) \"unused\" 42)
(inc (pick \"wrong\"))
(pick)")]
    (is (= [[9 "TSP2345"] [10 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest generic-variadic-captures-are-checked-and-instantiate-on-call
  (let [result (checked "(defn first-number {:t/sig '(t/all [(n :< number?)] [n & n :-> n])}
                   [x & more] x)
(inc (first-number 1 2 3))
(inc ((partial first-number 1 2) 3))
(first-number 1 \"wrong\")
(partial first-number 1 \"wrong\")")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(def hof-source
  "(defn apply-one {:t/sig '(t/all [a b] [a (t/fn [a :-> b]) :-> b])} [x f] (f x))\n")

(deftest contextual-callback
  (let [r (checked (str hof-source
                       "(defn length-of {:t/sig '[string? :-> int?]} [s] (apply-one s (fn [text] (count text))))"))]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r))))
  (let [r (checked (str hof-source
                       "(defn bad-length {:t/sig '[string? :-> int?]} [s] (apply-one s (fn [text] \"wrong\")))"))]
    (is (some #{"TSP2322"} (codes r)) (pr-str (:diagnostics r)))))

(deftest bound-rejects-concrete-incompatible-input
  (let [r (checked
           "(defn numeric-id {:t/sig '(t/all [(a :< number?)] [a :-> a])} [x] x)
            (defn bad [] (numeric-id \"wrong\"))")]
    (is (seq (filter #(= :error (:severity %)) (:diagnostics r))))
    (is (not-any? #{"TSP9001"} (codes r)) (pr-str (:diagnostics r)))))

(deftest generic-closed-maps-check-extra-keys-and-key-presence
  (let [result (checked "(defn item {:t/sig '(t/all [a] [(t/keys-str {\"item\" a} :opt {\"note\" string?} :closed true) :-> a])}
                   [m] (get m \"item\"))
(inc (item {\"item\" 1}))
(inc (item {\"item\" 1 \"note\" \"ok\"}))
(item {\"item\" 1 \"extra\" true})
(item {\"item\" 1 \"note\" true})
(defn open-item {:t/sig '[(t/keys-str {\"item\" int?} :rest string?) :-> int?]} [m] (item m))")
        issues (:diagnostics result)]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:key-presence} (:reasons (last issues))))))

(deftest generic-map-fields-and-tails-infer-and-check-independently
  (let [result (checked "(defn item {:t/sig '(t/all [a] [(t/keys-str {\"item\" a}) :-> a])}
                   [m] (get m \"item\"))
(defn string-row {:t/sig '(t/all [a] [(t/keys-str {\"item\" a} :rest string?) :-> a])}
                   [m] (get m \"item\"))
(defn assoc-item {:t/sig '(t/all [a] [(s/map-of string? a) a :-> (s/map-of string? a)])}
                   [m x] (assoc m \"item\" x))
(inc (item {\"item\" 1 \"untyped\" true}))
(inc (string-row {\"item\" 1 \"label\" \"ok\"}))
(inc (get (assoc-item {\"prior\" 1} 2) \"item\" 0))
(item {\"item\" 1 :extra true})
(string-row {\"item\" 1 \"bad\" true})
(inc (item {\"item\" \"wrong\"}))
(defn tail-call {:t/sig '[(t/keys-str {\"item\" int?} :rest string?) :-> int?]} [m] (string-row m))")
        issues (:diagnostics result)]
    (is (= [[11 "TSP2345"] [12 "TSP2345"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest generic-mutable-cells-pin-the-invariant-content-type
  (let [result (checked "(defn peek-atom {:t/sig '(t/all [a] [(t/atom a) :-> a])} [cell] @cell)
(defn write-atom {:t/sig '(t/all [a] [(t/atom a) a :-> a])} [cell x] (reset! cell x))
(defn peek-volatile {:t/sig '(t/all [a] [(t/volatile a) :-> a])} [cell] @cell)
(defn write-volatile {:t/sig '(t/all [a] [(t/volatile a) a :-> a])} [cell x] (vreset! cell x))
(defn same-kind {:t/sig '(t/all [a] [(t/atom a) (t/atom a) :-> a])} [cell _] @cell)
(defn numbers {:t/sig '[:-> (t/atom number?)]} [] (atom 42))
(defn ints {:t/sig '[:-> (t/atom int?)]} [] (atom 42))
(defn strings {:t/sig '[:-> (t/volatile string?)]} [] (volatile! \"value\"))
(defn narrow-write {:t/sig '[int? :-> number?]} [x] (write-atom (numbers) x))
(inc (peek-atom (numbers)))
(subs (peek-volatile (strings)) 0)
(subs (write-volatile (strings) \"updated\") 0)
(write-atom (numbers) \"wrong\")
(same-kind (numbers) (ints))
(write-volatile (strings) 1)")
        issues (:diagnostics result)]
    (is (= [[14 "TSP2345"] [15 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest generic-cells-can-escape-with-the-same-rigid-content
  (let [result (checked "(defn keep {:t/sig '(t/all [a] [(t/atom a) :-> (t/atom a)])} [cell] cell)
(defn make-atom {:t/sig '(t/all [a] [a :-> (t/atom a)])} [value] (atom value))
(defn make-volatile {:t/sig '(t/all [a] [a :-> (t/volatile a)])} [value] (volatile! value))
(subs @(keep (make-atom \"value\")) 0)
(inc @(make-volatile 42))
(inc @(keep (make-atom \"wrong\")))")
        issues (:diagnostics result)]
    (is (= [[7 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest generic-sequential-contracts-infer-from-proved-collection-kinds
  (let [result (checked "(defn head-value {:t/sig '(t/all [a] [(s/coll-of a :kind sequential? :min-count 1) :-> a])}
                   [xs] (first xs))
(inc (head-value [1]))
(inc (head-value (map inc [1])))
(inc (head-value (for [n [1]] n)))
(inc (head-value (concat [] [1])))
(inc (head-value (iterate inc 0)))
(head-value #{1})
(defn arbitrary {:t/sig '[(s/coll-of int? :kind seq? :min-count 1) :-> int?]} [xs] (head-value xs))
(inc (head-value (for [s [\"wrong\"]] s)))")
        issues (:diagnostics result)]
    (is (= [[9 "TSP2345"] [10 "TSP210-01"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest a-proven-generic-container-mismatch-does-not-need-a-type-candidate
  (let [result (checked "(defn item {:t/sig '(t/all [a] [(t/keys-str {\"item\" a} :closed true) :-> a])}
                   [m] (get m \"item\"))
(defn cell-value {:t/sig '(t/all [a] [(t/atom a) :-> a])} [cell] @cell)
(defn heads {:t/sig '(t/all [a] [(s/coll-of a :kind vector?) :-> (s/nilable a)])}
                   [xs] (first xs))
(item 42)
(cell-value (volatile! 1))
(heads #{1})
(defn unknown-cell [x] (cell-value x))")
        issues (:diagnostics result)]
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest structural-generic-bounds-check-bodies-and-callers
  (let [source "(ns bounded (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::note string?)
(s/def ::named (s/keys :req-un [::id] :opt-un [::note]))
(defn id-of {:t/sig '(t/all [(a :< ::named)] [a :-> int?])} [x] (:id x))
(defn keep-row {:t/sig '(t/all [(a :< ::named)] [a :-> a])} [x] x)
(defn fixed {:t/sig '(t/all [(a :< (t/exact ::named))] [a :-> a])} [x] x)
(defn first-number {:t/sig '(t/all [(a :< (s/tuple int? string?))] [a :-> int?])} [xs] (first xs))
(id-of {:id 1})
(subs (:extra (keep-row {:id 1 :extra \"kept\"})) 0)
(fixed {:id 1})
(first-number [1 \"two\"])
(id-of {:id :wrong})
(id-of {:note \"no id\"})
(id-of {:id 1 :note nil})
(fixed {:id 1 :extra true})
(first-number [1])
(defn bad-read {:t/sig '(t/all [a] [a :-> int?])} [x] (:id x))
(defn unknown-argument [x] (id-of x))"
        result (check/check-files [(parse/parse-string "bounded.clj" source)] {:strict-nil true})
        issues (:diagnostics result)]
    (is (= [[13 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"] [16 "TSP2345"] [17 "TSP2345"]
            [18 "TSP210-01"] [19 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(re-find #"generic bound a" (:message %)) (take 5 issues)))
    (is (= "generic declaration" (get-in (first issues) [:related 0 :message])))
    (is (= 5 (get-in (first issues) [:related 0 :pos :row])))
    (is (= "::id" (main/type-at result "bounded.clj" 5 65)))))

(deftest direct-protocol-obligations-require-each-arity-from-a-source-implementation
  (let [source "(ns bounded (:require [clojure.spec.alpha :as s]))
(defprotocol Named (label [x] [x locale]))
(s/fdef label :args (s/cat :x any? :locale (s/? keyword?)) :ret string?)
(defrecord Present [] Named (label [_] \"present\") (label [_ l] (name l)))
(defrecord Absent [])
(extend-type Absent Named (label ([_] \"extension\") ([_ l] (name l))))
(defn show-label
  {:t/sig '(t/all [(a :< (t/direct-protocol Named))] [a :-> string?])}
  [item]
  (label item))
(show-label (->Present))
(show-label (reify Named (label [_] \"one\") (label [_ _] \"two\")))
(show-label (reify Named (label [_] \"one\")))
(show-label (->Absent))
(show-label nil)
(show-label (Object.))"
        result (check/check-files [(parse/parse-string "bounded.clj" source)] {})
        issues (:diagnostics result)]
    (is (= [[13 "TSP2345"] [13 "TSP430-02"] [14 "TSP2345"] [15 "TSP2345"] [16 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(re-find #"t/direct-protocol bounded/Named" (:message %))
                (remove #(= "TSP430-02" (:code %)) issues)))
    (is (= #{:protocol-dispatch} (:reasons (last issues))))
    (is (= #{['label 1] ['label 2]} (t/direct-protocol-obligations (:env result) 'bounded/Named)))))

(deftest generic-bounds-report-absent-cyclic-and-metadata-contracts
  (let [source "(ns bounded (:require [clojure.spec.alpha :as s]))
(s/def ::cycle (s/keys :opt [::cycle]))
(defprotocol Dynamic :extend-via-metadata true (label [x]))
(defn undefined {:t/sig '(t/all [(a :< ::missing)] [a :-> a])} [x] x)
(defn recursive {:t/sig '(t/all [(a :< ::cycle)] [a :-> a])} [x] x)
(defn dynamic {:t/sig '(t/all [(a :< (t/direct-protocol Dynamic))] [a :-> a])} [x] x)"
        result (check/check-files [(parse/parse-string "bounded.clj" source)] {})]
    (is (= [[4 "TSP231-01"] [5 "TSP231-01"] [6 "TSP231-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (every? #(false? (get-in result [:env :vars % :complete?]))
                ['bounded/undefined 'bounded/recursive 'bounded/dynamic]))))

(def ^:private associated-source
  "(ns data-source)
(defprotocol Source (read-items [source]))
(defrecord Ints [] Source (read-items [_] [42]))
(defrecord Texts [] Source (read-items [_] [\"text\"]))
(defrecord Incorrect [] Source (read-items [_] [\"not an int\"]))
(defrecord Other [] Source (read-items [_] [:unregistered]))
(defrecord Plain [])")

(def ^:private associated-config
  {:associated-types
   {'data-source/Source
    {:slots {:item {'data_source.Ints 'int? 'data_source.Texts 'string? 'data_source.Incorrect 'int?}}
     :methods {'read-items '(t/all [(r :< (t/associated-source data-source/Source :item))]
                              [r :-> (s/coll-of (t/associated data-source/Source r :item))])}}}})

(deftest associated-types-follow-nominal-receivers-and-verify-method-bodies
  (let [data (parse/parse-string "data_source.clj" associated-source)
        consumer (parse/parse-string "consumer.clj"
                  "(ns consumer (:require [data-source :as d]))
(defn first-item
  {:t/sig '(t/all [(r :< (t/associated-source d/Source :item))]
             [r :-> (s/nilable (t/associated d/Source r :item))])}
  [reader] (first (d/read-items reader)))
(defn concrete {:t/sig '[ :-> (s/nilable (t/associated d/Source data_source.Ints :item))]}
  [] (first-item (d/->Ints)))
(defn good-number [] (if-some [value (first-item (d/->Ints))] (inc value) 0))
(defn good-string [] (if-some [value (first-item (d/->Texts))] (subs value 1) \"\"))
(defn wrong-string [] (if-some [value (first-item (d/->Ints))] (subs value 1) \"\"))
(first-item (d/->Other))
(defn unclear [x] (first-item x))")
        result (check/check-files [consumer data] (assoc associated-config :strict-nil true))
        issues (:diagnostics result)]
    (is (= [["consumer.clj" 10 "TSP2345"] ["consumer.clj" 11 "TSP2345"] ["consumer.clj" 12 "TSP210-01"]
            ["data_source.clj" 5 "TSP2322"] ["data_source.clj" 6 "TSP430-03"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:int :string}
           (set (map (comp :name :type)
                     (vals (select-keys (get-in result [:env :associated-types 'data-source/Source :item])
                                        ["data_source.Ints" "data_source.Texts"]))))))
    (is (= "typespec.edn" (get-in (nth issues 3) [:related 0 :file])))
    (is (some #(= "(s/nilable int?)" (t/show (:type %)))
              (filter #(and (= "consumer.clj" (:file %)) (= 7 (get-in % [:pos :row]))) (:types result))))))

(deftest associated-type-declarations-reject-cycles-and-unproved-receivers
  (let [data (parse/parse-string "data_source.clj" associated-source)
        result (check/check-files
                [data]
                {:associated-types
                 {'data-source/Source
                  {:slots {:item {'data_source.Ints '(t/associated Source data_source.Texts :item)
                                  'data_source.Texts '(t/associated Source data_source.Ints :item)
                                  'data_source.Plain 'string?}}}}})
        issues (filter #(= "TSP232-01" (:code %)) (:diagnostics result))]
    (is (= 3 (count issues)) (pr-str (:diagnostics result)))
    (is (= 2 (count (filter #(re-find #"cyclic associated type" (:message %)) issues))))
    (is (some #(re-find #"complete direct implementation" (:message %)) issues))
    (is (empty? (get-in result [:env :associated-types])))))

(deftest local-generic-aliases
  (let [r (checked (str identity-source
                       "(defn text-value {:t/sig '[string? :-> string?]} [s]
                          (let [f identity-value] (f s)))
                        (defn numbers {:t/sig '[int? :-> int?]} [n]
                          (let [f identity-value g f] (g n)))"))]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest unknown-evidence-is-incomplete
  (doseq [strict? [false true]]
    (let [r (check/check-files
             [(parse/parse-string "generic.clj"
                (str "(ns generic)\n" identity-source
                     "(defn- consume [x] (identity-value x))"))]
             {:strict strict?})
          ds (:diagnostics r)]
      (is (= ["TSP210-01"] (codes r)) (pr-str ds))
      (is (= (if strict? :error :warning) (:severity (first ds)))))))

(deftest callback-context-is-independent-of-argument-order
  (let [r (checked
           "(defn apply-last {:t/sig '(t/all [a b] [(t/fn [a :-> b]) a :-> b])} [f x] (f x))
            (defn length-of {:t/sig '[string? :-> int?]} [s]
              (apply-last (fn [text] (count text)) s))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest polymorphic-callback-is-instantiated-at-a-proved-input-type
  (let [source (str identity-source hof-source
                    "(defn numeric {:t/sig '(t/all [(a :< number?)] [a :-> a])} [x] x)\n")
        r (checked (str source "(inc (apply-one 42 identity-value))
(subs (apply-one \"label\" identity-value) 1)
(apply-one \"label\" numeric)
(defn weak [unknown] (apply-one unknown identity-value))"))]
    (is (= [[7 "TSP2345"] [8 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest unresolved-callback-input-is-incomplete
  (let [r (checked
           "(defn make-one {:t/sig '(t/all [a b] [(t/fn [a :-> b]) :-> b])} [f] (throw (Exception.)))
            (defn f [] (make-one (fn [x] x)))")]
    (is (= ["TSP210-01"] (codes r)) (pr-str (:diagnostics r)))))

(deftest generic-through-core-callback-application
  (let [r (checked (str identity-source
                       "(defn f {:t/sig '[int? :-> (s/coll-of int? :kind vector?)]} [n]
                          (mapv identity-value [n]))"))]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))


(deftest failed-generic-call-does-not-repeat-return-diagnostic
  (let [r (checked (str identity-source
                       "(defn f {:t/sig '[any? :-> string?]} [x] (identity-value x))"))]
    (is (= ["TSP210-01"] (codes r)) (pr-str (:diagnostics r)))))

(deftest collection-evidence-contextualizes-callback
  (let [r (checked
           "(defn first-mapped {:t/sig '(t/all [a b] [(s/coll-of a :kind vector?) (t/fn [a :-> b]) :-> b])}
              [xs f] (f (nth xs 0)))
            (defn f {:t/sig '[string? :-> int?]} [s]
              (first-mapped [s] (fn [text] (count text))))")]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))


(deftest incomplete-callback-still-checks-its-body
  (let [r (checked (str hof-source
                       "(defn f [x] (apply-one x (fn [v] (subs 42 0))))"))]
    (is (some #{"TSP2345"} (codes r)) (pr-str (:diagnostics r)))
    (is (= 1 (count (filter #{"TSP210-01"} (codes r)))) (pr-str (:diagnostics r)))))

(deftest unresolved-inference-variables-do-not-escape
  (let [r (checked (str hof-source "(defn f [x] (apply-one x (fn [v] v)))"))]
    (is (not-any? #(and (map? %) (= :ivar (:t %)))
                  (tree-seq coll? seq (:types r))) (pr-str (:types r)))))
