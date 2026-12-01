(ns typespec.records-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.parse :as parse]))

(defn- checked [provider client]
  (check/check-files [(parse/parse-string "provider.cljc" provider)
                      (parse/parse-string "client.clj" client)]
                     {}))

(deftest record-collection-writes-retain-class-and-check-primitive-fields
  (let [provider "(ns provider)
(defrecord Row [^long n label])
(defn need-row {:t/sig '[Row :-> int?]} [row] (:n row))
(defn changed {:t/sig '[Row :-> Row]} [row] (conj row [:n 2.5]))"
        client "(ns client (:require [provider :as p]))
(let [row (p/->Row 1 \"first\")]
(p/need-row (p/changed row))
(p/need-row (conj row {:n 3.5 :extra true}))
(p/need-row (apply conj row [[:n 4.5]]))
(p/need-row (into row [[:n 5.5] [:extra 7]]))
(p/need-row (into row (map (fn [n] [:n n])) [6.5]))
(conj row [:n \"bad\"])
(into row [[:n \"bad\"]])
(merge row {:n \"bad\"})
(merge-with (fn [_ _] \"bad\") row {:n 2})
(apply merge row [{:n \"bad\"}])
(p/need-row (conj row [nil \"extra\"])))"
        issues (:diagnostics (checked provider client))]
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest record-predicate-and-empty-follow-native-record-semantics
  (let [file (parse/parse-string "records.clj" "(ns demo (:require [clojure.spec.alpha :as s]))
(defrecord Row [x])
(s/fdef read-record :args (s/cat :x record?) :ret string?)
(defn read-record [_] \"record\")
(defn safe [choose?]
  (let [row (->Row \"x\")
        value (if choose? row (dissoc row :x))]
    (if (record? value) (read-record value) \"map\")))
(read-record (dissoc (->Row 1) :x))
(if (record? (->Row 1)) 1 (inc \"unreachable\"))
(empty (->Row 1))")
        issues (:diagnostics (check/check-files [file] {:levels {'TSP350-04 :warning}}))]
    (is (= [[9 "TSP2345"] [11 "TSP350-04"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest dot-member-fallback-checks-source-fields-and-method-precedence
  (let [provider (parse/parse-string "provider.clj" "(ns records.provider (:require [clojure.spec.alpha :as s]))
(deftype Meter [^long ticks])
(deftype ComparableSlot [^long equals])
(defrecord Row [title])
(defrecord Counted [count])
(defprotocol Fetch (value [this]))
(s/fdef value :args (s/cat :this any?) :ret keyword?)
(defrecord WithValue [value] Fetch (value [_] :protocol))")
        api (parse/parse-string "api.clj" "(ns records.api (:require [records.provider :as p] [clojure.spec.alpha :as s]))
(s/fdef ticks :args (s/cat :m records.provider.Meter) :ret int?)
(defn ticks [m] (.ticks m))
(s/fdef title :args (s/cat) :ret string?)
(defn title [] (. (p/->Row \"entry\") title))
(s/fdef implicit-method :args (s/cat) :ret int?)
(defn implicit-method [] (.count ^records.provider.Counted (p/->Counted \"text\")))
(s/fdef explicit-field :args (s/cat) :ret string?)
(defn explicit-field [] (.-count (p/->Counted \"text\")))
(s/fdef field-with-overload :args (s/cat) :ret int?)
(defn field-with-overload [] (.equals ^records.provider.ComparableSlot (p/->ComparableSlot 4)))
(s/fdef protocol-method :args (s/cat) :ret keyword?)
(defn protocol-method [] (.value ^records.provider.WithValue (p/->WithValue \"field\")))
(s/fdef wrong :args (s/cat :m records.provider.Meter) :ret string?)
(defn wrong [m] (.ticks m))
(s/fdef grouped :args (s/cat :m records.provider.Meter) :ret int?)
(defn grouped [m] (. m (ticks)))")
        client (parse/parse-string "client.clj" "(ns records.client (:require [records.api :as a] [records.provider :as p]))
(inc (a/ticks (p/->Meter 42)))
(subs (a/title) 0)
(a/ticks (p/->Row \"wrong\"))")
        diagnostics (:diagnostics (check/check-files [client provider api] {}))]
    (is (= [["api.clj" 13 "TSP210-01"] ["api.clj" 15 "TSP2322"] ["api.clj" 17 "TSP210-01"]
            ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest record-factories-retain-declared-java-interfaces
  (let [provider (parse/parse-string "provider.clj" "(ns records.provider (:import [java.io Closeable]))
(defrecord Job [id] Closeable (close [_] nil))
(defrecord Other [id])
(defn create ^Closeable [] (->Job 1))")
        api (parse/parse-string "api.clj" "(ns records.api (:require [clojure.spec.alpha :as s]))
(s/fdef use-job :args (s/cat :job #(instance? AutoCloseable %)) :ret nil?)
(defn use-job [^AutoCloseable job] (.close job))")
        client (parse/parse-string "client.clj" "(ns records.client (:require [records.provider :as r] [records.api :as a]))
(a/use-job (r/->Job 1))
(a/use-job (r/map->Job {:id 1 :extra \"x\"}))
(a/use-job (assoc (r/->Job 1) :extra \"x\"))
(a/use-job (dissoc (assoc (r/->Job 1) :extra \"x\") :extra))
(a/use-job (dissoc (r/->Job 1) :id))
(a/use-job (select-keys (r/->Job 1) [:id]))
(a/use-job {:id 1})
(a/use-job (update-vals (r/->Job 1) identity))
(a/use-job (r/map->Other (r/->Job 1)))
(a/use-job (assoc (dissoc (r/->Job 1) :id) :id 1))
(inc (:id (r/->Job 1)))
(subs (:id (r/->Job 1)) 0)")
        issues (:diagnostics (check/check-files [client api provider] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [6 7 8 9 10 11 13])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest primitive-factories-check-declared-and-runtime-parameter-types
  (let [provider (parse/parse-string "provider.clj" "(ns provider (:require [clojure.spec.alpha :as s]))
(defrecord Counter [^long n label])
(s/fdef ->Counter :args (s/cat :n (s/or :normal int? :invalid string?) :label string?) :ret Counter)
(deftype Gauge [^double level ^boolean active])
(s/fdef ->Gauge :args (s/cat :level any? :active any?) :ret Gauge)
(deftype Letter [^char value])
(s/fdef ->Letter :args (s/cat :value char?) :ret Letter)
(defrecord Ordered [^long rank])
(s/def ::orderable (partial instance? Comparable))
(s/fdef ->Ordered :args (s/cat :rank ::orderable) :ret Ordered)")
        client (parse/parse-string "client.clj" "(ns client (:require [provider :as p]))
(p/->Counter 4 \"value\")
(p/->Counter \"wrong\" \"value\")
(p/->Counter 4 :wrong-label)
(apply p/->Counter [4 \"value\"])
(apply p/->Counter [\"wrong\" \"value\"])
(p/->Gauge 0.5 true)
(p/->Gauge \"wrong\" true)
(p/->Gauge 1.5 :wrong)
((partial p/->Counter 1) \"good\")
((partial p/->Counter \"wrong\") \"bad\")
(p/->Letter \\A)
(p/->Letter 65)
(p/->Counter 1.5 \"spec still requires a fixed integer\")
(p/->Ordered 1)
(p/->Ordered \"numeric field\")
(p/->Ordered (java.util.concurrent.atomic.AtomicInteger. 1))
(mapv p/->Letter [\\A \\B])
(mapv p/->Letter [65])")
        issues (:diagnostics (check/check-files [client provider] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [3 4 6 8 9 11 13 14 16 17 19])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest native-deftype-factories-check-primitive-field-inputs
  (let [result (checked
                "(ns sample.types (:require [clojure.spec.alpha :as s]))
(deftype Value [^int count ^boolean enabled ^char letter ^float ratio ^String label])
(s/fdef ->Value :ret #(instance? Value %))
(s/fdef accept :args (s/cat :value #(instance? Value %)) :ret char?)
(defn accept [^Value value] (.-letter value))"
                "(ns sample.client (:require [sample.types :as s]))
(s/accept (s/->Value 2.5 true \\A 2.5 :label))
(s/accept (apply s/->Value [2 true \\A 2.5 nil]))
(s/->Value \"not number\" true \\A 2.5 \"label\")
(s/->Value 1 :truthy \\A 2.5 \"label\")
(s/->Value 1 true 65 2.5 \"label\")
(s/->Value 1 true \\A \\B \"label\")
(s/->Value nil true \\A 2.5 \"label\")
(apply s/->Value [1 true \\A :not-float \"label\"])")
        issues (:diagnostics result)]
    (is (= (mapv #(vector "client.clj" % "TSP2345") (range 4 10))
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-dissoc-retains-record-and-removal-alternatives
  (let [result (checked
                "(ns sample.record-remove (:require [clojure.spec.alpha :as s]))
(defrecord Row [label n])
(s/fdef checked :args (s/cat :key string?) :ret Row)
(defn checked [key] (dissoc (->Row \"old\" 3) key))
(s/fdef safe :args (s/cat :key string?))
(defn safe [key] (dissoc (->Row \"old\" 3) key))
(s/fdef remove-key :args (s/cat :key keyword?))
(defn remove-key [key] (apply dissoc [(->Row \"old\" 3) key]))
(s/fdef guarded :args (s/cat :key keyword?) :ret string?)
(defn guarded [key] (let [value (remove-key key)] (if (instance? Row value) (subs (:label value) 0) \"\")))"
                "(ns sample.client (:require [sample.record-remove :as a]))
(subs (:label (a/safe \"label\")) 0)
(subs (:label (a/remove-key :label)) 0)
(subs (a/guarded :label) 0)")
        issues (:diagnostics result)]
    (is (= [["client.clj" 3 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest dissoc-uses-record-fields-from-hints-and-specs
  (let [result (checked
                "(ns sample.record-remove (:require [clojure.spec.alpha :as s]))
(defrecord Row [n label])
(s/fdef accept :args (s/cat :row Row) :ret keyword?)
(defn accept [_] :ok)
(defn removed [^Row row] (dissoc row :n))
(defn restored [^Row row] (assoc (dissoc row :n) :n 7))
(defn kept [^Row row] (dissoc row :extra))
(s/fdef contract :args (s/cat :row Row) :ret Row)
(defn contract [row] (dissoc row :n))
(defn spread [^Row row] (apply dissoc [row :n]))"
                "(ns sample.client (:require [sample.record-remove :as a]))
(a/accept (a/removed (a/->Row 1 \"ok\")))
(a/accept (a/restored (a/->Row 1 \"ok\")))
(a/accept (a/kept (a/->Row 1 \"ok\")))
(inc (:n (a/restored (a/->Row 1 \"ok\"))))
(a/accept (a/spread (a/->Row 1 \"ok\")))")
        issues (:diagnostics result)]
    (is (= [["client.clj" 2 "TSP2345"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["provider.cljc" 9 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-assoc-retains-record-class-and-possible-field-writes
  (let [result (checked
                "(ns sample.record-write (:require [clojure.spec.alpha :as s]))
(defrecord Row [label count])
(s/fdef checked :args (s/cat :key keyword?) :ret Row)
(defn checked [key] (assoc (->Row \"old\" 3) key false))
(s/fdef safe :args (s/cat :key string?))
(defn safe [key] (assoc (->Row \"old\" 3) key false))
(s/fdef dynamic :args (s/cat :key keyword?))
(defn dynamic [key] (apply assoc [(->Row \"old\" 3) key false]))
(s/fdef conditional :args (s/cat :flag boolean? :key keyword?) :ret Row)
(defn conditional [flag key] (assoc (when flag (->Row \"old\" 3)) key false))"
                "(ns sample.client (:require [sample.record-write :as a]))
(subs (:label (a/safe \"extra\")) 0)
(subs (:label (a/dynamic :label)) 0)
(a/checked :label)")
        issues (:diagnostics result)]
    (is (= [["client.clj" 3 "TSP2345"] ["provider.cljc" 10 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest path-writes-check-and-coerce-primitive-record-fields
  (let [result (checked
                "(ns sample.record-write (:require [clojure.spec.alpha :as s]))
(defrecord Row [^long n ^double rate])
(s/fdef expect-int :args (s/cat :value int?) :ret int?)
(defn expect-int [value] value)
(defn patched [^Row row] (update-in {:row row} [:row :n] (constantly 2.5)))
(defn reassigned [] (assoc-in (->Row 1 0.0) [:n] 3.5))
(defn spread [] (apply update-in [(->Row 1 0.0) [:n] (constantly 4.5)]))"
                "(ns sample.client (:require [sample.record-write :as a]))
(a/expect-int (get-in (a/patched (a/->Row 1 0.0)) [:row :n]))
(a/expect-int (:n (a/reassigned)))
(a/expect-int (:n (a/spread)))
(update (a/->Row 1 0.0) :n (constantly \"wrong\"))
(assoc-in (a/->Row 1 0.0) [:rate] nil)
(apply update-in [(a/->Row 1 0.0) [:n] (constantly \\A)])
(a/expect-int (:n (update (a/->Row 1 0.0) :n (constantly 2.5))))")
        issues (:diagnostics result)]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [5 6 7])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest named-assoc-coerces-primitive-record-fields-at-typed-calls
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defrecord Row [^long value label])
(s/fdef expect-long :args (s/cat :x (partial instance? Long)) :ret keyword?)
(defn expect-long [_] :ok)
(defn patched [m] (assoc m :value 2.75))
(defn invalid [m] (assoc m :value \"bad\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn good [^api.Row row] (a/expect-long (:value (a/patched row))))
(a/expect-long (:value (a/patched (a/->Row 1 \"ready\"))))
(a/invalid (a/->Row 1 \"ready\"))
(subs (:value (a/invalid {})) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest assoc-checks-and-coerces-primitive-record-fields
  (let [result (checked
                "(ns sample.record-write (:require [clojure.spec.alpha :as s]))
(defrecord Row [^long n ^double rate label])
(s/fdef expect-int :args (s/cat :value int?) :ret int?)
(defn expect-int [value] value)
(defn typed [^Row row] (assoc row :n 2.5))
(defn changed [] (assoc (->Row 1 0.0 nil) :n 2.5 :rate 7 :label \"new\"))
(defn choose-field [flag] (assoc (->Row 1 0.0 nil) (if flag :n :label) \"bad\"))"
                "(ns sample.client (:require [sample.record-write :as a]))
(a/expect-int (:n (a/changed)))
(a/expect-int (:n (a/typed (a/->Row 1 0.0 nil))))
(a/expect-int (:n (apply assoc [(a/->Row 1 0.0 nil) :n 3.5])))
(a/expect-int (:n (assoc (a/->Row 1 0.0 nil) :n \\A)))
(assoc (a/->Row 1 0.0 nil) :n \"wrong\")
(apply assoc [(a/->Row 1 0.0 nil) :rate nil])
(subs (:label (a/changed)) 0)
(subs (:note (assoc (a/->Row 1 0.0 nil) :note \"extra\")) 0)")
        issues (:diagnostics result)]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["provider.cljc" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest merge-with-uses-the-first-record-as-its-result-class
  (let [result (checked
                "(ns sample.merge-record (:require [clojure.spec.alpha :as s]))
(defrecord Row [rank])
(defrecord Counter [^long n])
(s/fdef accept :args (s/cat :row Row) :ret keyword?)
(defn accept [_] :ok)
(s/fdef int-only :args (s/cat :n int?) :ret int?)
(defn int-only [n] n)
(defn merged [] (merge-with + (->Row 4) {:rank 3}))
(defn plain [] (merge-with + nil (->Row 4)))
(defn spread [] (apply merge-with + [nil (->Row 4)]))
(defn counter [] (merge-with + (->Counter 1) {:n 2.5}))
(defn bad [] (merge-with + (->Row \"oops\") {:rank 3}))
(defn typed [^Row row] (merge-with (fn [_ value] value) row {:rank 3}))
(defn typed-plain [^Row row] (merge-with + nil row))
(defn combine-longs [a b] {:pre [(int? a) (number? b)]} (+ (double a) b))
(defn multi-counter [] (merge-with combine-longs (->Counter 1) {:n 2.5} {:n 3.5}))"
                "(ns sample.client (:require [sample.merge-record :as a]))
(a/accept (a/merged))
(inc (:rank (a/merged)))
(a/accept (a/plain))
(inc (:rank (a/plain)))
(a/accept (a/spread))
(a/int-only (:n (a/counter)))
(a/accept (a/typed (a/->Row 1)))
(a/accept (a/typed-plain (a/->Row 1)))
(a/int-only (:n (a/multi-counter)))")
        issues (:diagnostics result)]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["provider.cljc" 12 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest merge-uses-the-first-record-as-its-result-class
  (let [result (checked
                "(ns sample.merge-record (:require [clojure.spec.alpha :as s]))
(defrecord Row [label])
(defrecord Primitive [^long n])
(s/fdef accept :args (s/cat :row Row) :ret keyword?)
(defn accept [_] :ok)
(s/fdef int-only :args (s/cat :n int?) :ret int?)
(defn int-only [n] n)
(defn patched [] (merge (->Row \"old\") {:label \"new\" :n 3}))
(defn overlay [] (merge nil (->Row \"ok\")))
(defn spread [] (apply merge [(->Row \"old\") {:label \"new\"}]))
(defn patch-typed [^Row row] (merge row {:label \"next\"}))
(s/fdef patch-index :args (s/cat :labels (s/map-of keyword? string?)))
(defn patch-index [labels] (merge (->Row \"old\") labels))"
                "(ns sample.client (:require [sample.merge-record :as a]))
(a/accept (a/patched))
(subs (:label (a/patched)) 0)
(inc (:n (a/patched)))
(a/accept (a/overlay))
(subs (:label (a/overlay)) 0)
(a/accept (a/spread))
(a/accept (merge (a/->Row \"old\") nil {}))
(a/accept (merge {} (a/->Row \"plain\")))
(subs (:label (merge (a/->Row \"old\") {:label 42})) 0)
(a/accept (a/patch-typed (a/->Row nil)))
(subs (:label (a/patch-typed (a/->Row nil))) 0)
(a/accept (a/patch-index {:note \"ok\"}))
(a/int-only (:n (merge (a/->Primitive 1) {:n 2.5})))")
        issues (:diagnostics result)]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [5 9 10])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest direct-construction-checks-source-classes-across-namespaces
  (let [result (checked
                "(ns sample.native-classes (:require [clojure.spec.alpha :as s]))
(deftype Counter [^int n ^boolean visible ^String label])
(defrecord Row [^long id ^String name])
(s/fdef exact-counter :args (s/cat :x #(instance? Counter %)) :ret #(instance? Counter %))
(defn exact-counter [x] x)
(new Counter 1 true :local)"
                "(ns sample.client (:require [sample.native-classes :as n])
  (:import [sample.native_classes Counter Row]))
(n/exact-counter (new Counter 2.5 true :stored))
(n/exact-counter (Counter. 1 true \"label\"))
(Row. 2N :stored)
(new Row 3 :name {:note true} {:extra 4})
(Row. 3 :name nil nil 0 0)
(Counter. 1 true)
(new Counter \"not a number\" true :x)
(new Counter 1 \"not a bool\" :x)
(Row. :bad \"x\")
(Row. 1 \"x\" nil)")
        issues (:diagnostics result)]
    (is (= [["client.clj" 8 "TSP2554"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2345"]
            ["client.clj" 12 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest direct-field-access-uses-native-source-layout
  (let [result (checked
                "(ns sample.native-fields (:require [clojure.spec.alpha :as s]))
(defrecord Entry [^long ledger-id ^String label])
(defprotocol Source (hidden-value [self]))
(s/fdef hidden-value :args (s/cat :self any?) :ret int?)
(deftype Value [^char letter ^int int-id ^boolean active ^String label
                ^:unsynchronized-mutable ^long hidden]
  Source
  (hidden-value [self] (.-hidden ^Value self)))
(s/fdef count-id :args (s/cat :x #(instance? Entry %)) :ret int?)
(defn count-id [^Entry x] (.-ledger-id x))
(s/fdef accept-char :args (s/cat :x char?) :ret char?)
(defn accept-char [x] x)"
                "(ns sample.client (:require [sample.native-fields :as n]) (:import [sample.native_fields Value]))
(n/count-id (n/->Entry 1 :legit))
(inc (.-ledger-id (n/->Entry 1 :legit)))
(n/accept-char (.-letter (Value. \\A 7 true :any 0)))
(inc (. (Value. \\A 7 true :any 0) -int-id))
(subs (.-ledger-id (n/->Entry 1 :legit)) 0)
(inc (.-letter (Value. \\A 7 true :any 0)))
(.-hidden (Value. \\A 7 true :any 0))
(.-missing (Value. \\A 7 true :any 0))
(set! (.-int-id (Value. \\A 7 true :any 0)) 42)
(subs (.-label (n/->Entry 1 \"name\")) 0)
(subs (.-label (n/->Entry 1 :wrong)) 0)
(subs (.-label (Value. \\A 7 true :any 0)) 0)")
        issues (:diagnostics result)]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2339"] ["client.clj" 9 "TSP2339"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 12 "TSP2345"]
            ["client.clj" 13 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest positional-record-constructors-preserve-field-values-and-class
  (let [result (checked
                "(ns sample.items (:require [clojure.spec.alpha :as s])
  (:import [java.util.function LongSupplier]))
(defrecord Item [^long id ^String title]
  LongSupplier (getAsLong [_] id))
(s/def ::id int?)
(s/def ::title string?)
(s/def ::labelled (s/keys :req-un [::id ::title]))
(s/fdef read-title :args (s/cat :item ::labelled) :ret string?)
(defn read-title [{:keys [title]}] title)
(s/fdef same-type :args (s/cat :item #(instance? Item %)) :ret #(instance? Item %))
(defn same-type [item] item)"
                "(ns sample.client (:require [sample.items :as d]) (:import [sample.items Item]))
(d/read-title (Item. 1 \"ok\"))
(d/read-title (new Item 2 \"ok\"))
(d/read-title (Item. 1 :wrong))
(let [{:keys [id title]} (new Item 1 \"hi\")] (subs title id))
(subs (.-title (Item. 1 :wrong)) 0)
(d/same-type (assoc (Item. 1 \"hi\") :extra 7))
(d/same-type (dissoc (Item. 1 \"hi\") :id))
(inc (.getAsLong (Item. 1 \"hi\")))
(inc (:id (new Item 1 \"hi\" nil {:extra 42})))
(inc (get (Item. 1 \"hi\") :missing))")
        issues (:diagnostics result)]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest record-alternatives-of-the-same-class-preserve-java-access
  (let [result (checked
                "(ns sample.api (:require [clojure.spec.alpha :as s])
  (:import [java.util.function LongSupplier]))
(defrecord Entry [^long id label] LongSupplier (getAsLong [_] id))
(s/fdef direct-id :args (s/cat :flag boolean?) :ret int?)
(defn direct-id [flag]
  (let [entry (if flag (Entry. 1 \"left\") (new Entry 2 \"right\"))]
    (.getAsLong entry)))
(s/fdef factory-id :args (s/cat :flag boolean?) :ret int?)
(defn factory-id [flag]
  (.getAsLong (if flag (->Entry 1 \"left\") (->Entry 2 \"right\"))))
(s/fdef field-value :args (s/cat :flag boolean?) :ret string?)
(defn field-value [flag]
  (.-label (if flag (->Entry 1 \"left\") (->Entry 2 \"right\"))))
(defn invalid-field [flag]
  (subs (.-label (if flag (->Entry 1 \"left\") (->Entry 2 :bad))) 0))"
                "(ns sample.client (:require [sample.api :as a]))
(inc (a/direct-id false))
(inc (a/factory-id true))
(subs (a/field-value false) 0)
(a/direct-id :invalid)")
        issues (:diagnostics result)]
    (is (= [["client.clj" 5 "TSP2345"] ["provider.cljc" 10 "TSP7023"] ["provider.cljc" 15 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest extended-record-constructors-preserve-disjoint-key-values
  (let [result (checked
                "(ns sample.items (:require [clojure.spec.alpha :as s]))
(defrecord Entry [^long id ^String label])
(s/def ::id int?)
(s/def ::label string?)
(s/def ::tag keyword?)
(s/def ::tagged (s/keys :req-un [::id ::label ::tag]))
(s/fdef consume :args (s/cat :entry ::tagged) :ret string?)
(defn consume [{:keys [label tag]}] (str label (name tag)))
(s/fdef same-type :args (s/cat :entry #(instance? Entry %)) :ret #(instance? Entry %))
(defn same-type [entry] entry)"
                "(ns sample.client (:require [sample.items :as d]) (:import [sample.items Entry]))
(d/consume (Entry. 1 \"ok\" {:meta true} {:tag :done}))
(d/consume (new Entry 2 \"ok\" nil {:tag :done} 0 0))
(d/consume (new Entry 3 \"wrong\" nil {:tag \"not-keyword\"}))
(subs (.-label (Entry. 1 \"ok\" nil nil)) 0)
(subs (.-label (Entry. 1 :wrong nil nil)) 0)
(inc (:missing (Entry. 1 \"ok\" nil nil)))
(d/same-type (dissoc (Entry. 1 \"ok\" nil {:tag :done}) :tag))
(d/same-type (dissoc (Entry. 1 \"ok\" nil {:tag :done}) :id))
(inc (:id (Entry. 1 \"ok\" nil {:id :duplicate})))
(inc (get (Entry. 1 \"ok\" nil {:id :duplicate}) :unwritten))")
        issues (:diagnostics result)]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2531"] ["client.clj" 9 "TSP2345"] ["client.clj" 11 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nominal-record-contracts-preserve-declared-key-types
  (let [result (checked
                "(ns sample.records (:require [clojure.spec.alpha :as s]))
(defrecord Entry [^long ledger-id ^double score ^String note])
(defrecord Other [^long ledger-id ^double score])
(s/fdef metrics :args (s/cat :entry #(instance? Entry %))
  :ret (s/tuple int? double? int? int? double? int? true?))
(defn metrics [entry]
  (let [{:keys [ledger-id] :or {ledger-id :unused}} entry
        key :score]
    [(:ledger-id entry)
     (get entry :score)
     ledger-id
     (get-in entry [:ledger-id])
     (get entry key)
     (val (find entry :ledger-id))
     (contains? entry :ledger-id)]))"
                "(ns sample.client (:require [sample.records :as r]) (:import [sample.records Entry Other]))
(let [[id score] (r/metrics (Entry. 5 1.25 :note))] (inc id) (+ score 0.25))
(r/metrics (Other. 1 2.5))
(subs (:ledger-id (Entry. 1 2.5 \"note\") \"missing\") 0)
(inc (get (new Entry 1 2.5 \"note\" nil {:ledger-id :duplicate}) :note))
(inc (get (new Entry 1 2.5 \"note\" nil {:ledger-id :duplicate}) :ledger_id))")
        issues (:diagnostics result)]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP210-01"] ["client.clj" 6 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest imported-record-contracts-require-the-source-class
  (let [result (checked
                "(ns records.provider-data)
(defrecord User [id])
(defrecord Team [id])"
                "(ns records.client (:require [records.provider-data :as r] [clojure.spec.alpha :as s])
  (:import [records.provider_data User Team]))
(s/fdef keep-user :args (s/cat :x #(instance? User %)) :ret #(instance? User %))
(defn keep-user [^User x] x)
(keep-user (r/->User 1))
(keep-user (r/map->User {:id 1 :marker :x}))
(keep-user (assoc (r/->User 1) :name \"ok\"))
(keep-user (r/->Team 1))
(keep-user {:id 1})
(keep-user (assoc (dissoc (r/->User 1) :id) :id 1))
(defn labeled ^User [] (assoc (r/->User 1) :name \"ok\"))
(defn wrong-type [^Team x] (keep-user x))
(defn unknown-type [x] (keep-user x))")
        issues (:diagnostics result)]
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [12 "TSP2345"] [13 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest record-types-resolve-from-source-without-an-explicit-import
  (let [result (checked
                "(ns records.provider-data (:require [clojure.spec.alpha :as s]))
(defrecord User [id])
(defrecord Team [id])
(s/fdef own :args (s/cat :x #(instance? User %)) :ret #(instance? User %))
(defn own [^User x] x)
(defn make ^User [] (->User 0))
(defn wrong ^User [] (->Team 0))
(defn wrong-local [] (let [^User x (->Team 0)] x))"
                "(ns records.client (:require [records.provider-data :as r]))
(defn take-user {:t/sig '[records.provider_data.User :-> records.provider_data.User]} [x] x)
(take-user (r/->User 1))
(take-user (r/->Team 1))
(r/own {:id 1})
(r/own (r/->User 1))
(r/own (r/make))")
        issues (:diagnostics result)]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["provider.cljc" 7 "TSP2322"] ["provider.cljc" 8 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest record-java-methods-check-fields-parameters-and-results
  (let [helpers (parse/parse-string "helpers.clj" "(ns helpers (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (str value))")
        records (parse/parse-string "records.clj" "(ns records (:require [helpers :as h])
  (:import [java.util.function IntUnaryOperator BooleanSupplier]))
(defrecord Add [^long delta]
  IntUnaryOperator
  (applyAsInt [_ x] (int (+ delta x))))
(defrecord BadField [^long delta]
  IntUnaryOperator
  (applyAsInt [_ x] (h/label delta) (int x)))
(defrecord BadParam [^long delta]
  IntUnaryOperator
  (applyAsInt [_ x] (h/label x) (int delta)))
(defrecord BadReturn []
  BooleanSupplier
  (getAsBoolean [_] :truthy))
(defrecord MethodShadow [^long x]
  java.util.function.Function
  (apply [_ x] (if (string? x) (h/label x) \"\")))")
        issues (:diagnostics (check/check-files [records helpers] {}))]
    (is (= [["records.clj" 8 "TSP2345"] ["records.clj" 11 "TSP2345"] ["records.clj" 14 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest record-protocol-methods-use-contracts-from-other-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Renderable
  (render [this prefix])
  (scale [this n]))
(s/fdef render :args (s/cat :this any? :prefix string?) :ret string?)
(s/fdef scale :args (s/cat :this any? :n integer?) :ret integer?)")
        impl (parse/parse-string "impl.clj" "(ns impl (:require [api :as a]))
(defrecord Good [^long score]
  a/Renderable
  (render [_ prefix] (str prefix score))
  (scale [_ n] (+ score n)))
(defrecord Bad [^long score]
  a/Renderable
  (render [_ prefix] (inc score))
  (scale [_ n] (subs n 0) score))
(defrecord Incomplete []
  a/Renderable
  (render [_ prefix] prefix))")
        client (parse/parse-string "use.clj" "(ns use (:require [api :as a] [impl :as r]))
(a/render (r/->Good 2) \"score\")
(a/render (r/->Good 2) 4)")
        issues (:diagnostics (check/check-files [client impl api] {}))]
    (is (= [["impl.clj" 8 "TSP2322"] ["impl.clj" 9 "TSP2345"] ["impl.clj" 11 "TSP430-02"]
            ["use.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest deftype-methods-use-java-classes-and-source-protocols
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Reading (label [this prefix]))
(s/fdef label :args (s/cat :this any? :prefix string?) :ret string?)
(s/fdef show :args (s/cat :value string?) :ret string?)
(defn show [value] (subs value 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a])
  (:import [java.util.function LongSupplier IntSupplier BooleanSupplier]))
(deftype Counter [^long n]
  LongSupplier
  (getAsLong [_] (inc n))
  a/Reading
  (label [_ prefix] (str prefix n)))
(deftype WrongJava [^long n]
  LongSupplier
  (getAsLong [_] (str n)))
(deftype WrongProtocol [^long n]
  a/Reading
  (label [_ prefix] (a/show n) (str prefix n)))
(a/label (->Counter 1) \"count\")
(a/label (->Counter 1) 22)
(deftype PrimitiveFields [^int attempts ^boolean ready ^String label]
  BooleanSupplier
  (getAsBoolean [_] ready)
  IntSupplier
  (getAsInt [_] (+ attempts (.length label))))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 10 "TSP2322"] ["client.clj" 13 "TSP2345"] ["client.clj" 15 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest record-interfaces-and-calls-follow-the-generated-jvm-class
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef runnable :args (s/cat :x #(instance? Runnable %)) :ret any?)
(defn runnable [x] x)
(s/fdef consume-string :args (s/cat :x string?) :ret string?)
(defn consume-string [x] x)")
        records (parse/parse-string "records.clj" "(ns records)
(defrecord Field [id])
(defrecord Work [id] Runnable (run [_] nil))
(defrecord Lookup [id] clojure.lang.IFn (invoke [_ k] (str k)))")
        client (parse/parse-string "client.clj" "(ns client (:require [records :as r] [api :as a])
  (:import [records Field]))
(a/runnable {:id 1})
(a/runnable (r/->Work 1))
(a/runnable (r/->Field 1))
(defn wrong-hint [^Field x] (a/runnable x))
(inc (:id (r/->Field 1)))
(inc ((r/->Field 1) :id))
(apply (r/->Field 1) [:id])
(a/consume-string ((r/->Lookup 1) :id))
(a/consume-string ({:id \"ok\"} :id))
(mapv (r/->Field 1) [:id])")
        issues (:diagnostics (check/check-files [client records api] {}))]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP210-01"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(re-find #"record records.Field cannot be called" (:message %))
                (map #(nth issues %) [2 3 5])))))

(deftest deftype-factories-retain-the-source-class-and-java-interfaces
  (let [provider (parse/parse-string "provider.clj" "(ns records.source-types (:import [java.util.function LongSupplier]))
(deftype Counter [^long n] LongSupplier (getAsLong [_] n))
(deftype Other [^long n])
(defn counter ^Counter [] (->Counter 1))
(defn wrong ^Counter [] (->Other 1))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util.function LongSupplier]))
(s/fdef read-counter :args (s/cat :source #(instance? LongSupplier %)) :ret int?)
(defn read-counter [^LongSupplier source] (.getAsLong source))")
        client (parse/parse-string "client.clj" "(ns client (:require [records.source-types :as r] [api :as a])
  (:import [java.util.function LongSupplier]))
(defn keep-counter {:t/sig '[records.source_types.Counter :-> records.source_types.Counter]} [x] x)
(keep-counter (r/->Counter 1))
(keep-counter (r/->Other 1))
(a/read-counter (r/->Counter 1))
(a/read-counter (r/->Other 1))
(a/read-counter (r/counter))
(inc (.getAsLong ^LongSupplier (r/->Counter 1)))
(subs (.getAsLong (r/counter)) 0)
(.getAsLong (r/counter) 1)")
        issues (:diagnostics (check/check-files [client api provider] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2554"]
            ["provider.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest potemkin-record-factories-preserve-fields-and-arity
  (let [result (checked
                "(ns records.provider (:require [potemkin.types :as p] [potemkin :refer [defrecord+]]))
(p/defrecord+ Reading [^long n ^String label])
(defrecord+ Pair [left right])"
                "(ns records.client (:require [records.provider :as a]))
(inc (:n (a/->Reading 41 \"valid\")))
(a/->Reading 1)
(a/map->Reading {:n 3 :label \"valid\"})
(a/map->Reading {:n \"invalid\" :label \"valid\"})
(inc (:left (a/->Pair 1 2)))
(a/->Pair 1)")
        issues (:diagnostics result)]
    (is (= [[3 "TSP2554" nil] [5 "TSP2345" [:n]] [7 "TSP2554" nil]]
           (mapv (juxt (comp :row :pos) :code :type-path) issues))
        (pr-str issues))))

(deftest type-declarations-create-positional-factories-across-namespaces
  (let [result (checked
                "(ns records.provider (:require [potemkin :as p] [potemkin.types :as pt] [clojure.spec.alpha :as s]))
(p/definterface+ IReading (read-value [this]))
(p/deftype+ Reading [^long n] IReading (read-value [_] n))
(pt/deftype+ Pair [left right])
(deftype Label [^String text])
(s/fdef ->Pair :args (s/cat :left int? :right int?))"
                "(ns records.client (:require [records.provider :as a]))
(a/read-value (a/->Reading 2))
(a/->Reading)
(a/->Reading \"invalid\")
(a/->Pair 1 2)
(a/->Pair 1 :bad)
(a/->Label :label)
(a/->Label)
(a/map->Label {:text \"label\"})")
        issues (:diagnostics result)]
    (is (= [["client.clj" 3 "TSP2554"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 8 "TSP2554"] ["client.clj" 9 "TSP2305"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest potemkin-map-types-produce-map-factories-across-namespaces
  (let [result (checked
                "(ns records.provider (:require [potemkin :as p]))
(declare ->Wrapped)
(p/def-map-type Wrapped [value]
  (get [_ key fallback] (clojure.core/get value key fallback))
  (assoc [_ key entry] (->Wrapped (clojure.core/assoc value key entry)))
  (dissoc [_ key] (->Wrapped (clojure.core/dissoc value key)))
  (keys [_] (clojure.core/keys value))
  (meta [_] nil)
  (with-meta [this _] this)
  clojure.lang.Counted
  (count [_] (clojure.core/count value)))"
                "(ns records.client (:require [records.provider :as a] [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :data map?) :ret int?)
(defn size [data] (count data))
(size (a/->Wrapped {:key :value}))
(a/->Wrapped)
(a/map->Wrapped {:value {}})")
        issues (:diagnostics result)]
    (is (= [["client.clj" 5 "TSP2554"] ["client.clj" 6 "TSP2305"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-record-factories-check-the-exact-primitive-boxes
  (let [result (checked
                "(ns records.provider (:require [clojure.spec.alpha :as s]))
(defrecord Reading [^long n ^double rate label])
(defrecord Tagged [^long n])
(s/fdef map->Tagged :ret map?)
(s/def ::n number?)
(s/def ::rate number?)
(s/def ::args (s/keys :req-un [::rate] :opt-un [::n]))
(s/fdef make-record :args (s/cat :m ::args) :ret map?)
(defn make-record [m] (map->Reading m))"
                "(ns records.client (:require [records.provider :as a]))
(inc (:n (a/map->Reading {:n 2 :rate 1.0})))
(a/map->Reading {:rate 1.0})
(a/map->Reading {:n \"bad\" :rate 1.0})
(a/map->Reading {:n 1 :rate nil})
(a/map->Reading nil)
(a/map->Reading [[:n 1] [:rate false]])
(a/map->Tagged {:n 1})
(a/map->Tagged {:n nil})
(a/map->Reading {:n 2N :rate 1.0})
(a/map->Reading {:n 2 :rate 1})
(inc (:rate (a/map->Reading [[:n 2] [:rate 1.0]])))")
        issues (:diagnostics result)]
    (is (= (frequencies [["client.clj" 3 "TSP2531" [:n]] ["client.clj" 4 "TSP2345" [:n]]
                         ["client.clj" 5 "TSP2531" [:rate]] ["client.clj" 6 "TSP2531" [:n]]
                         ["client.clj" 6 "TSP2531" [:rate]] ["client.clj" 7 "TSP2345" [:rate]]
                         ["client.clj" 9 "TSP2531" [:n]] ["client.clj" 10 "TSP2345" [:n]]
                         ["client.clj" 11 "TSP2345" [:rate]] ["provider.cljc" 9 "TSP210-01" [:n]]
                         ["provider.cljc" 9 "TSP210-01" [:rate]] ["provider.cljc" 9 "TSP2531" [:n]]])
           (frequencies (map (juxt :file (comp :row :pos) :code :type-path) issues)))
        (pr-str issues))))

(deftest map-record-factories-check-sequences-of-entries
  (let [result (checked
                "(ns records.provider (:require [clojure.spec.alpha :as s]))
(defrecord Row [label n])
(s/def ::entries (s/coll-of (s/tuple #{:n} int?) :kind vector? :min-count 1))
(s/fdef build :args (s/cat :entries ::entries) :ret (s/nilable int?))
(defn build [entries] (:n (map->Row entries)))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)"
                "(ns records.client (:require [records.provider :as a]))
(a/accept (:n (a/map->Row [[:n 42]])))
(subs (:label (a/map->Row (list [:label \"ok\"]))) 0)
(inc (:n (a/map->Row [[:n \"discarded\"] [:n 42]])))
(subs (:n (a/map->Row [[:n \"discarded\"] [:n 42]])) 0)
(inc (:n (a/map->Row [])))
(a/map->Row [[:bad]])
(a/map->Row [[1 2 3]])
(a/map->Row [true])
(a/build [[:n 42]])
(a/build [[:n \"bad\"]])")
        issues (:diagnostics result)]
    (is (= [[5 "TSP2345"] [6 "TSP2531"] [7 "TSP2345"]
            [8 "TSP2345"] [9 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))))

(deftest positional-record-factories-check-primitive-field-arguments
  (let [result (checked
                "(ns records.provider (:require [clojure.spec.alpha :as s]))
(defrecord Reading [^long n ^double rate ^String label])
(s/fdef build :args (s/cat :n (s/nilable number?)) :ret any?)
(defn build [n] (->Reading n 0.5 \"x\"))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)"
                "(ns records.client (:require [records.provider :as a]))
(a/accept (:n (a/->Reading 1.9 2 42)))
(a/->Reading 1M 2/3 \"ok\")
(a/->Reading \\A 1 \"bad\")
(a/->Reading 1 \\B \"bad\")
(a/->Reading nil 1 \"nil\")
(a/->Reading \"not-number\" 1 \"bad\")
(a/->Reading 1 false \"bad\")
(apply a/->Reading [1 \"wrong\" \"bad\"])
(a/->Reading [1] 1 \"bad\")")
        issues (:diagnostics result)]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP2345"] ["provider.cljc" 4 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-record-factories-preserve-extra-and-nil-fields-across-files
  (let [result (checked
                "(ns records.provider (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::n int?)
(s/def ::row-input (s/keys :req-un [::label ::n]))
(s/def ::any-fields (s/map-of string? int?))
(defrecord Row [label n])
(s/fdef pack :args (s/cat :m ::row-input) :ret ::row-input)
(defn pack [m] (map->Row m))
(s/fdef from-index :args (s/cat :m ::any-fields) :ret nil?)
(defn from-index [m] (:label (map->Row m)))"
                "(ns records.client (:require [records.provider :as a]))
(subs (:label (a/map->Row {:label \"ok\" :n 42})) 0)
(inc (:extra (a/map->Row {:extra 42})))
(inc (:label (a/map->Row {:label \"ok\"})))
(inc (:n (a/map->Row {:label \"ok\"}) 0))
(inc (:n (a/map->Row nil)))
(inc (:n (apply a/map->Row [{:n 42}])))
(subs (:label (a/pack {:label \"ok\" :n 42})) 0)
(a/pack {:label \"ok\" :n \"bad\"})
(inc (a/from-index {\"x\" 42}))")
        issues (:diagnostics result)]
    (is (= [[4 "TSP2345"] [5 "TSP2531"] [6 "TSP2531"] [9 "TSP2322"] [10 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))))

(deftest positional-record-factories-preserve-field-types-across-files
  (let [result (checked
                "(ns records.provider (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::n int?)
(s/def ::row (s/keys :req-un [::label ::n]))
(defrecord Row [label n])
(defrecord Empty [])
(defrecord Typed [^String label ^long n])
(s/fdef pack :args (s/cat :label string? :n int?) :ret ::row)
(defn pack [label n] (->Row label n))
(s/fdef accept :args (s/cat :row ::row) :ret int?)
(defn accept [{:keys [n]}] n)"
                "(ns records.client (:require [records.provider :as a]))
(subs (:label (a/->Row \"ok\" 42)) 0)
(inc (:label (a/->Row \"ok\" 42)))
(inc (:n (apply a/->Row [\"ok\" 42])))
(inc (:n (a/->Row \"ok\" nil)))
(a/accept (a/->Row \"ok\" 42))
(a/accept (a/->Row 42 \"bad\"))
(subs (:label (a/pack \"ok\" 42)) 0)
(subs (:value (a/->Empty) \"fallback\") 0)
(into-array Long [(:n (a/->Typed 42 1.9))])
(inc (:label (a/->Typed 42 1)))")
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [5 "TSP2531"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))))

(deftest generated-record-factories-are-callable-across-files
  (let [r (checked
           "(ns records.provider)
            (declare ->Entry)
            (defrecord Entry [^String label data])
            (clojure.core/defrecord Empty [])
            (->Entry 42 {})"
           "(ns records.client
                (:require [records.provider :as p :refer [->Entry map->Empty]]))
            (p/->Entry \"ok\" {})
            (->Entry 42 nil)
            (p/map->Entry nil)
            (p/map->Entry [[:label \"ok\"]])
            (p/->Empty)
            (map->Empty {})
            (p/->Entry 1)
            (map->Empty)
            (p/->Empty 1)
            (apply p/->Entry [1])")
        ds (:diagnostics r)]
    (is (= [[9 "TSP2554"] [10 "TSP2554"] [11 "TSP2554"] [12 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["p/->Entry expects 2 argument(s), got 1"
            "map->Empty expects 1 argument(s), got 0"
            "p/->Empty expects 0 argument(s), got 1"]
           (mapv :message (take 3 ds))))
    (is (= {:file "provider.cljc" :source :record}
           (select-keys (get-in r [:env :vars 'records.provider/->Entry]) [:file :source])))))

(deftest explicit-factory-specs-respect-the-generated-arity
  (let [r (checked
           "(ns records.provider (:require [clojure.spec.alpha :as s]))
            (defrecord Entry [label])
            (s/fdef ->Entry :args (s/cat :label string?) :ret map?)
            (s/fdef map->Entry :args (s/cat :m map? :extra any?) :ret map?)"
           "(ns records.client (:require [records.provider :as p]))
            (p/->Entry \"ok\")
            (p/->Entry 42)
            (p/map->Entry {})
            (p/map->Entry {} nil)")
        ds (:diagnostics r)]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2554"]
            ["provider.cljc" 4 "TSP2790"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= :fdef (get-in r [:env :vars 'records.provider/->Entry :source])))))

(deftest source-factories-reject-impossible-result-contracts
  (let [result (checked
                "(ns records.provider (:require [clojure.spec.alpha :as s]))
(defrecord Entry [id])
(s/fdef ->Entry :args (s/cat :id int?) :ret string?)
(s/fdef map->Entry :ret #(instance? String %))
(deftype Meter [^long reading])
(s/fdef ->Meter :ret keyword?)
(s/def ::id int?)
(s/def ::entry (s/keys :req-un [::id]))
(defrecord Declared [id])
(s/fdef ->Declared :args (s/cat :id int?) :ret ::entry)
(deftype Ordered [] Comparable (compareTo [_ other] 0))
(s/fdef ->Ordered :ret #(instance? Comparable %))"
                "(ns records.client (:require [records.provider :as p]))
(inc (:id (p/->Entry 1)))
(inc (:id (apply p/map->Entry [{:id 1}])))
(inc (.-reading (p/->Meter 2)))
(inc (:id (p/->Declared 1)))
(p/->Ordered)
(subs (p/->Entry 1) 0)
(p/->Entry \"wrong\")")
        issues (:diagnostics result)]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]
            ["provider.cljc" 3 "TSP2790"] ["provider.cljc" 4 "TSP2790"] ["provider.cljc" 6 "TSP2790"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest record-factories-keep-return-only-specs-and-generated-arities
  (let [r (checked "(ns records.provider (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::entry (s/keys :req-un [::label]))
(defrecord Entry [label])
(s/fdef ->Entry :ret ::entry)
(s/fdef map->Entry :ret ::entry)"
                   "(ns records.client (:require [records.provider :as p] [clojure.string :as str]))
(str/upper-case (:label (p/->Entry \"ok\")))
(inc (:label (p/->Entry \"ok\")))
(str/upper-case (:label (apply p/map->Entry [{:label \"ok\"}])))
(inc (:label (p/map->Entry {:label \"ok\"})))
(p/->Entry)
(p/map->Entry {} {})")
        diagnostics (:diagnostics r)]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2554"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest explicit-redefinitions-replace-factory-signatures
  (let [r (checked
           "(ns records.provider)
            (defn ->Entry [x y] x)
            (defrecord Entry [label])
            (defn map->Entry [x y] x)
            (defrecord Rebound [label])
            (def ->Rebound (fn [] :ok))"
           "(ns records.client (:require [records.provider :as p]))
            (p/->Entry \"ok\")
            (p/->Entry \"bad\" nil)
            (p/map->Entry {} nil)
            (p/->Rebound)")]
    (is (= [[3 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))
