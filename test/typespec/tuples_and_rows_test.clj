(ns typespec.tuples-and-rows-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.spec.alpha :as s]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(defn- checked [source]
  (check/check-files [(parse/parse-string "sample.clj" (str "(ns sample (:require [clojure.spec.alpha :as s]))\n" source))]
                     {:strict-nil true}))

(defn- codes [result] (mapv :code (:diagnostics result)))
(defn- type-at [result row] (main/type-at result "sample.clj" row 1))

(deftest vector-conversion-preserves-map-entries
  (let [result (checked "(s/def ::by-name (s/map-of keyword? int? :min-count 1))
(defn typed {:t/sig '[::by-name :-> int?]} [m]
  (inc (val (first (vec m)))))
(defn literal [] (inc (val (first (vec {:a 1 :b 2})))))
(defn grouped [] (count (val (first (vec (group-by identity [:a :b]))))))
(defn wrong-entry [] (val (first (vec [[:a 1]]))))
(defn wrong-value [] (subs (val (first (vec {:a 1}))) 0))
(defn empty-map [] (inc (val (first (vec {})))))")
        issues (:diagnostics result)]
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP210-01"] [9 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= 1 (val (first (vec {:a 1})))))
  (is (thrown? ClassCastException (val (first (vec [[:a 1]]))))))

(deftest first-class-vec-preserves-known-collection-types
  (let [file (parse/parse-string "coercions.clj" "(ns coercions (:require [clojure.spec.alpha :as s]))
(defn through-alias []
  (let [make vec] (subs (first (make (list \"abc\"))) 1)))
(defn through-comp []
  ((comp count vec) (list \"abc\" \"def\")))
(defn preserve-entry []
  (let [make vec] (inc (val (first (make {:a 1 :b 2}))))))
(defn invalid-source []
  (let [make vec] (make 42)))
(defn invalid-element []
  (let [make vec] (subs (first (make [42])) 0)))
(defn empty []
  ((comp count vec) nil))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[9 "TSP2345"] [11 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (is (= 2 ((comp count vec) (list "abc" "def"))))
  (is (= [[:a 1]] (vec {:a 1}))))

(deftest explicit-row-edits-preserve-each-callers-rest-and-check-the-body
  (let [result (checked
                "(defn stamp
  {:t/sig '(t/all [(r :< map?) a] [r a :-> (t/row-assoc (t/row-dissoc r :temp) :version a)])}
  [row value] (assoc (dissoc row :temp) :version value))
(defn text {:t/sig '[string? :-> string?]} [x]
  (let [f stamp] (:name (f {:name x :version \"old\" :temp true} 1))))
(defn integer {:t/sig '[int? :-> int?]} [x]
  (:amount (stamp {:amount x :name 2 :temp true} \"latest\")))
(defn overwritten {:t/sig '[string? :-> int?]} [x] (:version (stamp {:version 42} x)))
(defn removed {:t/sig '[int? :-> nil?]} [x] (:temp (stamp {:temp x} 2)))
(defn impossible {:t/sig '(t/all [(r :< map?)] [r :-> r])} [row] (assoc row :version 2))
(defn wrong-change {:t/sig '(t/all [(r :< map?)] [r :-> (t/row-dissoc r :version)])}
  [row] (dissoc row :temp))
(defn dynamic-change {:t/sig '(t/all [(r :< map?)] [r keyword? :-> (t/row-dissoc r :version)])}
  [row key] (dissoc row key))")
        issues (:diagnostics result)]
    (is (= [[9 "TSP2322"] [11 "TSP2322"] [13 "TSP2322"] [15 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest row-edits-compose-and-keep-union-branches
  (let [result (checked
                "(defn add {:t/sig '(t/all [(r :< map?) v] [r v :-> (t/row-assoc r :item v)])} [r v] (assoc r :item v))
(defn nested {:t/sig '(t/all [(r :< map?) v] [r v :-> (t/row-dissoc (t/row-assoc r :item v) :gone)])}
  [r v] (dissoc (add r v) :gone))
(defn from-union {:t/sig '[boolean? :-> (t/or int? string?)]} [b]
  (:label (nested (if b {:label 1 :gone true} {:label \"one\" :gone false}) :t)))
(defrecord Box [^long item])
(defn number-before-removing {:t/sig '[number? :-> int?]} [n]
  (:item (add (->Box 1) n)))
(defn after-removing
  {:t/sig '(t/all [(r :< map?) v] [r v :-> (t/row-assoc (t/row-dissoc r :item) :item v)])}
  [r v] (assoc (dissoc r :item) :item v))
(defn text-after-removing {:t/sig '[string? :-> string?]} [s]
  (:item (after-removing (->Box 1) s)))")]
    (is (empty? (codes result)) (pr-str (:diagnostics result)))
    (is (some #{"(t/row-dissoc (t/row-assoc r :item v) :gone)"}
              (map (fn [site] (t/show (:type site))) (:types result))))))

(deftest row-edits-reject-unbounded-rows-and-malformed-edits
  (let [result (checked
                "(defn no-map {:t/sig '(t/all [r] [r :-> (t/row-assoc r :k int?)])} [r] r)
(defn no-pair {:t/sig '(t/all [(r :< map?)] [r :-> (t/row-assoc r :k)])} [r] r)
(defn no-keys {:t/sig '(t/all [(r :< map?)] [r :-> (t/row-dissoc r)])} [r] r)")]
    (is (= ["TSP311-01" "TSP311-01" "TSP311-01"] (codes result)) (pr-str (:diagnostics result)))
    (is (every? #(false? (get-in result [:env :vars % :complete?]))
                ['sample/no-map 'sample/no-pair 'sample/no-keys]))))

(deftest row-edits-retain-known-fields-next-to-opaque-values
  (let [result (checked
                "(s/def ::label string?)
(s/def ::entity (s/keys :req-un [::label]))
(defn stamp {:t/sig '(t/all [(r :< map?)] [r :-> (t/row-assoc r :version int?)])}
  [r] (assoc r :version 1))
(defn keep-label {:t/sig '[string? t/unknown :-> string?]} [label payload]
  (:label (stamp {:label label :payload payload})))
(defn local-literal {:t/sig '[t/unknown :-> int?]} [payload]
  (let [row {:payload payload}] (:version (stamp row))))
(defn need-label {:t/sig '(t/all [(r :< ::entity)] [r :-> (t/row-assoc r :version int?)])}
  [r] (assoc r :version 1))
(defn unknown-label [label] (need-label {:label label}))
(defn unknown-row [row] (stamp row))")]
    (is (= [[12 "TSP210-01"] [13 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest update-vals-preserves-required-fields-and-vector-kind
  (let [api (parse/parse-string "rows.clj" "(ns rows (:require [clojure.spec.alpha :as s]))
(s/def ::amount int?)
(s/fdef raw :args (s/cat) :ret (s/keys :req-un [::amount]))
(defn raw [] {:amount 2})")
        client (parse/parse-string "client.clj" "(ns client (:require [rows :as api] [clojure.string :as str]))
(str/upper-case (:amount (update-vals (api/raw) str)))
(inc (:amount (update-vals (api/raw) str)))
(first (update-vals [1 2] inc))
(:absent (update-vals nil 42) :default)
(update-vals {:amount \"bad\"} inc)
(update-vals 42 inc)
(update-vals {})")
        r (check/check-files [api client] {})]
    (is (= [[3 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["int?" ":default"] (mapv #(main/type-at r "client.clj" % 1) [4 5]))))
  (is (= [2 3] (update-vals [1 2] inc)))
  (is (= {} (update-vals nil 42)))
  (is (thrown? ClassCastException (update-vals {:amount "bad"} inc))))

(deftest update-keys-checks-key-callbacks-and-preserves-value-types
  (let [r (checked "(inc (:target (update-keys {:source 2} (fn [_] :target))))
(:target (update-keys {:source 2} (fn [_] :target)))
(:target (update-keys nil 42) :default)
(get (update-keys [\"one\" \"two\"] str) \"0\" \"missing\")
(subs (:target (update-keys {:source 2} (fn [_] :target))) 0)
(update-keys {:source 2} inc)
(update-keys 42 str)
(update-keys {})")]
    (is (= ["int?" "2" ":default" "(t/or \"missing\" string?)"]
           (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= {"0" "one" "1" "two"} (update-keys ["one" "two"] str)))
  (is (thrown? ClassCastException (update-keys {:source 2} inc))))

(deftest merge-with-checks-only-colliding-keys-and-preserves-other-fields
  (let [r (checked "(:n (merge-with + {:n 2 :other \"word\"} {:n 3}))
(:other (merge-with + {:n 2 :other \"word\"} {:n 3}))
(:value (merge-with 42 nil {:value \"word\"}))
(merge-with + nil nil)
(merge-with +)
(merge-with + {:n 2} {:n \"bad\"})
(merge-with 42 {:n 2} {:n 3})
(merge-with)
(merge-with + false)")]
    (is (= ["int?" "\"word\"" "\"word\"" "nil?" "nil?" "nil?"] (mapv #(type-at r %) [2 3 4 5 6 10])))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= {:n 5 :other "word"} (merge-with + {:n 2 :other "word"} {:n 3})))
  (is (thrown? ClassCastException (merge-with + {:n 2} {:n "bad"}))))

(deftest spread-merge-with-checks-collisions-and-preserves-other-fields
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef sum :args (s/cat :left int? :right int?) :ret int?)
(defn sum [left right] (+ left right))
(defn maps [] [{:n 2 :other \"word\"} {:n 3}])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn combine [] (apply merge-with a/sum (a/maps)))
(inc (:n (combine)))
(subs (:other (combine)) 0)
(inc (:other (combine)))
(apply merge-with a/sum [{:n 2} {:n \"bad\"}])
(apply merge-with [nil {:x 1} {:y 2}])
(apply merge-with [nil {:x 1} {:x 2}])
(apply merge-with [])")
        result (check/check-files [api client] {})]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= {:n 5 :other "word"}
         (apply merge-with + [{:n 2 :other "word"} {:n 3}])))
  (is (= {:x 1 :y 2} (apply merge-with [nil {:x 1} {:y 2}]))))

(deftest rename-keys-reads-original-fields-and-preserves-swaps
  (let [r (checked "(get (clojure.set/rename-keys {:a 2 :b \"word\"} {:a :b :b :a}) :a)
(get (clojure.set/rename-keys {:a 2 :b \"word\"} {:a :b :b :a}) :b)
(:a (clojure.set/rename-keys {:a 2} {:a :b}) :default)
(clojure.set/rename-keys nil {:a :b})
(inc (:b (clojure.set/rename-keys {:a \"wrong\"} {:a :b})))
(clojure.set/rename-keys {})")]
    (is (= ["\"word\"" "2" ":default" "nil?"] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= {:a "word" :b 2} (clojure.set/rename-keys {:a 2 :b "word"} {:a :b :b :a}))))

(deftest rename-keys-preserves-indexed-contracts-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(s/def ::source (s/map-of keyword? string?))
(s/def ::mixed (s/map-of (s/or :word string? :id keyword?) string?))
(s/def ::before (s/map-of #{:old :kept} int?))
(s/def ::after (s/map-of #{:new :kept} int?))
(s/fdef migrated :args (s/cat :m ::source) :ret ::mixed)
(defn migrated [m] (set/rename-keys m {:old \"new\"}))
(s/fdef wrong-domain :args (s/cat :m ::source) :ret ::source)
(defn wrong-domain [m] (set/rename-keys m {:old \"new\"}))
(s/fdef finite :args (s/cat :m ::before) :ret ::after)
(defn finite [m] (set/rename-keys m {:old :new}))
(s/fdef read-moved :args (s/cat :m ::before) :ret int?)
(defn read-moved [m] (get (set/rename-keys m {:old :new}) :new 0))
(s/fdef read-removed :args (s/cat :m ::before) :ret keyword?)
(defn read-removed [m] (get (set/rename-keys m {:old :new}) :old :default))
(s/fdef wrong-value :args (s/cat :m ::source) :ret number?)
(defn wrong-value [m] (inc (get (set/rename-keys m {:old :new}) :new \"bad\")))
(s/fdef with-nil :args (s/cat :m (s/map-of keyword? (s/nilable int?))) :ret (s/nilable int?))
(defn with-nil [m] (get (set/rename-keys m {:old :new}) :new 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (get (a/migrated {:old \"ok\"}) \"new\" \"\") 0)
(a/migrated {:old 42})
(inc (a/read-moved {:old 42}))
(a/finite {:other 42})
(a/with-nil {:old nil})")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 9 "TSP2322"] ["api.clj" 17 "TSP2345"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= {:kept 3 :new 2} (clojure.set/rename-keys {:old 2 :new 1 :kept 3} {:old :new})))
  (is (nil? (get (clojure.set/rename-keys {:old nil} {:old :new}) :new :default))))

(deftest renames-retain-unchecked-key-presence
  (let [result (checked "(s/def ::old string?)
(s/def ::new string?)
(s/fdef accept :args (s/cat :m (s/keys :req-un [::new])) :ret string?)
(defn accept [m] (:new m))
(defn opaque [m] (accept (clojure.set/rename-keys (select-keys m [:old]) {:old :new})))
(s/fdef optional :args (s/cat :m (s/keys :opt-un [::old])) :ret string?)
(defn optional [m] (accept (clojure.set/rename-keys m {:old :new})))
(accept (clojure.set/rename-keys {:old \"passed\"} {:old :new}))
(accept (clojure.set/rename-keys {:old 42} {:old :new}))")
        diagnostics (:diagnostics result)]
    (is (= [[6 "TSP210-01"] [8 "TSP2741"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest map-invert-swaps-key-value-types-and-accounts-for-collisions
  (let [r (checked "(:ready (clojure.set/map-invert {:source :ready}))
(:ready (clojure.set/map-invert {:left :ready :right :ready}))
(:missing (clojure.set/map-invert nil) :default)
(name (:ready (clojure.set/map-invert {:source :ready})))
(inc (:ready (clojure.set/map-invert {:source :ready})))
(clojure.set/map-invert 42)
(clojure.set/map-invert)")]
    (is (= [":source" "#{:left :right}" ":default" "\"source\""] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= {:ready :source} (clojure.set/map-invert {:source :ready})))
  (is (contains? #{:left :right} (:ready (clojure.set/map-invert {:left :ready :right :ready})))))

(deftest map-invert-preserves-known-vector-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(s/def ::titles (s/tuple #{\"row\"} #{\"pivot-grouping\"} #{\"measure\"}))
(s/def ::second (s/int-in 1 2))
(s/def ::third (s/int-in 2 3))
(s/fdef pivot-index :args (s/cat :titles ::titles) :ret ::second)
(defn pivot-index [titles] (get (set/map-invert (vec titles)) \"pivot-grouping\"))
(s/fdef last-index :args (s/cat) :ret ::third)
(defn last-index [] (get (set/map-invert [\"pivot-grouping\" \"skip\" \"pivot-grouping\"]) \"pivot-grouping\"))
(s/fdef nil-index :args (s/cat) :ret ::second)
(defn nil-index [] (get (set/map-invert [\"title\" nil]) nil))
(s/fdef wrong-index :args (s/cat) :ret ::second)
(defn wrong-index [] (get (set/map-invert [\"title\" \"skip\" \"pivot-grouping\"]) \"pivot-grouping\"))
(s/fdef bounded-index :args (s/cat :titles (s/coll-of string? :kind vector? :max-count 3)) :ret (s/nilable (s/int-in 0 3)))
(defn bounded-index [titles] (get (set/map-invert titles) \"pivot-grouping\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.set :as set]))
(inc (a/pivot-index [\"row\" \"pivot-grouping\" \"measure\"]))
(a/pivot-index [\"row\" \"measure\" \"pivot-grouping\"])
(inc (get (set/map-invert [\"a\"]) \"missing\"))
(inc (get (set/map-invert [false 2]) 2))
(inc (get (set/map-invert [false 2]) false))
(name (get (set/map-invert {:pending nil}) nil))
(set/map-invert #{:wrong})")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 12 "TSP2322"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 4 "TSP2531"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= {"pivot-grouping" 2 "skip" 1} (clojure.set/map-invert ["pivot-grouping" "skip" "pivot-grouping"])))
  (is (= 1 (get (clojure.set/map-invert ["title" nil]) nil)))
  (is (instance? Integer (get (clojure.set/map-invert [false 2]) false))))

(deftest project-preserves-selected-field-types-and-set-cardinality
  (let [r (checked "(:n (first (clojure.set/project #{{:n 2 :other \"word\"}} [:n])))
(:other (first (clojure.set/project #{{:n 2 :other \"word\"}} [:n])) :default)
(bounded-count 0 (clojure.set/project nil [:n]))
(inc (:n (first (clojure.set/project #{{:n \"bad\"}} [:n]))))
(clojure.set/project 42 [:n])
(clojure.set/project #{})")]
    (is (= ["2" ":default" "0"] (mapv #(type-at r %) [2 3 4])))
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= #{{:n 2}} (clojure.set/project #{{:n 2 :other "word"}} [:n])))
  (is (= #{} (clojure.set/project nil [:n]))))

(deftest relation-rename-preserves-the-values-at-renamed-fields
  (let [r (checked "(:destination (first (clojure.set/rename #{{:source 2}} {:source :destination})))
(:source (first (clojure.set/rename #{{:source 2}} {:source :destination})) :default)
(bounded-count 0 (clojure.set/rename nil {:source :destination}))
(inc (:destination (first (clojure.set/rename #{{:source \"bad\"}} {:source :destination}))))
(clojure.set/rename 42 {:source :destination})
(clojure.set/rename #{})")]
    (is (= ["2" ":default" "0"] (mapv #(type-at r %) [2 3 4])))
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= #{{:destination 2}} (clojure.set/rename #{{:source 2}} {:source :destination})))
  (is (= #{} (clojure.set/rename nil {:source :destination}))))

(deftest set-select-checks-the-predicate-and-preserves-set-kind
  (let [r (checked "(bounded-count 0 (clojure.set/select (fn [_] true) #{1 2}))
(bounded-count 0 (clojure.set/select (fn [_] false) #{1 2}))
(clojure.set/select inc nil)
(clojure.set/select (fn [_] true) [\"word\"])
(clojure.set/select inc #{\"bad\"})
(clojure.set/select inc 42)
(clojure.set/select inc)")]
    (is (= ["2" "0" "nil?" "(s/coll-of string? :kind vector?)"]
           (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= #{1} (clojure.set/select number? #{1 :two})))
  (is (thrown? ClassCastException (clojure.set/select inc #{"bad"}))))

(deftest relation-index-types-projected-keys-and-nonempty-groups
  (let [r (checked "(s/fdef index :args (s/cat) :ret (s/map-of map? (s/coll-of map? :kind set? :min-count 1)))
(defn index [] (clojure.set/index #{{:id 1 :name \"a\"}} [:id]))
(:absent (clojure.set/index nil [:id]) :default)
(s/fdef wrong :args (s/cat) :ret (s/map-of map? int?))
(defn wrong [] (clojure.set/index #{{:id 1}} [:id]))
(clojure.set/index 42 [:id])
(clojure.set/index #{})")]
    (is (= ":default" (type-at r 4)))
    (is (= [[6 "TSP2322"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= {{:id 1} #{{:id 1 :name "a"}}}
         (clojure.set/index #{{:id 1 :name "a"}} [:id])))
  (is (thrown? IllegalArgumentException (clojure.set/index 42 [:id]))))

(deftest set-union-preserves-element-types-and-cardinality-bounds
  (let [r (checked "(first (clojure.set/union #{1} #{2}))
(clojure.set/union #{1 2} #{2 3 4})
(clojure.set/union nil #{})
(clojure.set/union #{} nil)
(clojure.set/union :single)
(subs (first (clojure.set/union #{1} #{2})) 0)
(clojure.set/union 42 #{1})")]
    (is (= ["int?" "(s/coll-of int? :kind set? :min-count 3 :max-count 5)"
            "nil?" "(s/coll-of t/never :kind set? :max-count 0)" ":single"]
           (mapv #(type-at r %) [2 3 4 5 6])))
    (is (= [[7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= #{1 2 3 4} (clojure.set/union #{1 2} #{2 3 4})))
  (is (nil? (clojure.set/union nil #{})))
  (is (= #{} (clojure.set/union #{} nil))))

(deftest set-intersection-and-difference-use-cardinality-and-membership
  (let [r (checked "(first (clojure.set/difference #{:a :b} #{:b :c}))
(first (clojure.set/intersection #{:a :b} #{:b :c}))
(clojure.set/intersection #{} nil)
(clojure.set/intersection nil #{})
(clojure.set/intersection #{} #{:a} nil)
(clojure.set/difference nil #{:a})
(clojure.set/difference #{:a} [:a])
(defn remaining {:t/sig '[(s/coll-of keyword? :kind set? :min-count 4 :max-count 6) (s/coll-of keyword? :kind set? :max-count 2) :-> (s/coll-of keyword? :kind set? :min-count 2 :max-count 6)]} [all removed]
  (clojure.set/difference all removed))
(defn from-smallest {:t/sig '[(s/coll-of keyword? :kind set? :count 1) (s/coll-of string? :kind set? :count 2) :-> (s/nilable keyword?)]} [smaller larger]
  (first (clojure.set/intersection smaller larger)))
(clojure.set/intersection)")]
    (is (= [":a" ":b" "(s/coll-of t/never :kind set? :max-count 0)" "nil?" "nil?" "nil?" "t/unknown"]
           (mapv #(type-at r %) (range 2 9))))
    (is (= [[13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (let [tree (sorted-set-by (fn [_ _] 0) "x")]
    (is (= #{:a} (clojure.set/intersection #{:a} tree)))
    (is (empty? (clojure.set/intersection tree #{:a})))
    (is (empty? (clojure.set/difference tree #{:a})))
    (is (= #{"x"} (clojure.set/difference tree #{:a :b})))))

(deftest apply-set-overlap-checks-finite-spreads
  (let [r (checked "(first (apply clojure.set/intersection [#{:a :b} #{:b :c}]))
(first (apply clojure.set/difference #{:a :b} [#{:b}]))
(apply clojure.set/difference [:unchanged])
(apply clojure.set/intersection nil [#{}])
(apply clojure.set/intersection [])
(apply clojure.set/difference nil)
(let [intersection (fn [a b] :replacement)] (apply intersection [1 2]))
(defn common {:t/sig '[(s/coll-of (s/coll-of keyword? :kind set? :max-count 2) :min-count 1 :max-count 3) :-> (s/coll-of keyword? :kind set? :max-count 2)]} [groups]
  (apply clojure.set/intersection groups))
(defn unbounded {:t/sig '[(s/coll-of (s/coll-of keyword? :kind set?) :min-count 1) :-> any?]} [groups]
  (apply clojure.set/intersection groups))")]
    (is (= [":b" ":a" ":unchanged" "nil?" ":replacement"]
           (mapv #(type-at r %) [2 3 4 5 8])))
    (is (= "t/unknown" (main/type-at r "sample.clj" 12 3)))
    (is (= [[6 "TSP2554"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest apply-set-overlap-respects-rebindings-and-externs
  (let [r (checked "(with-redefs-fn {#'clojure.set/intersection (fn [& _] [:replacement])}
  (fn [] nil))
(apply clojure.set/intersection [#{:a} #{:a}])")]
    (is (= "t/unknown" (type-at r 4))))
  (let [source (parse/parse-string "external.clj" "(ns external (:require [clojure.set :as sets]))
(apply sets/intersection [#{:a} #{:a}])
(first (apply sets/difference [#{:a :b} #{:b}]))")
        entry {:source :extern
               :type {:t :fn :arities [{:params [t/any t/any] :ret (t/prim :string)}]}}
        r (check/check-files [source] {:extern-contracts {:vars {'clojure.set/intersection entry}}})]
    (is (= ["string?" ":a"]
           (mapv #(main/type-at r "external.clj" % 1) [2 3])))
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest tuple-contracts-check-positions-and-length
  (let [r (checked "(s/fdef pair :args (s/cat :p (s/tuple int? string?)) :ret string?)
(defn pair [[id text]] (subs text id))
(pair [1 \"text\"])
(pair [\"text\" 1])
(pair [1])
(pair [1 \"text\" 2])
(defn forward [^clojure.lang.IPersistentVector v] (pair v))")]
    (is (= ["TSP2345" "TSP330-01" "TSP330-01" "TSP210-01"] (codes r)) (pr-str (:diagnostics r)))
    (is (= #{:tuple-length} (:reasons (last (:diagnostics r)))))
    (is (= "string?" (type-at r 4)))))

(deftest homogeneous-spec-checks-the-known-positions-before-their-widened-type
  (let [api (parse/parse-string "rows.clj" "(ns rows (:require [clojure.spec.alpha :as s]))
(s/def ::states (s/coll-of #{:ready :done} :kind vector?))
(s/fdef states :args (s/cat :values ::states) :ret ::states)
(defn states [values] values)
(s/fdef labels :args (s/cat) :ret (s/coll-of qualified-ident? :kind vector?))
(defn labels [] [:ready/code 'done/code])")
        client (parse/parse-string "client.clj" "(ns client (:require [rows :as rows] [clojure.spec.alpha :as s]))
(let [states [:ready :done]] (rows/states states))
(let [states [:ready :bad]] (rows/states states))
(s/fdef unexpected :args (s/cat) :ret (s/coll-of qualified-ident? :kind vector?))
(defn unexpected [] [:ready/code 'plain])
(mapv namespace (rows/labels))")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/coll-of string? :kind vector?)" (main/type-at result "client.clj" 6 1))))
  (is (s/valid? (s/coll-of #{:ready :done} :kind vector?) [:ready :done]))
  (is (not (s/valid? (s/coll-of #{:ready :done} :kind vector?) [:ready :bad]))))

(deftest positions-distinguish-absence-nil-and-defaults
  (let [r (checked "(let [[id text & rest :as pair] [1 \"text\" nil]] (nth pair 1))
(first [nil 1])
(second [1])
(nth [nil] 0 :missing)
(nth [nil] 1 :missing)
(nth [nil] 1)
#_(t/ignore TSP330-02 \"Verifier fixture\") (nth [1] 2)
#_(t/ignore TSP330-02 \"Fixed\") (nth [1] 0)
(let [[id & tail] [1 \"text\"]] (first tail))")]
    (is (= ["TSP330-02" "TSP2578"] (codes r)) (pr-str (:diagnostics r)))
    (is (= {:cast 0 :any 0 :ignore 2} (:trust r)))
    (is (= ["\"text\"" "nil?" "nil?" "nil?" ":missing" "\"text\""]
           (mapv #(type-at r %) [2 3 4 5 6 10])))))

(deftest tuple-positions-bind-generic-parameters
  (let [r (checked "(defn text {:t/sig '(t/all [a] [(s/tuple int? a) :-> a])} [[_ value]] value)
(text [1 \"Ada\"])
(text [1 true])")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["\"Ada\"" "true"] (mapv #(type-at r %) [3 4])))))

(deftest named-map-edits-keep-integer-and-boolean-keys
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef accept :args (s/cat :value (s/tuple string? string? #{:missing})) :ret keyword?)
(defn accept [_] :ok)
(defn adjust [m] (-> m (assoc 0 \"new\") (dissoc false)))
(defn set-flag [m] (assoc m false 8))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(let [m (a/adjust {0 1 false :remove :label \"kept\"})]
  (a/accept [(get m 0) (:label m) (get m false :missing)])
  (inc (get m 0)))
(let [m (a/set-flag {:label \"kept\" false \"old\"})]
  (inc (get m false))
  (subs (:label m) 0)
  (subs (get m false) 0))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest named-map-edits-refine-open-map-contracts-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn stamp [m] (-> m (assoc :result/label \"ready\") (dissoc :obsolete)))
(defn removed [m] (dissoc m :obsolete))
(defn put-int [m] (assoc m 7 42))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :m map?) :ret string?)
(defn label [m] (:result/label (a/stamp m)))
(s/fdef missing :args (s/cat :m map?) :ret #{:absent})
(defn missing [m] (get (a/removed m) :obsolete :absent))
(s/fdef value :args (s/cat :m map?) :ret int?)
(defn value [m] (get (a/put-int m) 7))
(s/fdef invalid :args (s/cat :m map?) :ret int?)
(defn invalid [m] (:result/label (a/stamp m)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 9 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest named-map-edits-preserve-dictionary-types-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef absent :args (s/cat :value #{:missing}) :ret keyword?)
(defn absent [_] :ok)
(defn rewrite [m] (-> m (assoc \"port\" 5432) (dissoc \"password\")))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef connect :args (s/cat :m (s/map-of string? string?)))
(defn connect [m]
  (let [r (a/rewrite m)]
    (subs (get r \"host\" \"\") 0)
    (inc (get r \"port\" 0))
    (a/absent (get r \"password\" :missing))
    (inc (get r \"host\" \"\"))))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest named-map-edits-apply-clojure-nil-semantics-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::ready boolean?)
(s/def ::state (s/keys :req-un [::ready]))
(s/fdef accept :args (s/cat :state ::state) :ret keyword?)
(defn accept [_] :ok)
(s/fdef nothing :args (s/cat :state nil?) :ret keyword?)
(defn nothing [_] :ok)
(defn initialize [m] (-> m (dissoc :old) (assoc :ready true)))
(defn strip [m] (dissoc m :old))
(defn clear [m] (-> m (assoc :old 1) (dissoc :old)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/initialize nil))
(a/nothing (a/strip nil))
(a/nothing (a/clear nil))
(subs (:ready (a/initialize nil)) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest named-map-transformations-preserve-caller-fields
  (let [r (checked "(defn normalize [m] (-> m (assoc :version 1) (dissoc :temp)))
(let [f normalize] (:name (f {:name \"Ada\" :version \"old\" :temp true})))
(:enabled (normalize {:enabled false}))
(:version (normalize {:version \"old\"}))
(:temp (normalize {:temp true}))
(defn remove-dynamic [m k] (dissoc m k))
(:name (remove-dynamic {:name \"Ada\"} :temp))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["\"Ada\"" "false" "int?" "nil?" "t/unknown"]
           (mapv #(type-at r %) [3 4 5 6 8])))))

(deftest map-transformations-use-spec-across-namespaces
  (let [consumer "(ns client (:require [provider :as p]))
(:id (p/stamp {:app/name \"Ada\" :id 7}))
(p/stamp {:app/name 42})"
        provider "(ns provider (:require [clojure.spec.alpha :as s]))
(s/def :app/name string?)
(s/def ::required (s/keys :req [:app/name]))
(s/fdef stamp :args (s/cat :m ::required) :ret map?)
(defn stamp [m] (assoc m :app/name (clojure.string/upper-case (:app/name m))))"
        result (check/check-files [(parse/parse-string "client.clj" consumer)
                                   (parse/parse-string "provider.clj" provider)] {})]
    (is (= ["TSP2322"] (codes result)) (pr-str (:diagnostics result)))
    (is (= "7" (main/type-at result "client.clj" 2 1)))))

(deftest uncertain-var-roots-do-not-prove-a-map-transformation
  (let [r (checked "(defn stamp [m] (assoc m :version 1))
(with-redefs [stamp (fn [_] {})] (:id (stamp {:id 7})))
(defn ^:dynamic *stamp* [m] (assoc m :version 1))
(:id (*stamp* {:id 7}))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["t/unknown" "t/unknown"] (mapv #(type-at r %) [3 5])))))
