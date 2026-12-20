(ns typespec.maps-regression-test
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(defn infer-type
  ([source] (infer-type source {}))
  ([source locals]
   (let [file (parse/parse-string "maps-regression.clj" source)]
     (binding [check/*diags* (atom [])]
       (check/infer {:env {} :file file :locals locals :opts {:strict-nil true}}
                    (first (:forms file)))))))

(defn alternatives [ty] (set (t/members {} ty)))
(defn map-type [req opt] {:t :map :req req :opt opt})

(deftest a-single-key-lookup-preserves-defaults-and-source-evidence
  (let [integer (t/prim :int)
        required (map-type {:value t/nil-t} {})
        optional (map-type {} {:value t/nil-t})
        local (t/with-assumption (map-type {:value integer} {}) :cast)
        file (parse/parse-string
              "amount.clj"
              "(ns amount)
(defn amount {:t/sig '[int? :-> int?]} [x] x)
(amount (:value {:value 4}))
(amount (:value {:value \"bad\"}))
(defn open-amount {:t/sig '[map? :-> int?]} [m]
  (amount (:value m)))")]
    (is (= t/nil-t (infer-type "(:value m 42)" {'m required})))
    (is (= #{t/nil-t (t/lit 42)} (alternatives (infer-type "(:value m 42)" {'m optional}))))
    (let [value (infer-type "(:value m)" {'m local})]
      (is (= integer value))
      (is (= :cast (t/assumption value))))
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[4 "TSP2345"] [6 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= {:reason :unknown-map-key :file "amount.clj" :symbol ":value"}
               (select-keys (:unknown-origin (second issues)) [:reason :file :symbol])))))))

(deftest a-key-declared-in-one-map-alternative-can-be-read
  (let [value (parse/parse-string "database.clj"
                                 "(ns database (:require [clojure.spec.alpha :as s]))
(s/def ::dbtype string?)
(s/def ::jdbcUrl string?)
(s/def ::connection (s/or :db (s/keys :req-un [::dbtype]) :url (s/keys :req-un [::jdbcUrl])))
(s/fdef choose :args (s/cat :source ::connection))
(defn choose [source] (if (:jdbcUrl source) :url :db))
(s/fdef typo :args (s/cat :source ::connection))
(defn typo [source] (:jdbcURL source))")
        diagnostics (:diagnostics (check/check-files [value] {}))
        text (t/prim :string)
        database (map-type {:dbtype text} {})
        url (map-type {:jdbcUrl text} {})]
    (is (= [[8 "TSP2339"]] (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (doseq [form ["(:jdbcUrl source)" "(get source :jdbcUrl :absent)" "(get-in source [:jdbcUrl])"]]
      (is (= t/unknown (infer-type form {'source (t/union database url)})) form))
    (is (= #{text t/nil-t}
           (alternatives (infer-type "(:jdbcUrl source)"
                                     {'source (t/union (assoc database :complete-keys? true) url)}))))))

(deftest keyword-lookups-support-persistent-sets
  (let [enabled (t/lit :enabled)
        text (t/prim :string)
        numbers {:t :coll :kind :set :of (t/prim :int)}
        setting (map-type {:enabled text} {})
        flags {:t :coll :kind :set :of enabled :min-count 1 :max-count 1}
        file (parse/parse-string "branches.clj"
                                 "(ns branches)
(defn select-branches [types]
  (let [types (set (or (seq types) #{:enabled :disabled}))]
    (cond-> [] (:enabled types) (conj :enabled) (:disabled types) (conj :disabled))))")]
    (is (= enabled (infer-type "(:enabled #{:enabled})")))
    (is (= (t/lit :missing) (infer-type "(:enabled #{:disabled} :missing)")))
    (is (= t/nil-t (infer-type "(:enabled flags)" {'flags numbers})))
    (is (= #{text enabled}
           (alternatives (infer-type "(:enabled source)" {'source (t/union setting flags)}))))
    (is (= #{(t/prim :keyword) t/nil-t}
           (alternatives (:of (infer-type "(mapv :enabled [#{:enabled} #{}])")))))
    (is (= enabled (infer-type "(let [{:keys [enabled]} #{:enabled}] enabled)")))
    (is (empty? (:diagnostics (check/check-files [file] {}))))))

(deftest fixed-write-paths-keep-map-shapes-with-unknown-keys
  (let [source "(ns paths (:require [clojure.spec.alpha :as s]))
(defn label {:t/sig '[(s/coll-of t/unknown) :-> string?]} [names]
  (let [config (reduce (fn [acc name] (assoc-in acc [:extras :names name] :enabled))
                       {:label \"original\"} names)]
    (:label config)))
(defn bad [key] (update-in {:counts {}} [:counts key] inc))
(defn undecided-index [index] (assoc-in [1 2] [index] 4))"
        result (check/check-files [(parse/parse-string "paths.clj" source)] {:strict-nil true})]
    (is (= [[6 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest integer-parameters-in-vector-write-paths
  (let [source "(ns vector-index)
(defn good {:t/sig '[int? :-> number?]} [i]
  (inc (nth (assoc-in [1 2] [i] 3) 0)))
(defn bad {:t/sig '[int? :-> number?]} [i]
  (inc (nth (assoc-in [1 2] [i] \"oops\") 0)))
(defn update-bad {:t/sig '[int? :-> t/unknown]} [i]
  (update-in [\"one\" \"two\"] [i] inc))
(defn nested {:t/sig '[int? :-> number?]} [i]
  (inc (first (:xs (assoc-in {:xs [1 2]} [:xs i] \"oops\")))))
(defn scalar {:t/sig '[int? :-> t/unknown]} [i]
  (assoc-in true [i] 3))"
        issues (:diagnostics (check/check-files [(parse/parse-string "vector_index.clj" source)] {}))]
    (is (= [[5 "TSP2345"] [7 "TSP2345"] [9 "TSP2345"] [11 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= 4 (inc (nth (assoc-in [1 2] [0] 3) 0))))
  (is (thrown? ClassCastException (inc (nth (assoc-in [1 2] [0] "oops") 0))))
  (is (thrown? ClassCastException (update-in ["one" "two"] [0] inc))))

(deftest indexing-mapped-rows-by-the-original-length-does-not-create-map-entries
  (let [source "(ns grid-last)
(defn read-id {:t/sig '[map? :-> t/unknown]} [item] (:id item))
(defn rows {:t/sig '[(s/coll-of (s/coll-of int? :kind vector?) :kind vector?) :-> t/unknown]} [xs]
  (let [result (cond-> (mapv (fn [row] (mapv (fn [x] {:id x}) row)) xs)
                 (seq xs) (assoc-in [(dec (count xs)) (dec (count (peek xs))) :last] true))]
    (mapv read-id (mapcat identity result))))"
        issues (:diagnostics (check/check-files [(parse/parse-string "grid_last.clj" source)] {}))]
    (is (empty? (filter #(= :error (:severity %)) issues)) (pr-str issues))))

(deftest named-keyword-fields-override-the-typed-map-tail
  (let [file (parse/parse-string "maps.clj" "(ns maps (:require [clojure.spec.alpha :as s]))
(s/def ::id string?)
(s/def ::note string?)
(defn field {:t/sig '[(t/keys {:req-un [::id] :opt-un [::note]} :rest (s/map-of keyword? number?)) :-> string?]}
  [m] (:id m))
(field {:id \"ok\" :note \"label\" :balance 2})
(field {:id \"ok\" :balance \"wrong\"})
(field {:id \"ok\" \"bad-key\" 2})
(field {:balance 2})
(defn value-at {:t/sig '(t/all [a] [(t/keys {:req-un [::id]} :rest (s/map-of keyword? a)) :-> (s/nilable a)])}
  [m] (get m :value))
(inc (or (value-at {:id \"ok\" :value 42}) 0))")
        result (check/check-files [file] {:strict-nil true})
        issues (:diagnostics result)
        contract (get-in result [:env :vars 'maps/field :type :arities 0 :params 0])
        restored (t/parse-type {:fail #(throw (ex-info "unreadable map type" {:form %}))}
                               (read-string (t/show contract)))]
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2741"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= contract restored))
    (is (= {:t :map-of :k (t/prim :keyword) :v (t/prim :number)} (:map-index restored)))))

(deftest exact-map-contracts-reject-known-extra-keys-and-require-closure-evidence
  (let [file (parse/parse-string "maps.clj" "(ns maps (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::row (s/keys :req-un [::id]))
(defn read-id {:t/sig '[(t/exact ::row) :-> int?]} [row] (:id row))
(defn empty-ok {:t/sig '[(t/partial (t/exact ::row)) :-> any?]} [row] row)
(read-id {:id 1})
(read-id {:id 1 :extra true})
(let [row {:id 1 :extra true}] (read-id row))
(defn from-open {:t/sig '[::row :-> int?]} [row] (read-id row))
(defn project {:t/sig '[::row :-> int?]} [row] (read-id (select-keys row [:id])))
(empty-ok {})
(empty-ok {:extra true})")
        result (check/check-files [file] {})
        issues (:diagnostics result)]
    (is (= [[7 "TSP2353"] [8 "TSP2353"] [9 "TSP210-01"] [12 "TSP2353"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= [:extra] (:type-path (second issues))))
    (is (= #{:key-presence} (:reasons (nth issues 2))))
    (is (= "[(t/exact :maps/row) :-> int?]" (t/show (get-in result [:sigs 'maps/read-id]))))))

(deftest map-merge-keeps-fields-across-typed-open-tails
  (let [file (parse/parse-string "maps.clj" "(ns maps (:require [clojure.spec.alpha :as s]))
(s/fdef tagged :args (s/cat) :ret (s/map-of keyword? int?))
(s/fdef data :args (s/cat) :ret (s/map-of string? int?))
(subs (get (merge {\"id\" \"ready\"} (tagged)) \"id\") 0)
(inc (get (merge {\"id\" \"ready\"} (tagged)) :attempt 0))
(inc (get (merge {\"id\" \"ready\"} (tagged)) \"id\"))
(inc (get (merge {\"id\" \"ready\"} (data)) \"id\"))
(inc (get (merge {\"id\" 7} (data)) \"id\"))")
        result (check/check-files [file] {})
        issues (:diagnostics result)]
    (is (= [[6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest direct-dissoc-checks-arity-and-target-when-removing-a-key
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/fdef accept :args (s/cat :value (s/keys :req-un [::label])) :ret string?)
(defn accept [x] (:label x))
(defn keep-label [] (dissoc {:label \"ok\" :unused true} :unused))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/keep-label))
(inc (dissoc 7))
(inc (apply dissoc [7]))
(dissoc)
(dissoc 42 :key)
(dissoc (java.util.HashMap.) :key)
(apply dissoc [42 :key])
(nil? (dissoc nil :key))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[5 "TSP2554"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest direct-assoc-checks-arity-pairs-and-target-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/fdef label :args (s/cat :items (s/keys :req-un [::label])) :ret string?)
(defn label [items] (:label items))
(s/fdef with-label :args (s/cat :text string?))
(defn with-label [text] (assoc nil :label text))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label (a/with-label \"ok\"))
(subs (nth (assoc [1 \"old\"] 1 \"new\") 1) 0)
(assoc {} :x)
(assoc {} :x 1 :dangling)
(assoc 42 :x 1)
(assoc (java.util.HashMap.) :x 1)
(apply assoc [42 :x 1])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[4 "TSP2554"] [5 "TSP2554"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest merge-with-checks-overlapping-open-spec-fields
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::amount int?)
(s/def :incoming/amount string?)
(s/def ::base (s/keys :req-un [::amount]))
(s/def ::optional (s/keys :opt-un [::amount]))
(s/def ::incoming (s/keys :req-un [:incoming/amount]))
(s/fdef joined :args (s/cat :left ::base :right ::incoming))
(defn joined [left right] (merge-with (fn [n text] (str n \"/\" text)) left right))
(s/fdef bad :args (s/cat :left ::base :right ::incoming) :ret map?)
(defn bad [left right] (merge-with + left right))
(s/fdef spread :args (s/cat :left ::optional :right ::incoming))
(defn spread [left right] (apply merge-with (fn [n text] (str n \"/\" text)) [left right]))
(s/fdef unknown-extra :args (s/cat :left ::incoming :right (s/keys)))
(defn unknown-extra [left right] (merge-with (fn [_ value] value) left right))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (:amount (a/joined {:amount 18} {:amount \"ok\"})) 0)
(inc (:amount (a/joined {:amount 18} {:amount \"ok\"})))
(subs (:amount (a/spread {} {:amount \"ok\"})) 0)
(subs (:amount (a/spread {:amount 18} {:amount \"ok\"})) 0)
(subs (:amount (a/unknown-extra {:amount \"ok\"} {:amount 18})) 0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 10 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest merge-with-types-indexed-maps-and-known-fields
  (let [source "(ns scores (:require [clojure.spec.alpha :as s]))
(s/def ::scores (s/map-of keyword? int?))
(s/def ::names (s/map-of keyword? string?))
(s/fdef totals :args (s/cat :left ::scores :right ::scores) :ret ::scores)
(defn totals [left right] (merge-with + left right))
(s/fdef spread :args (s/cat :left ::scores :right ::scores) :ret ::scores)
(defn spread [left right] (apply merge-with + [left right]))
(s/fdef known :args (s/cat :extra ::scores) :ret int?)
(defn known [extra] (:count (merge-with + {:count 1} extra)))
(s/fdef wrong :args (s/cat :left ::scores :right ::names) :ret map?)
(defn wrong [left right] (merge-with + left right))
(s/fdef unchanged :args (s/cat :left ::scores) :ret ::scores)
(defn unchanged [left] (merge-with + left nil {}))
(s/fdef widened :args (s/cat :left ::scores :right (s/map-of string? int?)) :ret ::scores)
(defn widened [left right] (merge-with + left right))"
        issues (:diagnostics (check/check-files [(parse/parse-string "scores.clj" source)] {}))]
    (is (= [[11 "TSP2345"] [15 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"returns \(s/map-of .*string\?" (:message (second issues)))))
  (is (= {:count 3 :other 4} (merge-with + {:count 1} {:count 2 :other 4}))))

(deftest merge-with-as-a-function-value
  (let [source "(ns totals (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of keyword? int?))
(defn sum-counts {:t/sig '[(s/coll-of ::counts) :-> ::counts]} [maps]
  (reduce (partial merge-with +) {} maps))
(defn combine {:t/sig '[::counts ::counts :-> ::counts]} [left right]
  (let [add-counts (partial clojure.core/merge-with +)]
    (add-counts left right)))
(let [add-counts (partial merge-with +)] (:a (add-counts {:a 1} {:a 2})))
(let [merge-maps merge-with] (:b (merge-maps 42 {:a 1} {:b 2})))
(let [add-counts (partial merge-with + {:a 1})] (add-counts {:a \"bad\"}))
((partial merge-with))
(let [merge-with (fn [_ _] :shadowed)] ((partial merge-with +) {:a 1}))"
        result (check/check-files [(parse/parse-string "totals.clj" source)] {:strict true})]
    (is (= [[10 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["3" "2" ":shadowed"]
           (mapv #(main/type-at result "totals.clj" % 1) [8 9 12]))))
  (let [source (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs [clojure.core/merge-with (fn [& _] :replaced)]
  (let [combine clojure.core/merge-with] (combine + {:a 1} {:a 2})))")
        result (check/check-files [source] {})]
    (is (= "t/unknown" (main/type-at result "rebound.clj" 2 1))))
  (is (= {:a 3 :b 4} (reduce (partial merge-with +) {} [{:a 1} {:a 2 :b 4}])))
  (is (= {:a 1 :b 2} ((partial merge-with 42) {:a 1} {:b 2}))))

(deftest merge-with-set-union-as-a-function-value
  (let [source "(ns labels (:require [clojure.spec.alpha :as s]
                                       [clojure.set :as set]))
(s/def ::labels (s/map-of keyword? (s/coll-of keyword? :kind set?)))
(defn merge-labels {:t/sig '[(s/coll-of ::labels) :-> ::labels]} [maps]
  (reduce (partial merge-with set/union) {} maps))
(let [join-sets set/union]
  (name (first (join-sets #{:left} #{:right}))))
((partial merge-with set/union) {:tag #{:left}} {:tag 42})"
        result (check/check-files [(parse/parse-string "labels.clj" source)] {:strict true})]
    (is (= [[8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= {:tag #{:left :right}}
         (reduce (partial merge-with set/union) {} [{:tag #{:left}} {:tag #{:right}}]))))

(deftest map-combiners-check-the-positions-of-spread-arguments
  (let [source "(ns spread (:require [clojure.spec.alpha :as s] [clojure.set :as set]))
(defn open-union {:t/sig '[(s/coll-of (s/coll-of keyword? :kind set? :count 1) :min-count 2) :-> t/unknown]} [sets]
  (apply set/union #{:seed} sets))
(defn open-merge {:t/sig '[(s/coll-of (s/map-of keyword? int?) :min-count 2) :-> t/unknown]} [maps]
  (apply (partial merge-with +) {:count 1} maps))
(:count (apply (partial merge-with +) {:count 1} [{:count 2} {:count 3}]))
(name (first (apply set/union #{:seed} [#{:left} #{:right}])))"
        result (check/check-files [(parse/parse-string "spread.clj" source)] {:strict true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["t/unknown" "t/unknown" "6" "string?"]
           (mapv (fn [[row col]] (main/type-at result "spread.clj" row col))
                 [[3 3] [5 3] [6 1] [7 1]]))))
  (is (= 3 (count (apply set/union #{:seed} [#{:left} #{:right}])))))

(deftest apply-merge-with-checks-its-callback-in-context
  (let [source "(ns totals (:require [clojure.spec.alpha :as s]))
(s/def ::values (s/map-of keyword? int?))
(s/fdef prefix :args (s/cat :left ::values :right ::values) :ret ::values)
(defn prefix [left right] (apply merge-with (fn [a b] (+ a b)) [left right]))
(s/fdef tail :args (s/cat :left ::values :right ::values) :ret ::values)
(defn tail [left right] (apply merge-with [(fn [a b] (+ a b)) left right]))
(s/fdef named :args (s/cat :left ::values :right ::values) :ret ::values)
(defn named [left right]
  (letfn [(combine [a b] (+ a b))]
    (apply merge-with combine [left right])))
(s/fdef wrong :args (s/cat :left ::values :right ::values))
(defn wrong [left right] (apply merge-with (fn [a _] (subs a 0)) [left right]))"
        issues (:diagnostics (check/check-files [(parse/parse-string "totals.clj" source)] {}))]
    (is (= [[12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest merge-with-preserves-facts-across-nilable-inputs
  (let [source "(ns totals (:require [clojure.spec.alpha :as s]))
(s/def ::values (s/map-of keyword? int?))
(s/def ::maybe-values (s/nilable ::values))
(s/fdef total :args (s/cat :left ::maybe-values :right ::maybe-values) :ret ::maybe-values)
(defn total [left right] (merge-with + left right))
(s/fdef spread :args (s/cat :left ::maybe-values :right ::maybe-values) :ret ::maybe-values)
(defn spread [left right] (apply merge-with (fn [a b] (+ a b)) [left right]))
(s/fdef forced :args (s/cat :left ::maybe-values :right ::maybe-values) :ret ::values)
(defn forced [left right] (merge-with + left right))
(s/fdef count-with-default :args (s/cat :left ::maybe-values) :ret int?)
(defn count-with-default [left] (:count (merge-with + left {:count 0})))
(s/fdef bad :args (s/cat :left ::maybe-values :right ::maybe-values))
(defn bad [left right] (merge-with (fn [a _] (subs a 0)) left right))
(defn false-base [] (inc (:count (merge-with + false {:count 1}))))"
        issues (:diagnostics (check/check-files [(parse/parse-string "totals.clj" source)] {}))]
    (is (= [[9 "TSP2322"] [13 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (nil? (merge-with + nil nil)))
  (is (= {:count 1} (merge-with + false {:count 1}))))

(deftest finite-map-discriminators-are-checked-against-whole-alternatives
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def :one/kind #{:one})
(s/def :two/kind #{:two})
(s/def ::kind #{:one :two})
(s/def :extra/kind #{:one :two :extra})
(s/def :one/value int?)
(s/def :two/value string?)
(s/def ::value int?)
(s/def ::known (s/or :one (s/keys :req-un [:one/kind]) :two (s/keys :req-un [:two/kind])))
(s/def ::payload (s/or :one (s/keys :req-un [:one/kind :one/value]) :two (s/keys :req-un [:two/kind :two/value])))
(s/fdef accept :args (s/cat :item ::known))
(defn accept [item] (:kind item))
(s/fdef payload :args (s/cat :item ::payload))
(defn payload [item] (:value item))
(s/fdef either :args (s/cat :item (s/keys :req-un [::kind])))
(defn either [item] (accept item))
(s/fdef outside :args (s/cat :item (s/keys :req-un [:extra/kind])))
(defn outside [item] (accept item))
(s/fdef incompatible :args (s/cat :item (s/keys :req-un [::kind ::value])))
(defn incompatible [item] (payload item))
(s/fdef accept-rows :args (s/cat :rows (s/coll-of ::known :kind vector?)))
(defn accept-rows [rows] rows)
(s/fdef either-rows :args (s/cat :rows (s/coll-of (s/keys :req-un [::kind]) :kind vector?)))
(defn either-rows [rows] (accept-rows rows))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/either {:kind :one})
(a/either {:kind :two})
(a/either {:kind :extra})
(a/either-rows [{:kind :one} {:kind :two}])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 18 "TSP2345"] ["api.clj" 20 "TSP2345"] ["client.clj" 4 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest keyword-lookup-in-a-map-or-scalar-union-is-nilable
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::engine string?)
(s/def ::config (s/keys :req-un [::engine]))
(s/def ::database (s/or :description ::config :id int?))
(s/fdef driver :args (s/cat :input ::database) :ret string?)
(defn driver [input] (if-let [engine (:engine input)] (subs engine 0) \"fallback\"))
(s/fdef nullable :args (s/cat :input ::database) :ret (s/nilable string?))
(defn nullable [input] (:engine input))
(s/fdef invalid :args (s/cat :input ::database) :ret string?)
(defn invalid [input] (subs (:engine input) 0))
(s/fdef scalar :args (s/cat :input int?) :ret any?)
(defn scalar [input] (:engine input))
(s/def ::strategy keyword?)
(s/def ::strategy-input (s/or :wrapped (s/keys :req-un [::strategy]) :raw #{:left :right}))
(s/fdef choose :args (s/cat :input ::strategy-input) :ret keyword?)
(defn choose [input] (or (:strategy input) :left))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/driver 7)
(a/driver {:engine \"sql\"})
(a/driver {:engine :sql})
(a/nullable 7)
(a/nullable {:engine \"sql\"})
(a/choose :right)
(a/choose {:strategy :right})")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 10 "TSP2531"] ["api.clj" 12 "TSP2339"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "(s/nilable ::engine)" (main/type-at result "api.clj" 8 25)))))

(deftest keyword-lookup-treats-a-vector-alternative-as-absent
  (let [api (parse/parse-string "query.clj"
              "(ns query (:require [clojure.spec.alpha :as s]))
(s/def ::where string?)
(s/def ::tuple (s/tuple #{:inline} map?))
(s/def ::compiled (s/or :wrapped (s/keys :req-un [::where]) :inline ::tuple))
(s/fdef where :args (s/cat :query ::compiled) :ret (s/nilable string?))
(defn where [query] (:where query))
(s/fdef with-default :args (s/cat :query ::compiled) :ret string?)
(defn with-default [query] (subs (:where query \"fallback\") 0))
(s/fdef requires-where :args (s/cat :query ::compiled) :ret string?)
(defn requires-where [query] (subs (:where query) 0))
(s/fdef vector-only :args (s/cat :query ::tuple))
(defn vector-only [query] (:where query))")
        result (check/check-files [api] {})
        issues (:diagnostics result)]
    (is (= [[10 "TSP2531"] [12 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nested-map-literal-mismatches-point-to-the-field
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::host string?)
(s/def ::port int?)
(s/def ::connection (s/keys :req-un [::host ::port]))
(s/def ::settings (s/keys :req-un [::connection]))
(s/fdef connect :args (s/cat :settings ::settings) :ret string?)
(defn connect [{:keys [connection]}] (:host connection))
(s/fdef broken :args (s/cat) :ret ::settings)
(defn broken [] {:connection {:host \"localhost\" :port \"5432\"}})")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/connect {:connection {:host \"localhost\" :port 5432}})
(a/connect {:connection {:host \"localhost\" :port \"5432\"}})
(a/connect {:connection {:host \"localhost\"}})
(a/connect {:connection {:host 42 :port 5432}})
(a/connect {:connection \"malformed\"})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 9 "TSP2322" [:connection :port]]
            ["client.clj" 3 "TSP2322" [:connection :port]]
            ["client.clj" 4 "TSP2741" [:connection :port]]
            ["client.clj" 5 "TSP2322" [:connection :host]]
            ["client.clj" 6 "TSP2322" nil]]
           (mapv (juxt :file (comp :row :pos) :code :type-path) issues))
        (pr-str issues))
    (is (= ["at [:connection :port]: \"5432\" is not assignable to int?"
            "at [:connection :port]: \"5432\" is not assignable to int?"
            "at [:connection :port]: required key :port is missing"
            "at [:connection :host]: 42 is not assignable to string?"]
           (mapv :message (take 4 issues))))))

(deftest assoc-builds-a-non-nil-map-from-a-nilable-generic-map
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::code int?)
(s/fdef with-code :args (s/cat :data (s/nilable map?)) :ret (s/keys :req-un [::code]))
(defn with-code [data] (assoc data :code 403))
(s/fdef with-dynamic-key :args (s/cat :data (s/nilable map?) :key keyword?) :ret map?)
(defn with-dynamic-key [data key] (assoc data key 403))
(s/fdef bad-code :args (s/cat :data (s/nilable map?)) :ret (s/keys :req-un [::code]))
(defn bad-code [data] (assoc data :code :bad))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a]))
(ex-info \"x\" (a/with-code nil))
(inc (:code (a/with-code {})))
(ex-info \"x\" (a/with-dynamic-key nil :code))
(a/with-code \"not a map\")")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 8 "TSP2322"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest sorted-map-preserves-fields-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn settings [] (sorted-map :host \"db\" :port 5432))
(defn empty-settings [] (sorted-map))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (:host (a/settings)) 0)
(inc (:host (a/settings)))
(inc (:port (into (a/empty-settings) [[:port 5432]])))
(apply sorted-map [:host])
(sorted-map :host 1 \"text\" 2)
(sorted-map nil :nil \"text\" :text)
(sorted-map 1 :old 1N :new)")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2554"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [:host :port] (vec (keys (sorted-map :port 5432 :host "db")))))
  (is (= [nil "text"] (vec (keys (sorted-map "text" 1 nil 2)))))
  (is (thrown? ClassCastException (sorted-map :host 1 "text" 2))))

(deftest sorted-map-by-checks-the-comparator-and-known-pairs
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn settings [& kvs] (apply sorted-map-by compare kvs))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(ex-info \"test\" (a/settings :a 1))
(inc (a/settings :a 1))
(sorted-map-by (fn [x y] (compare x y)) :a 1 :b 2)
(sorted-map-by (java.util.Comparator/naturalOrder) :a 1 :b 2)
(sorted-map-by nil :a 1)
(sorted-map-by 42 :a 1)
(sorted-map-by nil :a 1 :b 2)
(sorted-map-by compare :a)
(apply sorted-map-by [compare :a])
(apply sorted-map-by [])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]
            ["client.clj" 9 "TSP2554"] ["client.clj" 10 "TSP2554"] ["client.clj" 11 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (instance? clojure.lang.PersistentTreeMap (sorted-map-by nil :a 1)))
  (is (= ["aa"] (keys (sorted-map-by #(compare (count %1) (count %2)) "aa" 1 "bb" 2))))
  (is (thrown? NullPointerException (sorted-map-by nil :a 1 :b 2))))

(deftest associative-writes-check-path-container-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]) (:import [java.time Instant]))
(s/def ::label string?)
(s/def ::row (s/keys :req-un [::label]))
(s/fdef accept :args (s/cat :row ::row) :ret keyword?)
(defn accept [_] :ok)
(s/fdef scalar-path :args (s/cat :path int?))
(defn scalar-path [path] (assoc-in {} path \"text\"))
(defn bad-update [] (update-in {} :path (constantly \"text\")))
(defn bad-spread [] (apply assoc-in [{} Instant/EPOCH \"text\"]))
(defn bad-spread-update [] (apply update-in [{} 7 (constantly \"text\")]))
(defn from-list [] (assoc-in {} (list :label) \"text\"))
(defn from-spread [] (apply assoc-in [{} [:label] \"text\"]))
(defn empty-path [] (assoc-in {} nil \"text\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/from-list))
(a/accept (a/from-spread))
(a/empty-path)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 7 "TSP2345"] ["api.clj" 8 "TSP2345"]
            ["api.clj" 9 "TSP2345"] ["api.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest apply-assoc-in-preserves-nested-tuple-positions-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/tuple int? string?))
(s/def ::row (s/keys :req-un [::pair]))
(s/fdef accept :args (s/cat :row ::row) :ret keyword?)
(defn accept [_] :ok)
(s/fdef write :args (s/cat :row ::row :args (s/tuple (s/tuple #{:pair} #{1}) string?)))
(defn write [row args] (apply assoc-in row args))
(s/fdef wrong :args (s/cat :row ::row))
(defn wrong [row] (apply assoc-in [row [:pair 1] 7]))
(s/fdef bounds :args (s/cat :row ::row))
(defn bounds [row] (apply assoc-in [row [:pair 3] \"bad\"]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/write {:pair [1 \"old\"]} [[:pair 1] \"new\"]))
(a/accept (a/wrong {:pair [1 \"old\"]}))
(apply assoc-in [{} [:note]])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 11 "TSP330-02"] ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest apply-update-in-checks-a-tuple-path-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::count int?)
(s/def ::note string?)
(s/def ::stats (s/keys :req-un [::count ::note]))
(s/fdef changed :args (s/cat :value (s/keys :req-un [::stats]) :path (s/tuple #{:stats} #{:count}) :by (s/tuple int?)))
(defn changed [value path by] (apply update-in value path + by))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(let [updated (a/changed {:stats {:count 1 :note \"ok\"}} [:stats :count] [2])]
  (inc (get-in updated [:stats :count]))
  (subs (get-in updated [:stats :note]) 0)
  (subs (get-in updated [:stats :count]) 0))
(apply update-in {:stats {:count 1}} [:stats :count] + [\"bad\"])
(apply update-in [{:stats {:count 1}} [:stats :count]])
(inc (get-in (apply update-in nil [:stats :count] (fnil + 0) [2]) [:stats :count]))")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= {:stats {:count 2}} (apply update-in nil [:stats :count] (fnil + 0) [2])))
  (is (= {nil 2} (apply update-in {} [] (fnil + 0) [2]))))

(deftest get-in-checks-path-container-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]) (:import [java.time Instant]))
(s/fdef bad :args (s/cat :path int?))
(defn bad [path] (get-in {:name \"ok\"} path))
(defn bad-apply [] (apply get-in [{:name \"ok\"} Instant/EPOCH :missing]))
(defn bad-default [] (get-in {:name \"ok\"} :name :missing))
(defn good [] (get-in {:name \"ok\"} (list :name)))
(defn same [] (get-in {:name \"ok\"} nil :missing))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/good) 0)
(subs (:name (a/same)) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 3 "TSP2345"] ["api.clj" 4 "TSP2345"] ["api.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest apply-get-in-preserves-tuple-paths-and-defaults
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::row (s/tuple int? string?))
(s/def ::container (s/keys :req-un [::row]))
(s/def ::path (s/tuple #{:row} #{1}))
(s/fdef read-label :args (s/cat :parts (s/tuple ::container ::path)))
(defn read-label [parts] (apply get-in parts))
(s/fdef missing :ret #{:missing})
(defn missing [] (apply get-in [{:row [1]} [:row 1] :missing]))
(s/fdef stored :ret nil?)
(defn stored [] (apply get-in [{:row [1 nil]} [:row 1] :missing]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/read-label [{:row [1 \"ok\"]} [:row 1]]) 0)
(inc (a/read-label [{:row [1 \"ok\"]} [:row 1]]))
(a/missing)
(a/stored)
(apply get-in [{}])
(inc (:row (apply get-in [{:row 1} nil :missing])))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest get-in-enumerates-boolean-path-steps
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::path (s/tuple #{:flags} boolean?))
(s/fdef label :args (s/cat :path ::path))
(defn label [path] (get-in {:flags {true \"enabled\" false \"disabled\"}} path))
(s/fdef stored :args (s/cat :flag boolean?) :ret (s/nilable string?))
(defn stored [flag] (get-in {:flags {true nil false \"enabled\"}} [:flags flag] :missing))
(s/fdef defaulted :args (s/cat :flag boolean?) :ret string?)
(defn defaulted [flag] (get-in {:flags {true \"enabled\"}} [:flags flag] \"fallback\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/label [:flags false]) 0)
(inc (a/label [:flags true]))
(subs (a/defaulted false) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest associative-writes-enumerate-boolean-path-steps
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef accept :args (s/cat :row (s/tuple int? string?)) :ret keyword?)
(defn accept [_] :ok)
(s/fdef keep-path :args (s/cat :flag boolean?))
(defn keep-path [flag]
  (let [m (update-in {:flags {true 1 false \"old\"}} [:flags flag] identity)]
    [(get-in m [:flags true]) (get-in m [:flags false])]))
(s/fdef change-path :args (s/cat :path (s/tuple #{:flags} boolean?)))
(defn change-path [path]
  (let [m (apply assoc-in [{:flags {true 1 false \"old\"}} path :changed])]
    [(get-in m [:flags true]) (get-in m [:flags false])]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/keep-path true))
(a/accept (a/keep-path false))
(a/accept (a/change-path [:flags true]))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest update-in-correlates-callback-results-with-possible-paths
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/tuple int? string?))
(s/def ::rows (s/keys :req-un [::pair]))
(s/fdef accept :args (s/cat :rows ::rows) :ret keyword?)
(defn accept [_] :ok)
(s/fdef direct :args (s/cat :rows ::rows :index #{0 1}))
(defn direct [rows index] (update-in rows [:pair index] identity))
(s/fdef spread :args (s/cat :rows ::rows :path (s/tuple #{:pair} #{0 1})))
(defn spread [rows path] (apply update-in [rows path identity]))
(s/fdef wrong :args (s/cat :rows ::rows :index #{0 1}))
(defn wrong [rows index] (update-in rows [:pair index] inc))
(s/fdef wrong-result :args (s/cat :rows ::rows :index #{0 1}))
(defn wrong-result [rows index] (update-in rows [:pair index] (constantly 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/direct {:pair [1 \"x\"]} 0))
(a/accept (a/spread {:pair [1 \"x\"]} [:pair 1]))
(a/accept (a/wrong-result {:pair [1 \"x\"]} 1))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 11 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest apply-update-checks-spread-callbacks-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::count int?)
(s/def ::label string?)
(s/fdef changed :args (s/cat :value (s/keys :req-un [::count ::label]) :by (s/tuple int?)))
(defn changed [value by] (apply update value :count + by))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (:count (a/changed {:count 1 :label \"ok\"} [2])))
(inc (:label (a/changed {:count 1 :label \"ok\"} [2])))
(apply update {:count 1} :count + [\"bad\"])
(apply update [{:count 1} :count])
(inc (:count (apply update {} :count (fnil + 0) [2])))")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= {:count 2} (apply update {} :count (fnil + 0) [2])))
  (is (thrown? ClassCastException (apply update {:count 1} :count + ["bad"]))))

(deftest update-preserves-vector-and-map-results-of-nullable-sources
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::row (s/tuple int? string?))
(s/def ::value (s/or :row ::row :indexed (s/map-of int? int?)))
(s/fdef accept :args (s/cat :value ::value) :ret keyword?)
(defn accept [_] :ok)
(s/fdef row-only :args (s/cat :value ::row) :ret keyword?)
(defn row-only [_] :ok)
(s/fdef change :args (s/cat :source (s/nilable ::row)))
(defn change [source] (update source 0 (fnil inc 0)))
(s/fdef spread :args (s/cat :source (s/nilable ::row)))
(defn spread [source] (apply update [source 0 (fnil inc 0)]))
(s/fdef invalid :args (s/cat :source (s/nilable ::row)))
(defn invalid [source] (update source 1 (fnil inc 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/change nil))
(a/accept (a/spread [7 \"label\"]))
(a/row-only (a/change nil))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 13 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest dissoc-removes-integer-and-boolean-map-keys-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef accept :args (s/cat :row (s/tuple #{:missing} string?)) :ret keyword?)
(defn accept [_] :ok)
(s/fdef wrong-kind :args (s/cat :row (s/tuple #{:present} string?)) :ret keyword?)
(defn wrong-kind [_] :ok)
(defn direct [] (let [m (dissoc {0 :present false \"right\"} 0)] [(get m 0 :missing) (get m false)]))
(defn spread [] (let [m (apply dissoc [{0 \"right\" false :present} false])] [(get m false :missing) (get m 0)]))
(s/fdef selected :args (s/cat :key boolean?))
(defn selected [key] (let [m (dissoc {2 \"right\" true :on false :off} key)] (get m 2)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/direct))
(a/accept (a/spread))
(a/wrong-kind (a/direct))
(subs (a/selected false) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest select-keys-projects-integer-and-boolean-keys-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef absent :args (s/cat :x #{:missing}) :ret keyword?)
(defn absent [_] :ok)
(s/fdef project :args (s/cat :ks (s/tuple #{2} boolean?)))
(defn project [ks] (select-keys {2 \"name\" true 7 false 8 :extra :secret} ks))
(defn direct [] (select-keys {2 \"name\" true 7 false 8 :extra :secret} [2 false]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(let [m (a/project [2 false])]
  (subs (get m 2) 0)
  (inc (get m false 0))
  (a/absent (get m :extra :missing))
  (inc (get m 2)))
(let [m (a/direct)]
  (inc (get m false))
  (a/absent (get m true :missing)))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest assoc-retains-integer-and-boolean-map-keys-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef accept :args (s/cat :row (s/tuple int? string?)) :ret keyword?)
(defn accept [_] :ok)
(defn direct [] (let [m (assoc {0 \"old\" false \"right\"} 0 3)] [(get m 0) (get m false)]))
(defn spread [] (let [m (apply assoc [{0 1 false 7} false \"new\"])] [(get m 0) (get m false)]))
(defn wrong [] (let [m (assoc {0 1 false \"right\"} false 3)] [(get m 0) (get m false)]))
(s/fdef toggle :args (s/cat :key boolean?))
(defn toggle [key] (let [m (assoc {0 1 true \"a\" false \"b\"} key \"new\")] [(get m 0) (get m false)]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/direct))
(a/accept (a/spread))
(a/accept (a/wrong))
(a/accept (a/toggle false))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest update-checks-integer-and-boolean-map-keys-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef expect :args (s/cat :row (s/tuple int? string?)) :ret keyword?)
(defn expect [_] :ok)
(defn fixed [] (let [m (update {0 1 false \"old\"} 0 inc)] [(get m 0) (get m false)]))
(defn spread [] (let [m (apply update [{0 1 false \"old\"} false subs 1])] [(get m 0) (get m false)]))
(defn invalid [] (update {0 \"old\"} 0 inc))
(defn wrong-result [] (let [m (update {0 1 false \"old\"} false (constantly 7))] [(get m 0) (get m false)]))
(s/fdef boolean-edit :args (s/cat :key boolean?))
(defn boolean-edit [key] (let [m (update {true 1 false \"old\"} key identity)] [(get m true) (get m false)]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/expect (a/fixed))
(a/expect (a/spread))
(a/expect (a/wrong-result))
(a/expect (a/boolean-edit false))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest assoc-callback-preserves-fields-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:refer-clojure :rename {assoc put}))
(s/def ::label string?)
(s/def ::flag boolean?)
(s/def ::row (s/keys :req-un [::label ::flag]))
(s/fdef line :args (s/cat :rows (s/tuple ::row)) :ret boolean?)
(defn line [_] true)
(defn direct [] (update [{:label \"old\"}] 0 put :flag true))
(defn spread [] (apply update [[{:label \"old\"}] 0 clojure.core/assoc :flag true]))
(defn wrong [] (update [{:label \"old\"}] 0 put :flag \"no\"))
(defn invalid [] (update [1] 0 put :flag true))
(defn odd-arity [] (update [{}] 0 put :flag))
(defn shadowed [] (let [put (fn [row k v] {:label row :flag v})] (update [\"old\"] 0 put :flag true)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/line (api/direct))
(api/line (api/spread))
(api/line (api/wrong))
(api/line (api/shadowed))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 11 "TSP2345"] ["api.clj" 12 "TSP2554"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest apply-assoc-types-pairs-from-contracts-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef add-settings :args (s/cat :pair (s/tuple #{:host} string?)))
(defn add-settings [pair] (apply assoc {:port 5432} pair))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (:host (a/add-settings [:host \"db\"])) 0)
(inc (:host (a/add-settings [:host \"db\"])))
(inc (nth (apply assoc [1 \"x\"] [1 2]) 1))
(subs (:host (apply assoc nil [:host \"db\"])) 0)
(apply assoc [1 :key 2])
(apply assoc [nil :key])
(apply assoc [nil :key 1 :odd])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2554"] ["client.clj" 8 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [1 2] (apply assoc [1 "x"] [1 2])))
  (is (thrown? IllegalArgumentException (apply assoc [nil :key 1 :odd]))))

(deftest apply-dissoc-keeps-other-keys-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::keep string?)
(s/def ::drop int?)
(s/fdef cleaned :args (s/cat :source (s/keys :req-un [::keep ::drop]) :keys (s/tuple #{:drop})))
(defn cleaned [source keys] (apply dissoc source keys))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (:keep (a/cleaned {:keep \"label\" :drop 42} [:drop])) 0)
(inc (:keep (a/cleaned {:keep \"label\" :drop 42} [:drop])))
(inc (get (apply dissoc {:keep 2 :drop \"x\"} [:drop]) :drop 1))
(inc (apply dissoc [3]))
(apply dissoc [3 :drop])
(apply dissoc [])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= {:keep "label"} (apply dissoc {:keep "label" :drop 42} [:drop])))
  (is (= 3 (apply dissoc [3])))
  (is (thrown? ClassCastException (apply dissoc [3 :drop])))
  (let [source (parse/parse-string "callback.clj" "(ns callback)
(def entries (atom {}))
(swap-vals! entries dissoc :entry)")
        result (check/check-files [source] {})]
    (is (empty? (filter #(= :error (:severity %)) (:diagnostics result))))))

(deftest apply-merge-uses-the-entries-of-a-final-map
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn options [] (apply merge {:host \"old\"} {:host \"db\" :port 5432}))
(defn optional [include-port?] (apply merge {:host \"db\"} (if include-port? {:port 5432} {})))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (:port (a/options)))
(subs (:host (a/options)) 0)
(inc (:host (a/options)))
(inc (get (a/optional false) :port 0))
(apply merge nil {})
(apply merge {:port 1})")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "nil?" (main/type-at result "client.clj" 6 1)))
    (is (= "t/unknown" (main/type-at result "client.clj" 7 1))))
  (is (= {:host "db" :port 5432}
         (apply merge {:host "old"} {:host "db" :port 5432})))
  (is (nil? (apply merge nil {})))
  (is (map-entry? (apply merge {:port 1}))))

(deftest apply-merge-uses-known-spread-maps-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(def ^:private defaults {:host \"db\"})
(alter-var-root #'defaults merge {:port 5432})
(defn settings [overlays] (apply merge {:host \"db\"} overlays))
(s/fdef settings :args (s/cat :overlays (s/tuple nil? (s/keys :req-un [::port] :opt-un [::host]))))
(s/def ::host string?)
(s/def ::port int?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/def ::host string?)
(s/def ::port int?)
(defn connect [m] m)
(s/fdef connect :args (s/cat :config (s/keys :req-un [::host ::port])) :ret map?)
(connect (a/settings [nil {:port 5432}]))
(subs (:host (a/settings [nil {:port 5432}])) 0)
(inc (:host (a/settings [nil {:port 5432}])))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= {:host "db" :port 5432}
         (apply merge {:host "db"} [nil {:port 5432}]))))

(deftest merge-preserves-shapes-through-nil-overlays-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::limit int?)
(s/fdef options :args (s/cat :extra? boolean?) :ret (s/keys :req-un [::limit]))
(defn options [extra?] (merge {:limit 1} (when extra? {:limit 2})))
(s/fdef broken :args (s/cat :extra? boolean?) :ret (s/keys :req-un [::limit]))
(defn broken [extra?] (merge {:limit 1} (when extra? {:limit \"invalid\"})))
(defn defaults [] (merge nil {:limit 1} nil))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (:limit (a/options false)))
(inc (:limit (a/defaults)))
(subs (:limit (a/defaults)) 0)
(merge)
(merge nil nil)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 6 "TSP2322"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["nil?" "nil?"] (mapv #(main/type-at result "client.clj" % 1) [5 6]))))
  (is (= {:limit 1} (merge nil {:limit 1} nil)))
  (is (nil? (merge nil nil))))

(deftest merge-keeps-unknown-keys-and-overwrites-in-open-maps
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn stage [{:keys [source-query] :as query}]
  (let [current (merge {:kind :default} (dissoc query :source-query))]
    [(:kind current) (:joins current)]))
(s/def ::label string?)
(s/fdef overlay :args (s/cat :input (s/keys :opt-un [::label])))
(defn overlay [input] (merge {:count 1} input))
(s/fdef fixed :args (s/cat :input (s/keys :opt-un [::label])))
(defn fixed [input] (merge {:count 1} input {:count 2}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/stage {:joins [:initial]})
(inc (:count (a/overlay {:count \"invalid\"})))
(inc (:count (a/fixed {:count \"ignored\"})))
(inc (:count (merge {:count 1} {})))
(inc (:count (merge {} {:count \"invalid\"})))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP210-01"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= {:kind :override :joins [:initial]}
         (merge {:kind :default} (dissoc {:kind :override :joins [:initial] :source-query {}} :source-query)))))

(deftest merge-keeps-required-fields-before-an-untyped-overlay
  (let [locals {'overlay t/unknown}
        open (infer-type "(merge {:id 1} overlay)" locals)
        overwritten (infer-type "(merge {:id 1} overlay {:id 2})" locals)
        spread (infer-type "(apply merge {:id 1} [overlay {:id 2}])" locals)
        projected (infer-type "(merge (select-keys overlay [:id]) overlay)" locals)
        required #(t/sub-result {} %1 (map-type {%2 t/any} {}))
        untyped-receiver (infer-type "(merge overlay {:id 2})" locals)]
    (is (= {:id t/unknown} (:req open)))
    (is (false? (:complete-keys? open)))
    (is (= {:id (t/lit 2)} (:req overwritten) (:req spread)))
    (is (= :proved (:status (required open :id))))
    (is (= {:status :inconclusive :reasons #{:key-presence}}
           (required overwritten :other) (required projected :id)))
    (is (= t/unknown untyped-receiver)))
  (is (= {:id "updated" :other :retained}
         (merge {:id 1 :other :retained} [:id "updated"])))
  (is (= [:left {:id 2}] (merge [:left] {:id 2}))))

(deftest successful-keyword-tag-test-proves-an-open-map-key
  (let [file (parse/parse-string "tags.clj" "(ns tags (:require [clojure.spec.alpha :as s]))
(s/def ::kind some?)
(s/fdef accept :args (s/cat :m (s/keys :req-un [::kind])))
(defn accept [m] (:kind m))
(defn ready? [m] (= (:kind m) :ready))
(defn via-keyword [overlay]
  (let [m (merge {:name \"entry\"} overlay)]
    (when (= (:kind m) :ready) (accept m))))
(defn via-get [overlay]
  (let [m (merge {:name \"entry\"} overlay)]
    (when (= (get m :kind) :ready) (accept m))))
(defn via-guard [overlay]
  (let [m (merge {:name \"entry\"} overlay)]
    (when (ready? m) (accept m))))
(defn unsafe [overlay]
  (let [m (merge {:name \"entry\"} overlay)]
    (when (not= (:kind m) :ready) (accept m))))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[17 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest non-nil-lookups-prove-an-unlisted-key-of-an-inferred-open-map
  (let [file (parse/parse-string "present.clj" "(ns present (:require [clojure.spec.alpha :as s]))
(s/def ::kind some?)
(s/fdef accept :args (s/cat :m (s/keys :req-un [::kind])) :ret some?)
(defn accept [m] (:kind m))
(defn via-some [overlay]
  (let [row (merge {:label \"entry\"} overlay)]
    (if (some? (get row :kind))
      (accept row)
      (:kind row))))
(defn via-truthiness [overlay]
  (let [row (merge {:label \"entry\"} overlay)]
    (when (:kind row) (accept row))))
(defn with-default [overlay]
  (let [row (merge {:label \"entry\"} overlay)]
    (when (some? (:kind row :default)) (accept row))))")
        override (parse/parse-string "override.clj" "(ns override)
(alter-var-root #'clojure.core/some? (constantly (constantly true)))")
        result (check/check-files [file] {:strict-nil true})
        issues (:diagnostics result)
        overridden (:diagnostics (check/check-files [file override] {:strict-nil true}))]
    (is (= [[15 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "nil?" (main/type-at result "present.clj" 9 7)))
    (is (= [[8 "TSP210-01"] [15 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) overridden))
        (pr-str overridden)))
  (let [source "(when (some? (:kind row)) row)"
        closed (assoc (map-type {:label (t/prim :string)} {}) :inferred true :complete-keys? true)
        indexed {:t :map-of :k (t/prim :string) :v (t/prim :int)}]
    (is (= t/nil-t (infer-type source {'row closed})))
    (is (= t/nil-t (infer-type source {'row indexed})))))

(deftest get-in-propagates-java-map-values-through-paths
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn environment [] (System/getenv))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/def ::environment #(instance? java.util.Map %))
(s/fdef prefix :args (s/cat :key string?) :ret string?)
(defn prefix [key] (subs (get-in {::environment (a/environment)} [::environment key] \"\") 0))
(s/fdef wrong :args (s/cat :key string?) :ret (s/nilable number?))
(defn wrong [key]
  (when-let [value (get-in {::environment (a/environment)} [::environment key])] (inc value)))
(s/fdef unguarded :args (s/cat :key string?) :ret string?)
(defn unguarded [key] (get-in {::environment (a/environment)} [::environment key]))
(s/fdef first-char :args (s/cat :key string?) :ret char?)
(defn first-char [key] (get-in {::environment (a/environment)} [::environment key 0] \\?))
(prefix \"PATH\")
(prefix 42)
(s/fdef fixed-path :args (s/cat) :ret string?)
(defn fixed-path [] (get-in {::environment (a/environment)} [::environment \"PATH\"] \"\"))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2322"] ["client.clj" 13 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"may return nil" (:message (second issues))))))

(deftest get-propagates-java-map-values-and-missing-keys
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn environment [] (System/getenv))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef prefix :args (s/cat :key string?) :ret string?)
(defn prefix [key] (subs (get (a/environment) key \"\") 0))
(s/fdef wrong :args (s/cat :key string?) :ret (s/nilable number?))
(defn wrong [key]
  (when-let [value (get (a/environment) key)] (inc value)))
(s/fdef unguarded :args (s/cat :key string?) :ret string?)
(defn unguarded [key] (get (a/environment) key))
(prefix \"PATH\")
(prefix 42)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2322"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"may return nil" (:message (second issues))))))

(deftest keys-and-vals-project-map-entries
  (let [by-name {:t :map-of :k (t/prim :string) :v (t/prim :int)}
        complete (assoc (map-type {:required (t/lit 1)} {:optional t/nil-t}) :complete-keys? true)]
    (doseq [[source bounds element locals implementation]
            [["(keys {:known 1})" [1 1] (t/lit :known) {} (class (keys {:known 1}))]
             ["(vals {:a 1 :b 1})" [2 2] (t/lit 1) {} (class (vals {:a 1 :b 1}))]
             ["(keys m)" [1 2] (t/union (t/lit :required) (t/lit :optional)) {'m complete}]
             ["(vals m)" [1 2] (t/union (t/lit 1) t/nil-t) {'m complete}]
             ["(keys m)" [1 nil] (t/prim :string) {'m by-name}]
             ["(vals m)" [1 nil] (t/prim :int) {'m by-name}]
             ["(keys m)" [1 nil] t/any {'m (map-type {:open (t/lit 1)} {})}]]]
      (let [members (alternatives (infer-type source locals))
            items {:t :coll :kind :seq :of element :min-count (first bounds)}
            items (cond-> items
                    (second bounds) (assoc :max-count (second bounds))
                    implementation (assoc :jvm-class (.getName ^Class implementation)))]
        (is (= (if (= locals {'m by-name}) #{items t/nil-t} #{items}) members) source)))
    (is (= t/nil-t (infer-type "(keys {})")))
    (is (= t/nil-t (infer-type "(vals nil)")))
    (is (= t/nil-t (infer-type "(first (vals {:key nil}))")))))

(deftest map-projections-check-spec-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::index (s/map-of string? int?))
(s/fdef names :args (s/cat :m ::index) :ret (s/nilable (s/coll-of string? :kind seq?)))
(defn names [m] (keys m))")
        consumer (parse/parse-string "consumer.clj"
                   "(ns consumer (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef bad-names :args (s/cat :m ::api/index) :ret (s/coll-of int? :kind seq?))
(defn bad-names [m] (sort (api/names m)))
(s/fdef wrong-values :args (s/cat :m ::api/index) :ret (s/nilable (s/coll-of string? :kind seq?)))
(defn wrong-values [m] (vals m))
(keys)")
        ds (:diagnostics (check/check-files [consumer api] {:strict-nil true}))]
    (is (= [["consumer.clj" 3 "TSP2322"] ["consumer.clj" 5 "TSP2322"] ["consumer.clj" 6 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest spec-required-key-groups-check-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::tenant keyword?)
(s/def ::region keyword?)
(s/def ::id int?)
(s/def ::first-name string?)
(s/def ::last-name string?)
(s/def ::person (s/keys :req [(and ::tenant ::region)]
                         :req-un [(or ::id (and ::first-name ::last-name))]))
(s/fdef identify :args (s/cat :person ::person) :ret keyword?)
(defn identify [{::keys [tenant]}] tenant)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/identify {::api/tenant :a ::api/region :eu :id 1})
(api/identify {::api/tenant :a ::api/region :eu :first-name \"Ada\" :last-name \"Lovelace\"})
(api/identify {::api/tenant :a ::api/region :eu :id 1 :first-name \"Ada\"})
(api/identify {::api/tenant :a ::api/region :eu})
(api/identify {::api/tenant :a ::api/region :eu :first-name \"Ada\"})
(api/identify {::api/tenant :a :id 1})
(api/identify {::api/tenant :a ::api/region :eu :id 1 :first-name 2})")
        result (check/check-files [client api] {:strict-nil true})]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest spec-required-key-group-expansion-is-bounded
  (let [spec (list 's/keys :req [:schema/base] :req-un
                   (mapv (fn [i] (list 'or (keyword "schema" (str "left" i))
                                       (keyword "schema" (str "right" i))))
                         (range 7)))
        type (t/parse-type {:fail #(throw (ex-info "Unexpected opaque form" {:form %}))} spec)]
    (is (= {:schema/base (t/ref-t :schema/base)} (:req type)))
    (is (= 14 (count (:opt type))))
    (is (::t/unchecked-contract (meta type)))))

(deftest spec-merge-keeps-narrower-overlapping-fields
  (let [ids (parse/parse-string "ids.clj" "(ns ids (:require [clojure.spec.alpha :as s]))
(s/def ::id number?)
(s/def ::required (s/keys :req-un [::id]))
(s/def ::optional (s/keys :opt-un [::id]))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [ids :as ids]))
(s/def ::id int?)
(s/def ::required (s/keys :req-un [::id]))
(s/def ::optional (s/keys :opt-un [::id]))
(s/def ::record (s/merge ::ids/required ::optional))
(s/def ::reversed (s/merge ::required ::ids/required))
(s/def ::patch (s/merge ::optional ::ids/optional))
(s/fdef submit :args (s/cat :entry ::record) :ret int?)
(s/fdef replace-record :args (s/cat :entry ::reversed) :ret int?)
(s/fdef patch :args (s/cat :entry ::patch) :ret any?)
(defn submit [{:keys [id]}] id)
(defn replace-record [{:keys [id]}] id)
(defn patch [entry] entry)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/submit {:id 3})
(a/submit {:id 3.5})
(a/submit {})
(a/replace-record {:id 3})
(a/replace-record {:id 3.5})
(a/patch {})
(a/patch {:id 3})
(a/patch {:id 3.5})")
        issues (:diagnostics (check/check-files [client api ids] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"]
            ["client.clj" 6 "TSP2322"] ["client.clj" 9 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-merge-retains-required-key-alternatives
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::slug string?)
(s/def ::tenant keyword?)
(s/def ::context (s/keys :req-un [::tenant]))
(s/def ::lookup (s/keys :req-un [(or ::id ::slug)]))
(s/def ::request (s/merge ::context ::lookup))
(s/fdef find-record :args (s/cat :query ::request) :ret keyword?)
(defn find-record [{:keys [tenant]}] tenant)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/find-record {:tenant :a :id 2})
(a/find-record {:tenant :a :slug \"two\"})
(a/find-record {:tenant :a})
(a/find-record {:id 2})
(a/find-record {:tenant :a :id \"two\"})")
        issues (:diagnostics (check/check-files [client api] {:strict-nil true}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-merge-rejects-values-for-disjoint-scalar-fields
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::row (s/keys :req-un [::id]))
(s/def ::patch (s/keys :opt-un [::id]))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [schema :as schema]))
(s/def ::id string?)
(s/def ::row (s/merge ::schema/row (s/keys :req-un [::id])))
(s/def ::patch (s/merge (s/keys :opt-un [::id]) ::schema/patch))
(s/def ::choice (s/and #{:left} #{:right}))
(s/fdef save :args (s/cat :row ::row))
(s/fdef patch :args (s/cat :row ::patch))
(s/fdef choose :args (s/cat :key ::choice))
(defn save [row] row)
(defn patch [row] row)
(defn choose [key] key)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/save {:id \"text\"})
(a/save {:id 1})
(a/patch {})
(a/patch {:id \"text\"})
(a/patch {:id 1})
(a/choose :left)")
        issues (:diagnostics (check/check-files [client api schema] {}))]
    (is (= [[2 "TSP2322"] [3 "TSP2322"] [5 "TSP2322"] [6 "TSP2322"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(re-find #"t/never" (:message %)) issues))))

(deftest spec-merge-retains-the-intersection-of-scalar-alternatives
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [clojure.spec.alpha :as s]))
(s/def ::status #{:new :active})
(s/def ::state (s/nilable int?))
(s/def ::row (s/keys :req-un [::status ::state]))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [schema :as schema]))
(s/def ::status #{:active :closed})
(s/def ::state (s/nilable string?))
(s/def ::row (s/merge ::schema/row (s/keys :req-un [::status ::state])))
(s/fdef save :args (s/cat :row ::row))
(defn save [row] row)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/save {:status :active :state nil})
(a/save {:status :closed :state nil})
(a/save {:status :new :state nil})
(a/save {:status :active :state \"ready\"})
(a/save {:status :active :state 42})")
        issues (:diagnostics (check/check-files [client api schema] {}))]
    (is (= [[3 "TSP2322"] [4 "TSP2322"] [5 "TSP2322"] [6 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"to :active$" (:message (first issues))))
    (is (re-find #"to nil\?$" (:message (last issues))))))

(deftest spec-merge-bounds-the-combination-of-map-alternatives
  (let [options (fn [prefix n]
                  (apply t/union
                         (for [i (range n)]
                           (map-type {(keyword prefix (str "key" i)) (t/prim :int)} {}))))
        merged (fn [n] {:t :merge :types [(options "left" n) (options "right" n)]})]
    (is (= 64 (count (t/members {} (merged 8)))))
    (is (= [t/unknown] (t/members {} (merged 9))))))

(deftest get-uses-the-map-of-domain-for-computed-keys
  (let [by-name {:t :map-of :k (t/prim :string) :v (t/prim :int)}
        by-tag {:t :map-of :k (t/prim :keyword) :v (t/prim :boolean)}
        either (t/union by-name by-tag t/nil-t)
        nullable (update by-name :v t/union t/nil-t)
        string-key (t/prim :string)
        fallback (t/lit :missing)]
    (doseq [[source map-type key-type expected]
            [["(get m k)" by-name string-key #{t/nil-t (t/prim :int)}]
             ["(get m k :missing)" by-name string-key #{fallback (t/prim :int)}]
             ["(get m k :missing)" nullable string-key #{fallback t/nil-t (t/prim :int)}]
             ["(get m k :missing)" either string-key #{fallback (t/prim :int)}]
             ["(get m k :missing)" either (t/prim :int) #{fallback}]
             ["(get m k :missing)" either (t/union string-key (t/prim :keyword))
              #{fallback (t/prim :int) (t/prim :boolean)}]
             ["(get m \"name\" :missing)" by-name t/unknown #{fallback (t/prim :int)}]
             ["(get m k :missing)" by-name t/unknown #{fallback (t/prim :int)}]
             ["(get m k :missing)" t/nil-t string-key #{fallback}]]]
      (is (= expected (alternatives (infer-type source {'m map-type 'k key-type}))) source))))

(deftest get-reads-literal-string-keys-from-structural-maps
  (let [name-type (t/prim :string)
        status-type (t/prim :keyword)
        fallback (t/lit :missing)
        complete (assoc (map-type {"name" name-type "present-null" t/nil-t}
                                  {"status" status-type}) :complete-keys? true)
        open (map-type {"name" name-type} {})]
    (doseq [[source ty expected]
            [["(get m \"name\" :missing)" complete #{name-type}]
             ["(get m \"present-null\" :missing)" complete #{t/nil-t}]
             ["(get m \"absent\" :missing)" complete #{fallback}]
             ["(get m \"absent\")" complete #{t/nil-t}]
             ["(get m \"status\" :missing)" complete #{status-type fallback}]
             ["(get m \"name\" :missing)" (t/union complete t/nil-t) #{name-type fallback}]
             ["(let [k \"name\"] (get m k))" open #{name-type}]
             ["(get m \"unknown\")" open #{t/unknown}]]]
      (is (= expected (alternatives (infer-type source {'m ty}))) source))
    (is (= (t/lit "StructureDefinition")
           (infer-type "(get {\"resourceType\" \"StructureDefinition\"} \"resourceType\")")))))

(deftest computed-get-reads-possible-fields-from-closed-maps
  (let [integer (t/prim :int)
        string (t/prim :string)
        keyword (t/prim :keyword)
        fallback (t/lit :missing)
        closed (assoc (map-type {:limit integer "name" string} {:nullable t/nil-t}) :complete-keys? true)
        open (dissoc closed :complete-keys?)
        sorted (assoc closed :jvm-class "clojure.lang.PersistentTreeMap")]
    (doseq [[map key expected] [[closed keyword #{integer t/nil-t fallback}]
                                [closed string #{string fallback}]
                                [closed integer #{fallback}]
                                [open keyword #{t/unknown}]
                                [sorted keyword #{t/unknown}]]]
      (is (= expected (alternatives (infer-type "(get m k :missing)" {'m map 'k key})))))))

(deftest computed-get-in-reads-possible-fields-from-closed-maps
  (let [integer (t/prim :int)
        keyword (t/prim :keyword)
        string (t/prim :string)
        first-row (assoc (map-type {:value integer} {}) :complete-keys? true)
        nil-row (assoc (map-type {:value t/nil-t} {}) :complete-keys? true)
        closed (assoc (map-type {:primary first-row :nullable nil-row} {}) :complete-keys? true)
        open (dissoc closed :complete-keys?)
        fallback (t/lit :missing)]
    (doseq [[map key expected] [[closed keyword #{integer t/nil-t fallback}]
                                [closed string #{fallback}]
                                [open keyword #{t/unknown}]]]
      (is (= expected (alternatives (infer-type "(get-in m [k :value] :missing)" {'m map 'k key})))))))

(deftest computed-get-in-reads-known-vector-elements-and-defaults
  (let [file (parse/parse-string "example.clj" "(ns example)
(def grid [[1 2] [3 4]])
(defn safe [^long row ^long column] (odd? (get-in grid [row column] 0)))
(defn missing [^long row ^long column] (odd? (get-in grid [row column])))
(defn stored-nil [^long idx] (odd? (get-in [nil 4] [idx] 0)))
(defn incompatible [^long idx] (odd? (get-in [\"a\" \"b\"] [idx] \"missing\")))
(defn untyped-vector {:t/sig '[vector? int? :-> any?]} [xs idx]
  (odd? (get-in xs [idx] 0)))")]
    (doseq [strict-nil [false true]]
      (let [diagnostics (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[4 "TSP2531"] [5 "TSP2531"] [6 "TSP2345"] [8 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics))
        (is (= :unresolved-vector-path-index (get-in (last diagnostics) [:unknown-origin :reason])))))))

(deftest computed-get-in-uses-index-intervals-at-each-vector-step
  (let [file (parse/parse-string "grid.clj" "(ns grid (:require [clojure.spec.alpha :as s]))
(defn safe {:t/sig '[(s/int-in 0 2) (s/int-in 0 2) :-> any?]} [i j]
  (inc (get-in [[1 2] [3 4]] [i j])))
(defn past-end {:t/sig '[(s/int-in 0 2) (s/int-in 1 3) :-> any?]} [i j]
  (inc (get-in [[1 2] [3 4]] [i j])))
(defn ragged {:t/sig '[(s/int-in 0 2) (s/int-in 0 2) :-> any?]} [i j]
  (inc (get-in [[1] [3 4]] [i j])))
(defn with-default {:t/sig '[(s/int-in 0 2) (s/int-in -1 2) :-> any?]} [i j]
  (inc (get-in [[1 2] [3 4]] [i j] 0)))
(defn present-nil {:t/sig '[(s/int-in 0 2) (s/int-in 0 2) :-> any?]} [i j]
  (inc (get-in [[1 nil] [3 4]] [i j] 0)))
(defn select-column {:t/sig '[(s/int-in 1 3) :-> any?]} [j]
  (inc (get-in [[\"header\" 1 2]] [0 j])))
(defn select-wrong-column {:t/sig '[(s/int-in 0 2) :-> any?]} [j]
  (inc (get-in [[\"header\" 1 2]] [0 j])))
(defn narrowed-offset {:t/sig '[(s/int-in 0 2) :-> any?]} [j]
  (inc (get-in [[0 1 2]] [0 (inc j)])))")]
    (doseq [strict-nil [false true]]
      (let [diagnostics (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[5 "TSP2531"] [7 "TSP2531"] [11 "TSP2531"] [15 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics))))))

(deftest guarded-get-in-uses-the-first-vector-index-proof
  (let [file (parse/parse-string "guarded.clj" "(ns guarded (:require [clojure.spec.alpha :as s]))
(s/def ::index (s/int-in 0 16))
(s/def ::rows (s/coll-of (s/tuple int?) :kind vector?))
(s/def ::maybe-rows (s/coll-of (s/tuple (s/nilable int?)) :kind vector?))
(defn present {:t/sig '[::rows ::index :-> int?]} [rows i]
  (if (< i (count rows)) (inc (get-in rows [i 0])) 0))
(defn negative {:t/sig '[::rows (s/int-in -4 16) :-> int?]} [rows i]
  (if (< i (count rows)) (inc (get-in rows [i 0])) 0))
(defn wrong-source {:t/sig '[::rows ::rows ::index :-> int?]} [rows other i]
  (if (< i (count rows)) (inc (get-in other [i 0])) 0))
(defn stored-nil {:t/sig '[::maybe-rows ::index :-> int?]} [rows i]
  (if (< i (count rows)) (inc (get-in rows [i 0] 0)) 0))
(defn later-miss {:t/sig '[::rows ::index :-> int?]} [rows i]
  (if (< i (count rows)) (inc (get-in rows [i 1] 0)) 0))")]
    (doseq [strict-nil [false true]]
      (let [diagnostics (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[8 "TSP2531"] [10 "TSP2531"] [12 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) diagnostics))
            (pr-str diagnostics)))))
  (is (= 2 (get-in [[1] [2]] [1 0])))
  (is (nil? (get-in [[nil]] [0 0] 0)))
  (is (= 0 (get-in [[1]] [0 1] 0))))

(deftest saved-count-guards-retain-stable-vector-index-evidence
  (let [file (parse/parse-string "saved.clj" "(ns saved (:require [clojure.spec.alpha :as s]))
(s/def ::index (s/int-in 0 16))
(s/def ::rows (s/coll-of (s/tuple int?) :kind vector?))
(defn saved-get-in {:t/sig '[::rows ::index :-> int?]} [rows i]
  (let [n (count rows)]
    (if (< i n) (inc (get-in rows [i 0])) 0)))
(defn saved-get {:t/sig '[::rows ::index :-> int?]} [rows i]
  (let [n (count rows)]
    (if (< i n) (inc (get (get rows i) 0)) 0)))
(defn shifted {:t/sig '[::rows ::index :-> int?]} [rows i]
  (let [n (count rows) rows (pop rows)]
    (if (< i n) (inc (get-in rows [i 0])) 0)))
(defn different {:t/sig '[::rows ::rows ::index :-> int?]} [rows other i]
  (let [n (count rows)]
    (if (< i n) (inc (get-in other [i 0])) 0)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[12 "TSP2531"] [15 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [rows [[1] [2]]
        n (count rows)
        i 1]
    (is (= 2 (when (< i n) (get-in rows [i 0]))))
    (is (nil? (when (< i n) (get-in (pop rows) [i 0]))))))

(deftest guarded-lookups-retain-bounded-index-expressions
  (let [file (parse/parse-string "vector_bounds.clj" "(ns vector-bounds (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/coll-of (s/tuple string?) :kind vector?))
(defn forward {:t/sig '[::rows (s/int-in -50 500) :-> any?]} [v i]
  (when (and (<= -1 i) (< (inc i) (count v)))
    (subs (get-in v [(inc i) 0]) 0)))
(defn saved-count {:t/sig '[::rows (s/int-in -50 500) :-> any?]} [v i]
  (let [n (count v)]
    (when (and (<= -1 i) (> n (inc i)))
      (subs (get (get v (inc i)) 0) 0))))
(defn below-zero {:t/sig '[::rows (s/int-in -50 500) :-> any?]} [v i]
  (when (< (inc i) (count v))
    (subs (get-in v [(inc i) 0]) 0)))
(defn wrong-expression {:t/sig '[::rows (s/int-in -50 500) :-> any?]} [v i]
  (when (and (<= -1 i) (< (inc i) (count v)))
    (subs (get-in v [(inc (inc i)) 0]) 0)))
(defn wrong-receiver {:t/sig '[::rows ::rows (s/int-in -50 500) :-> any?]} [v w i]
  (when (and (<= -1 i) (< (inc i) (count v)))
    (subs (get-in w [(inc i) 0]) 0)))
(defn shadowed {:t/sig '[::rows (s/int-in -50 500) :-> any?]} [v i]
  (when (and (<= -1 i) (< (inc i) (count v)))
    (let [i (+ i 1)] (subs (get-in v [(inc i) 0]) 0))))
(defn stored-nil {:t/sig '[(s/coll-of (s/tuple (s/nilable string?)) :kind vector?) (s/int-in -50 500) :-> any?]} [v i]
  (when (and (<= -1 i) (< (inc i) (count v)))
    (subs (get-in v [(inc i) 0] \"fallback\") 0)))
(defn backward {:t/sig '[::rows (s/int-in -50 500) :-> any?]} [v i]
  (when (and (<= 1 i) (< (dec i) (count v)))
    (subs (nth (nth v (dec i) nil) 0) 0)))
(defn shadowed-operator {:t/sig '[::rows (s/int-in -50 500) :-> any?]} [v i]
  (when (and (<= -1 i) (< (inc i) (count v)))
    (let [inc (fn [_] -1)] (subs (get-in v [(inc i) 0]) 0))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[12 "TSP2531"] [15 "TSP2531"] [18 "TSP2531"] [21 "TSP2531"] [24 "TSP2531"] [30 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [rows [["first"] ["second"]]
        i 0]
    (is (= "second" (when (< (inc i) (count rows)) (get-in rows [(inc i) 0]))))
    (is (nil? (when (< (inc i) (count rows)) (get-in rows [(inc (inc i)) 0]))))))

(deftest repeated-vectors-use-their-local-count-for-guarded-lookups
  (let [file (parse/parse-string "dimensions.clj" "(ns dimensions (:require [clojure.spec.alpha :as s]))
(s/def ::size (s/int-in 1 500))
(defn lookup {:t/sig '[::size int? :-> any?]} [n i]
  (let [values (vec (repeat n \"abc\"))]
    (when (and (<= 0 i) (< i n)) (subs (get values i) 0))))
(defn nested {:t/sig '[::size int? :-> any?]} [n i]
  (let [rows (vec (repeat n [\"abc\"]))]
    (when (and (<= 0 i) (< i n)) (subs (get-in rows [i 0]) 0))))
(defn saved-count {:t/sig '[(s/coll-of int? :kind vector?) int? :-> any?]} [source i]
  (let [n (count source) values (vec (repeat n \"abc\"))]
    (when (and (<= 0 i) (< i n)) (subs (get values i) 0))))
(defn different-receiver {:t/sig '[::size int? :-> any?]} [n i]
  (let [values (vec (repeat n \"abc\")) other (pop values)]
    (when (and (<= 0 i) (< i n)) (subs (get other i) 0))))
(defn rebound-size {:t/sig '[::size int? :-> any?]} [n i]
  (let [values (vec (repeat n \"abc\")) n (+ n 2)]
    (when (and (<= 0 i) (< i n)) (subs (get values i) 0))))
(defn negative-index {:t/sig '[::size int? :-> any?]} [n i]
  (let [values (vec (repeat n \"abc\"))]
    (when (< i n) (subs (get values i) 0))))
(defn stored-nil {:t/sig '[::size int? :-> any?]} [n i]
  (let [rows (vec (repeat n [nil]))]
    (when (and (<= 0 i) (< i n)) (subs (get-in rows [i 0] \"fallback\") 0))))
(defn false-branch {:t/sig '[::size int? :-> any?]} [n i]
  (let [values (vec (repeat n \"abc\"))]
    (when (<= 0 i) (if (<= n i) nil (subs (get values i) 0)))))
(defn shadowed-vec {:t/sig '[::size int? :-> any?]} [n i]
  (let [vec (fn [_] []) values (vec (repeat n \"abc\"))]
    (when (and (<= 0 i) (< i n)) (subs (get values i) 0))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[14 "TSP2531"] [17 "TSP2531"] [20 "TSP2531"] [23 "TSP2531"] [29 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (re-find #"get-in returns nil\?" (:message (nth issues 3)))))))
  (let [n 2 i 1 rows (vec (repeat n ["abc"]))]
    (is (= "abc" (when (< i n) (get-in rows [i 0]))))
    (is (nil? (when (< i n) (get-in (pop rows) [i 0]))))))

(deftest any-count-does-not-prove-vector-bounds
  (let [file (parse/parse-string "unchecked_count.clj" "(ns unchecked-count (:require [clojure.spec.alpha :as s]))
(s/def ::small (s/int-in 0 6))
(defn valid {:t/sig '[int? int? :-> any?]} [n i]
  (let [xs (vec (repeat n 7))]
    (when (and (<= 0 i) (< i n)) (inc (get xs i)))))
(defn unchecked {:t/sig '[any? int? :-> any?]} [n i]
  (let [xs (vec (repeat n 7))]
    (when (and (<= 0 i) (< i n)) (inc (get xs i)))))
(defn right-extremum {:t/sig '[::small :-> ::small]} [x] (min 5 x))
(defn opaque-extremum {:t/sig '[any? :-> int?]} [x] (min 5 x))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[8 "TSP2531"] [10 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [n 1.5 i 1]
    (is (< i n))
    (is (nil? (get (vec (repeat n 7)) i)))))

(deftest padded-vectors-allow-the-original-size-as-an-index
  (let [file (parse/parse-string "padded.clj" "(ns padded (:require [clojure.spec.alpha :as s]))
(s/def ::size (s/int-in 1 20))
(defn inclusive {:t/sig '[::size int? :-> any?]} [n i]
  (let [xs (vec (repeat (inc n) 7))]
    (when (and (<= 0 i) (<= i n)) (+ (get xs i) (nth xs i)))))
(defn reverse {:t/sig '[::size int? :-> any?]} [n i]
  (let [xs (vec (repeat (inc n) [\"ok\"]))]
    (when (<= 0 i) (if (< n i) nil (subs (get-in xs [i 0]) 1)))))
(defn unpadded {:t/sig '[::size int? :-> any?]} [n i]
  (let [xs (vec (repeat n 7))]
    (when (and (<= 0 i) (<= i n)) (inc (get xs i)))))
(defn different {:t/sig '[::size ::size int? :-> any?]} [n m i]
  (let [xs (vec (repeat (inc n) 7))]
    (when (and (<= 0 i) (<= i m)) (inc (get xs i)))))
(defn overflow {:t/sig '[int? int? :-> any?]} [n i]
  (let [xs (vec (repeat (inc n) 7))]
    (when (and (<= 0 i) (<= i n)) (inc (get xs i)))))
(defn nil-item {:t/sig '[::size int? :-> any?]} [n i]
  (let [xs (vec (repeat (inc n) nil))]
    (when (and (<= 0 i) (<= i n)) (inc (get xs i 2)))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[11 "TSP2531"] [14 "TSP2531"] [17 "TSP2531"] [20 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest dotimes-retains-its-fixed-limit-and-count-relationship
  (let [file (parse/parse-string "dotimes_counts.clj" "(ns dotimes-counts (:require [clojure.spec.alpha :as s]))
(s/def ::ints (s/coll-of int? :kind vector?))
(s/def ::rows (s/coll-of (s/coll-of string? :kind vector? :min-count 1) :kind vector?))
(s/def ::short (s/int-in 0 8))
(defn exact {:t/sig '[::ints :-> any?]} [xs]
  (dotimes [i (count xs)] (+ (get xs i) (nth xs i))))
(defn saved {:t/sig '[::rows :-> any?]} [xs]
  (let [n (count xs)]
    (dotimes [i n] (subs (get-in xs [i 0]) 0))))
(defn expects-small {:t/sig '[::short :-> int?]} [n] n)
(defn bound [] (dotimes [i 8] (expects-small i)))
(defn wrong-bound [] (dotimes [i 9] (expects-small i)))
(defn unrelated {:t/sig '[::ints ::ints :-> any?]} [xs ys]
  (dotimes [i (count ys)] (inc (get xs i))))
(defn shadowed {:t/sig '[::ints :-> any?]} [xs]
  (let [count (constantly 8)] (dotimes [i (count xs)] (inc (get xs i)))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[12 "TSP2345"] [14 "TSP2531"] [16 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest range-comprehensions-retain-the-source-vector-count
  (let [file (parse/parse-string "counted_range.clj" "(ns counted-range (:require [clojure.spec.alpha :as s]))
(s/def ::numbers (s/coll-of int? :kind vector?))
(s/def ::rows (s/coll-of (s/coll-of string? :kind vector? :min-count 1) :kind vector?))
(defn walked {:t/sig '[::numbers :-> any?]} [xs]
  (for [i (range (count xs))] (inc (get xs i))))
(defn walked-saved {:t/sig '[::rows :-> any?]} [xs]
  (let [n (count xs)]
    (doseq [i (range n)] (subs (get-in xs [i 0]) 0))))
(defn unrelated {:t/sig '[::numbers ::numbers :-> any?]} [xs other]
  (for [i (range (count other))] (inc (get xs i))))
(defn shifted {:t/sig '[::numbers :-> any?]} [xs]
  (for [i (range (count xs))] (inc (get xs (inc i)))))
(defn rebound {:t/sig '[::numbers :-> any?]} [xs]
  (for [i (range (count xs)) :let [xs (subvec xs 1)]] (inc (get xs i))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[10 "TSP2531"] [12 "TSP2531"] [14 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest select-keys-projects-a-finite-dynamic-key-domain
  (let [file (parse/parse-string "finite_keys.clj" "(ns finite-keys (:require [clojure.spec.alpha :as s]))
(s/def ::choices (s/coll-of #{:name :label} :kind vector?))
(s/def ::name-selection (s/coll-of #{:name} :kind vector? :min-count 1))
(s/def ::pos-selection (s/coll-of #{1 2} :kind vector?))
(defn two-choices {:t/sig '[::choices :-> any?]} [ks]
  (let [picked (select-keys {:name \"Ada\" :label \"person\" :amount 2} ks)]
    (subs (get picked :name \"missing\") 1)))
(defn one-nonempty {:t/sig '[::name-selection :-> any?]} [ks]
  (subs (:name (select-keys {:name \"Ada\"} ks)) 1))
(defn wrong-value {:t/sig '[::name-selection :-> any?]} [ks]
  (inc (:name (select-keys {:name \"Ada\"} ks))))
(defn optional-result {:t/sig '[::choices :-> any?]} [ks]
  (subs (:name (select-keys {:name \"Ada\" :label \"person\"} ks)) 1))
(defn typed-numeric {:t/sig '[::pos-selection :-> any?]} [ks]
  (subs (get (select-keys {1 \"first\" 2 \"second\" :name 123} ks) 1 \"missing\") 1))
(s/def ::name string?)
(s/def ::only-nil (s/coll-of nil? :kind vector? :min-count 1))
(s/def ::boolean-keys (s/coll-of boolean? :kind vector? :min-count 1))
(defn open-map {:t/sig '[::choices (s/keys :req-un [::name]) :-> string?]} [ks input]
  (subs (get (select-keys input ks) :name \"missing\") 0))
(defn nil-key {:t/sig '[::only-nil :-> string?]} [ks]
  (subs (get (select-keys {nil \"yes\" :name 123} ks) nil) 0))
(defn false-key {:t/sig '[::boolean-keys :-> string?]} [ks]
  (subs (get (select-keys {false \"yes\" :name 123} ks) false \"missing\") 0))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[11 "TSP2345"] [13 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest counted-loop-bodies-prove-a-first-element
  (let [file (parse/parse-string "visited_vector.clj" "(ns visited-vector (:require [clojure.spec.alpha :as s]))
(s/def ::maybe-vector (s/nilable (s/coll-of int? :kind vector?)))
(defn direct {:t/sig '[::maybe-vector :-> any?]} [xs]
  (dotimes [i (count xs)] (inc (first xs))))
(defn saved {:t/sig '[::maybe-vector :-> any?]} [xs]
  (let [n (count xs)]
    (for [i (range n)] (inc (first xs)))))
(defn second-item {:t/sig '[::maybe-vector :-> any?]} [xs]
  (doseq [i (range (count xs))] (inc (second xs))))
(defn unrelated {:t/sig '[::maybe-vector ::maybe-vector :-> any?]} [xs ys]
  (dotimes [i (count ys)] (inc (first xs))))
(defn shadowed {:t/sig '[::maybe-vector :-> any?]} [xs]
  (let [count (constantly 1)] (dotimes [i (count xs)] (inc (first xs)))))
(defn rebound {:t/sig '[::maybe-vector :-> any?]} [xs]
  (doseq [i (range (count xs)) :let [xs []]] (inc (first xs))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[9 "TSP2531"] [11 "TSP2531"] [13 "TSP2531"] [15 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest indexed-callback-index-stays-with-its-source-vector
  (let [file (parse/parse-string "indexed.clj" "(ns indexed (:require [clojure.spec.alpha :as s]))
(s/def ::numbers (s/nilable (s/coll-of int? :kind vector?)))
(defn same-vector {:t/sig '[::numbers :-> any?]} [xs]
  (map-indexed (fn [i _] (inc (get xs i))) xs))
(defn same-nested {:t/sig '[::numbers :-> any?]} [xs]
  (keep-indexed #(inc (+ (get-in xs [%1]) (first xs) %2)) xs))
(defn shifted {:t/sig '[::numbers :-> any?]} [xs]
  (map-indexed (fn [i _] (inc (get xs (inc i)))) xs))
(defn different {:t/sig '[::numbers ::numbers :-> any?]} [xs other]
  (keep-indexed (fn [i _] (inc (get xs i))) other))
(defn rebound {:t/sig '[::numbers :-> any?]} [xs]
  (map-indexed (fn [i _] (let [xs []] (inc (get xs i)))) xs))
(defn recur-index {:t/sig '[::numbers :-> any?]} [xs]
  (map-indexed (fn [i value]
                 (if (zero? i) (recur 100 value) (inc (get xs i)))) xs))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[8 "TSP2531"] [10 "TSP2531"] [12 "TSP2531"] [15 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest stable-integer-lookups-refine-map-keys-and-vector-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/map-of int? (s/nilable string?)))
(s/fdef label :args (s/cat :labels ::labels) :ret (s/nilable string?))
(defn label [labels]
  (when (some? (get labels 1))
    (subs (get labels 1) 0)))
(s/fdef wrong-key :args (s/cat :labels ::labels) :ret (s/nilable string?))
(defn wrong-key [labels]
  (when (some? (get labels 1))
    (subs (get labels 2) 0)))
(s/fdef nested :args (s/cat :maps (s/map-of int? ::labels)) :ret (s/nilable string?))
(defn nested [maps]
  (when (some? (get-in maps [1 2]))
    (subs (get-in maps [1 2]) 0)))
(s/fdef mixed :args (s/cat :values (s/or :map ::labels :vector (s/tuple string? (s/nilable string?))))
  :ret (s/nilable string?))
(defn mixed [values]
  (when (some? (get values 4294967297))
    (subs (get values 4294967297) 0)))
(s/fdef negative-key :args (s/cat :values ::labels) :ret (s/nilable string?))
(defn negative-key [values]
  (when (some? (get values -1))
    (subs (get values -1) 0)))
(s/fdef found-label :args (s/cat :labels ::labels) :ret (s/nilable string?))
(defn found-label [labels]
  (when-let [entry (find labels 1)]
    (when (some? (val entry))
      (subs (get labels 1) 0))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label {1 \"ok\"})
(a/label {1 nil})
(a/nested {1 {2 \"ok\"}})
(a/label {\"1\" \"wrong\"})
(a/mixed {4294967297 \"wide-key\"})
(a/mixed [\"first\" \"wrapped-index\"])
(a/mixed [\"first\" nil])
(a/negative-key {-1 \"negative\"})
(a/found-label {1 \"ok\"})
(a/found-label {1 nil})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 10 "TSP2531"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest integer-map-keys-survive-literal-inference-and-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::lookup (s/map-of int? string?))
(s/fdef accept :args (s/cat :lookup ::lookup) :ret int?)
(defn accept [lookup] (count lookup))
(defn table [] {1 \"one\" 2 42})
(defn quoted-table [] '{1 \"one\" 2 42})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept {1 \"good\"})
(a/accept {1 12})
(a/accept {1 \"good\" :other \"bad\"})
(subs (get (a/table) 1N) 1)
(subs (get (a/table) 2) 1)
(subs (get (a/table) 3) 1)
(subs ((a/table) 1) 1)
(let [{text 1} (a/table)] (subs text 1))
(let [{text 2} (a/table)] (subs text 1))
(subs (get (a/quoted-table) 1) 1)
(subs (get (a/quoted-table) 2) 1)
(let [{text 3 :or {text \"fallback\"}} (a/table)] (subs text 1))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [6 "TSP2345"] [7 "TSP2531"]
            [10 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))))

(deftest boolean-map-keys-preserve-exhaustive-lookups
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/map-of boolean? string?))
(s/fdef accept :args (s/cat :labels ::labels) :ret int?)
(defn accept [labels] (count labels))
(defn status [] {true \"yes\" false \"no\"})
(defn mixed [] {true \"yes\" false 42})
(defn quoted-status [] '{true yes false 42})
(s/fdef get-label :args (s/cat :flag boolean?) :ret string?)
(defn get-label [flag] (get (status) flag))
(s/fdef invoke-label :args (s/cat :flag boolean?) :ret string?)
(defn invoke-label [flag] ((status) flag))
(s/fdef destructured-label :args (s/cat :flag boolean?) :ret string?)
(defn destructured-label [flag] (let [{label flag} (status)] label))
(s/fdef incomplete :args (s/cat :flag boolean?) :ret string?)
(defn incomplete [flag] (get {true \"present\"} flag))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept {false \"no\" true \"yes\"})
(a/accept {false 42})
(subs (get (a/mixed) true) 1)
(subs (get (a/mixed) false) 1)
(subs ((a/status) false) 1)
(let [{label false} (a/status)] (subs label 1))
(a/get-label true)
(a/invoke-label false)
(a/destructured-label true)
(inc (get (a/quoted-status) false))
(a/get-label :wrong)")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 15 "TSP2322"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 12 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "42" (main/type-at result "client.clj" 11 6)))))

(deftest literal-spec-fields-are-checked-alongside-computed-map-keys
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/fdef build :args (s/cat :entry-key keyword? :id ::d/id) :ret map?)
(defn build [entry-key id] {::d/id id entry-key \"extra\"})
(defn malformed [entry-key] {::d/id \"wrong\" entry-key \"extra\"})
(defn text [] \"name\")
(defn extension [] :extension)
(s/fdef size :args (s/cat :record map?) :ret int?)
(defn size [record] (count record))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [domain :as d]))
(a/build :extra 42)
(a/size {::d/id 1 (a/extension) 2})
(a/size {::d/id (a/text) (a/extension) 2})
(a/size {(a/extension) 2 ::d/id nil})
(a/build :extra \"wrong\")")
        issues (:diagnostics (check/check-files [client api domain] {}))]
    (is (= [["api.clj" 4 37 "TSP2322"] ["client.clj" 4 17 "TSP2322"]
            ["client.clj" 5 33 "TSP2322"] ["client.clj" 6 17 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) issues))
        (pr-str issues))
    (is (every? #(re-find #":domain/id" (:message %)) issues))))

(deftest map-constructors-check-surviving-qualified-fields
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::row (s/keys :req [::id]))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/fdef make-row :args (s/cat :id ::d/id) :ret ::d/row)
(defn make-row [id] (hash-map ::d/id id))
(s/fdef wrong-row :args (s/cat) :ret ::d/row)
(defn wrong-row [] (array-map ::d/id \"bad\"))
(defn overwritten [] (hash-map ::d/id \"unused\" ::d/id 42))
(defn also-overwritten [] (array-map ::d/id \"unused\" ::d/id 42))
(defn final-bad [] (hash-map ::d/id 42 ::d/id \"bad\"))
(defn spread-bad [] (apply hash-map [::d/id \"bad\"]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [domain :as d]))
(a/make-row 42)
(a/make-row \"bad\")
(hash-map ::d/id \"bad\")
(array-map ::d/id nil)
(inc (::d/id (a/overwritten)))
(inc (::d/id (a/also-overwritten)))
(inc (::d/id (apply array-map [::d/id \"unused\" ::d/id 42])))")
        issues (:diagnostics (check/check-files [client api domain] {}))]
    (is (= [["api.clj" 5 38 "TSP2322"] ["api.clj" 8 47 "TSP2322"] ["api.clj" 9 21 "TSP2322"]
            ["client.clj" 3 13 "TSP2345"] ["client.clj" 4 18 "TSP2322"] ["client.clj" 5 19 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) issues))
        (pr-str issues))
    (is (every? #(re-find #":domain/id" (:message %)) issues))))

(deftest missing-false-and-nil-keys-report-the-full-path-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn required [m]
  {:pre [(map? m) (map? (:branch m))
         (contains? (:branch m) nil) (contains? (:branch m) false)]}
  :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/required {:branch {nil nil false nil}})
(a/required {:branch {nil nil}})
(a/required {:branch {false nil}})
(def only-false {:branch {false nil}})
(a/required only-false)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2741" [:branch false]]
            ["client.clj" 4 "TSP2741" [:branch nil]]
            ["client.clj" 6 "TSP2741" [:branch nil]]]
           (mapv (juxt :file (comp :row :pos) :code :type-path) issues))
        (pr-str issues))))

(deftest find-distinguishes-a-nil-key-from-a-missing-entry-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn present [] (find {nil \"ready\" :other 1} nil))
(defn absent [] (find {:other 1} nil))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(subs (val (a/present)) 0)
(s/fdef entry-key :args (s/cat) :ret nil?)
(defn entry-key [] (key (a/present)))
(s/fdef missing :args (s/cat) :ret nil?)
(defn missing [] (a/absent))
(inc (val (a/present)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest updates-with-nil-keys-use-the-previous-field-value-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn direct [] (update {nil \"ready\" :kept 1} nil subs 1))
(defn spread [] (apply update {nil \"ready\" :kept 1} [nil subs 1]))
(defn bad [] (update {nil \"ready\"} nil inc))
(defn missing [] (update {} nil subs 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (get (a/direct) nil) 0)
(subs (get (a/spread) nil) 0)
(inc (:kept (a/direct)))
(inc (:kept (a/spread)))
(inc (get (a/direct) nil))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 4 "TSP2345"] ["api.clj" 5 "TSP2531"]
            ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-edits-with-nil-keys-preserve-neighboring-fields-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn stamped [] (assoc {:kept 1} nil \"ready\"))
(defn cleared [] (dissoc {nil \"old\" :kept 1} nil))
(defn via-apply [] (apply assoc {} [nil \"ready\"]))
(s/fdef with-choice :args (s/cat :k (s/nilable #{:label})))
(defn with-choice [k] (assoc {:kept 1} k \"ready\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(subs (get (a/stamped) nil) 0)
(inc (:kept (a/stamped)))
(inc (:kept (a/cleared)))
(subs (get (a/via-apply) nil) 0)
(s/fdef cleared :args (s/cat) :ret #{:absent})
(defn cleared [] (get (a/cleared) nil :absent))
(inc (get (a/stamped) nil))
(subs (get (a/cleared) nil :absent) 0)
(s/fdef label :args (s/cat :k (s/nilable #{:label})) :ret (s/nilable string?))
(defn label [k] (get (a/with-choice k) nil))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-literals-preserve-required-nil-keys-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn rows [label] {nil (str label) :count 42})
(defn nil-key [] nil)
(defn dynamic-nil [label] {(nil-key) (str label)})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef presence :args (s/cat) :ret #{true})
(defn presence [] (contains? (a/rows \"ready\") nil))
(subs (get (a/rows \"ready\") nil) 0)
(subs (get-in (a/dynamic-nil \"ready\") [nil]) 0)
(inc (:count (a/rows \"ready\")))
(inc (get (a/rows \"ready\") nil))
(s/fdef nil-keys :args (s/cat :m (s/map-of nil? string?)) :ret string?)
(defn nil-keys [m] (str (get m nil)))
(nil-keys (a/dynamic-nil \"ready\"))
(nil-keys {:other \"bad\"})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-map-literals-preserve-key-and-value-types
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::row (s/keys :req [::id]))
(s/def ::index (s/map-of string? int? :count 1))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/fdef make-index :args (s/cat :key string? :value int?) :ret ::d/index)
(defn make-index [key value] {key value})
(s/fdef bad-index :args (s/cat :key string?) :ret ::d/index)
(defn bad-index [key] {key \"bad\"})
(s/fdef make-row :args (s/cat :id ::d/id) :ret ::d/row)
(defn make-row [id] (let [key ::d/id] {key id}))
(defn bad-row [] (let [key ::d/id] {key \"bad\"}))
(defn loose [^String key] {key \"fixed\"})
(s/fdef take-one :args (s/cat :index ::d/index) :ret int?)
(defn take-one [index] (count index))
(s/fdef make-mixed :args (s/cat :key string? :id ::d/id) :ret ::d/row)
(defn make-mixed [key id] {::d/id id key \"extra\"})
(defn duplicate [] (let [key :x] {key 1 :x 2}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [domain :as d]))
(a/take-one (a/make-index \"ok\" 42))
(a/take-one (a/loose \"wrong-value\"))
(a/take-one (let [key :wrong-key] {key 42}))
(inc (first (vals (a/loose \"x\"))))
(subs (get (a/loose \"x\") \"x\" \"\") 1)
(inc (::d/id (a/make-row 42)))
(a/make-row \"bad\")
(inc (::d/id (a/make-mixed \"key\" 42)))")
        result (check/check-files [client api domain] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 5 "TSP2322"] ["api.clj" 8 "TSP2322"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/never" (main/type-at result "api.clj" 14 20)))))

(deftest get-on-sets-distinguishes-present-values-from-the-default
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::states (s/coll-of #{:ready :blocked} :kind set? :count 2))
(s/fdef states :args (s/cat) :ret ::states)
(defn states [] #{:ready :blocked})
(s/fdef want-ready :args (s/cat :state #{:ready}) :ret keyword?)
(defn want-ready [state] state)
(s/fdef want-false :args (s/cat :flag false?) :ret boolean?)
(defn want-false [flag] flag)
(s/fdef want-nil :args (s/cat :value nil?) :ret nil?)
(defn want-nil [value] value)
(s/fdef maybe-state :args (s/cat :states (s/nilable ::states)) :ret #{:ready :missing})
(defn maybe-state [states] (get states :ready :missing))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/want-ready (get #{:ready :blocked} :ready))
(a/want-ready (get (a/states) :ready :missing))
(a/want-ready (get (a/states) :blocked))
(a/want-ready (get #{:ready} :absent :blocked))
(a/want-false (get #{false nil} false :missing))
(a/want-nil (get #{false nil} nil :missing))
(inc (get #{} :absent 1))
(inc (get #{nil false} nil 1))
(get #{:ready} :absent)
(get #{1N} 1 0)
(a/maybe-state nil)")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 9 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["nil?" "1N"] (mapv #(main/type-at result "client.clj" % 1) [10 11])))))

(deftest get-checks-arity-and-eager-arguments
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef abort :args (s/cat) :ret string?)
(defn abort [] (get {:field 1} :field (throw (IllegalArgumentException.))))
(s/fdef fallback :args (s/cat) :ret string?)
(defn fallback [] (get {:field \"ok\"} :missing \"fallback\"))
(defn receiver-abort [] (get (throw (IllegalArgumentException.)) :field 2))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/fallback) 1)
(get)
(get {})
(get {:field 1} :field nil :extra)
(get {:field 1} :field nil (subs 42 0))
(inc (get [1] 0 5))
(inc (get #{:ready} :missing 2))
(inc (get {:field \"text\"} :field))")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [[3 1 "TSP2554"] [4 1 "TSP2554"] [5 1 "TSP2554"] [6 1 "TSP2554"]
            [6 34 "TSP2345"] [9 6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))
    (is (= ["t/never" "t/never"]
           (mapv (fn [[row col]] (main/type-at result "api.clj" row col)) [[3 16] [6 25]])))))

(deftest get-uses-the-lookup-rules-of-each-known-source-alternative
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::amount int?)
(s/def ::kind #{:map :set :vector :missing})
(s/def ::source (s/nilable (s/or :map (s/keys :req-un [::amount])
                                :set (s/coll-of #{:amount :other} :kind set? :count 2)
                                :vector (s/tuple int?))))
(s/fdef source :args (s/cat :kind ::kind) :ret ::source)
(defn source [kind] (case kind :map {:amount 21} :set #{:amount :other} :vector [22] nil))
(s/def ::indexed (s/or :set (s/coll-of #{:amount} :kind set? :count 1) :vector (s/tuple int?)))
(s/fdef indexed :args (s/cat :set? boolean?) :ret ::indexed)
(defn indexed [set?] (if set? #{:amount} [22]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef read-amount :args (s/cat :kind ::a/kind) :ret (s/or :number int? :marker #{:amount :absent}))
(defn read-amount [kind] (get (a/source kind) :amount :absent))
(s/fdef numeric-only :args (s/cat :kind ::a/kind) :ret number?)
(defn numeric-only [kind] (get (a/source kind) :amount :absent))
(s/fdef with-index :args (s/cat :set? boolean?) :ret (s/or :number int? :default string?))
(defn with-index [set?] (get (a/indexed set?) 0 \"absent\"))
(s/fdef wrong-index :args (s/cat :set? boolean?) :ret string?)
(defn wrong-index [set?] (get (a/indexed set?) 0 \"absent\"))
(read-amount :map)
(read-amount :wrong)
(with-index true)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2322"] ["client.clj" 9 "TSP2322"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #":amount :absent" (:message (first issues))))))

(deftest get-reads-vector-indices-with-clojure-presence-semantics
  (doseq [index [0 -1 2 4294967296 4294967297 1.0 1N]]
    (let [expected (get [nil :one] index :missing)
          expected (if (nil? expected) t/nil-t (t/lit expected))
          source (str "(get [nil :one] " (pr-str index) " :missing)")]
      (is (= expected (infer-type source)) source)))
  (let [element (t/prim :string)
        vector-type {:t :coll :kind :vector :of element :min-count 1 :max-count 2}
        optional (t/union vector-type t/nil-t)
        fallback (t/lit :missing)
        locals {'parts vector-type 'idx (t/prim :int)}]
    (is (= element (infer-type "(get parts 0 :missing)" locals)))
    (is (= #{element fallback}
           (alternatives (infer-type "(get parts 1 :missing)" locals))))
    (is (= fallback (infer-type "(get parts 2 :missing)" locals)))
    (is (= #{element t/nil-t}
           (alternatives (infer-type "(get parts idx)" (assoc locals 'parts optional)))))
    (is (= fallback (infer-type "(get parts idx :missing)" (assoc locals 'idx (t/prim :double)))))))

(deftest string-key-edits-keep-required-fields-and-removals
  (let [open (map-type {"url" (t/prim :string)} {"text" (t/prim :string)})]
    (is (= (t/lit 42) (infer-type "(get (assoc nil \"size\" 42) \"size\")")))
    (is (= (t/lit 42) (infer-type "(get (assoc {\"mode\" \"old\"} \"mode\" 42) \"mode\" :missing)")))
    (is (= (t/lit "kept")
           (infer-type "(get (dissoc {\"text\" \"old\" \"url\" \"kept\"} \"text\") \"url\")")))
    (is (= (t/lit :missing)
           (infer-type "(get (dissoc m \"text\") \"text\" :missing)" {'m open})))
    (is (= t/nil-t (infer-type "(get (assoc (dissoc m \"text\") \"text\" nil) \"text\" :missing)" {'m open})))))

(deftest string-key-edits-specialize-map-returns-across-namespaces
  (let [api (parse/parse-string "prepare.clj"
               "(ns prepare (:require [clojure.spec.alpha :as s]))
(s/fdef resource :args (s/cat :m map?) :ret map?)
(defn resource [m] (-> m (dissoc \"text\") (assoc \"_filename\" \"fixture.json\")))")
        consumer (parse/parse-string "client.clj"
                    "(ns client (:require [prepare :as prep] [clojure.spec.alpha :as s]))
(s/fdef url :args (s/cat) :ret string?)
(defn url [] (get (prep/resource {\"url\" \"urn:fixture\" \"text\" \"old\"}) \"url\"))
(s/fdef filename :args (s/cat) :ret int?)
(defn filename [] (get (prep/resource {\"text\" \"old\"}) \"_filename\"))
(get (prep/resource {\"text\" \"old\"}) \"text\" :missing)")
        result (check/check-files [consumer api] {:strict-nil true})]
    (is (= [["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ":missing" (main/type-at result "client.clj" 6 1)))))

(deftest defaults-replace-absence-not-nil
  (doseq [source ["(get m :x 42)" "(:x m 42)"]]
    (testing source
      (is (= t/nil-t (infer-type source {'m (map-type {:x t/nil-t} {})})))
      (is (= #{t/nil-t (t/prim :string) (t/lit 42)}
             (alternatives (infer-type source {'m (map-type {} {:x (t/union t/nil-t (t/prim :string))})}))))
      (is (= (t/lit 42) (infer-type source {'m t/nil-t})))
      (is (= (t/prim :string) (infer-type source {'m (map-type {:x (t/prim :string)} {})})))
      (is (= #{t/nil-t (t/lit 42)}
             (alternatives (infer-type source {'m (t/union t/nil-t (map-type {:x t/nil-t} {}))}))))))
  (is (= t/nil-t (infer-type "(get {:x nil} :x 42)")))
  (is (= t/nil-t (infer-type "(:x {:x nil} 42)"))))

(deftest get-in-default-tracks-absence-across-the-entire-path
  (doseq [[source expected]
          [["(get-in {:a {:b nil}} [:a :b] :missing)" t/nil-t]
           ["(get-in {:a nil} [:a :b] :missing)" (t/lit :missing)]
           ["(get-in {:a {}} [:a :b] :missing)" (t/lit :missing)]
           ["(let [m {}] (get-in m [:a :b] :missing))" (t/lit :missing)]
           ["(get-in {:a 1} [:a :b] :missing)" (t/lit :missing)]
           ["(get-in {:a {}} [:a :b])" t/nil-t]
           ["(get-in nil [] :missing)" t/nil-t]
           ["(get-in :root nil :missing)" (t/lit :root)]
           ["(get-in {:a [nil]} [:a 0] :missing)" t/nil-t]
           ["(get-in {:a [nil]} [:a 1] :missing)" (t/lit :missing)]]]
    (is (= (alternatives expected) (alternatives (infer-type source))) source))
  (let [m (map-type {} {:a (t/union t/nil-t (map-type {} {:b (t/union t/nil-t (t/prim :int))}))})]
    (is (= #{t/nil-t (t/prim :int) (t/lit :missing)}
           (alternatives (infer-type "(get-in m [:a :b] :missing)" {'m m})))))
  (let [entries {:t :coll :kind nil :of (t/prim :vector)}
        by-name {:t :map-of :k (t/prim :string) :v (t/prim :int)}]
    (is (= t/unknown (infer-type "(get-in m [0] :missing)" {'m entries})))
    (is (= #{(t/prim :int) (t/lit :missing)}
           (alternatives (infer-type "(get-in m [\"name\"] :missing)" {'m by-name}))))))

(deftest get-in-uses-computed-keys-from-known-types
  (let [cookie (map-type {:value (t/union t/nil-t (t/prim :string))} {})
        request (map-type {:cookies {:t :map-of :k (t/prim :string) :v cookie}} {})
        expected #{t/nil-t (t/prim :string) (t/lit :missing)}]
    (is (= expected (alternatives (infer-type "(get-in request [:cookies k :value] :missing)"
                                             {'request request 'k (t/prim :string)}))))
    (is (= (t/lit :missing) (infer-type "(get-in request [:cookies k :value] :missing)"
                                      {'request request 'k (t/prim :keyword)}))))
  (is (= #{(t/lit "first") (t/lit "last")}
         (alternatives (infer-type "(get-in [\"first\" :skipped \"last\"] [i] :missing)"
                                   {'i (t/union (t/lit 0) (t/lit 2))}))))
  (is (= #{t/nil-t (t/lit :missing)}
         (alternatives (infer-type "(get-in {:field nil} [k] :missing)"
                                   {'k (t/union (t/lit :field) (t/lit :other))})))))

(deftest get-in-follows-fixed-paths-stored-as-values
  (doseq [[source expected]
          [["(let [path [:a 0 :b]] (get-in {:a [{:b nil}]} path :missing))" t/nil-t]
           ["(let [path [:a 1 :b]] (get-in {:a [{:b nil}]} path :missing))" (t/lit :missing)]
           ["(let [path (if flag [:a :b] [:c])] (get-in {:a {:b 1} :c \"text\"} path :missing))"
            (t/union (t/lit 1) (t/lit "text"))]
           ["(let [path (if flag [:a] nil)] (get-in :root path :missing))"
            (t/union (t/lit :root) (t/lit :missing))]
           ["(let [path []] (get-in :root path :missing))" (t/lit :root)]
           ["(get-in :root path :missing)" t/unknown]]]
    (is (= (alternatives expected)
           (alternatives (infer-type source {'flag (t/prim :boolean) 'path (t/prim :vector)})))
        source)))

(deftest presence-guards-refine-nil-map-keys-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/map-of nil? string?))
(s/fdef by-contains :args (s/cat :m ::rows) :ret string?)
(defn by-contains [m] (if (contains? m nil) (subs (get m nil) 0) \"missing\"))
(s/fdef by-find :args (s/cat :m ::rows) :ret string?)
(defn by-find [m] (let [key nil] (if (find m key) (subs (get m key) 0) \"missing\")))
(s/fdef nullable :args (s/cat :m (s/map-of nil? (s/nilable string?))) :ret string?)
(defn nullable [m] (if (contains? m nil) (subs (get m nil) 0) \"missing\"))
(s/fdef via-entry :args (s/cat :m (s/map-of nil? (s/nilable string?))) :ret string?)
(defn via-entry [m]
  (if-let [entry (find m nil)]
    (if (some? (val entry)) (subs (get m nil) 0) \"missing\")
    \"missing\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/by-contains {nil \"ready\"}) 0)
(subs (a/by-find {}) 0)
(a/by-find {nil 7})
(subs (a/via-entry {nil nil}) 0)
(subs (a/via-entry {nil \"ready\"}) 0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2531"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest get-and-get-in-guards-refine-nil-map-keys-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/map-of nil? (s/nilable string?)))
(s/fdef label :args (s/cat :m ::rows) :ret string?)
(defn label [m]
  (if (some? (get m nil)) (subs (get m nil) 0) \"missing\"))
(s/fdef by-path :args (s/cat :m ::rows) :ret string?)
(defn by-path [m]
  (let [path [nil]]
    (if (some? (get-in m path)) (subs (get-in m [nil]) 0) \"missing\")))
(s/fdef wrong :args (s/cat :m ::rows) :ret number?)
(defn wrong [m]
  (if (some? (get m nil)) (inc (get m nil)) 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/label {nil \"ready\"}) 0)
(subs (a/by-path {nil nil}) 0)
(a/label {nil 7})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 12 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "string? is not assignable to number?" (:message (first issues))))))

(deftest get-and-get-in-guards-refine-boolean-map-keys-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/map-of boolean? (s/nilable string?)))
(s/fdef label :args (s/cat :m ::rows) :ret string?)
(defn label [m]
  (if (some? (get m false)) (subs (get m false) 0) \"missing\"))
(s/fdef by-path :args (s/cat :m ::rows) :ret string?)
(defn by-path [m]
  (let [path [false]]
    (if (some? (get-in m path)) (subs (get m false) 0) \"missing\")))
(s/fdef wrong :args (s/cat :m ::rows) :ret number?)
(defn wrong [m]
  (if (some? (get m false)) (inc (get m false)) 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/label {false \"ready\"}) 0)
(subs (a/by-path {false nil}) 0)
(a/label {false 7})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 12 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "string? is not assignable to number?" (:message (first issues))))))

(deftest get-in-guards-refine-singleton-tuple-paths-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::count (s/nilable int?))
(s/def ::other (s/nilable int?))
(s/def ::stats (s/keys :opt-un [::count ::other]))
(s/def ::state (s/keys :req-un [::stats]))
(s/def ::path (s/tuple #{:stats} #{:count}))
(s/def ::other-path (s/tuple #{:stats} #{:count :other}))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as api]))
(s/fdef typed :args (s/cat :m ::api/state :path ::api/path) :ret int?)
(defn typed [m path]
  (if-some [entry (get-in m path)]
    (+ entry (api/accept (get-in m [:stats :count]))) 0))
(s/fdef saved :args (s/cat :m ::api/state) :ret int?)
(defn saved [m]
  (let [path [:stats :count]]
    (if (some? (get-in m path)) (api/accept (get-in m path)) 0)))
(s/fdef ambiguous :args (s/cat :m ::api/state :path ::api/other-path) :ret int?)
(defn ambiguous [m path]
  (if (some? (get-in m path)) (api/accept (get-in m [:stats :count])) 0))
(s/fdef shadow :args (s/cat :m ::api/state :path ::api/path) :ret int?)
(defn shadow [m path]
  (if (some? (get-in m path))
    (let [path [:stats :other]] (inc (get-in m path))) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 12 "TSP2531"] ["client.clj" 16 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest get-in-guards-refine-fixed-vector-positions-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::count (s/nilable int?))
(s/def ::row (s/keys :req-un [::count]))
(s/def ::rows (s/tuple ::row ::row))
(s/def ::data (s/keys :req-un [::rows]))
(s/def ::path (s/tuple #{:rows} #{0} #{:count}))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as api]))
(s/fdef literal-path :args (s/cat :m ::api/data) :ret int?)
(defn literal-path [m]
  (if-some [n (get-in m [:rows 0 :count])]
    (+ n (api/accept (get-in m [:rows 0 :count]))) 0))
(s/fdef typed-path :args (s/cat :m ::api/data :path ::api/path) :ret int?)
(defn typed-path [m path]
  (let [[{:keys [count]}] (:rows m)]
    (if (some? (get-in m path)) (api/accept count) 0)))
(s/fdef local-index :args (s/cat :m ::api/data :i #{0}) :ret int?)
(defn local-index [m i]
  (if (some? (get-in m [:rows i :count])) (api/accept (get-in m [:rows 0 :count])) 0))
(s/fdef ambiguous :args (s/cat :m ::api/data :i #{0 1}) :ret int?)
(defn ambiguous [m i]
  (if (some? (get-in m [:rows i :count])) (api/accept (get-in m [:rows 0 :count])) 0))
(defn list-lookup []
  (let [row '(1)] (when (nil? (get-in row [0])) (api/accept \"wrong\"))))
(defn default-out-of-range []
  (let [row [1]] (if (some? (get-in row [1] 99)) (inc (get-in row [1])) 0)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 15 "TSP2531"] ["client.clj" 17 "TSP2345"] ["client.clj" 19 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest get-in-indexes-strings-and-arrays-through-typed-paths
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::values (partial instance? int/1))
(s/def ::request (s/keys :req-un [::values]))
(s/def ::path (s/tuple #{:values} #{0.9}))
(s/fdef read-at :args (s/cat :req ::request :path ::path) :ret int?)
(defn read-at [req path] (get-in req path 0))
(s/fdef take-int :args (s/cat :n int?) :ret int?)
(defn take-int [n] n)
(s/fdef take-char :args (s/cat :ch char?) :ret char?)
(defn take-char [ch] ch)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(a/read-at {:values (int-array [4])} [:values 0.9])
(a/read-at {:values (int-array [4])} [:values 1])
(a/take-int (get-in {:values (int-array [4])} [:values 4294967296]))
(a/take-int (get-in {:values (int-array [4])} [:values -1] 0))
(a/take-char (get-in {:text \"abc\"} [:text 0.9]))
(a/take-char (get-in {:text \"abc\"} [:text 10]))
(str/trim (get-in {:text \"abc\"} [:text 1.5] \"default\"))
(a/take-int (get-in {:values [4]} [:values 0.9] 7))
(str/trim (get-in {:values (into-array String [nil])} [:values 0] \"fallback\"))
(a/take-int (get-in {:values (int-array [4])} [:values 1]))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 7 "TSP2531"] ["client.clj" 8 "TSP2345"]
            ["client.clj" 10 "TSP2531"] ["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= 4 (get-in {:values (int-array [4])} [:values 4294967296])))
  (is (= \b (get-in {:text "abc"} [:text 1.5] "default")))
  (is (= 7 (get-in {:values [4]} [:values 0.9] 7)))
  (is (nil? (get-in {:values (into-array String [nil])} [:values 0] "fallback"))))

(deftest get-in-uses-jvm-index-conversion-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::value (s/nilable int?))
(s/def ::row (s/tuple ::value))
(s/def ::wide-path (s/tuple #{4294967296}))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as api]))
(api/accept (get-in [42] [4294967296]))
(api/accept (get-in [42] [-4294967296N]))
(api/accept (get-in [\"bad\"] [4294967296] 0))
(api/accept (get-in [\"bad\"] [4294967297] 0))
(api/accept (get-in [\"bad\"] [4294967295] 0))
(s/fdef with-wide-path :args (s/cat :row ::api/row :path ::api/wide-path) :ret int?)
(defn with-wide-path [row path]
  (if (some? (get-in row path)) (api/accept (nth row 0)) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= (t/class-type "java.lang.Character") (infer-type "(get-in \"x\" [4294967296N] :missing)")))
  (is (= (t/lit :missing) (infer-type "(get-in \"x\" [4294967297] :missing)")))
  (let [m (assoc (map-type {0 (t/lit :zero) 4294967296 (t/lit :wide)} {})
                 :map-index {:t :map-of :k (t/prim :int) :v (t/lit :unlisted)})]
    (is (= (t/lit :wide)
           (infer-type "(get-in m [4294967296] :missing)" {'m m})))))

(deftest get-in-guards-track-missing-vector-positions-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::count (s/nilable int?))
(s/def ::row (s/keys :req-un [::count]))
(s/def ::rows (s/nilable (s/tuple ::row)))
(s/def ::with-rows (s/nilable (s/keys :opt-un [::rows])))
(s/def ::mixed (s/or :short (s/tuple ::row) :full (s/tuple ::row ::row)))
(s/def ::path (s/tuple #{:rows} #{0} #{:count}))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as api]))
(s/fdef optional-parent :args (s/cat :m ::api/with-rows :path ::api/path) :ret int?)
(defn optional-parent [m path]
  (if-some [n (get-in m path)] (+ n (api/accept (get-in m [:rows 0 :count]))) 0))
(s/fdef mixed-lengths :args (s/cat :rows ::api/mixed) :ret int?)
(defn mixed-lengths [rows]
  (if (some? (get-in rows [1 :count])) (api/accept (get-in rows [1 :count])) 0))
(s/fdef nil-parent :args (s/cat :v (s/nilable (s/tuple (s/nilable int?)))) :ret int?)
(defn nil-parent [v]
  (if (some? (get-in v [0])) (api/accept (get-in v [0])) 0))
(s/fdef nil-branch :args (s/cat :rows ::api/mixed) :ret int?)
(defn nil-branch [rows]
  (if (nil? (get-in rows [1 :count])) (inc (get-in rows [1 :count] 0)) 0))
(s/fdef default-proves-nothing :args (s/cat :rows ::api/mixed) :ret int?)
(defn default-proves-nothing [rows]
  (if (some? (get-in rows [1 :count] 0)) (api/accept (get-in rows [1 :count])) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 13 "TSP2531"] ["client.clj" 16 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest get-in-checks-numeric-map-key-domains-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::by-name (s/map-of string? int?))
(s/def ::by-code (s/map-of int? (s/nilable int?)))
(s/def ::path (s/tuple #{0}))
(s/fdef text :args (s/cat :s string?) :ret string?)
(defn text [s] s)
(s/fdef integer :args (s/cat :n int?) :ret int?)
(defn integer [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as api]))
(s/fdef fallback :args (s/cat :m ::api/by-name) :ret string?)
(defn fallback [m] (api/text (get-in m [0] \"missing\")))
(s/fdef same-with-tuple :args (s/cat :m ::api/by-name :path ::api/path) :ret string?)
(defn same-with-tuple [m path] (api/text (get-in m path \"missing\")))
(s/fdef invalid-fallback :args (s/cat :m ::api/by-name) :ret int?)
(defn invalid-fallback [m] (api/integer (get-in m [0] false)))
(s/fdef stored-nil :args (s/cat :m ::api/by-code) :ret int?)
(defn stored-nil [m] (api/integer (get-in m [0] 0)))
(s/fdef valid-code :args (s/cat :m (s/map-of int? int?)) :ret int?)
(defn valid-code [m] (api/integer (get-in m [0] 0)))
(s/fdef finite-domain :args (s/cat :m (s/map-of #{1 2} int?)) :ret string?)
(defn finite-domain [m] (api/text (get-in m [0] \"missing\")))
(s/fdef map-or-vector :args (s/cat :v (s/or :map (s/map-of string? string?) :vec (s/tuple int?))) :ret int?)
(defn map-or-vector [v] (api/integer (get-in v [0] 0)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "false is not assignable to int?" (:message (first issues))))))

(deftest nil-lookup-defaults-preserve-narrowing-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::n (s/nilable int?))
(s/def ::row (s/keys :opt-un [::n]))
(s/def ::path (s/tuple #{:n}))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as api]))
(s/fdef with-get-in :args (s/cat :m ::api/row :p ::api/path) :ret int?)
(defn with-get-in [m p] (if (some? (get-in m p nil)) (api/accept (get m :n)) 0))
(s/fdef with-get :args (s/cat :m ::api/row) :ret int?)
(defn with-get [m]
  (let [fallback nil] (if (some? (get m :n fallback)) (api/accept (:n m)) 0)))
(s/fdef with-keyword :args (s/cat :m ::api/row) :ret int?)
(defn with-keyword [m] (if (some? (:n m nil)) (api/accept (get-in m [:n])) 0))
(s/fdef boolean-default :args (s/cat :m ::api/row) :ret int?)
(defn boolean-default [m] (if (some? (get-in m [:n] false)) (api/accept (get m :n)) 0))
(s/fdef mixed-default :args (s/cat :m ::api/row :fallback (s/nilable int?)) :ret int?)
(defn mixed-default [m fallback] (if (some? (get m :n fallback)) (api/accept (:n m)) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 10 "TSP2531"] ["client.clj" 12 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest get-in-with-an-empty-path-narrows-the-root-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::n (s/nilable int?))
(s/def ::row (s/keys :opt-un [::n]))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as api]))
(s/fdef empty-vector :args (s/cat :n ::api/n) :ret int?)
(defn empty-vector [n] (if (some? (get-in n [])) (api/accept n) 0))
(s/fdef empty-vector-default :args (s/cat :n ::api/n) :ret int?)
(defn empty-vector-default [n] (if (some? (get-in n [] 99)) (api/accept n) 0))
(s/fdef nil-path :args (s/cat :n ::api/n) :ret int?)
(defn nil-path [n] (if (some? (get-in n nil)) (api/accept n) 0))
(s/fdef local-nil-path :args (s/cat :n ::api/n) :ret int?)
(defn local-nil-path [n] (let [p nil] (if (some? (get-in n p 99)) (api/accept n) 0)))
(s/fdef normal-path :args (s/cat :m (s/nilable ::api/row)) :ret int?)
(defn normal-path [m] (if (some? (get-in m [:n] 99)) (api/accept (:n m)) 0))
(s/fdef nil-root :args (s/cat :n ::api/n) :ret int?)
(defn nil-root [n] (if (nil? (get-in n [] 99)) (api/accept n) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 11 "TSP2531"] ["client.clj" 13 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest empty-and-nil-paths-write-the-nil-key-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn from-empty [] (assoc-in {:keep 1} [] \"ready\"))
(defn from-nil [] (update-in {:keep 1 nil \"old\"} nil subs 1))
(defn from-apply [] (apply assoc-in {} [nil \"ready\"]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (get (a/from-empty) nil) 0)
(inc (:keep (a/from-empty)))
(subs (get (a/from-nil) nil) 0)
(subs (get (a/from-apply) nil) 0)
(inc (get (a/from-empty) nil))
(assoc-in [1] [] \"bad\")
(subs (get-in (assoc-in {} [nil :label] \"ready\") [nil :label]) 0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2339"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest literal-key-path-writes-rebuild-the-map
  (is (= (t/lit "text")
         (infer-type "(get-in (assoc-in nil [:a :b] \"text\") [:a :b])")))
  (is (= (t/lit :sibling)
         (infer-type "(get-in (assoc-in {:a {:c :sibling}} [:a :b] 2) [:a :c])")))
  (is (= t/nil-t
         (infer-type "(get-in (assoc-in {:a nil} [:a :b] nil) [:a :b] :missing)")))
  (is (= (t/lit 7)
         (infer-type "(get-in (update-in {} [:a :b] (fn [old n] (if (nil? old) n (inc old))) 7) [:a :b])")))
  (is (= (t/prim :string)
         (infer-type "(let [{:keys [a]} (update-in {:a {:b 1}} [:a :b] str) {:keys [b]} a] b)")))
  (is (= (t/union (t/lit 1) t/nil-t)
         (infer-type "(:k (cond-> {} flag (assoc :k 1)))" {'flag (t/prim :boolean)})))
  (is (= t/unknown (infer-type "(get-in (assoc {} k 1) [:a] :missing)" {'k t/unknown})))
  (is (= (t/lit 1) (infer-type "(get-in (assoc-in {} [:a 0] 1) [:a 0])")))
  (is (= t/unknown (infer-type "(update-in {} ks identity)"))))

(deftest typed-map-path-writes-preserve-shape-and-check-the-leaf-contract
  (let [updated (infer-type "(let [path [:routes (if flag :get :post)]]
                              (assoc-in {:routes {:sibling :kept}} path \"handler\"))"
                            {'flag (t/prim :boolean)})
        branches (alternatives updated)]
    (is (= #{#{:sibling :get} #{:sibling :post}}
           (set (map #(set (keys (get-in % [:req :routes :req]))) branches))))
    (is (= #{(t/lit :kept)} (set (map #(get-in % [:req :routes :req :sibling]) branches)))))
  (is (= (t/lit 4) (infer-type "(let [path [:route :count]]
                                           (get-in (update-in {:route {:count 3}} path inc) path))")))
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [clojure.spec.alpha :as s]))
(s/def ::handler string?)
(s/def ::path (s/tuple #{:routes} #{::handler}))")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [schema :as schema]))
(s/fdef put-handler :args (s/cat :path ::schema/path) :ret any?)
(defn put-handler [path] (assoc-in {} path 42))")
        diagnostics (:diagnostics (check/check-files [client schema] {}))]
    (is (= [["client.clj" 3 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest dynamic-dictionary-paths-track-values-and-possible-absence
  (let [dict {:t :map-of :k (t/prim :string) :v (t/prim :int)}
        typed {'counters dict 'name (t/prim :string)}]
    (is (= (assoc dict :v (t/lit 1)) (infer-type "(assoc-in {} [name] 1)" {'name (t/prim :string)}))
        "An empty map can start a dictionary with a computed key")
    (is (= dict (infer-type "(update-in counters [name] (fn [n] (if (nil? n) (inc 0) (inc n))))" typed)))
    (is (= #{(t/prim :string) (t/lit :new)}
           (alternatives (:k (infer-type "(assoc-in counters [kw] 1)"
                                        {'counters dict 'kw (t/lit :new)}))))))
  (let [file (parse/parse-string "index.clj" "(ns index (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/def ::indices (s/map-of string? ::counts))
(s/def ::path (s/tuple string? string?))
(s/fdef put :args (s/cat :m ::indices :path ::path) :ret ::indices)
(defn put [m path] (assoc-in m path 42))
(s/fdef put-bad :args (s/cat :m ::indices :path ::path) :ret ::indices)
(defn put-bad [m path] (assoc-in m path \"bad\"))
(s/fdef unsafe-inc :args (s/cat :m ::indices :path ::path) :ret ::indices)
(defn unsafe-inc [m path] (update-in m path inc))")
        diagnostics (:diagnostics (check/check-files [file] {}))]
    (is (= [[8 "TSP2322"] [10 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest literal-key-path-writes-check-types-from-spec
  (let [file (parse/parse-string "nested.clj"
                                "(ns nested (:require [clojure.spec.alpha :as s]))
                                 (s/def ::n int?)
                                 (s/def ::inner (s/keys :req [::n]))
                                 (s/def ::m (s/keys :req [::inner]))
                                 (s/fdef grow :args (s/cat :m ::m) :ret int?)
                                 (defn grow [m] (get-in (update-in m [::inner ::n] inc) [::inner ::n]))
                                 (assoc-in {} [::inner ::n] \"bad\")
                                 (update-in {:a {}} [:a :b] inc)
                                 (assoc-in {:a 1} [:a :b] true)
                                 (update-in {:a {:b \"text\"}} [:a :b] inc)
                                 (assoc-in {} [::n :child] true)")
        result (check/check-files [file] {})
        ds (:diagnostics result)]
    (is (= [[7 "TSP2322"] [8 "TSP2531"] [9 "TSP2339"] [10 "TSP2345"] [11 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))
    (is (= "int?" (main/type-at result "nested.clj" 6 49)))))

(deftest string-path-writes-preserve-siblings-and-stored-nil
  (doseq [[source expected]
          [["(get-in (assoc-in {:headers nil} [:headers \"content-type\"] \"json\") [:headers \"content-type\"] :missing)"
            (t/lit "json")]
           ["(get-in (assoc-in {:headers {\"vary\" \"Accept\"}} [:headers \"content-type\"] 42) [:headers \"vary\"])"
            (t/lit "Accept")]
           ["(get-in (assoc-in {} [\"outer\" :inner] nil) [\"outer\" :inner] :missing)"
            t/nil-t]
           ["(get-in (update-in {:headers {\"count\" 2}} [:headers \"count\"] inc) [:headers \"count\"])"
            (t/lit 3)]
           ["(get-in (update-in {:headers {}} [:headers \"count\"] (fn [old n] (if-some [x old] (+ x n) n)) 1) [:headers \"count\"])"
            (t/lit 1)]]]
    (is (= expected (infer-type source)) source)))

(deftest select-keys-derives-presence-and-value-types-for-string-keys
  (let [by-name {:t :map-of :k (t/prim :string) :v (t/prim :string)}
        projected (infer-type "(select-keys m [\"url\" :other])" {'m by-name})
        unknown (infer-type "(select-keys m [\"url\"])" {'m t/unknown})]
    (is (= {"url" (t/prim :string)} (:opt projected)))
    (is (empty? (:req projected)))
    (is (true? (:complete-keys? projected)))
    (is (= {"url" t/unknown} (:opt unknown)))
    (is (empty? (:req unknown))))
  (doseq [[source expected]
          [["(get-in (select-keys {\"url\" nil :tag 1} [\"url\" :tag]) [\"url\"] :missing)" t/nil-t]
           ["(get-in (select-keys {\"url\" 1 \"kind\" 2} [\"url\"]) [\"kind\"] :missing)" (t/lit :missing)]
           ["(get-in (select-keys nil [\"url\"]) [\"url\"] :missing)" (t/lit :missing)]
           ["(get-in (select-keys {\"url\" 1} []) [\"url\"] :missing)" (t/lit :missing)]
           ["(get-in (select-keys (if flag {\"url\" 1} {}) [\"url\"]) [\"url\"] :missing)"
            (t/union (t/lit 1) (t/lit :missing))]]]
    (is (= (alternatives expected)
           (alternatives (infer-type source {'flag (t/prim :boolean)}))) source)))

(deftest select-keys-distinguishes-unchecked-presence-from-known-absence
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id string?)
(s/def ::label string?)
(s/def ::record (s/keys :req-un [::id ::label]))
(s/def ::partial (s/keys :req-un [::label] :opt-un [::id]))
(s/def ::child (s/nilable ::tree))
(s/def ::tree (s/keys :req-un [::id] :opt-un [::child]))
(s/fdef need :args (s/cat :m ::record) :ret ::record)
(s/fdef need-tree :args (s/cat :m ::tree) :ret ::tree)
(defn need [m] m)
(defn need-tree [m] m)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(defn from-opaque [m] (a/need (select-keys m [:id :label])))
(a/need (select-keys {:id \"ok\" :label \"ok\" :extra 0} [:id :label]))
(s/fdef declared-opt :args (s/cat :m :api/partial))
(defn declared-opt [m] (a/need (select-keys m [:id :label])))
(defn unrequested [m] (a/need (select-keys m [:label])))
(defn wrong [m] (a/need (assoc (select-keys m [:id]) :label 4)))
(defn removed [m] (a/need (dissoc (select-keys m [:id :label]) :id)))
(defn supplied [m] (a/need (assoc (select-keys m [:id :label]) :id \"ok\" :label \"ok\")))
(s/fdef output :args (s/cat :m any?) :ret :api/record)
(defn output [m] (select-keys m [:id :label]))
(defn recursive [m] (a/need-tree (select-keys m [:id])))
(defn twice [m] (a/need (select-keys (select-keys m [:id :label]) [:id :label])))
(a/need-tree (select-keys {:child nil} [:child]))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[2 "TSP210-01"] [5 "TSP2741"] [6 "TSP2741"] [7 "TSP2345"] [8 "TSP2741"]
            [11 "TSP210-01"] [12 "TSP210-01"] [13 "TSP210-01"] [14 "TSP2741"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (contains? (:reasons (first (filter #(= 12 (get-in % [:pos :row])) issues))) :key-presence))))

(deftest assoc-keeps-unmodeled-fields-and-dissoc-establishes-absence
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::name string?)
(s/def ::level keyword?)
(s/def ::entry (s/keys :req-un [::name ::level]))
(s/def ::child (s/nilable ::tree))
(s/def ::tree (s/keys :req-un [::name ::level] :opt-un [::child]))
(s/fdef retain :args (s/cat :entry ::entry) :ret ::entry)
(s/fdef retain-tree :args (s/cat :tree ::tree) :ret ::tree)
(defn retain [entry] entry)
(defn retain-tree [tree] tree)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(defn unknown-open [m] (when (map? m) (a/retain (assoc m :level :debug))))
(a/retain (assoc {:name \"ok\"} :level :debug))
(a/retain (assoc {} :level :debug))
(defn removed [m] (when (map? m) (a/retain (dissoc (assoc m :level :debug) :name))))
(defn added [m] (when (map? m) (a/retain (assoc m :level :debug :name \"ok\"))))
(defn wrong [m] (when (map? m) (a/retain (assoc m :level 13))))
(s/fdef level-up :args (s/cat :m map?) :ret :api/entry)
(defn level-up [m] (assoc m :level :debug))
(defn removed-first [m] (when (map? m) (a/retain (assoc (dissoc m :name) :level :debug))))
(defn recursive [m] (when (map? m) (a/retain-tree (assoc m :level :debug))))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[2 "TSP210-01"] [4 "TSP2741"] [5 "TSP2741"] [7 "TSP2345"]
            [9 "TSP210-01"] [10 "TSP2741"] [11 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (not (re-find #"it is optional" (:message (nth issues 2)))))
    (is (contains? (:reasons (last issues)) :key-presence))))

(deftest assoc-and-update-preserve-literal-keyword-tags
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::kind #{:purchase})
(s/def ::name string?)
(s/def ::order (s/keys :req-un [::kind ::name]))
(s/fdef checkout :args (s/cat :entry ::order) :ret ::order)
(defn checkout [entry] entry)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(a/checkout (assoc {:name \"ok\"} :kind :purchase))
(a/checkout (assoc {:name \"ok\"} :kind :sale))
(a/checkout (update {:name \"ok\" :kind :sale} :kind (constantly :purchase)))
(defn from-bare-map [m] (when (map? m) (a/checkout (assoc m :kind :purchase))))
(defn uncertain [buy?] (a/checkout (assoc {:name \"ok\"} :kind (if buy? :purchase :sale))))
(s/def ::typed-kind #{:purchase :sale})
(defn wrong [m] (assoc m ::typed-kind :wrong))
(get (assoc {} ::typed-kind :purchase) ::typed-kind)")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [5 "TSP210-01"] [6 "TSP2345"] [8 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ":purchase" (main/type-at result "client.clj" 9 1)))))

(deftest select-keys-uses-the-shape-of-the-key-sequence
  (let [row (map-type {:id (t/prim :int)} {"name" (t/prim :string)})
        columns (t/tuple [(t/lit :id) (t/lit "name")])
        projected (infer-type "(select-keys row columns)" {'row row 'columns columns})]
    (is (= (:req row) (:req projected)))
    (is (= (:opt row) (:opt projected)))
    (is (true? (:complete-keys? projected))))
  (let [projected (infer-type "(let [columns [(if flag :id :name)]]
                                (select-keys {:id 1 :name \"Ada\"} columns))"
                              {'flag (t/prim :boolean)})]
    (is (= #{{:id (t/lit 1)} {:name (t/lit "Ada")}} (set (map :req (alternatives projected))))))
  (is (= (map-type {} {}) (select-keys (infer-type "(select-keys {:id 1} nil)") [:req :opt :t])))
  (is (= t/unknown (infer-type "(select-keys {:id 1} keys)" {'keys (t/prim :vector)}))))

(deftest symbolic-map-operations-check-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj"
                               "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of symbol? int?))
(s/def ::options (s/keys :req-un [::counts]))
(s/fdef accept :args (s/cat :options ::options) :ret int?)
(defn accept [options] 1)
(s/fdef accept-counts :args (s/cat :counts ::counts) :ret int?)
(defn accept-counts [counts] 1)")
        client (parse/parse-string "client.clj"
                                  "(ns client (:require [api :as api]))
(api/accept (assoc-in {:counts {}} [:counts 'fixture/n] 4))
(api/accept (assoc-in {:counts {}} [:counts (quote fixture/n)] \"bad\"))
(inc (get-in (assoc-in nil ['config 'fixture/n] 4) ['config 'fixture/n]))
(inc (get-in (update-in {'config {'fixture/n 4 :n \"keyword\"}} ['config 'fixture/n] inc) ['config 'fixture/n]))
(update-in {'config {'fixture/n \"bad\"}} ['config 'fixture/n] inc)
(update-in {} ['config 'fixture/n] inc)
(assoc-in {'config 1} ['config 'fixture/n] 4)
(api/accept-counts (select-keys {'fixture/n 4 'ignored \"bad\"} ['fixture/n]))
(api/accept-counts (select-keys {'fixture/n \"bad\"} [(quote fixture/n)]))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2531"]
            ["client.clj" 8 "TSP2339"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-symbol-paths-check-values-and-possible-absence
  (let [file (parse/parse-string "index.clj" "(ns index (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of symbol? (s/map-of symbol? int?)))
(s/def ::path (s/tuple symbol? symbol?))
(s/fdef upsert :args (s/cat :m ::counts :path ::path) :ret ::counts)
(defn upsert [m path] (update-in m path (fn [n] (if (nil? n) 1 (inc n)))))
(s/fdef bump :args (s/cat :m ::counts :path ::path) :ret ::counts)
(defn bump [m path] (update-in m path inc))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[7 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= t/nil-t (infer-type "(get-in (assoc-in {} '(config fixture/n) nil) ['config 'fixture/n] :missing)")))
  (is (= (t/lit :kept)
         (infer-type "(get-in (assoc-in {'config {:n :kept}} ['config 'fixture/n] 4) ['config :n])"))))

(deftest text-and-symbol-update-check-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/fdef accept :args (s/cat :counts ::counts) :ret int?)
(defn accept [counts] 1)
(s/fdef symbol-counts :args (s/cat) :ret (s/map-of symbol? int?))
(defn symbol-counts [] {'fixture/n 4})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/accept (update {\"n\" 4 \"sibling\" 2} \"n\" inc))
(api/accept (update {\"n\" 4} \"n\" str))
(inc (get (update nil \"n\" (fn [old n] (or old n)) 4) \"n\"))
(let [{:as all} (list :tag :count (seq (api/symbol-counts)))
      {:syms [fixture/n]} (update all (quote fixture/n) (fn [old] (if (nil? old) 0 (inc old))))]
  (inc n))
(update {'fixture/n \"bad\"} 'fixture/n inc)
(update {} \"absent\" inc)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest literal-key-update-checks-homogeneous-maps-and-preserves-siblings
  (let [file (parse/parse-string "counts.clj" "(ns counts (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of symbol? int?))
(s/fdef upsert :args (s/cat :m ::counts) :ret ::counts)
(defn upsert [m] (update m 'fixture/n (fn [old] (if (nil? old) 0 (inc old)))))
(s/fdef increment :args (s/cat :m ::counts) :ret ::counts)
(defn increment [m] (update m 'fixture/n inc))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[6 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= (t/lit :kept)
         (infer-type "(get (update {'n 1 \"n\" :kept} 'n inc) \"n\")"))))

(deftest computed-key-update-checks-spec-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::choice #{\"n\" \"m\"})
(s/def ::counts (s/map-of string? int?))
(s/def ::symbol-counts (s/map-of symbol? int?))
(s/fdef accept :args (s/cat :counts ::counts) :ret int?)
(defn accept [counts] 1)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef bump :args (s/cat :key ::api/choice) :ret int?)
(defn bump [key] (api/accept (update {\"n\" 1 \"m\" 2 \"keep\" 3} key inc)))
(s/fdef bad-result :args (s/cat :key ::api/choice) :ret int?)
(defn bad-result [key] (api/accept (update {\"n\" 1 \"m\" 2} key str)))
(s/fdef maybe-missing :args (s/cat :key ::api/choice) :ret ::api/counts)
(defn maybe-missing [key] (update {\"n\" 1} key inc))
(s/fdef upsert :args (s/cat :m ::api/symbol-counts :k symbol?) :ret ::api/symbol-counts)
(defn upsert [m k] (update m k (fn [n] (if (nil? n) 1 (inc n)))))
(s/fdef unsafe :args (s/cat :m ::api/symbol-counts :k symbol?) :ret ::api/symbol-counts)
(defn unsafe [m k] (update m k inc))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2531"] ["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-key-update-retains-each-possible-shape
  (let [result (infer-type "(update {\"a\" 1 \"b\" 2 \"keep\" :sibling} key inc)"
                           {'key (t/union (t/lit "a") (t/lit "b"))})]
    (is (= #{{"a" (t/lit 2) "b" (t/lit 2) "keep" (t/lit :sibling)}
             {"a" (t/lit 1) "b" (t/lit 3) "keep" (t/lit :sibling)}}
           (set (map :req (alternatives result))))))
  (is (= (t/prim :map)
         (infer-type "(update {} key identity)"
                     {'key (apply t/union (map #(t/lit (str %)) (range 257)))}))))

(deftest computed-get-checks-spec-contracts-after-update-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::key #{:n \"m\"})
(s/def ::maybe-key #{\"n\" \"absent\"})
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef bump :args (s/cat :key ::api/key) :ret int?)
(defn bump [key] (api/accept (get (update {:n 1 \"m\" 2} key inc) key \"unused\")))
(s/fdef wrong :args (s/cat :key ::api/key) :ret number?)
(defn wrong [key] (inc (get {:n 1 \"m\" \"bad\"} key)))
(s/fdef defaulted :args (s/cat :key ::api/maybe-key) :ret int?)
(defn defaulted [key] (inc (get {\"n\" 4} key 0)))
(s/fdef stored-nil :args (s/cat :key ::api/maybe-key) :ret int?)
(defn stored-nil [key] (inc (get {\"n\" nil} key 0)))
(let [key :n] (inc (get {:n 2} key)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 9 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-get-applies-its-default-only-to-absent-keys
  (let [bindings {'k (t/union (t/lit 'fixture/n) (t/lit "n"))}]
    (is (= #{(t/lit 1) (t/lit 2)}
           (alternatives (infer-type "(get {'fixture/n 1 \"n\" 2} k :missing)" bindings))))
    (is (= #{t/nil-t (t/lit :missing)}
           (alternatives (infer-type "(get {'fixture/n nil} k :missing)" bindings)))))
  (is (= t/unknown
         (infer-type "(get {:a 1} k)" {'k (apply t/union (map #(t/lit (str %)) (range 257)))}))))

(deftest computed-dissoc-checks-spec-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::drop-key #{:a :b})
(s/def ::maybe-required #{:a :keep})
(s/def ::gone #{\"gone\"})
(s/def ::keep int?)
(s/def ::options (s/keys :req-un [::keep]))
(s/def ::words (s/map-of string? string?))
(s/fdef accept :args (s/cat :options ::options) :ret int?)
(defn accept [options] (:keep options))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef trim :args (s/cat :key ::api/drop-key) :ret int?)
(defn trim [key] (api/accept (dissoc {:a 1 :b 2 :keep 4} key)))
(s/fdef bad-trim :args (s/cat :key ::api/maybe-required) :ret int?)
(defn bad-trim [key] (api/accept (dissoc {:a 1 :keep 4} key)))
(s/fdef removed :args (s/cat :words ::api/words :key ::api/gone) :ret int?)
(defn removed [words key]
  (let [{:as all} (list :tag :words words)] (inc (get (dissoc all key) \"gone\" 0))))
(s/fdef nil-after :args (s/cat :key ::api/gone) :ret number?)
(defn nil-after [key] (inc (get (dissoc {\"gone\" 4} key) \"gone\")))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 10 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-dissoc-preserves-shapes-for-multiple-keys
  (let [result (infer-type "(dissoc {:a 1 :b 2 \"x\" 3 \"y\" 4 'n 5 :keep 6} k field 'n)"
                           {'k (t/union (t/lit :a) (t/lit :b))
                            'field (t/union (t/lit "x") (t/lit "y"))})]
    (is (= #{#{:a "x" :keep} #{:a "y" :keep} #{:b "x" :keep} #{:b "y" :keep}}
           (set (map #(set (keys (:req %))) (alternatives result))))))
  (let [keys (apply t/union (map #(t/lit (str %)) (range 17)))]
    (is (= (t/prim :map) (infer-type "(dissoc {:keep 1} first-key second-key)"
                                    {'first-key keys 'second-key keys})))))

(deftest computed-assoc-checks-spec-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::keep int?)
(s/def ::limit int?)
(s/def ::options (s/keys :req-un [::keep]))
(s/def ::new-key #{:a :b})
(s/def ::maybe-required #{:keep :extra})
(s/def ::maybe-limited #{::limit :extra})
(s/fdef accept :args (s/cat :m ::options) :ret int?)
(defn accept [m] (:keep m))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef good :args (s/cat :key ::api/new-key) :ret int?)
(defn good [key] (api/accept (assoc {:keep 4} key 2)))
(s/fdef bad :args (s/cat :key ::api/maybe-required) :ret int?)
(defn bad [key] (api/accept (assoc {:keep 4} key \"bad\")))
(s/fdef limits :args (s/cat :key ::api/maybe-limited) :ret map?)
(defn limits [key] (assoc {} key \"bad\"))
(s/fdef read-existing :args (s/cat :key ::api/new-key) :ret int?)
(defn read-existing [key] (inc (get (assoc {\"keep\" 4} key 1) \"keep\")))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-assoc-preserves-key-variants-and-write-order
  (let [result (infer-type "(assoc {:a 1 :b 2 \"keep\" :ok} k 3 :a \"final\")"
                           {'k (t/union (t/lit :a) (t/lit :b))})]
    (is (= #{{:a (t/lit "final") :b (t/lit 2) "keep" (t/lit :ok)}
             {:a (t/lit "final") :b (t/lit 3) "keep" (t/lit :ok)}}
           (set (map :req (alternatives result))))))
  (let [result (infer-type "(assoc nil k 4)" {'k (t/union (t/lit 'n) (t/lit "n"))})]
    (is (= #{{'n (t/lit 4)} {"n" (t/lit 4)}} (set (map :req (alternatives result))))))
  (let [keys (apply t/union (map #(t/lit (str %)) (range 17)))]
    (is (= (t/prim :map) (infer-type "(assoc {} first-key 1 second-key 2)"
                                    {'first-key keys 'second-key keys})))))

(deftest computed-contains-narrows-keys-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::key #{:n \"missing\"})
(s/def ::indexed-key #{\"n\" :missing})
(s/def ::numbers (s/map-of string? int?))
(s/fdef present :args (s/cat :key #{:n} :value int?) :ret int?)
(defn present [key value] value)
(s/fdef missing :args (s/cat :key #{\"missing\"}) :ret int?)
(defn missing [key] 0)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef guarded :args (s/cat :key ::api/key) :ret int?)
(defn guarded [key]
  (let [m {:n 4}]
    (if (contains? m key) (api/present key (get m key)) (api/missing key))))
(s/fdef indexed :args (s/cat :numbers ::api/numbers :key ::api/indexed-key) :ret int?)
(defn indexed [numbers key]
  (let [{:strs [n] :as all} (list :tag :count numbers)]
    (if (contains? all key) (inc n) 0)))
(s/fdef stored-nil :args (s/cat :key ::api/key) :ret int?)
(defn stored-nil [key]
  (let [m {:n nil}]
    (if (contains? m key) (inc (get m key 0)) 0)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 13 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-contains-retains-all-reachable-key-choices
  (let [bindings {'k (t/union (t/lit :a) (t/lit :b) (t/lit :c))}]
    (is (= #{(t/lit :a) (t/lit :b) (t/lit :absent)}
           (alternatives (infer-type "(let [m {:a 1 :b 2}] (if (contains? m k) k :absent))" bindings))))
    (is (= #{(t/lit :present) (t/lit :c)}
           (alternatives (infer-type "(let [m {:a 1 :b 2}] (if (contains? m k) :present k))" bindings))))))

(deftest contains-narrows-map-of-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/def ::words (s/map-of string? string?))
(s/def ::nullable (s/map-of string? (s/nilable int?)))
(s/def ::key #{\"n\" :missing})
(s/fdef present :args (s/cat :key #{\"n\"} :n int?) :ret int?)
(defn present [key n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef count-at :args (s/cat :m ::api/counts) :ret int?)
(defn count-at [m] (if (contains? m \"n\") (inc (get m \"n\")) 0))
(s/fdef computed :args (s/cat :m ::api/counts :key ::api/key) :ret int?)
(defn computed [m key] (if (contains? m key) (api/present key (get m key)) 0))
(s/fdef absent :args (s/cat :m ::api/words) :ret int?)
(defn absent [m] (if (contains? m \"n\") 0 (inc (get m \"n\" 0))))
(s/fdef stored-nil :args (s/cat :m ::api/nullable) :ret int?)
(defn stored-nil [m] (if (contains? m \"n\") (inc (get m \"n\")) 0))
(s/fdef unsafe :args (s/cat :m ::api/counts :key string?) :ret ::api/counts)
(defn unsafe [m key] (if (contains? m \"n\") (update m key inc) m))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2531"] ["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest contains-preserves-dictionary-types-for-iteration-and-writes
  (let [file (parse/parse-string "counts.clj" "(ns counts (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/fdef names :args (s/cat :m ::counts) :ret (s/nilable (s/coll-of string? :kind seq?)))
(defn names [m] (when (contains? m \"n\") (keys m)))
(s/fdef values :args (s/cat :m ::counts) :ret (s/nilable (s/coll-of int? :kind seq?)))
(defn values [m] (when (contains? m \"n\") (vals m)))
(s/fdef total :args (s/cat :m ::counts) :ret int?)
(defn total [m] (if (contains? m \"n\") (reduce-kv (fn [acc _ n] (+ acc n)) 0 m) 0))
(s/fdef edit :args (s/cat :m ::counts :key string?) :ret ::counts)
(defn edit [m key] (if (contains? m \"n\") (assoc m key 1) (dissoc m key)))
(s/fdef upsert :args (s/cat :m ::counts :key string?) :ret ::counts)
(defn upsert [m key]
  (if (contains? m \"n\") (update-in m [key] (fn [n] (if (nil? n) 1 (inc n)))) m))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (empty? issues) (pr-str issues))))

(deftest get-in-uses-defaults-after-unsupported-steps-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn metrics [] {:counts (int-array [1 2]) :text \"abc\" :opaque (Object.)})
(defn choice [flag] (if flag (int-array [1]) {:n 42}))
(s/fdef read-value :args (s/cat :flag boolean?) :ret int?)
(defn read-value [flag] (get-in (choice flag) [:n] 0))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (get-in (a/metrics) [:counts :missing] 7))
(a/accept (get-in (a/metrics) [:opaque 0] 7))
(a/accept (get-in (a/metrics) [:opaque :key] 7))
(a/accept (get-in (a/metrics) [:counts :missing]))
(subs (get-in (a/metrics) [:opaque 0] 42) 0)
(inc (get-in (a/metrics) [:counts 0] :wrong))
(a/accept (a/read-value false))
(a/accept (a/read-value true))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest get-returns-defaults-from-known-nonlookup-values
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/def ::data (s/or :config (s/keys :req-un [::n]) :unset keyword? :disabled boolean?))
(s/fdef read-value :args (s/cat :m ::data) :ret int?)
(defn read-value [m] (get m :n 0))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (get 42 :n 0))
(a/accept (get false 9 0))
(a/accept (get :none :n 0))
(subs (get (Object.) :n \"fallback\") 0)
(inc (get :none :n))
(subs (get false :n 42) 0)
(inc (a/read-value {:n 42}))
(inc (a/read-value false))
(a/read-value \"bad\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2531"] ["client.clj" 7 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest contains-preserves-known-membership-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef map-hit :args (s/cat) :ret true?)
(defn map-hit [] (contains? {:value nil} :value))
(s/fdef set-hit :args (s/cat) :ret true?)
(defn set-hit [] (contains? #{false nil} false))
(s/fdef text-hit :args (s/cat) :ret true?)
(defn text-hit [] (contains? \"x\" 0.9))
(s/fdef vector-miss :args (s/cat) :ret false?)
(defn vector-miss [] (contains? [42] 0.9))
(s/fdef nil-miss :args (s/cat) :ret false?)
(defn nil-miss [] (contains? nil :value))
(s/fdef bad :args (s/cat) :ret false?)
(defn bad [] (contains? (int-array [42]) 4294967296))
(defn values [] {false nil})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef require-present :args (s/cat :hit true?) :ret boolean?)
(defn require-present [hit] hit)
(require-present (contains? (a/values) false))
(require-present (contains? (a/values) true))
(require-present (contains? #{false nil} nil))
(if (contains? [42] 1) (subs 42 0) 0)
(if (contains? [\"wrong\"] 4294967296) (inc \"wrong\") 0)
(require-present (a/map-hit))
(require-present (a/vector-miss))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 13 "TSP2322"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest contains-reports-unsupported-containers-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::some-index (s/or :array #(instance? int/1 %) :text string? :invalid keyword?))
(s/fdef hit? :args (s/cat :target ::some-index) :ret boolean?)
(defn hit? [target] (contains? target 0))
(defn label [] :unknown)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(contains? [42] 0)
(contains? #{42} 42)
(contains? \"text\" 0)
(contains? (int-array [42]) 0)
(contains? (java.util.HashSet.) 0)
(contains? (java.util.HashMap.) :value)
(contains? nil :value)
(contains? 42 0)
(contains? (a/label) 0)
(contains? (list 1 2) 0)
(a/hit? \"abc\")
(a/hit? (int-array [42]))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 4 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest find-reports-unsupported-containers-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn rows [] {:value 42})
(defn index [] [42])
(defn invalid [] \"bad\")
(s/def ::maybe-source (s/or :m (s/map-of keyword? int?) :invalid keyword?))
(s/fdef from-mixed :args (s/cat :source ::maybe-source) :ret (s/nilable int?))
(defn from-mixed [source] (when-let [entry (find source :value)] (val entry)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (val (find (a/rows) :value)))
(inc (val (find (a/index) 0)))
(find nil :value)
(find (a/invalid) 0)
(find #{:value} :value)
(find (list 1 2) 0)
(find (int-array [1 2]) 0)
(find (java.util.HashMap.) :value)
(a/from-mixed {:value 42})
(a/from-mixed false)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 7 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest find-on-vectors-preserves-the-entry-and-guards-its-position
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::row (s/tuple string? int?))
(s/fdef width :args (s/cat :row ::row) :ret int?)
(defn width [row] (val (find row 1)))
(s/fdef absent :args (s/cat :row ::row) :ret nil?)
(defn absent [row] (find row 2))
(s/fdef item :args (s/cat :xs (s/coll-of int? :kind vector?)) :ret int?)
(defn item [xs] (if-some [entry (find xs 1)] (+ (val entry) (get xs 1)) 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/width [\"ok\" 42]))
(inc (val (find [42] 4294967296)))
(let [[i n] (find [42] 4294967296)] (+ i n))
(subs (val (find [42] 0)) 0)
(val (find [42] 0.9))
(val (find [42] 1))
(val (find [42] false))
(a/width [42 \"bad\"])
(a/item [1])
(a/item [\"bad\"])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[5 "TSP2345"] [6 "TSP2531"] [7 "TSP2531"] [8 "TSP2531"]
            [9 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues)))
  (is (= (t/lit 4294967296) (infer-type "(key (find [42] 4294967296))")))
  (is (= clojure.lang.BigInt
         (t/literal-number-class (infer-type "(key (find [42] -4294967296N))")))))

(deftest find-guards-refine-integer-and-boolean-keys-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::flags (s/map-of boolean? int?))
(s/def ::maybe-flags (s/map-of boolean? (s/nilable int?)))
(s/def ::ports (s/map-of int? int?))
(s/fdef accept :args (s/cat :key false? :n int?) :ret int?)
(defn accept [key n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef flag :args (s/cat :m ::a/flags) :ret int?)
(defn flag [m] (if-let [[found n] (find m false)] (a/accept found (+ n (get m false))) 0))
(s/fdef port :args (s/cat :m ::a/ports) :ret int?)
(defn port [m] (if-some [entry (find m 1)] (+ (val entry) (get m 1)) 0))
(s/fdef absent :args (s/cat :m ::a/flags) :ret int?)
(defn absent [m] (if (nil? (find m false)) (inc (get m false 1)) 0))
(s/fdef maybe :args (s/cat :m ::a/maybe-flags) :ret int?)
(defn maybe [m] (if-let [entry (find m false)] (inc (get m false)) 0))
(s/fdef wrong :args (s/cat :m ::a/flags) :ret int?)
(defn wrong [m] (if-let [entry (find m false)] (inc (get m true)) 0))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 9 "TSP2531"] ["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest contains-guards-refine-integer-and-boolean-keys-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::flags (s/map-of boolean? int?))
(s/def ::maybe-flags (s/map-of boolean? (s/nilable int?)))
(s/def ::ports (s/map-of int? int?))
(s/def ::mixed (s/or :map ::ports :vector (s/tuple int?)))
(s/fdef downstream :args (s/cat :value int?) :ret int?)
(defn downstream [value] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef flag :args (s/cat :m ::a/flags) :ret int?)
(defn flag [m] (if (contains? m false) (a/downstream (get m false)) 0))
(s/fdef port :args (s/cat :m ::a/ports) :ret int?)
(defn port [m] (if (contains? m 4294967296) (inc (get m 4294967296)) 0))
(s/fdef wrapped :args (s/cat :m ::a/mixed) :ret int?)
(defn wrapped [m] (if (contains? m 4294967296) (inc (get m 4294967296)) 0))
(s/fdef maybe :args (s/cat :m ::a/maybe-flags) :ret int?)
(defn maybe [m] (if (contains? m false) (inc (get m false)) 0))
(s/fdef wrong-key :args (s/cat :m ::a/flags) :ret int?)
(defn wrong-key [m] (if (contains? m true) (inc (get m false)) 0))
(s/fdef missing :args (s/cat :m ::a/flags) :ret int?)
(defn missing [m] (if (contains? m false) 0 (inc (get m false 1))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2531"] ["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-path-writes-preserve-integer-and-boolean-keys-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::row (s/map-of boolean? int?))
(s/def ::table (s/map-of int? ::row))
(s/def ::path (s/tuple (s/and int? #{1}) false?))
(s/fdef add :args (s/cat :m ::table :path ::path) :ret ::table)
(defn add [m path] (update-in m path (fnil inc 0)))
(s/fdef bad :args (s/cat :m ::table :path ::path) :ret ::table)
(defn bad [m path] (assoc-in m path \"wrong\"))
(s/fdef explode :args (s/cat :m ::table :path ::path) :ret ::table)
(defn explode [m path] (update-in m path subs 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (get-in (assoc-in {} [1 false] 3) [1 false] :missing))
(inc (get-in (update-in {} [1 false] (fnil inc 0)) [1 false] :missing))
(subs (get-in (assoc-in {} [1 false] 3) [1 false] \"missing\") 0)
(a/add {1 {false 3}} [1 false])
(a/add {1 {false \"bad\"}} [1 false])
(assoc-in [1 2] [0] 42)
(inc (get-in (assoc-in {} [4294967296 :field] 42) [4294967296 :field] :missing))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 8 "TSP2322"] ["api.clj" 10 "TSP2322"] ["api.clj" 10 "TSP2345"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest get-in-returns-the-stored-set-member-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn words [] #{:on \"present\"})
(defn numbers [] #{1N})
(defn maybe-words [enabled?] (when enabled? (words)))
(s/fdef enabled :args (s/cat) :ret #{:on})
(defn enabled [] (get-in (words) [:on] :missing))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(name (get-in (a/words) [:on] 42))
(inc (get-in (a/words) [\"absent\"] 42))
(subs (get-in (a/words) [\"present\"] 42) 1)
(subs (get-in (a/numbers) [2] \"none\") 1)
(inc (get-in (a/numbers) [1] \"none\"))
(inc (get-in (a/numbers) [2] \"none\"))
(inc (get-in (a/maybe-words false) [:on] 42))
(inc (get-in #{false nil} [false] 42))
(inc (get-in #{false nil} [nil] 42))
(name (a/enabled))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= 43 (inc (get-in (when false #{:on "present"}) [:on] 42))))
  (is (= clojure.lang.BigInt (t/literal-number-class (infer-type "(get-in #{1N} [1])"))))
  (is (= t/nil-t (infer-type "(let [path [nil]] (get-in #{false nil} path 42))"))))

(deftest get-in-preserves-numeric-map-fields-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn config [] {1 {:port 42 :label nil} 4294967296 {:port 7}})
(defn vector-config [] [{:port 9}])
(s/fdef port :args (s/cat) :ret int?)
(defn port [] (get-in (config) [1 :port] :missing))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (get-in (a/config) [1 :port] :missing))
(inc (get-in (a/config) [4294967296 :port] :missing))
(inc (get-in (a/vector-config) [4294967296 :port] :missing))
(inc (get-in (a/config) [1 :label] 99))
(inc (get-in (a/config) [2 :port] :missing))
(subs (get-in (a/config) [1 :port] :missing) 0)
(inc (a/port))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"42 is not assignable to string" (:message (last issues))))))

(deftest dictionary-value-guards-narrow-spec-contracts-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? (s/nilable int?)))
(s/def ::words (s/map-of string? string?))
(s/def ::nested (s/map-of string? (s/map-of symbol? int?)))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef count-at :args (s/cat :m ::api/counts) :ret int?)
(defn count-at [m] (if (some? (get m \"n\")) (inc (get m \"n\")) 0))
(s/fdef by-alias :args (s/cat :m ::api/counts) :ret int?)
(defn by-alias [{:strs [n] :as all}] (if (some? n) (inc (get all \"n\")) 0))
(s/fdef nested :args (s/cat :m ::api/nested) :ret int?)
(defn nested [m]
  (if (some? (get-in m [\"outer\" 'fixture/n]))
    (api/accept (get-in m [\"outer\" 'fixture/n]))
    0))
(s/fdef absent :args (s/cat :m ::api/words) :ret int?)
(defn absent [m] (if (nil? (get m \"n\")) (inc (get m \"n\" 0)) 0))
(s/fdef stored-nil :args (s/cat :m ::api/counts) :ret int?)
(defn stored-nil [m] (if (nil? (get m \"n\")) (inc (get m \"n\" 0)) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 14 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest dictionary-some-guard-keeps-false-as-a-present-value
  (let [bindings {'m {:t :map-of :k (t/prim :string) :v (t/lit false)}}]
    (is (= #{(t/lit false) (t/lit :absent)}
           (alternatives
            (infer-type "(if (some? (get m \"flag\")) (get m \"flag\" :missing) :absent)" bindings))))))

(deftest stable-local-lookup-keys-refine-map-reads-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::key #{\"n\"})
(s/def ::maybe-key #{\"n\" :missing})
(s/def ::bucket #{\"outer\"})
(s/def ::field #{:n})
(s/def ::counts (s/map-of string? (s/nilable int?)))
(s/def ::rows (s/map-of string? (s/map-of keyword? int?)))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef simple :args (s/cat :m ::api/counts :k ::api/key) :ret int?)
(defn simple [m k] (if (some? (get m k)) (api/accept (get m \"n\")) 0))
(s/fdef guarded :args (s/cat :m ::api/counts :k ::api/maybe-key) :ret int?)
(defn guarded [m k]
  (if (and (contains? m k) (some? (get m k))) (inc (get m \"n\")) 0))
(s/fdef nested :args (s/cat :m ::api/rows :outer ::api/bucket :inner ::api/field) :ret int?)
(defn nested [m outer inner]
  (if (some? (get-in m [outer inner])) (api/accept (get-in m [\"outer\" :n])) 0))
(s/fdef shadow :args (s/cat :m ::api/counts :k ::api/key) :ret int?)
(defn shadow [m k]
  (if (some? (get m k)) (let [k \"other\"] (inc (get m k))) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 12 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest a-lookup-with-multiple-key-choices-does-not-prove-an-exact-field
  (let [file (parse/parse-string "counts.clj" "(ns counts (:require [clojure.spec.alpha :as s]))
(s/fdef read-n :args (s/cat :m (s/map-of string? int?) :key #{\"n\" \"other\"}) :ret int?)
(defn read-n [m key] (if (some? (get m key)) (inc (get m \"n\")) 0))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[3 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest find-guards-refine-key-presence-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/def ::words (s/map-of string? string?))
(s/def ::nullable (s/map-of string? (s/nilable int?)))
(s/def ::key #{\"n\" :missing})
(s/fdef accept :args (s/cat :key #{\"n\"} :value int?) :ret int?)
(defn accept [key value] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef count-at :args (s/cat :m ::api/counts) :ret int?)
(defn count-at [m] (if-some [entry (find m \"n\")] (+ (val entry) (get m \"n\")) 0))
(s/fdef computed :args (s/cat :m ::api/counts :key ::api/key) :ret int?)
(defn computed [m key]
  (if-let [[found value] (find m key)] (api/accept key (+ value (get m key))) 0))
(s/fdef absent :args (s/cat :m ::api/words) :ret int?)
(defn absent [m] (if (nil? (find m \"n\")) (inc (get m \"n\" 0)) 0))
(s/fdef stored-nil :args (s/cat :m ::api/nullable) :ret int?)
(defn stored-nil [m] (if-some [entry (find m \"n\")] (inc (get m \"n\")) 0))
(s/fdef truthy :args (s/cat :m ::api/counts) :ret (s/nilable int?))
(defn truthy [m] (when (find m \"n\") (inc (get m \"n\"))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 10 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest a-shadowed-find-function-does-not-prove-map-key-presence
  (let [file (parse/parse-string "counts.clj" "(ns counts (:require [clojure.spec.alpha :as s]))
(s/fdef read-n :args (s/cat :m (s/map-of string? int?)) :ret int?)
(defn read-n [m]
  (let [find (fn [_m _key] true)]
    (if-some [entry (find m \"n\")] (inc (get m \"n\")) 0)))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[5 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest saved-find-results-refine-keys-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/def ::words (s/map-of string? string?))
(s/def ::key #{\"n\" :missing})
(s/fdef accept :args (s/cat :key #{\"n\"} :n int?) :ret int?)
(defn accept [key n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef direct :args (s/cat :m ::api/counts) :ret int?)
(defn direct [m]
  (let [entry (find m \"n\")]
    (if entry (+ (val entry) (get m \"n\")) 0)))
(s/fdef computed :args (s/cat :m ::api/counts :key ::api/key) :ret int?)
(defn computed [m key]
  (let [entry (find m key)]
    (if (some? entry) (api/accept key (+ (val entry) (get m key))) 0)))
(s/fdef absent :args (s/cat :m ::api/words) :ret int?)
(defn absent [m]
  (let [entry (find m \"n\")]
    (if (nil? entry) (inc (get m \"n\" 0)) 0)))
(s/fdef rebind :args (s/cat :m ::api/counts) :ret int?)
(defn rebind [m]
  (let [entry (find m \"n\") m {}]
    (if entry (inc (get m \"n\")) 0)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 17 "TSP2531"]] (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest saved-find-results-respect-key-rebinding
  (let [file (parse/parse-string "counts.clj" "(ns counts (:require [clojure.spec.alpha :as s]))
(s/fdef read-n :args (s/cat :m (s/map-of string? int?) :key #{\"n\"}) :ret int?)
(defn read-n [m key]
  (let [entry (find m key) key \"other\"]
    (if (some? entry) (+ (val entry) (get m key)) 0)))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[5 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest find-value-guards-refine-the-source-field-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? (s/nilable int?)))
(s/def ::mixed (s/map-of string? (s/or :word string? :count int?)))
(s/fdef accept :args (s/cat :n int?) :ret int?)
(defn accept [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(s/fdef by-entry :args (s/cat :m ::api/counts) :ret int?)
(defn by-entry [m]
  (if-some [entry (find m \"n\")]
    (if (some? (val entry)) (api/accept (get m \"n\")) 0) 0))
(s/fdef saved :args (s/cat :m ::api/counts) :ret int?)
(defn saved [m]
  (let [entry (find m \"n\")]
    (if (and entry (some? (val entry))) (+ (val entry) (get m \"n\")) 0)))
(s/fdef by-predicate :args (s/cat :m ::api/mixed :key #{\"n\"}) :ret int?)
(defn by-predicate [m key]
  (if-let [entry (find m key)]
    (if (string? (val entry)) (count (get m key)) (api/accept (get m key))) 0))
(s/fdef nil-field :args (s/cat :m ::api/counts) :ret int?)
(defn nil-field [m]
  (if-some [entry (find m \"n\")]
    (if (nil? (val entry)) (inc (get m \"n\" 0)) 0) 0))
(s/fdef shadow :args (s/cat :m ::api/counts) :ret int?)
(defn shadow [m]
  (let [entry (find m \"n\") m {}]
    (if (and entry (some? (val entry))) (inc (get m \"n\")) 0)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 17 "TSP2531"] ["client.clj" 21 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest string-map-operations-preserve-contract-checks-across-namespaces
  (let [api (parse/parse-string "api.clj"
                               "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::headers (s/map-of string? string?))
(s/def ::response (s/keys :req-un [::headers]))
(s/fdef send-response :args (s/cat :response ::response) :ret any?)
(defn send-response [response] response)
(s/fdef store-index :args (s/cat :row (s/map-of string? string?)) :ret any?)
(defn store-index [row] row)")
        client (parse/parse-string "client.clj"
                                  "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))
(api/send-response (assoc-in {:headers {}} [:headers \"content-type\"] \"json\"))
(api/send-response (assoc-in {:headers {}} [:headers \"content-type\"] 42))
(api/store-index (select-keys {\"url\" \"urn:test\" \"ignored\" 42} [\"url\"]))
(api/store-index (select-keys {\"url\" 42 \"ignored\" \"anything\"} [\"url\"]))
(s/fdef good :args (s/cat :headers ::api/headers) :ret ::api/headers)
(defn good [headers] (update-in headers [\"content-type\"] (fn [old] (or old \"json\"))))
(s/fdef bad :args (s/cat :headers ::api/headers) :ret ::api/headers)
(defn bad [headers] (assoc-in headers [\"content-type\"] 42))
(s/fdef count-entry :args (s/cat :counts (s/map-of string? int?)) :ret any?)
(defn count-entry [counts] (update-in counts [\"count\"] inc))
(s/fdef modes :args (s/cat :m (s/map-of string? #{:enabled :disabled})) :ret (s/map-of string? #{:enabled :disabled}))
(defn modes [m] (assoc-in m [\"mode\"] :enabled))
(s/fdef literal-mode :args (s/cat) :ret (s/map-of string? #{\"json\" \"xml\"}))
(defn literal-mode [] (assoc-in {} [\"mode\"] \"json\"))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"]
            ["client.clj" 5 "TSP2345"]
            ["client.clj" 9 "TSP2322"]
            ["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest updating-a-map-of-keeps-the-written-key-and-other-entries
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of keyword? int?))
(s/fdef label :args (s/cat :m ::counts) :ret string?)
(defn label [m] (get (update m :status (fn [_] \"done\")) :status))
(s/fdef wrong :args (s/cat :m ::counts) :ret int?)
(defn wrong [m] (get (update m :status (fn [_] \"done\")) :status))
(s/fdef preserved :args (s/cat :m ::counts) :ret int?)
(defn preserved [m] (get (update m :status (fn [_] \"done\")) :n 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (a/label {:n 1}))
(a/label {:n \"wrong\"})
(inc (a/preserved {:n 1}))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 6 "TSP2322"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "returns string?, but the signature says int?" (:message (first issues))))))

(deftest assoc-keeps-known-writes-distinct-from-the-map-of-index
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/fdef install :args (s/cat :m ::counts) :ret string?)
(defn install [m] (get (assoc m \"status\" \"ready\") \"status\"))
(s/fdef preserve :args (s/cat :m ::counts) :ret int?)
(defn preserve [m] (get (assoc m \"status\" \"ready\") \"other\" 0))
(s/fdef from-key :args (s/cat :m ::counts :key #{\"status\"}) :ret string?)
(defn from-key [m key] (get (assoc m key \"ready\") \"status\"))
(s/fdef from-choice :args (s/cat :m ::counts :key #{\"status\" \"other\"}) :ret string?)
(defn from-choice [m key] (get (assoc m key \"ready\") \"status\" \"fallback\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (a/install {\"other\" 10}))
(inc (a/preserve {\"other\" 10}))
(str/upper-case (a/from-key {} \"status\"))
(a/from-key {} \"other\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 10 "TSP2322"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest dissoc-proves-finite-removals-in-a-map-of
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/fdef fallback :args (s/cat :m ::counts) :ret string?)
(defn fallback [m] (get (dissoc m \"a\") \"a\" \"none\"))
(s/fdef neighbour :args (s/cat :m ::counts) :ret int?)
(defn neighbour [m] (get (dissoc m \"a\") \"b\" 0))
(s/fdef removed :args (s/cat :m ::counts :key #{\"a\"}) :ret nil?)
(defn removed [m key] (get (dissoc m key) \"a\"))
(s/fdef uncertain :args (s/cat :m ::counts :key #{\"a\" \"b\"}) :ret nil?)
(defn uncertain [m key] (get (dissoc m key) \"a\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (a/fallback {\"a\" 1}))
(inc (a/neighbour {\"a\" 1 \"b\" 2}))
(a/removed {\"a\" 1} \"a\")
(a/removed {\"a\" 1} \"b\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 10 "TSP2322"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest merge-keeps-the-map-of-index-beneath-closed-overlays
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/fdef status :args (s/cat :m ::counts) :ret string?)
(defn status [m] (get (merge m {\"status\" 42} {\"status\" \"ok\"}) \"status\"))
(s/fdef neighbour :args (s/cat :m ::counts) :ret int?)
(defn neighbour [m] (get (merge m {\"status\" \"ok\"}) \"n\" 0))
(s/fdef wrong :args (s/cat :m ::counts) :ret int?)
(defn wrong [m] (get (merge m {\"status\" \"ok\"}) \"status\"))
(s/fdef identity-merge :args (s/cat :m ::counts) :ret ::counts)
(defn identity-merge [m] (merge m))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (a/status {\"n\" 1}))
(inc (a/neighbour {\"n\" 1}))
(a/status {\"n\" \"wrong\"})
(a/status (a/identity-merge {\"n\" 1}))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2322"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-conj-checks-entries-and-preserves-written-fields
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::name string?)
(s/def ::count int?)
(s/def ::entry (s/tuple #{::name} string?))
(s/def ::row (s/keys :req [::name ::count]))
(s/fdef render :args (s/cat :row ::row) :ret string?)
(defn render [{::keys [name count]}] (str name count))
(s/fdef from-entry :args (s/cat :entry ::entry) :ret ::row)
(defn from-entry [entry] (conj {::count 1} entry))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render (conj {::a/count 1} [::a/name \"Ada\"]))
(a/render (conj {} {::a/name \"Ada\"} [::a/count 1]))
(a/render (conj {::a/count 1 ::a/name \"Ada\"} nil))
(a/render (conj {::a/count 1 ::a/name \"Ada\"} [::a/name 4]))
(conj {} [:a 1 2])
(conj {} 42)
(a/render (a/from-entry [::a/name \"Ada\"]))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= {:name "Ada" :count 1} (conj {} {:name "Ada"} [:count 1] nil)))
  (is (= {:name 4} (conj {:name "Ada"} [:name 4])))
  (is (thrown? IllegalArgumentException (conj {} [:a 1 2])))
  (is (thrown? IllegalArgumentException (conj {} 42))))

(deftest map-into-checks-ordered-entries-and-preserves-written-fields
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::name string?)
(s/def ::count int?)
(s/def ::row (s/keys :req [::name ::count]))
(s/fdef render :args (s/cat :row ::row) :ret string?)
(defn render [{::keys [name count]}] (str name count))
(s/def ::tallies (s/map-of keyword? int?))
(s/fdef tally :args (s/cat :entries (s/coll-of (s/tuple keyword? int?) :kind vector?)) :ret ::tallies)
(defn tally [entries] (into {} entries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render (into {::a/count 1} [[::a/name \"Ada\"]]))
(a/render (into {::a/count 1} {::a/name \"Ada\"}))
(a/render (into {::a/count 1 ::a/name \"Ada\"} nil))
(a/render (into {::a/count 1 ::a/name \"Ada\"} [[::a/name 4]]))
(a/render (into {} [[::a/name 4] [::a/name \"Ada\"] [::a/count 1]]))
(into {} [[:a 1 2]])
(into {} 42)
(inc (get (a/tally [[:a 1]]) :a 0))
(a/tally [[:a \"wrong\"]])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= {:name "Ada" :count 1} (into {} [[:name 4] [:name "Ada"] [:count 1]])))
  (is (thrown? IllegalArgumentException (into {} [[:a 1 2]])))
  (is (thrown? IllegalArgumentException (into {} 42))))

(deftest merge-required-left-optional-right
  (let [a (map-type {:x (t/prim :string)} {:z (t/prim :string)})
        b (map-type {} {:x (t/prim :int) :z t/nil-t})
        merged (infer-type "(merge a b)" {'a a 'b b})]
    (is (= #{(t/prim :string) (t/prim :int)} (alternatives (get-in merged [:req :x]))))
    (is (not (contains? (:opt merged) :x)))
    (is (= #{(t/prim :string) t/nil-t} (alternatives (get-in merged [:opt :z]))))
    (is (= (t/prim :string) (get-in (infer-type "(merge b a)" {'a a 'b b}) [:req :x])))
    (is (= t/nil-t (get-in (infer-type "(merge a b c)" {'a a 'b b 'c (map-type {:x t/nil-t} {})}) [:req :x])))))

(deftest clojure-truthiness
  (doseq [[source expected]
          [["(if false :yes :no)" :no]
           ["(if nil :yes :no)" :no]
           ["(if 0 :yes :no)" :yes]
           ["(if \"\" :yes :no)" :yes]
           ["(if (some? false) :yes :no)" :yes]
           ["(if-not false :yes :no)" :yes]
           ["(if-let [x false] :yes :no)" :no]
           ["(if-some [x false] :yes :no)" :yes]]]
    (is (= (t/lit expected) (infer-type source)) source))
  (is (= (t/lit true) (infer-type "(some? false)")))
  (is (= (t/lit false) (infer-type "(nil? false)")))
  (is (= (t/prim :boolean) (infer-type "(some? x)" {'x t/unknown})))
  (is (= #{(t/lit :yes) (t/lit :no)}
         (alternatives (infer-type "(if (some? x) :yes :no)" {'x t/unknown}))))
  (is (= t/nil-t (infer-type "(when false 1)")))
  (is (= (t/lit 1) (infer-type "(when-not false 1)")))
  (is (= (t/lit false) (infer-type "(and false 1)")))
  (is (= (t/lit 1) (infer-type "(or false 1)")))
  (is (= t/nil-t (infer-type "(when-let [x false] x)")))
  (is (= (t/lit false) (infer-type "(when-some [x false] x)"))))

(deftest branches-narrow-false-and-nil-separately
  (let [locals {'x (t/union t/nil-t (t/prim :boolean) (t/prim :string))}]
    (is (= #{(t/lit true) (t/prim :string) (t/lit :no)}
           (alternatives (infer-type "(if x x :no)" locals))))
    (is (= #{t/nil-t (t/lit false) (t/lit :yes)}
           (alternatives (infer-type "(if x :yes x)" locals))))
    (is (= #{(t/prim :boolean) (t/prim :string) (t/lit :no)}
           (alternatives (infer-type "(if (some? x) x :no)" locals))))
    (is (= #{t/nil-t (t/lit :yes)}
           (alternatives (infer-type "(if (some? x) :yes x)" locals))))
    (is (= #{t/nil-t (t/lit :no)}
           (alternatives (infer-type "(if (nil? x) x :no)" locals))))))

(deftest maps-with-unknown-entries-have-incomplete-row-evidence
  (let [source (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::value string?)
(defn read-value [{:keys [value]}] value)
(s/fdef read-value :args (s/cat :input (s/keys :req-un [::value])) :ret string?)
(defn plain-map [] {})
(s/fdef plain-map :args (s/cat) :ret map?)
(read-value (plain-map))
(read-value {:value 3})
(read-value {})
(read-value 7)")
        issues (:diagnostics (check/check-files [source] {}))]
    (is (= [[7 "TSP210-01"] [8 "TSP2322"] [9 "TSP2741"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:map-entries} (:reasons (first issues))))
    (let [row (map-type {:value (t/prim :string)} {})
          optional-root (t/union (t/prim :map) t/nil-t)]
      (is (= :mismatch (:status (t/contract-sub-result (t/prim :map) row))))
      (is (= :mismatch (:status (t/sub-result {:strict-nil true} optional-root row)))))))

(deftest dictionaries-check-optional-row-fields-when-their-keys-overlap
  (let [source (parse/parse-string "retries.clj" "(ns retries (:require [clojure.spec.alpha :as s]))
(s/def ::retries nat-int?)
(s/fdef call :args (s/cat :options (s/keys :opt-un [::retries])) :ret nat-int?)
(defn call [options] (get options :retries 0))
(s/fdef wrong :args (s/cat :options (s/map-of keyword? string?)) :ret nat-int?)
(defn wrong [options] (call options))
(s/fdef unrelated :args (s/cat :options (s/map-of string? string?)) :ret nat-int?)
(defn unrelated [options] (call options))
(s/fdef valid :args (s/cat :options (s/map-of keyword? nat-int?)) :ret nat-int?)
(defn valid [options] (call options))")
        errors (filter #(= :error (:severity %)) (:diagnostics (check/check-files [source] {})))]
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) errors)) (pr-str errors))))

(deftest unclassified-dictionary-entries-do-not-prove-closed-row-mismatches
  (let [row (assoc (map-type {} {:enabled (t/prim :boolean)})
                   :complete-keys? true :exact-keys? true)
        opaque {:t :map-of :k t/unknown :v t/unknown :min-count 1}]
    (is (= {:status :inconclusive :reasons #{:map-entries}} (t/sub-result {} opaque row)))
    (is (= :mismatch (:status (t/contract-sub-result opaque row))))
    (is (= :mismatch (:status (t/sub-result {} (assoc opaque :min-count 2) row))))
    (is (= :mismatch (:status (t/sub-result {} (assoc opaque :k (t/lit :other)) row))))
    (is (= :mismatch (:status (t/sub-result {} (t/union opaque t/nil-t) row))))
    (is (= :mismatch (:status (t/sub-result {} (t/union (assoc opaque :max-count 1) t/nil-t)
                                           (assoc row :checked-map-count? true)))))))

(deftest literal-map-guards-narrow-the-lookup-key
  (let [file (parse/parse-string "flags.clj" "(ns flags (:require [clojure.spec.alpha :as s]))
(def flags {:a :a-active :b false :c nil})
(def ^:dynamic dynamic-flags {:a :a-active})
(def rebound-flags {:a :a-active})
(s/def ::value #{:a :b :c})
(defn need-a [x] x)
(s/fdef need-a :args (s/cat :x #{:a}) :ret #{:a})
(defn need-active [x] x)
(s/fdef need-active :args (s/cat :x #{:a-active}) :ret #{:a-active})
(defn use-flags [k]
  (when (flags k) (need-a k) (need-active (flags k)))
  (when ({:a true :b false} k) (need-a k))
  (when-not (flags k) (need-a k))
  (when (dynamic-flags k) (need-a k))
  (with-redefs [rebound-flags {:b true}] (when (rebound-flags k) (need-a k))))
(s/fdef use-flags :args (s/cat :k ::value) :ret any?)")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[13 "TSP2345"] [14 "TSP2345"] [15 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest into-from-a-transducer-retains-value-types-for-each-key
  (let [source (parse/parse-string "options.clj" "(ns options (:require [malli.experimental :as m]))
(def flags {:a :a-active :b :b-active})
(m/defn changed :- [:map {:closed true}
                    [:a {:optional true} :nil] [:b {:optional true} :nil] [:c {:optional true} :nil]
                    [:a-active {:optional true} :boolean] [:b-active {:optional true} :boolean]]
  [keys :- [:sequential [:enum :a :b :c]]]
  (into {} (mapcat (fn [k] (cond-> [[k nil]] (flags k) (conj [(flags k) false])))) keys))
(m/defn wrong :- [:map {:closed true} [:a-active {:optional true} :boolean]]
  [xs :- [:sequential :int]]
  (into {} (map (fn [x] [:a-active (str x)])) xs))")
        options {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        diagnostics (:diagnostics (check/check-files [source] options))
        errors (filter #(= :error (:severity %)) diagnostics)]
    (is (= [[10 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str diagnostics))))

(deftest a-map-or-keyword-result-keeps-its-sentinel-at-call-sites
  (let [source (parse/parse-string "types.clj" "(ns probe (:require [clojure.spec.alpha :as s]))
(s/def ::size int?)
(defn result [failed?]
  (if failed? ::failed {:size 3}))
(defn consume [m] (:size m))
(s/fdef consume :args (s/cat :m (s/keys :req-un [::size])) :ret int?)
(defn checked [failed?]
  (let [r (result failed?)] (if (= ::failed r) 0 (consume r))))
(defn unchecked [failed?] (consume (result failed?)))
(defn across-vector [flags]
  (let [results (mapv result flags)]
    (mapv (fn [r] (if (= ::failed r) 0 (consume r))) results)))")
        diagnostics (:diagnostics (check/check-files [source] {}))]
    (is (= [[9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))))

(deftest transducing-a-fixed-sequence-with-map-retains-required-fields
  (let [source (parse/parse-string "histogram.clj" "(ns histogram)
(def ^:private fixed-percentiles [[:q1 25] [:q3 75]])
(defn estimates []
  (into {} (map (fn [[key value]] [key (inc value)])) fixed-percentiles))
(defn difference [] (let [values (estimates)] (- (:q3 values) (:q1 values))))")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))]
    (is (empty? (filter #(= :error (:severity %)) diagnostics)) (pr-str diagnostics))))

(deftest a-keyword-dictionary-can-also-validate-known-optional-entries
  (let [api (parse/parse-string "options.clj" "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::order-by (s/coll-of keyword? :kind vector? :min-count 1))
(s/def ::options (s/and (s/map-of keyword? any?)
                         (s/keys :opt-un [::order-by])))
(s/fdef configure :args (s/cat :options ::options))
(defn configure [options] options)
(configure {:order-by [:id] :vendor-extension :valid})
(configure {:vendor-extension true})
(configure {:order-by \"id\"})
(configure {\"unexpected-key-type\" true})")
        issues (:diagnostics (check/check-files [api] {}))]
    (is (= [[9 "TSP2322"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest transient-assoc-infers-the-destructured-alias-input
  (let [source (parse/parse-string "transient.clj" "(ns scratch-transient (:require [clojure.core :as core]))
(defn replace-entry! [{:keys [data] :as tx} value]
  (let [value (or value data)] (core/assoc! tx :data value)))
(replace-entry! (transient {:data 1}) 2)
(replace-entry! {:data 1} 2)
(defn wrong-vector [^clojure.lang.ITransientVector tx] (replace-entry! tx 2))
(defn untouched [{:keys [data] :as tx}]
  (let [tx (transient {})] (core/assoc! tx :data data)))
(untouched {:data 1})
(defn read-entry [{:keys [data]}] data)
(read-entry (replace-entry! (transient {:data 1}) 3))
(defn alias-needs-map [{:keys [data] :as tx}] (dissoc tx :data))
(alias-needs-map (transient {:data 1}))")
        issues (:diagnostics (check/check-files [source] {}))]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest filter-retains-truthy-keyword-fields
  (let [file (parse/parse-string "rows.clj" "(ns rows (:require [clojure.spec.alpha :as s])) (s/def ::hidden boolean?)
(s/def ::id (s/nilable int?))
(s/def ::rows (s/coll-of (s/keys :opt-un [::id ::hidden])))
(defn selected {:t/sig '[::rows :-> any?]} [rows]
  (mapv #(inc (:id %)) (filter (fn [r] (and (:id r) (not (:hidden r)))) rows)))
(defn inverted {:t/sig '[::rows :-> any?]} [rows]
  (mapv #(inc (:id %)) (remove #(not (:id %)) rows)))
(defn fallback {:t/sig '[::rows :-> any?]} [rows]
  (mapv #(inc (:id %)) (filter #(:id % 1) rows)))
(defn disjunction {:t/sig '[::rows :-> any?]} [rows]
  (mapv #(inc (:id %)) (filter #(or (:id %) (:hidden %)) rows)))
(defn rejected {:t/sig '[::rows :-> any?]} [rows]
  (mapv #(inc (:id %)) (remove #(:id %) rows)))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [9 11 13] (mapv (comp :row :pos) (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest truthy-dictionary-reads-require-the-same-bindings
  (let [file (parse/parse-string "lookup.clj" "(ns lookup (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of keyword? (s/nilable int?)))
(defn guarded {:t/sig '[::counts keyword? :-> int?]} [m k]
  (cond (not (m k)) 0 :else (let [v (m k)] (inc v))))
(defn via-get {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (get m k) (inc (m k)) 0))
(defn via-call {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (m k) (inc (get m k)) 0))
(defn rebound {:t/sig '[::counts keyword? keyword? :-> int?]} [m k other]
  (if (m k) (let [k other] (inc (m k))) 0))
(defn fallback {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (m k 1) (inc (m k)) 0))
(defn alternate {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (m k) 0 (inc (m k))))
(defn changed {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (m k) (let [m (dissoc m k)] (inc (m k))) 0))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[10 "TSP2531"] [12 "TSP2531"] [14 "TSP2531"] [16 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest computed-contains-tracks-an-immutable-dictionary-key
  (let [file (parse/parse-string "membership.clj" "(ns membership (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of keyword? int?))
(s/def ::nullable-counts (s/map-of keyword? (s/nilable int?)))
(defn guarded {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (contains? m k) (inc (get m k)) 0))
(defn missing {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (contains? m k) 0 (get m k 1)))
(defn fixed-default {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (contains? m k) (inc (get m k :impossible)) 0))
(defn stored-nil {:t/sig '[::nullable-counts keyword? :-> int?]} [m k]
  (if (contains? m k) (inc (get m k 0)) 0))
(defn unguarded {:t/sig '[::counts keyword? :-> int?]} [m k]
  (inc (get m k)))
(defn rebound {:t/sig '[::counts keyword? keyword? :-> int?]} [m k other]
  (if (contains? m k) (let [k other] (inc (get m k))) 0))
(defn other-map {:t/sig '[::counts ::counts keyword? :-> int?]} [m other k]
  (if (contains? m k) (inc (get other k)) 0))
(defn empty-branch {:t/sig '[::counts keyword? :-> #{:missing}]} [m k]
  (if (contains? m k) :missing (get m k :missing)))
(defn unrelated-test {:t/sig '[::counts keyword? boolean? :-> int?]} [m k flag]
  (if (or flag (contains? m k)) (inc (get m k)) 0))
(defn saved {:t/sig '[::counts keyword? :-> int?]} [m k]
  (let [present? (contains? m k)]
    (if present? (inc (get m k)) (get m k 0))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[11 "TSP2531"] [13 "TSP2531"] [15 "TSP2531"] [17 "TSP2531"] [21 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest dictionary-key-guards-narrow-the-first-step-of-get-in
  (let [file (parse/parse-string "paths.clj" "(ns paths (:require [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/def ::row (s/keys :req-un [::n]))
(s/def ::rows (s/map-of keyword? ::row))
(s/def ::nullable-row (s/keys :req-un [::nullable-n]))
(s/def ::nullable-n (s/nilable int?))
(s/def ::nullable-rows (s/map-of keyword? ::nullable-row))

(defn guarded {:t/sig '[::rows keyword? :-> int?]} [m k]
  (if (contains? m k) (inc (get-in m [k :n])) 0))
(defn absent {:t/sig '[::rows keyword? :-> #{:absent}]} [m k]
  (if (contains? m k) :absent (get-in m [k :n] :absent)))
(defn find-guard {:t/sig '[::rows keyword? :-> int?]} [m k]
  (if (find m k) (inc (get-in m [k :n])) 0))
(defn stored-nil {:t/sig '[::nullable-rows keyword? :-> int?]} [m k]
  (if (contains? m k) (inc (get-in m [k :nullable-n] 0)) 0))
(defn rebound {:t/sig '[::rows keyword? keyword? :-> int?]} [m k other]
  (if (contains? m k) (let [k other] (inc (get-in m [k :n]))) 0))
(defn wrong-level {:t/sig '[(s/map-of keyword? ::rows) keyword? keyword? :-> int?]} [m k other]
  (if (contains? m k) (inc (get-in m [k other :n])) 0))
(defn shadowed-find {:t/sig '[::rows keyword? :-> int?]} [m k]
  (let [find (fn [_ _] true)]
    (if (find m k) (inc (get-in m [k :n])) 0)))
(defn saved-find {:t/sig '[::rows keyword? :-> int?]} [m k]
  (if-let [entry (find m k)]
    (inc (get-in m [k :n]))
    (get-in m [k :n] 0)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[16 "TSP2531"] [18 "TSP2531"] [20 "TSP2531"] [23 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest membership-guards-read-closed-map-alternatives
  (let [file (parse/parse-string "closed_membership.clj" "(ns closed-membership)
(defn present {:t/sig '[boolean? keyword? :-> int?]} [flag k]
  (let [m (if flag {:a 1} {:b 2})]
    (if (contains? m k) (inc (get m k)) 0)))
(defn absent {:t/sig '[boolean? keyword? :-> #{:missing}]} [flag k]
  (let [m (if flag {:a 1} {:b 2})]
    (if (contains? m k) :missing (get m k :missing))))
(defn deep {:t/sig '[boolean? keyword? :-> int?]} [flag k]
  (let [m (if flag {:a {:n 1}} {:b {:n 2}})]
    (if (find m k) (inc (get-in m [k :n])) 0)))
(defn preserved-nil {:t/sig '[boolean? keyword? :-> int?]} [flag k]
  (let [m (if flag {:a nil} {:b 2})]
    (if (contains? m k) (inc (get m k 0)) 0)))
(defn changed-map {:t/sig '[boolean? keyword? :-> int?]} [flag k]
  (let [m (if flag {:a 1} {:b 2})]
    (if (contains? m k) (inc (get (dissoc m k) k)) 0)))
(defn wrong-key {:t/sig '[boolean? keyword? keyword? :-> int?]} [flag k other]
  (let [m (if flag {:a 1} {:b 2})]
    (if (contains? m k) (inc (get m other)) 0)))
(defn filter-present {:t/sig '[boolean? :-> sequential?]} [flag]
  (let [m (if flag {:a 1} {:b 2})]
    (filter (fn [k] (pos? (get m k))) (keys m))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[13 "TSP2531"] [15 "TSP210-01"] [16 "TSP210-01"] [19 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest union-lookup-preserves-known-absence-and-present-nil
  (let [a (map-type {:value (t/lit 1) :a t/nil-t} {})
        b (map-type {:value t/nil-t :b t/nil-t} {})
        c (assoc (map-type {:c t/nil-t} {}) :complete-keys? true)
        read-value #(alternatives (infer-type "(get row :value 9)" {'row %}))
        file (parse/parse-string "choice.clj" "(ns choice)
(defn amount [b] (inc (get (if b {:value 1} {:other true}) :value 9)))
(defn wrong [b] (inc (get (if b {:value \"s\"} {:other true}) :value 9)))")]
    (is (= #{(t/lit 1) t/nil-t} (read-value (t/union a b))))
    (is (= #{(t/lit 1) (t/lit 9)} (read-value (t/union a c))))
    (is (= #{(t/lit 1) t/nil-t (t/lit 9)} (read-value (t/union a b c))))
    (doseq [strict? [false true]]
      (is (= [[3 "TSP2345"]]
             (mapv (juxt (comp :row :pos) :code)
                   (:diagnostics (check/check-files [file] {:strict-nil strict?}))))))))

(deftest dynamic-contains-proves-only-the-receiver-is-present
  (let [file (parse/parse-string "dynamic.clj" "(ns dynamic (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/nilable (s/map-of string? (s/nilable string?))))
(s/fdef lookup :args (s/cat :rows ::rows :k string?))
(defn lookup [rows k] (cond-> {} (contains? rows k) (assoc :v (rows k))))
(s/fdef value :args (s/cat :rows ::rows :k string?))
(defn value [rows k] (when (contains? rows k) (subs (rows k) 0)))
(s/fdef absent :args (s/cat :rows ::rows :k string?))
(defn absent [rows k] (when-not (contains? rows k) (rows k)))
(s/fdef shadow :args (s/cat :rows ::rows :k string?))
(defn shadow [rows k] (let [contains? (constantly true)] (when (contains? rows k) (rows k))))")
        ds (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [6 8 10] (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds))) (pr-str ds))))

(deftest non-nil-dictionary-reads-preserve-false
  (let [file (parse/parse-string "lookup.clj" "(ns lookup (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of keyword? (s/nilable int?)))
(defn guarded {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (some? (get m k)) (inc (m k)) 0))
(defn via-call {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (nil? (m k)) 0 (inc (get m k :fallback))))
(defn via-path {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if-some [v (get m k)] (+ v (get-in m [k])) 0))
(defn nullable {:t/sig '[(s/nilable ::counts) keyword? :-> int?]} [m k]
  (if (some? (get m k)) (inc (m k)) 0))
(defn other {:t/sig '[::counts keyword? keyword? :-> int?]} [m k j]
  (if (some? (get m k)) (inc (get m j)) 0))
(defn fallback {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (some? (get m k 1)) (inc (get m k)) 0))
(defn rebound {:t/sig '[::counts keyword? keyword? :-> int?]} [m k j]
  (if (some? (m k)) (let [k j] (inc (m k))) 0))
(defn flags {:t/sig '[(s/map-of keyword? (s/nilable boolean?)) keyword? :-> any?]} [m k]
  (if (some? (get m k)) (if (m k) 1 (inc \"reachable\")) 0))")]
    (doseq [strict? [false true]]
      (let [ds (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [[12 "TSP2531"] [14 "TSP2531"] [16 "TSP2531"] [18 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) ds)))
            (pr-str ds))))))

(deftest stable-map-fields-as-dictionary-keys
  (let [file (parse/parse-string "fields.clj" "(ns fields (:require [clojure.spec.alpha :as s]))
(s/def ::id keyword?)
(s/def ::other keyword?)
(s/def ::row (s/keys :req-un [::id ::other]))
(s/def ::counts (s/map-of keyword? int?))
(s/def ::maybe (s/map-of keyword? (s/nilable int?)))
(defn hit {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (contains? m (:id row)) (inc (get m (get row :id))) 0))
(defn path {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (contains? m (get row :id)) (inc (get-in m [(:id row)])) 0))
(defn present {:t/sig '[::maybe ::row :-> int?]} [m row]
  (if (some? (get m (:id row))) (inc (m (:id row))) 0))
(defn different {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (contains? m (:id row)) (inc (get m (:other row))) 0))
(defn rebound {:t/sig '[::counts ::row ::row :-> int?]} [m row next-row]
  (if (contains? m (:id row)) (let [row next-row] (inc (get m (:id row)))) 0))
(defn stored-nil {:t/sig '[::maybe ::row :-> int?]} [m row]
  (if (contains? m (:id row)) (inc (get m (:id row))) 0))
(defn repeated-call {:t/sig '[::counts [:-> keyword?] :-> int?]} [m next-key]
  (if (contains? m (next-key)) (inc (get m (next-key))) 0))
(defn invoke {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (contains? m (:id row)) (inc (m (:id row) :missing)) (m (:id row) 0)))
(defn invoke-nil {:t/sig '[::maybe ::row :-> int?]} [m row]
  (if (contains? m (:id row)) (inc (m (:id row))) 0))
(defn replacement {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (contains? m (:id row)) (let [get (fn [_ _] :other)] (inc (m (get row :id)))) 0))")]
    (doseq [strict? [false true]]
      (let [ds (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [14 16 18 20 24 26] (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds)))
            (pr-str ds))))))

(deftest single-step-get-in-guards
  (let [file (parse/parse-string "reads.clj" "(ns reads (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of keyword? (s/nilable int?)))
(s/def ::id keyword?)
(s/def ::row (s/keys :req-un [::id]))
(defn hit {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (some? (get-in m [k])) (inc (get m k)) 0))
(defn via-call {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (get-in m [k] nil) (inc (m k)) 0))
(defn via-get {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if-some [v (get m k nil)] (+ v (get-in m [k])) 0))
(defn via-default {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (nil? (m k nil)) 0 (inc (get-in m [k]))))
(defn field {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (some? (get-in m [(get-in row [:id])])) (inc (m (:id row))) 0))
(defn fallback {:t/sig '[::counts keyword? :-> int?]} [m k]
  (if (some? (get-in m [k] false)) (inc (m k)) 0))
(defn other {:t/sig '[::counts keyword? keyword? :-> int?]} [m k j]
  (if (get-in m [k]) (inc (get m j)) 0))
(defn flags {:t/sig '[(s/map-of keyword? (s/nilable boolean?)) keyword? :-> any?]} [m k]
  (if (some? (get-in m [k])) (if (m k) 1 (inc \"reachable\")) 0))
(defn shadow {:t/sig '[::counts keyword? :-> int?]} [m k]
  (let [get-in (constantly true)] (if (get-in m [k]) (inc (m k)) 0)))")]
    (doseq [strict? [false true]]
      (let [ds (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [16 18 20 22] (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds)))
            (pr-str ds))))))

(deftest keyword-reads-on-mixed-jvm-scalar-and-map-results
  (let [row (map-type {:id (t/lit 1)} {})
        input (t/union row (t/platform (t/class-type "long") "long")
                       (t/platform (t/class-type "double") "double")
                       (t/prim :boolean) (t/prim :string))]
    (is (= #{(t/lit 1) t/nil-t} (alternatives (infer-type "(:id x)" {'x input}))))
    (is (= #{(t/lit 1) (t/lit 0)} (alternatives (infer-type "(:id x 0)" {'x input}))))
    (is (= [1 nil nil nil nil] (mapv :id [{:id 1} 1 1.5 true "x"])))))

(deftest integer-map-paths-retain-unrelated-fields
  (let [source "(ns path-map)
(defn grow {:t/sig '[int? :-> int?]} [id]
  (let [acc (assoc-in {:results {} :queries 1} [:results id :values] [1])]
    (inc (:queries acc))))
(defn invalidate {:t/sig '[int? :-> number?]} [id]
  (let [acc (assoc-in {:results {} :queries \"one\"} [:results id :values] [1])]
    (inc (:queries acc))))"
        issues (:diagnostics (check/check-files [(parse/parse-string "path_map.clj" source)] {}))]
    (is (= [[7 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest nested-immutable-fields-as-dictionary-keys
  (let [file (parse/parse-string "nested.clj" "(ns nested (:require [clojure.spec.alpha :as s]))
(s/def ::id keyword?)
(s/def ::owner (s/keys :req-un [::id]))
(s/def ::other ::owner)
(s/def ::row (s/keys :req-un [::owner ::other]))
(s/def ::counts (s/map-of keyword? int?))
(defn hit {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (contains? m (get-in row [:owner :id])) (inc (get m (:id (:owner row)))) 0))
(defn nested {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (some? (get m (get (:owner row) :id))) (inc (m (get-in row [:owner :id]))) 0))
(defn other {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (contains? m (:id (:owner row))) (inc (m (:id (:other row)))) 0))
(defn shadow {:t/sig '[::counts ::row ::row :-> int?]} [m row b]
  (if (contains? m (:id (:owner row))) (let [row b] (inc (m (:id (:owner row))))) 0))
(defn defaulted {:t/sig '[::counts ::row :-> int?]} [m row]
  (if (contains? m (get-in row [:owner :id] :none)) (inc (m (:id (:owner row)))) 0))
(defn unstable {:t/sig '[::counts [:-> ::row] :-> int?]} [m fetch]
  (if (contains? m (get-in (fetch) [:owner :id])) (inc (m (:id (:owner (fetch))))) 0))")]
    (doseq [strict? [false true]]
      (let [ds (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [12 14 16 18] (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds))) (pr-str ds))))))

(deftest sequential-path-writes-explain-the-associative-requirement
  (let [file (parse/parse-string "grid.clj" "(ns grid (:require [clojure.spec.alpha :as s]))
(defn write-cell {:t/sig '[(s/coll-of int? :kind sequential?) :-> any?]} [xs]
  (assoc-in xs [0] 1))
(defn update-cell {:t/sig '[(s/coll-of int? :kind sequential?) :-> any?]} [xs]
  (update-in {:row xs} [:row 0] inc))
(assoc-in [[0]] [0 0] 1)")
        issues (filterv #(= "TSP2339" (:code %)) (:diagnostics (check/check-files [file] {})))]
    (is (= [3 5] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (re-find #"path index 0" (or (:message (first issues)) "")))
    (is (re-find #"path index 1" (or (:message (second issues)) "")))
    (is (every? #(re-find #"sequential\?.*list.*vector" (:message %)) issues)))
  (is (= [[1]] (assoc-in [[0]] [0 0] 1)))
  (is (thrown? ClassCastException (assoc-in '((0)) [0 0] 1))))

(deftest proved-map-returns-reuse-the-subtype-check
  (let [file (parse/parse-string "return.clj" "{:name \"Ada\" :nam 1}")
        node (first (:forms file))
        actual (assoc (map-type {:name (t/lit "Ada") :nam (t/lit 1)} {}) :fresh true)
        expected (map-type {:name (t/prim :string)} {})
        compare-types t/sub-result
        comparisons (atom [])
        diagnostics (atom [])]
    (binding [check/*diags* diagnostics]
      (with-redefs [t/sub-result (fn [env a b]
                                   (swap! comparisons conj [a b])
                                   (compare-types env a b))]
        (#'check/check-return-contract! {:env {} :file file} node actual expected nil)))
    (is (= [[actual expected]] @comparisons))
    (is (= ["TSP2353"] (mapv :code @diagnostics)) (pr-str @diagnostics))))
