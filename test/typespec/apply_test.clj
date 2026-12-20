(ns typespec.apply-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]))

(defn- checked
  ([source] (checked source {}))
  ([source opts]
   (check/check-files [(parse/parse-string "spread.clj" (str "(ns spread (:require [clojure.spec.alpha :as s]))\n" source))]
                      opts)))

(defn- codes [r] (mapv :code (:diagnostics r)))
(defn- type-at [r row] (main/type-at r "spread.clj" row 1))

(deftest apply-update-types-inline-callbacks-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/tuple int? string?))
(s/def ::rows (s/tuple ::pair))
(s/def ::box (s/keys :req-un [::pair]))
(s/fdef accept :args (s/cat :rows ::rows) :ret keyword?)
(defn accept [_] :ok)
(s/fdef accept-box :args (s/cat :box ::box) :ret keyword?)
(defn accept-box [_] :ok)
(s/fdef change :args (s/cat :rows ::rows :offsets (s/tuple int?)))
(defn change [rows offsets]
  (apply update rows 0 (fn [[id label] offset] [(+ id offset) (subs label offset)]) offsets))
(s/fdef nested :args (s/cat :box ::box))
(defn nested [box]
  (apply update-in [box [:pair] (fn [[id label]] [(inc id) (subs label 1)])]))
(s/fdef wrong :args (s/cat :rows ::rows :offsets (s/tuple int?)))
(defn wrong [rows offsets]
  (apply update rows 0 (fn [[id label] offset] [(subs id 0) (subs label offset)]) offsets))
(s/fdef malformed :args (s/cat :rows ::rows))
(defn malformed [rows] (apply update rows 0 (fn [[_ label] _] label) []))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/accept (a/change [[1 \"abc\"]] [1]))
(a/accept-box (a/nested {:pair [1 \"abc\"]}))
(a/accept (a/wrong [[1 \"abc\"]] [1]))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 17 "TSP2345"] ["api.clj" 19 "TSP2554"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest closures-export-nilable-rest-sequences
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn collector [] (fn [ignored & rest] rest))
(defn reader-collector [] #(identity %&))
(defn default-label [] (fn [k & {:keys [label]}] (or label k)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(count ((a/collector) :ignore))
(subs ((a/collector) :ignore 1) 0)
(count ((a/reader-collector) 1))
(subs ((a/reader-collector) 1) 0)
((a/default-label) :default :label \"ok\")")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [collector #(identity %&)]
    (is (nil? (collector)))
    (is (= [1 2] (vec (collector 1 2))))))

(deftest defn-returns-a-nilable-sequence-from-rest-parameters
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn collect [ignored & rest] rest)
(defn tagged [& args] (apply vector :tag args))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(count (a/collect :ignore))
(subs (a/collect :ignore 1) 0)
(a/tagged 1)
(assoc (a/tagged 1) 0 :replacement)
(inc (a/tagged))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(t/or (s/coll-of keyword? :kind vector?) (s/coll-of t/unknown :kind vector? :min-count 2))"
           (main/type-at result "client.clj" 4 1))))
  (let [collect (fn [& args] args)]
    (is (nil? (collect)))
    (is (seq? (collect 1)))))

(deftest apply-juxt-checks-callback-arity-and-retains-result-length
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::projector (s/fspec :args (s/cat :id int?) :ret string?))
(s/fdef expose :args (s/cat :projectors (s/coll-of ::projector :kind vector? :min-count 2)))
(defn expose [projectors] (apply juxt projectors))
(s/fdef label :args (s/cat :id int?) :ret string?)
(defn label [id] (str id))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (nth ((a/expose [a/label a/label]) 3) 1) 0)
(inc (nth ((a/expose [a/label a/label]) 3) 1))
((a/expose [a/label a/label]) \"bad\")
((a/expose [a/label a/label]))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [3 3] ((apply juxt (repeat 2 inc)) 2))))

(deftest apply-juxt-preserves-callbacks-and-result-positions-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn projector [] (apply juxt [first second]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn pair [] ((a/projector) [\"a\" 2]))
(subs (first (pair)) 0)
(inc (second (pair)))
(inc (first (pair)))
(apply juxt [])
(apply juxt [42])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2554"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= ["a" 2] ((apply juxt [first second]) ["a" 2])))
  (is (thrown? clojure.lang.ArityException (apply juxt []))))

(deftest apply-map-checks-a-callback-against-collection-elements
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef combine :args (s/cat :x int? :y int?) :ret string?)
(defn combine [x y] (str (+ x y)))
(defn rows [] (apply map combine [[1 2] [10 20 30]]))
(defn pairs [] (apply map vector [[\"a\"] [1]]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (nth (a/rows) 1) 0)
(inc (nth (a/rows) 1))
(nth (a/rows) 2)
(inc (second (first (a/pairs))))
(subs (second (first (a/pairs))) 0)
(apply map a/combine [[1] [\"bad\"]])
(apply map [42 [] [1]])
(apply map [])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP330-02"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [11 22] (vec (apply map + [[1 2] [10 20 30]]))))
  (is (empty? (apply map [42 [] [1]]))))

(deftest apply-vector-preserves-an-open-tail-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef fields :args (s/cat :parts (s/coll-of string? :kind vector? :min-count 2)))
(defn fields [parts] (apply vector \"first\" parts))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (nth (a/fields [\"middle\" \"last\"]) 2) 0)
(inc (nth (a/fields [\"middle\" \"last\"]) 2))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/coll-of string? :kind vector? :min-count 3)"
           (main/type-at result "api.clj" 3 22))))
  (is (= ["first" "middle" "last"] (apply vector "first" (map str ["middle" "last"])))))

(deftest apply-concat-combines-outer-and-inner-count-bounds
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pieces (s/coll-of (s/coll-of string? :kind vector? :min-count 2 :max-count 3) :kind vector? :min-count 2))
(s/fdef flattened :args (s/cat :pieces ::pieces))
(defn flattened [pieces] (apply concat [\"prefix\"] pieces))
(s/fdef broken :args (s/cat :pieces (s/coll-of int? :kind vector? :min-count 1)))
(defn broken [pieces] (apply concat pieces))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (nth (a/flattened [[\"a\" \"b\"] [\"c\" \"d\"]]) 4) 0)
(inc (nth (a/flattened [[\"a\" \"b\"] [\"c\" \"d\"]]) 4))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/coll-of string? :kind seq? :min-count 5)"
           (main/type-at result "api.clj" 4 26))))
  (is (= "d" (nth (apply concat ["prefix"] [["a" "b"] ["c" "d"]]) 4))))

(deftest apply-concat-checks-sequence-items-and-result-bounds
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef flattened :args (s/cat :pieces (s/tuple (s/tuple string?) (s/tuple string? string?))))
(defn flattened [pieces] (apply concat pieces))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (nth (a/flattened [[\"a\"] [\"b\" \"c\"]]) 2) 0)
(inc (nth (a/flattened [[\"a\"] [\"b\" \"c\"]]) 2))
(nth (a/flattened [[\"a\"] [\"b\" \"c\"]]) 3)
(apply concat [[1] 42])
(apply concat [])")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP330-02"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= ["a" "b" "c"] (vec (apply concat [["a"] ["b" "c"]]))))
  (is (thrown? IllegalArgumentException (doall (apply concat [[1] 42])))))

(deftest apply-conj-retains-spread-positions-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef appended :args (s/cat :tail (s/tuple string? int?)))
(defn appended [tail] (apply conj [true] tail))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (nth (a/appended [\"text\" 1]) 1) 0)
(inc (nth (a/appended [\"text\" 1]) 1))
(nth (a/appended [\"text\" 1]) 3)
(inc (first (apply conj nil [\"text\" 2])))
(inc (apply conj [7]))
(apply conj [7 :item])
(apply conj [])")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP330-02"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [true "text" 1] (apply conj [true] ["text" 1])))
  (is (= '(2 "text") (apply conj nil ["text" 2])))
  (is (= [] (apply conj [])))
  (let [result (checked "(def seen (atom #{}))
(swap! seen conj :item)")]
    (is (empty? (filter #(= :error (:severity %)) (:diagnostics result))))))

(deftest applies-known-positions-including-prefixes-and-empty-tails
  (let [r (checked "(apply subs [\"abc\" 1])
(let [pair [1 2]] (clojure.core/apply subs \"abc\" pair))
(apply + [])
(apply + nil)
(apply + '())
(apply + ())
(apply subs \"abc\" 1 nil)
(let [[_ & tail] [:skip \"abc\" 1]] (apply subs tail))
(apply (fn [x] (inc x)) [1])
(let [apply (fn [_ _] :local)] (apply subs []))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= ["string?" "string?" "0" "0" "0" "0" "string?" "string?" "2" ":local"]
           (mapv #(type-at r %) (range 2 12))))))

(deftest applies-java-list-positions-and-bounded-stream-results
  (let [result (checked "(apply subs (java.util.List/of \"abc\" 1))
(apply (fn [entry] (val entry)) (java.util.Map/of :key \"value\"))
(defn optional-count {:t/sig '[(s/nilable string?) :-> int?]} [value]
  (apply (fn ([] 0) ([text] (count text)))
         (.toList (java.util.stream.Stream/ofNullable value))))
(apply subs (java.util.List/of 1 \"abc\"))"
                        {:strict-nil true})
        diagnostics (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["string?" "\"value\""] (mapv #(type-at result %) [2 3])))
    (is (= [[7 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics)) (pr-str diagnostics)))
  (is (= "bc" (apply subs (java.util.List/of "abc" 1)))))

(deftest spreads-persistent-maps-as-typed-entries
  (let [api (parse/parse-string "entries.clj" "(ns entries (:require [clojure.spec.alpha :as s]))
(s/fdef describe :args (s/cat :a clojure.lang.IMapEntry :b clojure.lang.IMapEntry) :ret string?)
(defn describe [a b] (str (key a) (key b)))")
        client (parse/parse-string "client.clj" "(ns client (:require [entries :as api]))
(apply api/describe {:a 1 :b 2})
(apply api/describe {:a 1})
(apply + {})
(apply (fn [entry] (inc (val entry))) {:a 42})
(apply (fn [entry] (inc (val entry))) {:a \"wrong\"})")
        r (check/check-files [api client] {})]
    (is (= [[3 "TSP2554"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["string?" "0" "43"]
           (mapv #(main/type-at r "client.clj" % 1) [2 4 5]))))
  (is (= 43 (apply (fn [entry] (inc (val entry))) {:a 42})))
  (is (thrown? clojure.lang.ArityException (apply (fn [_ _] :ok) {:a 1}))))

(deftest rejects-final-java-spread-types-that-cannot-be-sequenced
  (let [r (checked "(apply str (StringBuilder. \"ok\"))
(apply + java.time.Instant/EPOCH)
(apply + (java.time.LocalDate/of 2025 1 1))
(apply + (int-array [1 2]))")]
    (is (= [[3 "TSP2345"] [4 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["string?" "int?"] (mapv #(type-at r %) [2 5]))))
  (is (= "ok" (apply str (StringBuilder. "ok"))))
  (is (thrown? IllegalArgumentException (apply + java.time.Instant/EPOCH))))

(deftest applies-keywords-with-an-optional-default
  (let [r (checked "(apply :key [{:key 7}])
(apply :key {:key nil} [42])
(apply :key [{:other 7} :default])
(apply :key [42 :default])
(apply :key [])
(apply :key [nil :default :extra])
(inc (apply :key [{:key \"wrong\"}]))")]
    (is (= ["7" "nil?" ":default" ":default"] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2554"] [7 "TSP2554"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= :default (apply :key [42 :default])))
  (is (nil? (apply :key [{:key nil} 42])))
  (is (thrown? clojure.lang.ArityException (apply :key []))))

(deftest applies-quoted-symbols-as-map-keys
  (let [r (checked "(apply 'field [{'field 7}])
(apply 'field [{'field nil} :default])
(apply 'field [{} :default])
(apply 'field [nil :default])
(apply 'field [])
(inc (apply 'field [{'field \"wrong\"}]))")]
    (is (= ["7" "nil?" ":default" ":default"] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2554"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= 7 (apply 'field [{'field 7}])))
  (is (thrown? clojure.lang.ArityException (apply 'field []))))

(deftest applies-maps-as-lookups-and-preserves-spec-values
  (let [api (parse/parse-string "config.clj" "(ns config (:require [clojure.spec.alpha :as s]))
(s/def ::title string?)
(s/fdef read :args (s/cat) :ret (s/keys :req-un [::title]))
(defn read [] {:title \"text\"})")
        client (parse/parse-string "client.clj" "(ns client (:require [config :as api] [clojure.string :as str]))
(str/upper-case (apply (api/read) [:title]))
(apply {:title \"text\"} [:title])
(apply {:title nil} [:title 42])
(apply {:title \"text\"} [:miss 42])
(inc (apply (api/read) [:title]))
(apply {:title \"text\"} [])")
        r (check/check-files [api client] {})]
    (is (= [[6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["\"text\"" "nil?" "42"] (mapv #(main/type-at r "client.clj" % 1) [3 4 5]))))
  (is (nil? (apply {:title nil} [:title 42])))
  (is (= 42 (apply {:title "text"} [:miss 42]))))

(deftest applies-sets-as-one-argument-lookups
  (let [r (checked "(apply #{false nil :present} [false])
(apply #{false nil :present} [nil])
(apply #{:present} [:missing])
(apply #{:present} [:present])
(s/fdef known-set :args (s/cat) :ret (s/coll-of string? :kind set?))
(defn known-set [] #{\"word\"})
(apply (known-set) [\"word\"])
(apply (known-set) [:other])
(inc (apply #{\"wrong\"} [\"wrong\"]))
(apply #{:present} [:present :default])")]
    (is (= ["false" "nil?" "nil?" ":present" "(s/nilable string?)" "nil?"]
           (mapv #(type-at r %) [2 3 4 5 8 9])))
    (is (= [[10 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (false? (apply #{false nil} [false])))
  (is (thrown? clojure.lang.ArityException (apply #{:present} [:present :default]))))

(deftest applies-vectors-with-checked-positions-and-jvm-index-coercion
  (let [r (checked "(apply [\"text\" 2] [0])
(apply [\"text\" 2] [1N])
(apply [\"text\" 2] [4294967296])
(apply [\"text\" 2] [0.5])
(apply [\"text\" 2] [2])
(apply [\"text\" 2] [-1])
(apply [\"text\" 2] [0 :extra])
(apply [] [0])")]
    (is (= ["\"text\"" "2" "\"text\""] (mapv #(type-at r %) [2 3 4])))
    (is (= [[5 "TSP2345"] [6 "TSP330-02"] [7 "TSP330-02"] [8 "TSP2554"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= 20 (get-in r [:diagnostics 1 :pos :col]))))
  (is (= "text" (apply ["text"] [4294967296])))
  (is (thrown? IndexOutOfBoundsException (apply ["text"] [1])))
  (is (thrown? IllegalArgumentException (apply ["text"] [0.5]))))

(deftest direct-calls-use-typed-data-lookups
  (let [config (parse/parse-string "config.clj" "(ns config)
(def ^:const routes {:auto \"ready\" :manual 42})")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [config :as c] [clojure.spec.alpha :as s]))
(s/fdef auto-label :args (s/cat) :ret string?)
(defn auto-label [] (c/routes :auto))
(s/fdef wrong-label :args (s/cat) :ret string?)
(defn wrong-label [] (c/routes :manual))
(let [row {:port 443}] (inc (row :port)))
(let [row {:port \"443\"}] (inc (row :port)))
({:title nil} :title :default)
(c/routes :missing :default)
((quote status) {(quote status) :open})
(let [pair [\"root\" 2]] (inc (pair 1)))
([\"root\" 2] 2)
(#{:auto} :auto)
(#{:auto} :auto :default)")
        result (check/check-files [client config] {})]
    (is (= [[5 "TSP2322"] [7 "TSP2345"] [12 "TSP330-02"] [14 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["nil?" ":default" ":open" ":auto"]
           (mapv #(main/type-at result "client.clj" % 1) [8 9 10 13]))))
  (is (= [nil :default :open :auto]
         [({:title nil} :title :default) ({:title nil} :missing :default)
          ('status {'status :open}) (#{:auto} :auto)])))

(deftest cons-produces-a-typed-prefix-for-apply
  (let [r (checked "(apply subs (cons \"text\" [1]))
(apply subs (cons \"text\" (int-array [1])))
(first (cons \"text\" nil))
(second (cons \"text\" [2]))
(apply subs (cons \"text\" [\"bad\"]))
(apply subs (cons \"text\" nil))
(cons :key false)
(cons :key)")]
    (is (= ["string?" "string?" "\"text\"" "2"] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= "ext" (apply subs (cons "text" [1]))))
  (is (thrown? ClassCastException (apply subs (cons "text" ["bad"])))))

(deftest apply-preserves-a-declared-result-without-argument-arities
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef format-value :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/upper-case (apply a/format-value [:label \"a\"]))
(inc (apply a/format-value [:label \"a\"]))
(defn use [^clojure.lang.ISeq values]
  (str/upper-case (apply a/format-value :label values)))
(defn invalid [^clojure.lang.ISeq values]
  (inc (apply a/format-value :label values)))
(apply a/format-value :label 42)")
        r (check/check-files [client api] {})]
    (is (= [[3 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (str/includes? (get-in r [:diagnostics 2 :message]) "apply cannot spread 42"))))

(deftest list-star-keeps-prefixes-and-spreads-the-final-argument
  (let [r (checked "(apply subs (list* \"text\" [1 3]))
(apply subs (list* \"text\" 1 [3]))
(apply (fn [a b c d e] (str a b c d e)) (list* :a :b :c :d [:e]))
(list* [])
(first (list* [:key]))
(apply subs (list* \"text\" [\"bad\"]))
(list* :key false)
(list*)")]
    (is (= ["string?" "string?" "\":a:b:c:d:e\"" "nil?" ":key"]
           (mapv #(type-at r %) [2 3 4 5 6])))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= "ex" (apply subs (list* "text" 1 [3]))))
  (is (nil? (list* [])))
  (is (thrown? IllegalArgumentException (list* :key false))))

(deftest lazy-seq-preserves-the-positions-its-body-will-produce
  (let [r (checked "(apply subs (lazy-seq [\"text\" 1]))
(apply + (lazy-seq nil))
(first (lazy-seq [\"word\" 2]))
(let [_ (lazy-seq (throw (Exception.)))] :ok)
(apply subs (lazy-seq [\"text\" \"wrong\"]))
(apply subs (lazy-seq [\"text\"]))
(lazy-seq 42)
(lazy-seq java.time.Instant/EPOCH)")]
    (is (= ["string?" "0" "\"word\"" ":ok"] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= "ext" (apply subs (lazy-seq ["text" 1]))))
  (is (thrown? ClassCastException (apply subs (lazy-seq ["text" "wrong"])))))

(deftest vector-construction-preserves-positions-directly-and-through-apply
  (let [r (checked "(first (vector \"text\" 2))
(second (apply vector \"text\" [2]))
(first (apply clojure.core/vector []))
(apply subs (apply vector [\"text\" 1]))
(apply subs (vector \"text\" \"wrong\"))
(nth (apply vector [\"text\"]) 1)
(let [vector (fn [& _] :local)] (apply vector []))")]
    (is (= ["\"text\"" "2" "nil?" "string?" ":local"] (mapv #(type-at r %) [2 3 4 5 8])))
    (is (= [[6 "TSP2345"] [7 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= ["text" 2] (apply vector "text" [2])))
  (is (thrown? ClassCastException (apply subs (vector "text" "wrong")))))

(deftest applied-list-preserves-positions-for-a-subsequent-apply
  (let [r (checked "(apply subs (apply list [\"text\" 1]))
(second (apply list \"text\" [2]))
(first (apply clojure.core/list []))
(apply subs (apply list [\"text\" \"wrong\"]))
(apply subs (apply list [\"text\"]))")]
    (is (= ["string?" "2" "nil?"] (mapv #(type-at r %) [2 3 4])))
    (is (= [[5 "TSP2345"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= "ext" (apply subs (apply list ["text" 1]))))
  (is (thrown? ClassCastException (apply subs (apply list ["text" "wrong"])))))

(deftest hash-map-preserves-known-pairs-and-rejects-unpaired-keys
  (let [r (checked "(:name (hash-map :name \"text\"))
(:name (apply hash-map :name [\"text\"]))
(:name (hash-map :name \"old\" :name \"new\"))
(:missing (apply hash-map []) :default)
(inc (:name (hash-map :name \"bad\")))
(hash-map :unpaired)
(apply hash-map [:name \"text\" :unpaired])")]
    (is (= ["\"text\"" "\"text\"" "\"new\"" ":default"] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= {:name "new"} (hash-map :name "old" :name "new")))
  (is (thrown? IllegalArgumentException (apply hash-map [:unpaired]))))

(deftest array-map-preserves-pairs-declared-in-another-namespace
  (let [api (parse/parse-string "fields.clj" "(ns fields (:require [clojure.spec.alpha :as s]))
(s/fdef entry :args (s/cat) :ret (s/tuple #{:title} string?))
(defn entry [] [:title \"ready\"])")
        client (parse/parse-string "client.clj" "(ns client (:require [fields :as api] [clojure.string :as str]))
(str/upper-case (:title (apply array-map (api/entry))))
(inc (:title (apply array-map (api/entry))))
(get (array-map 'title 1 'title 2) 'title)
(array-map :unpaired)
(apply array-map [:unpaired])")
        r (check/check-files [api client] {})]
    (is (= [[3 "TSP2345"] [5 "TSP2554"] [6 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= "2" (main/type-at r "client.clj" 4 1))))
  (is (= {'title 2} (array-map 'title 1 'title 2)))
  (is (thrown? IllegalArgumentException (apply array-map [:unpaired]))))

(deftest hash-set-infers-elements-and-counts-duplicate-values-once
  (let [r (checked "(first (hash-set \"text\"))
(bounded-count 0 (apply hash-set [:a :a :b]))
(bounded-count 0 (hash-set nil nil false))
(first (apply hash-set []))
(inc (first (seq (apply hash-set [1 2]))))
(subs (first (hash-set 1)) 0)
(subs (first (apply hash-set [1])) 0)")]
    (is (= ["\"text\"" "2" "2" "nil?"] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= #{:a :b} (apply hash-set [:a :a :b])))
  (is (thrown? ClassCastException (subs (first (hash-set 1)) 0))))

(deftest applies-core-positional-readers-with-their-original-rules
  (let [r (checked "(apply first [[\"text\" 2]])
(apply clojure.core/second [[\"text\" 2]])
(apply first [[nil 2]])
(let [first (fn [_] :local)] (apply first [[]]))
(apply first [42])
(apply second [])
(inc (apply first [[\"wrong\"]]))")]
    (is (= ["\"text\"" "2" "nil?" ":local"] (mapv #(type-at r %) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= 2 (apply second [["text" 2]])))
  (is (thrown? IllegalArgumentException (apply first [42]))))

(deftest applies-entry-readers-with-typed-key-value-positions
  (let [r (checked "(apply key [(find {:amount 42} :amount)])
(apply clojure.core/val [(find {:amount 42} :amount)])
(inc (apply val [(find {:amount 42} :amount)]))
(inc (apply key [(find {:amount 42} :amount)]))
(apply val [[:amount 42]])
(apply key [nil])
(apply val [])")]
    (is (= [":amount" "42" "43"] (mapv #(type-at r %) [2 3 4])))
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2531"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= 42 (apply val [(find {:amount 42} :amount)])))
  (is (thrown? ClassCastException (apply val [[:amount 42]]))))

(deftest applied-unary-builtins-preserve-known-results
  (let [api (parse/parse-string "labels.clj" "(ns labels (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat) :ret qualified-keyword?)
(defn label [] :scope/label)")
        client (parse/parse-string "client.clj" "(ns client (:require [labels :as api] [clojure.string :as str]))
(str/upper-case (apply namespace [(api/label)]))
(str/upper-case (apply namespace [:label]))
(apply parse-long [\"42\"])
(inc (apply parse-long [\"bad\"]))
(apply parse-boolean [\"false\"])
(apply parse-long [])")
        r (check/check-files [api client] {})]
    (is (= [[3 "TSP2531"] [5 "TSP2531"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["42" "false"] (mapv #(main/type-at r "client.clj" % 1) [4 6]))))
  (is (= 42 (apply parse-long ["42"])))
  (is (nil? (apply namespace [:label]))))

(deftest identity-preserves-types-in-direct-apply-and-callback-calls
  (let [r (checked "(identity \"text\")
(apply identity [nil])
(first (mapv identity [\"text\"]))
(:key (identity {:key 42}))
(let [identity (fn [_] :local)] (identity \"text\"))
(inc (apply identity [\"bad\"]))
(identity)
(apply identity [1 2])")]
    (is (= ["\"text\"" "nil?" "\"text\"" "42" ":local"] (mapv #(type-at r %) [2 3 4 5 6])))
    (is (= [[7 "TSP2345"] [8 "TSP2554"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= "text" (apply identity ["text"])))
  (is (thrown? ClassCastException (inc (apply identity ["bad"])))))

(deftest format-checks-a-string-template-and-returns-a-string
  (let [r (checked "(format \"literal\")
(apply format [\"value=%s\" 42])
(apply format \"value=%s\" [:item])
(format :wrong)
(apply format [:wrong 42])
(format)")]
    (is (= ["[:string {:min 7, :max 7}]" "[:string {:min 6}]" "[:string {:min 6}]"]
           (mapv #(type-at r %) [2 3 4])))
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= "value=42" (apply format ["value=%s" 42])))
  (is (thrown? ClassCastException (format :wrong))))

(deftest reports-arity-and-element-diagnostics-at-the-source
  (let [forms ["(apply subs [\"abc\"])"
               "(apply subs [\"abc\" \"wrong\"])"
               "(let [tail [\"wrong\"]] (apply subs \"abc\" tail))"
               "(apply subs \"abc\" \"wrong\" [])"
               "(apply inc 42)"
               "(apply 42 [1])"
               "(apply inc)"]
        r (checked (str/join "\n" forms))
        ds (:diagnostics r)]
    (is (= ["TSP2554" "TSP2345" "TSP2345" "TSP2345" "TSP2345" "TSP2345" "TSP2554"] (codes r))
        (pr-str ds))
    (is (= (vec (range 2 9)) (mapv (comp :row :pos) ds)))
    (is (= (inc (str/index-of (nth forms 1) "\"wrong\"")) (get-in ds [1 :pos :col])))
    (is (= (inc (str/last-index-of (nth forms 2) "tail")) (get-in ds [2 :pos :col])))
    (is (= (inc (str/index-of (nth forms 3) "\"wrong\"")) (get-in ds [3 :pos :col])))))

(deftest reuses-generic-variadic-and-map-return-contracts
  (let [r (checked "(defn retain {:t/sig '(t/all [a] [a :-> a])} [x] x)
(apply retain [\"text\"])
(defn render {:t/sig '[string? & int? :-> string?]} [prefix & suffix] prefix)
(apply render \"label\" [1 2])
(apply render \"label\" [1 \"wrong\"])
(defn with-version [m] (assoc m :version 1))
(:id (apply with-version [{:id 42}]))")]
    (is (= ["TSP2345"] (codes r)) (pr-str (:diagnostics r)))
    (is (= ["\"text\"" "string?" "42"] (mapv #(type-at r %) [3 5 8])))))

(deftest spreads-a-tuple-declared-in-spec
  (let [r (checked "(s/fdef slice :args (s/cat :args (s/tuple string? int?)) :ret string?)
(defn slice [args] (apply subs args))
(slice [\"abc\" 1])")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= "string?" (main/type-at r "spread.clj" 3 20)))))

(deftest checks-every-known-tail-branch
  (let [r (checked "(defn render {:t/sig '(t/fn ([int? :-> int?] [int? int? :-> string?]))}
  ([x] x) ([x y] (str x y)))
(defn choice [flag] (apply render (if flag [1] [1 2])))
(defn invalid [flag] (apply inc (if flag [1] [])))")]
    (is (= ["TSP2554"] (codes r)) (pr-str (:diagnostics r)))
    (is (= "(t/or int? string?)" (main/type-at r "spread.clj" 4 21)))))

(deftest applies-finite-length-intervals-from-spec
  (let [api (parse/parse-string
             "render.clj"
             "(ns render (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/alt :one (s/cat :x int?) :two (s/cat :x int? :y int?)) :ret string?)
(defn render ([x] (str x)) ([x y] (str x \":\" y)))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [render :as r] [clojure.spec.alpha :as s]))
(s/def ::tail (s/coll-of int? :kind vector? :min-count 1 :max-count 2))
(s/fdef good :args (s/cat :xs ::tail) :ret string?)
(defn good [xs] (apply r/render xs))
(s/fdef bad :args (s/cat :xs ::tail) :ret any?)
(defn bad [xs] (apply inc xs))")
        r (check/check-files [api client] {:strict true})
        ds (:diagnostics r)]
    (is (= [["client.clj" 6 "TSP2554" "apply inc expects 1 argument(s), got 2"]]
           (mapv (juxt :file (comp :row :pos) :code :message) ds))
        (pr-str ds))
    (is (= "string?" (main/type-at r "client.clj" 4 17)))))

(deftest apply-str-uses-known-element-lengths-in-cross-namespace-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::two (s/and string? #(= 2 (count %))))
(s/def ::empty (s/and string? #(zero? (count %))))
(s/def ::items (s/tuple ::two nil?))
(s/fdef render :args (s/cat :items ::items) :ret ::two)
(defn render [items] (apply str items))
(s/fdef empty-text :args (s/cat) :ret ::empty)
(defn empty-text [] (apply str nil))
(s/fdef bad-width :args (s/cat :items ::items) :ret ::two)
(defn bad-width [items] (apply str \\! items))
(s/fdef unknown-width :args (s/cat :items seqable?) :ret ::two)
(defn unknown-width [items] (apply str items))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render [\"😀\" nil])
(a/render [\"x\" nil])
(a/render [\"😀\" false])
(a/empty-text)
(apply str 42)
(let [str (fn [& _] 7)] (inc (apply str [\"😀\"])))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 10 "TSP2322"] ["api.clj" 12 "TSP210-01"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spreads-counted-string-literals
  (let [r (checked "(apply (fn [x y] (str x y)) \"ab\")
(apply (fn [x y] (str x y)) \"😀\")
(apply + \"ab\")
(apply + \"\")")]
    (is (= [[4 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["[:string {:min 2, :max 2}]" "[:string {:min 2, :max 2}]" "0"]
           (mapv #(type-at r %) [2 3 5]))))
  (is (= 2 (count (apply (fn [x y] (str x y)) "ab"))))
  (is (= "😀" (apply (fn [x y] (str x y)) "😀")))
  (is (thrown? ClassCastException (apply + "ab"))))

(deftest spreads-jvm-arrays-using-component-type-and-length
  (let [r (checked "(apply (fn [x y] (+ x y)) (int-array [1 2]))
(apply subs (int-array [1 2]))
(apply inc (int-array 0))
(s/fdef nullable :args (s/cat :x string?) :ret string?)
(defn nullable [x] x)
(apply nullable (make-array String 1))")]
    (is (= [[3 "TSP2345"] [4 "TSP2554"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "int?" (type-at r 2))))
  (is (= 3 (apply + (int-array [1 2]))))
  (is (thrown? ClassCastException (apply subs (int-array [1 2]))))
  (is (thrown? clojure.lang.ArityException (apply inc (int-array 0)))))

(deftest uses-array-return-hints-from-another-namespace
  (let [api (parse/parse-string "arrays.clj"
                               "(ns arrays)
(defn ^ints values [] (int-array [1 2]))
(defn ^booleans flags [] (boolean-array [true]))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [arrays :as a] [clojure.spec.alpha :as s]))
(s/fdef total :args (s/cat) :ret int?)
(defn total [] (apply + (a/values)))
(defn bad [] (apply + (a/flags)))")
        r (check/check-files [api client] {})]
    (is (= "int?" (main/type-at r "client.clj" 3 16)))
    (is (= [[4 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest callback-inference-keeps-spread-positions-correlated
  (let [api (parse/parse-string
             "choices.clj"
             "(ns choices (:require [clojure.spec.alpha :as s]))
(s/fdef pairs :args (s/cat :flag boolean?) :ret (s/or :text (s/tuple string? string?) :number (s/tuple int? int?)))
(defn pairs [flag] (if flag [\"x\" \"y\"] [1 2]))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [choices :as c] [clojure.spec.alpha :as s]))
(s/fdef inline :args (s/cat :flag boolean?) :ret (s/or :text string? :number int?))
(defn inline [flag]
  (apply (fn [x y] (if (string? x) (subs y 0) (inc y))) (c/pairs flag)))
(s/fdef local :args (s/cat :flag boolean?) :ret (s/or :text string? :number int?))
(defn local [flag]
  (let [render (fn [x y] (if (string? x) (subs y 0) (inc y)))]
    (apply render (c/pairs flag))))
(defn invalid [flag]
  (apply (fn [x y] (if (string? x) (subs y 0) (inc y))) (if flag [\"x\" 1] [1 2])))")
        r (check/check-files [api client] {})
        ds (:diagnostics r)]
    (is (= [["client.clj" 10 "TSP2345"]] (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["(t/or string? int?)" "(t/or string? int?)"]
           (mapv #(apply main/type-at r "client.clj" %) [[4 3] [8 5]])))))

(deftest spread-callback-trust-counts-directives-across-branches
  (let [r (checked "(defn render [flag]
  (apply (fn [x]
           (str #_(t/any \"shared\") x)
           (if (string? x) x #_(t/cast int?) x))
         (if flag [\"x\"] [1])))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= {:any 1 :cast 1 :ignore 0} (:trust r)))))

(deftest reports-unknown-tail-shapes-and-supports-targeted-ignore
  (let [r (checked "(s/fdef forward :args (s/cat :xs (s/coll-of int? :kind vector?)) :ret any?)
(defn forward [xs] (apply inc xs))
(defn ignored [xs] #_(t/ignore TSP410-01 \"Caller validates length\") (apply inc xs))
(defn unchecked-variadic [x & more] x)
(defn wrapper [xs] (apply unchecked-variadic xs))")]
    (is (= ["TSP410-01"] (codes r)) (pr-str (:diagnostics r)))
    (is (= [:warning #{:apply-tail}] ((juxt :severity :reasons) (first (:diagnostics r)))))
    (is (= 1 (get-in r [:trust :ignore]))))
  (let [r (checked "(defn forward [xs] (apply inc xs))" {:strict true})]
    (is (= :error (:severity (first (filter #(= "TSP410-01" (:code %)) (:diagnostics r))))))))

(deftest checks-seqable-tails-with-a-single-variadic-contract
  (let [r (checked "(s/fdef join :args (s/cat :items (partial instance? clojure.lang.ISeq)) :ret string?)
(defn join [items] (apply str items))
(s/fdef label :args (s/cat :label string? :items (s/* int?)) :ret string?)
(defn label [label & items] label)
(s/fdef good :args (s/cat :items (s/coll-of int? :kind vector?)) :ret string?)
(defn good [items] (apply label \"good\" items))
(s/fdef bad :args (s/cat :items (s/coll-of keyword? :kind vector?)) :ret string?)
(defn bad [items] (apply label \"bad\" items))
(s/fdef missing-prefix :args (s/cat :items (s/coll-of string? :kind vector?)) :ret any?)
(defn missing-prefix [items] (apply label items))
(s/fdef choice :args (s/cat :flag boolean? :items (s/coll-of #{1} :kind vector?)) :ret string?)
(defn ones {:t/sig '[& #{1} :-> string?]} [& items] \"ok\")
(defn choice [flag items] (apply ones (if flag [1] items)))")]
    (is (= [[9 "TSP2345"] [11 "TSP410-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= "string?" (main/type-at r "spread.clj" 3 20)))))

(deftest homogeneous-spread-uses-minimum-length-and-overloads
  (let [api (parse/parse-string
             "total.clj"
             "(ns total (:require [clojure.spec.alpha :as s]))
(s/fdef required :args (s/cat :x int? :more (s/+ int?)) :ret int?)
(defn required [x & more] (reduce + x more))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [total :as total] [clojure.spec.alpha :as s]))
(s/def ::numbers (s/coll-of int? :kind vector? :min-count 2))
(s/def ::strings (s/coll-of string? :kind vector? :min-count 2))
(s/fdef sum :args (s/cat :xs ::numbers) :ret int?)
(defn sum [xs] (apply total/required xs))
(s/fdef bad :args (s/cat :xs ::strings) :ret any?)
(defn bad [xs] (apply total/required xs))
(s/fdef add :args (s/cat :xs (s/coll-of int? :kind vector?)) :ret int?)
(defn add [xs] (apply + xs))
(s/fdef maybe-short :args (s/cat :xs (s/coll-of int? :kind vector? :min-count 1)) :ret any?)
(defn maybe-short [xs] (apply total/required xs))")
        r (check/check-files [api client] {})
        ds (:diagnostics r)]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 11 "TSP410-01"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= "apply total/required needs at least 2 elements in the final argument, which guarantees only 1"
           (:message (second ds))))
    (is (= ["int?" "int?"] (mapv #(main/type-at r "client.clj" % 16) [5 9])))))

(deftest apply-tail-minimum-discounts-fixed-arguments
  (let [r (checked "(s/fdef forward :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn forward [xs]
  (apply max xs)
  (apply max 0 xs)
  (apply + xs)
  (apply quot 1 xs))")
        issues (:diagnostics r)]
    (is (= ["TSP410-01" "TSP410-01"] (mapv :code issues)) (pr-str issues))
    (is (= ["apply max needs at least 1 element in the final argument, which may be empty"
            "apply quot needs at least 1 element in the final argument, which may be empty"]
           (mapv :message issues)))))

(deftest homogeneous-spread-includes-the-empty-call-and-fixed-overloads
  (let [r (checked "(defn combine {:t/sig '(t/fn ([:-> string?] [int? :-> keyword?] [int? int? & int? :-> int?]))}
  ([] \"empty\") ([x] :one) ([x y & tail] (+ x y)))
(s/fdef forward :args (s/cat :xs (s/coll-of int? :kind vector?)) :ret any?)
(defn forward [xs] (apply combine xs))")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= "(t/or string? keyword? int?)" (main/type-at r "spread.clj" 5 20)))))

(deftest spread-arguments-are-inferred-once
  (let [r (checked "(apply str [#_(t/any \"fixture\") 42])")]
    (is (empty? (codes r)) (pr-str (:diagnostics r)))
    (is (= 1 (get-in r [:trust :any])))))


(deftest opaque-apply-spreads-respect-covered-argument-counts
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn all-counts ([] :empty) ([one] :single) ([one two & rest] :more))
(defn no-single ([] :empty) ([one two & rest] :more))
(defn needs-text {:t/sig '[string? & any? :-> int?]} [value & _] (count value))
(defn all-safe [inputs] (apply all-counts inputs))
(defn prefixed-safe [inputs] (apply no-single 1 2 inputs))
(defn alias-safe [inputs] (let [f no-single] (apply f 1 2 inputs)))
(defn missing-count [inputs] (apply no-single inputs))
(defn checked-position [inputs] (apply needs-text \"prefix\" inputs))
(defn known-text [] (apply needs-text \"prefix\" []))
(defn known-wrong [] (apply needs-text :bad []))")]
    (doseq [[opts expected] [[{} [8 9]]
                             [{:strict-nil true} [8 9]]
                             [{:strict true} [5 6 7 8 9]]]]
      (let [issues (:diagnostics (check/check-files [file] opts))
            spread-issues (filter #(= "TSP410-01" (:code %)) issues)]
        (is (= expected (mapv (comp :row :pos) spread-issues))
            (pr-str issues))
        (is (every? #(= (if (:strict opts) :error :warning) (:severity %)) spread-issues))
        (is (= [11] (mapv (comp :row :pos) (filter #(= "TSP2345" (:code %)) issues))))))))

(deftest open-conj-spreads-use-the-tail-length-interval
  (let [source "(defn f {:t/sig '[(s/coll-of int? :kind vector? :min-count 1 :max-count 100) :-> any?]} [xs]
  (let [add conj]
    (inc (first (apply add [] xs)))
    (nth (apply add [] xs) 99)
    (nth (apply conj [1] xs) 100)
    (nth (apply (partial conj [] 1) 2 xs) 101)
    (nth (apply add [] xs) 100)
    (nth (apply conj [1] xs) 101)
    (nth (apply (partial conj [] 1) 2 xs) 102)))"
        r (checked source {:strict-nil true})]
    (is (= [[8 "TSP330-02"] [9 "TSP330-02"] [10 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["1 to 100" "2 to 101" "3 to 102"]
           (mapv #(last (str/split (:message %) #"length ")) (:diagnostics r))))))

(deftest open-conj-spreads-preserve-and-rewrite-known-positions
  (let [r (checked "(defn f {:t/sig '[(s/coll-of string? :kind vector?) :-> any?]} [xs]
  (let [v (apply (partial conj [0]) 2 xs)]
    (nth (apply conj [] xs) 5)
    (inc (first v))
    (inc (second v))
    (inc (v 0))
    (inc (get v 1))
    (inc (nth v 1))
    (inc (first (assoc v 1 \"s\")))
    (subs (second (assoc v 1 \"s\")) 0)
    (inc (second (assoc v 1 \"s\")))
    (subs (first (assoc v 1 \"s\")) 0)))" {:strict-nil true})]
    (is (= [[12 "TSP2345"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest apply-as-a-function-value-checks-spread-calls
  (let [forms "(defn same {:t/sig '[:-> boolean?]} [] ((partial apply =) [1 1]))
(defn sum-all {:t/sig '[:-> int?]} [] (let [f apply] (f + 1 [2 3])))
(defn last-item {:t/sig '[:-> string?]} [] (second ((partial apply conj []) [1 \"a\"])))
(defn lookup {:t/sig '[:-> int?]} [] (let [f apply] (f :id [{:id 1}])))
(defn nested {:t/sig '[:-> int?]} [] ((partial apply apply) [inc [2]]))
(defn sums {:t/sig '[:-> int?]} [] (first (map (partial apply +) [[1 2] [3 4]])))"
        opts {:strict-nil true}]
    (is (empty? (codes (checked forms opts))))
    (is (= (repeat 6 "TSP2322")
           (codes (checked (str/replace forms #":-> (int|boolean|string)\?" ":-> keyword?") opts)))))
  (let [bad (checked "((partial apply inc) [1 2])
((partial apply inc) [\"wrong\"])
(let [f apply] (f + 4))
(let [f apply] (f 1 []))
(let [f apply] (f inc))
(map (partial apply inc) [[1 2]])")]
    (is (= ["TSP2554" "TSP2345" "TSP2345" "TSP2345" "TSP2554" "TSP2554"] (codes bad)))
    (is (= [3 23] ((juxt :row :col) (:pos (second (:diagnostics bad))))))))

(deftest lazy-cat-combines-positions-and-checks-each-body
  (let [r (checked "(apply subs (lazy-cat [\"text\"] nil [1]))
(first (lazy-cat [] nil [\"word\"] [2]))
(second (clojure.core/lazy-cat [\"word\"] [2]))
(count (lazy-cat nil [1] [] [2 3]))
(count (lazy-cat))
(let [_ (lazy-cat (throw (Exception.)))] :ok)
(first (lazy-cat [1] (throw (Exception.))))
(lazy-cat 42)
(apply subs (lazy-cat [\"text\"] [\"wrong\"]))
(apply subs (lazy-cat [\"text\"] nil))
(lazy-cat (throw (Exception.)) [(inc :bad)])
(lazy-cat [(inc :bad)] [(inc :oops)])
(let [lazy-cat inc] (lazy-cat :bad))" {:strict-nil true})]
    (is (= ["string?" "\"word\"" "2" "3" "0" ":ok" "1"] (mapv #(type-at r %) (range 2 9))))
    (is (= [[9 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"] [12 "TSP2345"]
            [13 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= [17 30] (mapv (comp :col :pos) (filter #(= 13 (get-in % [:pos :row])) (:diagnostics r))))))
  (is (= "ext" (apply subs (lazy-cat ["text"] nil [1]))))
  (is (= 1 (first (lazy-cat [1] (throw (Exception.))))))
  (is (= ["TSP210-01"] (codes (checked "(with-redefs [concat str] (inc (first (lazy-cat [\"bad\"]))))")))))

(deftest indirect-reduce-checks-actual-calls
  (let [r (checked "(apply reduce [+ 0 [1 :oops]])
(let [f reduce] (f + 0 [1 :oops]))
((partial reduce + 0) [1 :oops])
(let [f (let [step +] (partial reduce step 0)) step str] (f [1 :bad]))
(apply reduce [inc 0 [1]])
((partial reduce inc) [])
(apply reduce [+ 0 42])
(apply reduce [42 0 [1]])")]
    (is (= ["TSP2345" "TSP2345" "TSP2345" "TSP2345" "TSP2554" "TSP2554" "TSP2345" "TSP2345"]
           (codes r)))
    (is (= [2 3 4 5 6 7 8 9] (mapv (comp :row :pos) (:diagnostics r))))))

(deftest indirect-reduce-preserves-seeds-and-positions
  (let [r (checked "(apply reduce [inc 7 []])
((partial reduce inc) [1])
(apply reduce [+ []])
(second (apply reduce [conj [] [1 :x]]))
(second ((partial reduce into []) [[1] [:tail]]))
(let [f reduce] (f str \"\" [1 2]))")]
    (is (empty? (codes r)))
    (is (= ["7" "int?" "0" ":x" ":tail" "string?"]
           (mapv #(type-at r %) (range 2 8))))))

(deftest indirect-reduce-respects-rebindings
  (let [r (checked "(with-redefs [reduce (fn [& _] :fixed)] (apply reduce [+ 0 [1 :bad]]))")]
    (is (= "t/unknown" (type-at r 2)))
    (is (not-any? #{"TSP2345"} (codes r)))))

(deftest applied-reduce-checks-inline-functions-with-their-inputs
  (let [r (checked "(apply reduce [#(+ %1 %2) 0 [1 :bad]])
(apply reduce (fn [a x] (+ a x)) [0 [1 :bad]])
(apply reduce [(fn [a x] (+ a x)) 0 [1 2]])
(apply reduce (fn [a x] (if (keyword? x) (reduced x) a)) 0 [[1 :hit 2]])
(apply reduce [#(+ %1 %2) 7 []])
(apply reduce [#(+ %1 %2)])
(apply reduce [(fn [a x] x) 0 42])")]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [7 "TSP2554"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["int?" ":hit" "7"] (mapv #(type-at r %) [4 5 6])))))

(deftest indirect-reductions-and-map-rewrites-check-callbacks
  (let [r (checked "(apply reduce-kv [+ 0 {:a 1}])
((partial reductions + 0) [1 :bad])
(let [f update-vals] (f {:a :bad} inc))
((partial update-keys {:a 1}) inc)
(apply update-vals [{:a :oops} #(inc %)])
(apply update-keys {:a 1} [#(inc %)])
(apply reduce-kv [(fn [a k v] (inc v)) 0 [1 :x]])
(apply reductions [#(+ %1 %2) 0 [1 :x]])")]
    (is (= (mapv #(vector % "TSP2345") (range 2 10))
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))))

(deftest indirect-reductions-and-map-rewrites-check-arities
  (let [r (checked "(apply reduce-kv [+ 0])
(apply update-vals [{}])
(apply reductions [inc 0 [1 2]])
(apply reduce-kv [inc 0 {:a 1}])
(apply update-keys [{:a 1} assoc])
(apply reduce-kv [(fn [a k v] v) {}])
(apply update-keys [{} (fn [k] k) :extra])")]
    (is (= (repeat 7 "TSP2554") (codes r)))))

(deftest indirect-reductions-preserve-early-returns-and-positions
  (let [r (checked "(apply reduce-kv [inc :seed {}])
((partial reduce-kv + 42) nil)
(get (apply reduce-kv [assoc {} [1 :x]]) 1)
(second (apply reductions [(fn [a x] (reduced x)) 0 [:hit :skip]]))
(first (apply reductions [+ []]))
(let [f update-vals] (:a (f {:a 1} inc)))
(let [u update-keys] (get (u {:a 1} (constantly :key)) :key))
(get ((partial reduce-kv assoc {}) [:a :b]) 0)")]
    (is (empty? (codes r)))
    (is (= [":seed" "42" ":x" ":hit" "int?" "2" "1" ":a"]
           (mapv #(type-at r %) (range 2 10))))))

(deftest map-rewrite-inputs-and-identity
  (let [r (checked "(:a (update-vals (seq {:a 1}) inc))
(get (update-vals (subvec [1 :bad] 0 2) identity) 1)
(:a (update-vals {:a :x :b 2} identity))
(:a (apply update-keys [{:a :x :b 2} identity]))
(get (update-keys [:a :b] identity) 0)
(first (update-vals [1 :b] identity))
(:x (update-keys (list) inc) :absent)
(:x (update-keys \"\" inc) :absent)
(update-vals #{} inc)
(update-vals (seq {:a :oops}) inc)
(update-vals (list [:a 1]) inc)")]
    (is (= [[11 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["2" ":bad" ":x" ":x" ":a" "1" ":absent" ":absent"]
           (mapv #(type-at r %) (range 2 10)))))
  (is (= {0 1 1 :bad} (update-vals (subvec [1 :bad] 0 2) identity)))
  (is (= {:a 2} (update-vals (seq {:a 1}) inc)))
  (is (thrown? ClassCastException (update-vals (list [:a 1]) inc))))

(deftest intermediate-vector-positions-and-numeric-keys
  (let [r (checked "(nth (second (reductions conj [] [:a :b])) 0 :missing)
(nth (last (apply reductions [conj [] [:a :b]])) 1 :missing)
(first (second ((partial reductions into []) [[:a] [:b]])))
(get (reduce-kv assoc {} [false 2]) 0 :missing)
(get (apply reduce-kv [assoc {0 :old} [1 2]]) 0 :missing)
(get (let [r reduce-kv] (r assoc nil [1 2])) 1 :missing)")]
    (is (empty? (codes r)))
    (is (= [":a" ":b" ":a" "false" "1" "2"] (mapv #(type-at r %) (range 2 8))))))

(deftest reducer-callability-depends-on-the-source
  (let [r (checked "(reduce 42 0 [1])
(apply reduce-kv [42 0 {:a 1}])
(reduce nil 0 [1])
(apply reduce [42 0 []])
(reduce-kv 42 0 {})
(apply reduce [42 0 nil])
(reduce nil 0 [])
(reduce-kv nil :seed {})
(reduce 42 0 {})")]
    (is (= (mapv #(vector % "TSP2345") (range 2 7))
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["0" "0" ":seed" "0"] (mapv #(type-at r %) (range 7 11)))))
  (is (thrown? ClassCastException (reduce 42 0 [])))
  (is (thrown? ClassCastException (reduce-kv 42 0 {})))
  (is (= 0 (apply reduce [42 0 nil])))
  (is (= 0 (reduce 42 0 {}))))

(deftest select-keys-projects-vectors-and-preserves-stored-nil
  (let [r (checked "(get (select-keys [:x nil false] [1 2]) 1 :absent)
(get (apply select-keys [[:x nil false] [1 2]]) 2 :absent)
(get ((partial select-keys [:x nil false]) [1 2]) 0 :absent)
(get (select-keys [:x] [1 :a]) 1 :absent)
(get (select-keys {nil false} [nil]) nil :absent)
(let [pick select-keys] (:a (pick {:a :x :b 2} [:a])))
(get (select-keys 42 []) :a :absent)
(select-keys {:a 1} 42)
(apply select-keys [{:a 1} 42])
(apply select-keys [{}])")]
    (is (= ["nil?" "false" ":absent" ":absent" "false" ":x" ":absent"]
           (mapv #(type-at r %) (range 2 9))))
    (is (= [[9 "TSP2345"] [10 "TSP2345"] [11 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (= {1 nil 2 false} (select-keys [:x nil false] [1 2])))
  (is (= {} (select-keys 42 []))))

(deftest empty-preserves-collection-kinds-and-zero-length
  (let [r (checked "(count (empty [1]))
(get (apply empty [{:a 1}]) :a :absent)
(let [f empty] (count (f #{:x})))
(peek (empty (list :x)))
(nth (empty [:x]) 0 :absent)
(empty (find {:a 1} :a))
(empty \"abc\")
(empty (int-array 3))
(first (conj (empty [1]) :x))
(first (conj (empty (list 1)) :x))
(pop (empty [:x]))
(apply empty [])")]
    (is (= ["0" ":absent" "0" "nil?" ":absent" "nil?" "nil?" "nil?" ":x" ":x"]
           (mapv #(type-at r %) (range 2 12))))
    (is (= [[12 "TSP330-02"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))))
  (is (nil? (empty (find {:a 1} :a))))
  (is (nil? (empty "abc"))))

(deftest contextual-callbacks-survive-aliases-and-captured-sources
  (let [r (checked "(let [r reduce] (r #(+ %1 %2) 0 [1 :bad]))
(let [r reduce-kv] (r (fn [a k v] (inc v)) 0 [1 :oops]))
((partial update-vals {:a :bad}) #(inc %))
(let [f (partial update-keys {:a 1})] (:x (f (fn [k] :x))))
(let [r reductions] (second (r (fn [a x] (reduced x)) 0 [:hit :ignored])))")]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["1" ":hit"] (mapv #(type-at r %) [5 6])))))

(deftest lazy-cat-tail-needs-a-consumer
  (let [r (checked "(first (lazy-cat [1] false))
(second (lazy-cat [1] [2] false))
(second (lazy-cat [1] false))
(first (lazy-cat [] false))
(count (lazy-cat [1] false))
(first (lazy-cat [1] (inc :bad)))
(first (lazy-cat [(lazy-cat [] false)] false))
(let [first count] (first (lazy-cat [1] false)))
(nth (lazy-cat [1 2] [3] false) 2)
(nth (lazy-cat [1 2] [3] false) 3 nil)
(defn at [i] (nth (lazy-cat [1 2] false) i))
(defn maybe-empty [x] (first (lazy-cat (if x [] [1]) false)))")]
    (is (= [4 5 6 7 8 9 11 12 13] (mapv (comp :row :pos) (:diagnostics r))) (pr-str (:diagnostics r))))
  (is (= 2 (second (lazy-cat [1] [2] false))))
  (is (thrown? IllegalArgumentException (second (lazy-cat [1] false)))))

(deftest apply-unconstrained-variadic-functions-still-need-a-first-argument
  (let [source "(s/fdef check-xs :args (s/cat :xs (s/coll-of int? :kind vector?)))
(defn check-xs [xs]
  (apply distinct? xs)
  (apply = xs)
  (apply not= xs)
  (when (seq xs) (apply = xs))
  (apply not= 0 xs)
  (apply + xs)
  (let [distinct? (fn [& _] true)] (apply distinct? xs)))"]
    (doseq [opts [{} {:strict true}]]
      (let [issues (filter #(= "TSP410-01" (:code %)) (:diagnostics (checked source opts)))]
        (is (= [4 5 6] (mapv (comp :row :pos) issues)) (pr-str issues))
        (is (every? #(str/includes? (:message %) "which may be empty") issues))
        (is (every? #(= (if (:strict opts) :error :warning) (:severity %)) issues))))
    (is (= ["TSP2554"] (codes (checked "(apply = [])"))))
    (is (thrown? clojure.lang.ArityException (apply = [])))))

(deftest derived-variadic-spreads-without-element-constraints-stay-strict-only
  (let [source "(s/fdef compare-tags :args (s/cat :tags (s/coll-of int? :kind vector?)))
(defn compare-tags [tags]
  (let [positive (filter pos? tags)]
    (apply distinct? positive)))"]
    (is (empty? (codes (checked source))))
    (is (some #{"TSP410-01"} (codes (checked source {:strict true}))))))

(deftest format-requires-a-value-for-each-consuming-conversion
  (let [r (checked "(format \"%s: %d\" \"count\")
(apply format [\"%s%n%s\" :one])
(apply format \"%% %s\" [])
(format \"%% %n\")
(format \"%s\" :one :extra)
(format \"%1$s %1$s\" :one)
(let [format (fn [x] x)] (format \"%s\"))
(defn dynamic [fmt] (format fmt))
(defn unknown-tail [xs] (apply format \"%s\" xs))
(format \"%2$s\" :one)
(format \"%1$s %s %<s\" :one)
(format \"%1$s %s %s\" :one)
(format \"%03d %.2f\" 2)")
        errors (filter #(= :error (:severity %)) (:diagnostics r))]
    (is (= [[2 "TSP2554"] [3 "TSP2554"] [4 "TSP2554"]
            [11 "TSP2554"] [13 "TSP2554"] [14 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) errors)) (pr-str (:diagnostics r)))
    (is (re-find #"at least 2 .*got 1" (or (:message (first errors)) ""))))
  (is (thrown? java.util.MissingFormatArgumentException (format "%s: %d" "count")))
  (is (= "% x" (format "%% %s" "x" 1))))

(deftest numeric-format-conversions-check-arguments-at-their-actual-position
  (let [r (checked "(format \"%d\" \"12\")
(format \"%f\" 12)
(format \"%2$x\" 1 :bad)
(format \"%s %<d\" \"abc\")
(apply format \"%d\" [false])
(format \"%s %s %s\" \"12\" 12 nil)
(format \"%02d %.1f %x\" 3 1.5 4)
(format \"%d %e\" nil nil)
(defn dynamic [x] (format \"%d\" x))
(defn text {:t/sig '[string? :-> string?]} [s] (format \"%d\" s))
(format \"%1$s %1$d\" 3)
(format \"%s %d\" :x 42)")
        errors (filter #(= :error (:severity %)) (:diagnostics r))]
    (is (= [2 3 4 5 6 11] (mapv (comp :row :pos) errors)) (pr-str (:diagnostics r)))
    (is (every? #(= "TSP2345" (:code %)) errors))
    (is (= 14 (get-in (first errors) [:pos :col])))
    (is (re-find #"%x.*argument 2" (or (:message (nth errors 2 nil)) ""))))
  (is (thrown? java.util.IllegalFormatConversionException (format "%d" "12")))
  (is (thrown? java.util.IllegalFormatConversionException (format "%f" 12)))
  (is (= "null null" (format "%d %e" nil nil))))

(deftest expected-format-failures-are-specific-to-the-tested-call
  (let [source (parse/parse-string "example_test.clj" "(ns example-test
  (:require [clojure.test :as t])
  (:import [java.util MissingFormatArgumentException IllegalFormatConversionException]))
(t/deftest negative-cases
  (t/is (thrown? MissingFormatArgumentException (format \"%s\")))
  (t/is (thrown-with-msg? IllegalFormatConversionException #\"d\" (apply format \"%d\" [\"x\"])))
  (t/is (thrown? MissingFormatArgumentException (format \"%d\" \"x\")))
  (t/is (thrown? IllegalFormatConversionException (format \"%s\")))
  (t/is (thrown? MissingFormatArgumentException (format \"%s %s\" (inc :bad))))
  (try (format \"%d\" :x) (catch IllegalFormatConversionException e :ok))
  (try (format \"%d\" :x) (catch IllegalFormatConversionException e (throw e)))
  (try (format \"%s\") (catch Exception _ :ignore))
  (format \"%s\"))")
        ds (filter #(= :error (:severity %)) (:diagnostics (check/check-files [source] {})))]
    (is (= [[7 "TSP2345"] [8 "TSP2554"] [9 "TSP2345"] [11 "TSP2345"]
            [12 "TSP2554"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))

(deftest character-and-time-formats-respect-jvm-representations
  (let [r (checked "(format \"%c\" 65)
(format \"%C\" \"A\")
(format \"%tF\" \"today\")
(format \"%2$tY %<tm\" 42 true)
(apply format \"%TY\" [(int 65)])
(format \"%tY %<tm\")
(format \"%c %c\" \\A (int 65))
(format \"%tF %<tT\" 0)
(format \"%tY %c\" nil nil)
(format \"%tY\" #inst \"2020-01-01\")
(defn dynamic [x] (format \"%c %tY\" x x))
(format \"%tq\" 1)")
        errors (filter #(= :error (:severity %)) (:diagnostics r))]
    (is (= [2 3 4 5 6 7] (mapv (comp :row :pos) errors)) (pr-str (:diagnostics r)))
    (is (= ["TSP2345" "TSP2345" "TSP2345" "TSP2345" "TSP2345" "TSP2554"]
           (mapv :code errors)))
    (is (re-find #"java\.lang\.Long" (or (:message (first errors)) "")))
    (is (re-find #"%tF" (or (:message (nth errors 2 nil)) ""))))
  (is (thrown? java.util.IllegalFormatConversionException (format "%c" 65)))
  (is (thrown? java.util.IllegalFormatConversionException (format "%tY" (int 65))))
  (is (= "AA" (format "%c%c" (int 65) \A))))

(deftest flagged-numeric-format-arguments
  (let [r (checked "(format \"%,d\" :bad)
(format \"%+08d\" \"bad\")
(format \"%2$,.2f\" 1)
(apply format \"%#x\" [false])
(format \"%s %<,d\" :bad)
(format \"%(,.2f\" 2)
(format \"%+08d %,.2f %#x\" 1 1.5 42)
(format \"%,d %<+d %2$#x\" 1234 10)
(format \"%,s %d\" 1)
(format \"%++d\" :bad)
(format \"%+ d\" :bad)
(format \"%0d\" :bad)")
        errors (filter #(= :error (:severity %)) (:diagnostics r))]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2554"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) errors)) (pr-str errors)))
  (is (thrown? java.util.IllegalFormatConversionException (format "%s %<,d" :bad)))
  (is (string? (format "%,d %<+d %2$#x" 1234 10))))
