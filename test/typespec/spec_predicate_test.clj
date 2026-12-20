(ns typespec.spec-predicate-test
  (:require [clojure.spec.alpha :as s]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.project-contracts :as contracts]
            [typespec.spec-conform :as conform]
            [typespec.types :as t]))

(s/def ::http-method #(contains? #{:get :post :put :delete :patch :head} %))
(s/def ::middleware #(or (list? %) (vector? %)))

(defn- predicate-results [forms]
  (let [source (str "(ns predicate (:require [clojure.spec.alpha :as s]))\n" forms)
        r (check/check-files [(parse/parse-string "predicate.clj" source)] {:strict-nil true})]
    [(mapv (juxt (comp :row :pos) :code) (:diagnostics r))
     (mapv #(main/type-at r "predicate.clj" % 1) (range 2 (+ 2 (count (str/split-lines forms)))))]))

(deftest generators-preserve-the-underlying-validation-and-output
  (is (= [[] ["t/unknown" "false" "false" ":clojure.spec.alpha/invalid" "42" "false"]]
         (predicate-results "(s/def ::gen (s/with-gen (s/or :i int? :s string?) (fn [] nil)))
(s/valid? ::gen false)
(s/valid? (s/with-gen string? (fn [] nil)) 1)
(s/conform (s/with-gen string? (fn [] nil)) 1)
(val (s/conform ::gen 42))
(s/valid? (s/spec string? :gen (fn [] nil)) 42)"))))

(deftest predicate-specs-refine-through-functions-and-filters
  (is (= [[] ["t/unknown" "\"a\"" "(t/or [:string {:min 1, :max 1}] 2)" "\"a\"" ":ok" "t/unknown" "boolean?"]]
         (predicate-results "(defn word? [x] (s/valid? string? x))
(first (filter word? [1 \"a\"]))
(let [x (if (rand-nth [true false]) 1 \"a\")] (if (word? x) (subs x 0) (inc x)))
(first (filter #(s/valid? string? %) [1 \"a\"]))
(first (filter #(s/valid? keyword? %) [::s/invalid :ok]))
(defn custom? [string? x] (s/valid? string? x))
(custom? int? 1)"))))

(deftest named-predicate-specs-refine-both-branches-through-guards
  (is (= [[] ["t/unknown" "t/unknown" "\"a\"" "\"a\"" "(t/or [:string {:min 1, :max 1}] 2)"]]
         (predicate-results "(s/def ::word string?)
(defn word? [x] (s/valid? ::word x))
(first (filter word? [1 \"a\"]))
(first (filter #(s/valid? ::word %) [1 \"a\"]))
(let [x (if (rand-nth [true false]) 1 \"a\")] (if (word? x) (subs x 0) (inc x)))"))))

(deftest uuid-and-uri-predicates-check-literals-and-constructors
  (is (= [[[12 "TSP2345"]]
          ["true" "false" "true" ":clojure.spec.alpha/invalid" "boolean?" "false" "uuid?"
           "uuid?" "t/unknown" "true" "number?" "boolean?" "true"]]
         (predicate-results "(uuid? (random-uuid))
(uuid? \"bad\")
(s/valid? uuid? (random-uuid))
(s/conform uuid? 1)
(uri? (java.net.URI/create \"https://example.org\"))
(uri? :foo)
(first (filter uuid? [42 (random-uuid)]))
#uuid \"00000000-0000-0000-0000-000000000000\"
(def id #uuid \"00000000-0000-0000-0000-000000000000\")
(uuid? id)
(inc id)
(uuid? #uuid \"bad\")
(uri? (java.net.URI. \"x\"))"))))

(deftest uri-contracts-and-quoted-uuid-literals
  (is (= [[[4 "TSP2345"] [7 "TSP2345"]]
          ["t/unknown" "t/unknown" "java.net.URI" "java.net.URI" "uuid?" "number?"]]
         (predicate-results "(s/fdef take-uri :args (s/cat :x uri?) :ret uri?)
(defn take-uri [x] x)
(take-uri \"x\")
(take-uri (java.net.URI. \"x\"))
(first '[#uuid \"00000000-0000-0000-0000-000000000000\"])
(inc #uuid \"00000000-0000-0000-0000-000000000000\")"))))

(deftest uuid-and-uri-predicates-refine-branches-and-callbacks
  (is (= [[] ["t/unknown" "true" "java.net.URI" "false" "(t/or string? 2)" "(t/or string? 2)"
              "true" "false" "java.net.URI" "true"]]
         (predicate-results "(s/def ::link uri?)
(s/valid? ::link (java.net.URI. \"x\"))
(s/conform ::link (java.net.URI. \"x\"))
(s/valid? ::link {})
(let [x (rand-nth [(random-uuid) 1])] (if (uuid? x) (str x) (inc x)))
(let [x (rand-nth [(java.net.URI. \"x\") 1])] (if (uri? x) (str x) (inc x)))
(apply uuid? [(random-uuid)])
(apply uri? [(atom 1)])
(first (filter uri? [{} (java.net.URI. \"x\")]))
((partial s/valid? uuid?) (parse-uuid \"1-1-1-1-1\"))")))
  (is (= [[] ["t/unknown" "t/unknown"]]
         (predicate-results "(with-redefs [uuid? (constantly false)] (uuid? (random-uuid)))
(with-redefs [uri? (constantly true)] (uri? 1))"))))

(deftest partially-applied-validation-refines-filter-and-remove
  (is (= [[] ["t/unknown" "\"ok\"" "1" "1" "true" "\"ok\"" "\"ok\""]]
         (predicate-results "(s/def ::word string?)
(first (filter (partial s/valid? ::word) [1 \"ok\"]))
(first (remove (partial s/valid? string?) [1 \"ok\"]))
(first (filter (complement (partial s/valid? string?)) [1 \"ok\"]))
((partial s/valid? int?) 1)
(let [f (partial s/valid? string?)] (first (filter f [1 \"ok\"])))
(first (filter #(s/valid? ::word %) [1 \"ok\"]))"))))

(deftest saved-validation-preserves-arity-and-narrows-branches
  (is (= [[[9 "TSP2554"] [10 "TSP2554"]]
          ["t/unknown" "t/unknown" "false" "\"ok\"" "t/unknown" "false" "true" "boolean?"
           "boolean?" "false" "false" "2" "(t/or [:string {:min 1, :max 1}] 2)"]]
         (predicate-results "(s/def ::word string?)
(def word? (partial s/valid? ::word))
(word? 1)
(first (filter word? [1 \"ok\"]))
(def word2? (partial s/valid? string?))
(word2? 1)
((partial s/valid? int?) 2 nil)
((partial s/valid? int?))
((partial s/valid? int?) 2 nil 3)
((partial s/valid? keyword?) ::s/invalid)
((partial s/int-in-range? 1 4) 4)
(first (filter (partial s/int-in-range? 1 4) [0 2]))
(let [f (partial s/valid? string?) x (rand-nth [1 \"a\"])] (if (f x) (subs x 0) (inc x)))"))))

(deftest partial-validation-composes-with-boolean-functions
  (is (= [[] ["t/unknown" "false" "1" "(t/or [:string {:min 1, :max 1}] 2)" "1" "1" "1" "false"]]
         (predicate-results "(def positive? (partial s/valid? (s/and int? pos?)))
(positive? -1)
(first (filter positive? [-2 1]))
(let [x (rand-nth [1 \"a\"])] (if ((partial s/valid? string?) x) (subs x 0) (inc x)))
(first (filter (comp not (partial s/valid? string?)) [\"a\" 1]))
(let [f (comp not (partial s/valid? string?))] (first (filter f [\"a\" 1])))
(let [f (complement (partial s/valid? string?))] (first (filter f [\"a\" 1])))
((partial (partial s/valid? string?) 1))"))))

(deftest partial-validation-respects-shadowing-and-root-changes
  (is (= [[] ["boolean?" "false" "false" "false"]]
         (predicate-results "(let [string? int?] ((partial s/valid? string?) 1))
(let [partial (fn [f x] (constantly false))] ((partial s/valid? int?) 1))
(let [p (partial s/valid? string?)] (p 1))
(let [p (partial s/valid? int?)] (p \"x\"))")))
  (is (= [[] ["boolean?"]]
         (predicate-results "(with-redefs [s/valid? (constantly true)] ((partial s/valid? int?) false))"))))

(deftest compound-predicate-specs-select-original-values
  (is (= [[] ["t/unknown" "t/unknown" "t/unknown" "t/unknown" "t/unknown"
              "\"a\"" "1" ":id" "2" "1" "\"a\""]]
         (predicate-results "(s/def ::word (s/nilable string?))
(s/def ::id (s/or :word ::word :id keyword?))
(s/def ::n (s/and int? pos?))
(s/def ::age (s/int-in 1 4))
(defn word? [x] (s/valid? ::word x))
(first (filter word? [1 \"a\"]))
(first (remove word? [nil \"a\" 1]))
(first (filter #(s/valid? ::id %) [1 :id]))
(first (filter #(s/valid? ::n %) [-1 2]))
(first (filter #(s/valid? ::age %) [0 1 4]))
(first (filter #(s/valid? (s/nilable string?) %) [1 \"a\"]))"))))

(deftest inline-predicate-specs-respect-local-shadowing
  (is (= [[] ["2" ":key" "2" "(s/coll-of #{2 \"a\"} :kind vector?)" ":b"
              "t/unknown" "(s/nilable #{1 \"a\"})"]]
         (predicate-results "(first (filter #(s/valid? (s/and int? pos?) %) [-1 2]))
(first (remove #(s/valid? (s/or :s string? :i int?) %) [1 \"a\" :key]))
(first (filter #(s/valid? (s/int-in 1 3) %) [0 2]))
(first (filter #(s/valid? (s/tuple int? string?) %) [[3 1] [2 \"a\"]]))
(first (filter #(s/valid? #{:k :b} %) [1 :b]))
(defn tricky? [x] (let [string? int?] (s/valid? (s/nilable string?) x)))
(first (filter tricky? [1 \"a\"]))"))))

(deftest collection-specs-refine-through-functions-and-filters
  (is (= [[] ["t/unknown" "t/unknown" "t/unknown" "1" "\"a\"" "\"a\"" "1" "\"a\""]]
         (predicate-results "(s/def ::xs (s/coll-of int? :kind vector?))
(s/def ::table (s/map-of keyword? string?))
(defn xs? [x] (s/valid? ::xs x))
(first (first (filter xs? [[\"a\"] [1]])))
(first (first (remove xs? [[1] [\"a\"]])))
(:x (first (filter #(s/valid? ::table %) [{:x 1} {:x \"a\"}])))
(first (first (filter #(s/valid? (s/coll-of int?) %) [[\"a\"] [1]])))
(:x (first (filter #(s/valid? (s/map-of keyword? string?) %) [{:x 1} {:x \"a\"}])))"))))

(deftest keys-specs-refine-through-functions-and-filters
  (is (= [[[10 "TSP2322"]]
          ["t/unknown" "t/unknown" "t/unknown" "t/unknown" "1" "\"a\"" "1" "1" "boolean?"]]
         (predicate-results "(s/def ::n int?)
(s/def ::row (s/keys :req-un [::n]))
(s/def ::rows (s/coll-of ::row :kind vector?))
(defn row? [x] (s/valid? ::row x))
(:n (first (filter row? [{:n \"a\"} {:n 1}])))
(:n (first (remove row? [{:n 1} {:n \"a\"}])))
(:n (first (filter #(s/valid? (s/keys :req-un [::n]) %) [{} {:n 1}])))
(:n (ffirst (filter #(s/valid? ::rows %) [[{}] [{:n 1}]])))
(empty? (filter row? [{:n 1 ::n \"bad\"}]))"))))

(deftest specs-distinguish-qualified-identifiers-and-boolean-identity
  (is (= [[] ["false" "true" "true" "t/unknown" "true" ":clojure.spec.alpha/invalid"
              ":good/id" "false" "true" "false" "false" "false" "false" "false"]]
         (predicate-results "(s/valid? qualified-keyword? :x)
(s/valid? simple-ident? 'a)
(s/valid? qualified-symbol? 'a/b)
(s/def ::id qualified-ident?)
(s/valid? ::id :a/b)
(s/conform ::id :bad)
(s/conform ::id :good/id)
(s/valid? ident? 42)
(s/valid? (s/and simple-keyword? keyword?) :ok)
(s/valid? simple-ident? (int-array 3))
(s/valid? qualified-symbol? \\a)
(s/valid? true? (Boolean. true))
(s/valid? false? nil)
(s/conform false? false)"))))

(deftest valid-refines-both-branches-for-core-predicates
  (is (= [[[12 "TSP2554"]]
          ["false" "true" "true" "false" "true" "true" "false" "t/unknown" "t/unknown"
           "(t/or [:string {:min 3, :max 3}] 2)" "boolean?"]]
         (predicate-results "(s/valid? string? 1)
(s/valid? string? \"ok\")
(s/valid? int? 1)
(s/valid? fn? :k)
(s/valid? ifn? :k)
(s/valid? ifn? [])
(s/valid? string? :bad nil)
(defn len {:t/sig '[t/unknown :-> int?]} [x] (if (s/valid? string? x) (count x) 0))
(defn upper {:t/sig '[t/unknown :-> string?]} [x] (if (s/valid? string? x) (subs x 0) \"\"))
(let [x (if (pos? (rand)) \"yes\" 1)] (if (s/valid? string? x) (subs x 0) (inc x)))
(s/valid? int?)")))
  (is (= [[] ["t/unknown" "false" "true" "2" "t/unknown" "false"]]
         (predicate-results "(s/def ::word string?)
(s/valid? ::word 1)
(s/valid? ::word \"ok\")
(let [x (if (pos? (rand)) \"ok\" 1)] (if (s/valid? ::word x) (count x) (inc x)))
(s/def ::kw keyword?)
(s/valid? ::kw ::s/invalid)")))
  (is (= [[] ["boolean?" "boolean?" "true"]]
         (predicate-results "(with-redefs [string? (constantly false)] (s/valid? string? \"yes\"))
(s/valid? string? \"yes\")
(s/valid? int? 1)"))))

(deftest valid-preserves-invalid-sentinel-and-evaluation-order
  (is (= [[] ["false" "false" "false" "false" "true" "true" "false" "true"
              "boolean?" "false" "t/never" "boolean?" "t/never" "2" "true" "true"]]
         (predicate-results "(s/valid? keyword? ::s/invalid)
(s/valid? any? ::s/invalid)
(s/valid? ifn? ::s/invalid)
(s/valid? some? ::s/invalid)
(s/valid? keyword? :ok)
(s/valid? any? nil)
(s/valid? some? nil)
(s/valid? nil? nil)
(s/valid? keyword? (if (pos? (rand)) :ok ::s/invalid))
(s/valid? int? 1N)
(s/valid? string? (throw (Exception.)))
(let [string? (constantly false)] (s/valid? string? \"ok\"))
(s/valid? string? \"ok\" (throw (Exception.)))
(let [x (if (pos? (rand)) \"ok\" 1) valid (s/valid? string? x)] (if valid (count x) (inc x)))
(s/valid? ifn? inc)
(s/valid? fn? (fn [x] x))"))))

(deftest conform-preserves-the-input-or-returns-invalid
  (is (= [[] [":clojure.spec.alpha/invalid" "\"foo\"" ":clojure.spec.alpha/invalid"
              "t/unknown" ":clojure.spec.alpha/invalid" "\"ok\"" "0" "#{0 2}" "nil?"
              "false" "t/never" "t/unknown" "t/unknown"]]
         (predicate-results "(s/conform string? 42)
(s/conform string? \"foo\")
(s/conform keyword? ::s/invalid)
(s/def ::word string?)
(s/conform ::word 2)
(s/conform ::word \"ok\")
(let [x (s/conform string? 42)] (if (s/invalid? x) 0 (count x)))
(let [x (s/conform ::word (if (pos? (rand)) \"ok\" nil))] (if (s/invalid? x) 0 (count x)))
(s/conform nil? nil)
(s/conform boolean? false)
(s/conform string? (throw (Exception.)))
(let [string? (constantly false)] (s/conform string? \"ok\"))
(defn checked {:t/sig '[t/unknown :-> string?]} [x] (let [v (s/conform string? x)] (if (s/invalid? v) \"\" (subs v 0))))")))
  (is (= [[] ["t/never" "false" "false" "false"]]
         (predicate-results "(s/invalid? (throw (Exception.)))
(s/invalid? (s/conform any? (int-array 3)))
(s/invalid? (s/conform char? \\a))
(s/invalid? (s/conform float? (float 1.5)))"))))

(deftest predicate-spec-aliases-and-literal-sets
  (is (= [[] ["t/unknown" "t/unknown" "false" "\"ok\"" "true" ":clojure.spec.alpha/invalid"
              "false" ":clojure.spec.alpha/invalid" "false" "t/unknown" "true" "false"
              "false" ":post" "#{\"get\" 2}" "2"]]
         (predicate-results "(s/def ::word string?)
(s/def ::text ::word)
(s/valid? ::text 4)
(s/conform ::text \"ok\")
(s/valid? #{:get :post} :get)
(s/conform #{:get :post} :put)
(s/valid? #{nil false true} false)
(s/conform #{nil false true} nil)
(s/valid? #{} :ok)
(s/def ::methods #{:get :post nil false ::s/invalid})
(s/valid? ::methods :get)
(s/valid? ::methods nil)
(s/valid? ::methods ::s/invalid)
(s/conform ::methods :post)
(let [x (if (pos? (rand)) :get 1)] (if (s/valid? ::methods x) (name x) (inc x)))
(let [x (if (pos? (rand)) \"ok\" 1)] (if (s/valid? #{\"ok\"} x) (count x) (inc x)))"))))

(deftest preserving-specs-refine-nested-and-inline-conditions
  (is (= [[] ["true" "false" "nil?" "\"ok\"" ":clojure.spec.alpha/invalid" "t/unknown"
              "false" "\"ok\"" "nil?" "2" "2" "false" "true"]]
         (predicate-results "(s/valid? (s/nilable string?) nil)
(s/valid? (s/nilable string?) false)
(s/conform (s/nilable string?) nil)
(s/conform (s/spec string?) \"ok\")
(s/conform (s/and string? #{\"ok\"}) \"bad\")
(s/def ::word (s/nilable (s/and string? #{\"ok\"})))
(s/valid? ::word \"bad\")
(s/conform ::word \"ok\")
(s/conform ::word nil)
(let [x (if (pos? (rand)) \"ok\" 1)] (if (s/valid? ::word x) (count x) (inc x)))
(let [x (if (pos? (rand)) \"ok\" 1)] (if (s/valid? (s/and string? #{\"ok\"}) x) (count x) (inc x)))
(s/valid? (s/nilable keyword?) ::s/invalid)
(s/valid? (s/nilable boolean?) false)")))
  (is (= [[] ["(t/or (s/tuple :text string?) (s/tuple :n int?) :clojure.spec.alpha/invalid)"
              "\"ok\"" "true" "boolean?" "boolean?" "t/unknown" "false" "false" "false"]]
         (predicate-results "(s/conform (s/and (s/or :text string? :n int?) vector?) \"hey\")
(s/conform (s/nonconforming string?) \"ok\")
(s/valid? (s/nilable (s/spec #{:a :b})) :a)
(let [string? (constantly false)] (s/valid? (s/spec string?) \"ok\"))
(s/valid? (s/and string? #(= % \"ok\")) \"wrong\")
(s/conform (s/and (s/conformer str) string?) 42)
(s/valid? (s/nilable (s/and int? pos?)) -1)
(s/valid? (s/and (s/nilable string?) some?) nil)
(s/conform (s/nilable boolean?) false)"))))

(deftest numeric-spec-stages-require-a-prior-number-check
  (is (= [[] ["t/unknown" ":clojure.spec.alpha/invalid" "3" "false" "true" "true"
              "true" "true" "boolean?" "boolean?" "2"]]
         (predicate-results "(s/def ::retries (s/and int? pos?))
(s/conform ::retries 0)
(s/conform ::retries 3)
(s/valid? ::retries nil)
(s/valid? (s/and number? neg?) -0.5)
(s/valid? (s/and number? zero?) -0.0)
(s/valid? (s/and double? NaN?) ##NaN)
(s/valid? (s/and float? infinite?) ##Inf)
(s/valid? (s/and pos? int?) nil)
(s/valid? (s/and (s/nilable int?) pos?) nil)
(let [x (if (pos? (rand)) \"ok\" 1)] (if (s/valid? ::retries x) (inc x) (count x)))"))))

(deftest ordered-spec-alternatives-refine-inputs-and-choose-the-first-tag
  (is (= [[] ["t/unknown" "true" "false" "(s/tuple :word \"hi\")" ":clojure.spec.alpha/invalid"
              ":count" "43" "(s/tuple :special :x)" ":clojure.spec.alpha/invalid" "#{2 \"x\"}"
              "false" "(s/tuple :ok false)"]]
         (predicate-results "(s/def ::data (s/or :word string? :count int?))
(s/valid? ::data 42)
(s/valid? ::data :bad)
(s/conform ::data \"hi\")
(s/conform ::data false)
(first (s/conform ::data 42))
(inc (second (s/conform ::data 42)))
(s/conform (s/or :special #{:x} :normal keyword?) :x)
(s/conform (s/or :n int? :anything any?) ::s/invalid)
(let [x (if (pos? (rand)) :x 1)] (if (s/valid? ::data x) (inc x) (name x)))
(s/invalid? (s/conform ::data 42))
(s/conform (s/or :empty nil? :ok boolean?) false)")))
  (is (= [[] ["t/unknown" "t/unknown" "(s/tuple :kw (s/tuple :x :x))"
              "(s/tuple :kw (s/tuple :other :y))" "(s/tuple :s \"ok\")" ":clojure.spec.alpha/invalid"
              "nil?" "(s/tuple :kw (s/tuple :x :x))" ":x" ":clojure.spec.alpha/invalid"
              "(s/tuple :any \"hi\")" "(s/tuple :tag nil?)" "t/never"
              "(t/or (s/tuple :kw (t/or (s/tuple :x :x) (s/tuple :other keyword?))) (s/tuple :s string?) :clojure.spec.alpha/invalid)"
              "(s/tuple :s \"ok\")" ":clojure.spec.alpha/invalid"]]
         (predicate-results "(s/def ::inner (s/or :x #{:x} :other keyword?))
(s/def ::choice (s/or :kw ::inner :s string?))
(s/conform ::choice :x)
(s/conform ::choice :y)
(s/conform ::choice \"ok\")
(s/conform ::choice 1)
(s/conform (s/nilable ::choice) nil)
(s/conform (s/nilable ::choice) :x)
(s/conform (s/nonconforming ::choice) :x)
(s/conform (s/nonconforming ::choice) false)
(s/conform (s/or :any any? :s string?) \"hi\")
(s/conform (s/or :tag (s/nilable string?) :n int?) nil)
(s/conform (s/or :tag (s/nilable string?) :n int?) (throw (Exception.)))
(s/conform (s/and ::choice vector?) \"hi\")
(s/conform (s/and some? ::choice) \"ok\")
(s/conform (s/and string? ::choice) :x)"))))

(deftest tagged-spec-results-are-callable-map-entries
  (let [entry (s/conform (s/or :num int? :txt string?) 42)]
    (is (= [true true true false :num 42]
           [(map-entry? entry) (vector? entry) (ifn? entry) (fn? entry) (entry 0) (entry 1)])))
  (is (= [[] ["t/unknown" "true" "true" "42" ":num" "true" "43" "false" "true"
              "42" ":num" "false" ":clojure.spec.alpha/invalid"]]
         (predicate-results "(s/def ::v (s/or :num int? :txt string?))
(map-entry? (s/conform ::v 1))
(vector? (s/conform ::v \"x\"))
(val (s/conform ::v 42))
(key (s/conform ::v 42))
(ifn? (s/conform ::v 42))
(let [[tag n] (s/conform ::v 42)] (inc n))
(fn? (s/conform ::v 1))
(s/valid? map-entry? (s/conform ::v 1))
((s/conform ::v 42) 1)
((s/conform ::v 42) 0)
(s/valid? (s/or :tag (s/and int? pos?) :name string?) -2)
(s/conform (s/or :tag (s/and int? pos?) :name string?) -2)"))))

(deftest tuple-validation-checks-vector-size-and-each-position
  (is (= [[] ["t/unknown" "true" "false" "(s/tuple \"a\" 1)" ":clojure.spec.alpha/invalid"
              ":clojure.spec.alpha/invalid" "2" "(s/tuple (s/tuple :num 1) false)" "true"]]
         (predicate-results "(s/def ::pair (s/tuple string? int?))
(s/valid? ::pair [\"a\" 1])
(s/valid? ::pair [1 \"a\"])
(s/conform ::pair [\"a\" 1])
(s/conform ::pair [\"a\"])
(s/conform ::pair (list \"a\" 1))
(inc (second (s/conform ::pair [\"a\" 1])))
(s/conform (s/tuple (s/or :num int? :word string?) boolean?) [1 false])
(s/valid? (s/tuple (s/nilable int?) boolean?) [nil true])")))
  (is (= [[] ["t/unknown" "t/unknown" "t/unknown" ":clojure.spec.alpha/invalid" "false"
              "boolean?" "(s/tuple (s/tuple 42) false)" "(s/tuple nil?)" "#{3 2}"]]
         (predicate-results "(s/def ::pair (s/tuple string? int?))
(defn check-pair {:t/sig '[t/unknown :-> int?]} [v] (if (s/valid? ::pair v) (inc (second v)) 0))
(defn check-result {:t/sig '[t/unknown :-> int?]} [v] (let [p (s/conform ::pair v)] (if (s/invalid? p) 0 (inc (second p)))))
(s/conform (s/tuple any? nil?) [::s/invalid nil])
(s/valid? (s/tuple string? (s/and int? pos?)) [\"x\" 0])
(s/valid? (s/tuple string? pos?) [\"x\" nil])
(s/conform (s/tuple (s/tuple int?) boolean?) [[42] false])
(s/conform (s/tuple (s/nilable (s/or :n int? :s string?))) [nil])
(let [v (if (pos? (rand)) [\"x\" 2] [\"x\" \"ok\"])] (if (s/valid? ::pair v) (inc (second v)) (count (second v))))"))))

(deftest tuple-validation-distinguishes-functions-and-callable-data
  (is (= [[] ["true" "true" "false" "false" "true" "false" "true" "false" "false" "false"]]
         (predicate-results "(s/valid? (s/tuple any? int?) [inc 2])
(s/valid? (s/tuple fn? int?) [inc 2])
(s/valid? (s/tuple coll? int?) [inc 2])
(s/valid? (s/tuple string? int?) [(fn [x] x) 2])
(s/valid? (s/tuple ifn? int?) [:key 2])
(s/valid? (s/tuple fn? int?) [:key 2])
(s/valid? (s/tuple vector? int?) [[] 2])
(s/valid? (s/tuple vector? int?) [inc 2])
(s/valid? (s/tuple map-entry? int?) [inc 2])
(s/valid? (s/tuple integer? int?) [inc 2])"))))

(deftest keys-validation-preserves-present-fields-and-checks-registered-extras
  (is (= [[[11 "TSP2322"]]
          ["t/unknown" "t/unknown" "t/unknown" "t/unknown" "true" "false" "false"
           "false" "true" "false" ":clojure.spec.alpha/invalid" "4" "3" "42" "true" "false" "false"]]
         (predicate-results "(s/def ::name string?)
(s/def ::age (s/and int? pos?))
(s/def ::item (s/or :text string? :num int?))
(s/def ::user (s/keys :req-un [::name] :opt-un [::age ::item]))
(s/valid? ::user {:name \"A\"})
(s/valid? ::user {})
(s/valid? ::user {:name nil})
(s/valid? ::user {:name \"A\" :age 0})
(s/valid? ::user {:name \"A\" :extra false})
(s/valid? ::user {:name \"A\" ::age -1})
(s/conform ::user {})
(inc (:age (s/conform ::user {:name \"A\" :age 3})))
(val (:item (s/conform ::user {:name \"A\" :item 3})))
(:extra (s/conform ::user {:name \"A\" :extra 42}))
(s/valid? (s/keys :req [::age]) {::age 42})
(s/valid? ::user nil)
(s/valid? ::user [])")))
  (is (= [[] ["t/unknown" "t/unknown" "t/unknown" "t/unknown" "true" "true" "false"
              "false" "true" "true" ":s" ":s" "false" "false" "2" "true"]]
         (predicate-results "(s/def ::x int?)
(s/def ::y string?)
(s/def ::z (s/or :n int? :s string?))
(s/def ::xy (s/keys :req-un [(or ::x ::y)] :opt-un [::z]))
(s/valid? ::xy {:x 2})
(s/valid? ::xy {:y \"a\"})
(s/valid? ::xy {:x 2 :y 4})
(s/valid? ::xy {})
(s/valid? (s/keys) {})
(s/valid? (s/keys) {::x 2})
(key (::z (s/conform (s/keys) {::z \"hi\"})))
(key (:z (s/conform ::xy {:x 1 :z \"hi\"})))
(s/valid? (s/keys :opt-un [::z]) {:z ::s/invalid})
(s/valid? (s/keys :req [::x]) {:x 2})
(let [row (if (pos? (rand)) {:x 1} {:x \"hi\"})] (if (s/valid? ::xy row) (inc (:x row)) (count (:x row))))
(s/valid? (s/keys :req-un [::x]) {:x 42 :more inc})"))))

(deftest keys-validation-narrows-unknown-inputs-and-map-alternatives
  (is (= [[] ["t/unknown" "t/unknown" "t/unknown" "t/unknown" "t/unknown" "nil?"
              "(s/tuple :label \"pass\")" "\"hey\"" "boolean?" "false" "t/never" "2"]]
         (predicate-results "(s/def ::word string?)
(s/def ::code (s/or :num int? :label string?))
(s/def ::row (s/keys :req-un [::word] :opt-un [::code]))
(defn parse-word {:t/sig '[t/unknown :-> string?]} [raw] (if (s/valid? ::row raw) (subs (:word raw) 0) \"bad\"))
(defn from-result {:t/sig '[t/unknown :-> string?]} [raw] (let [out (s/conform ::row raw)] (if (s/invalid? out) \"bad\" (subs (:word out) 0))))
(:code (s/conform ::row {:word \"hey\"}))
(:code (s/conform ::row {:word \"hey\" :code \"pass\"}))
(:word (s/conform ::row {:word \"hey\"}))
(s/valid? ::row {:word (if (pos? (rand)) \"ok\" 1)})
(s/valid? ::row {:word \"ok\" :code nil})
(s/conform (s/keys :req-un [::word]) (throw (Exception.)))
(let [r (if (pos? (rand)) {:word \"ok\"} {:word 1})] (if (s/valid? ::row r) (count (:word r)) (inc (:word r))))"))))

(deftest malformed-key-specs-cannot-prove-success-or-crash-checking
  (is (= [[] ["boolean?" "boolean?" "boolean?" "boolean?" "t/unknown"]]
         (predicate-results "(s/valid? (s/keys :req-un [1]) {})
(s/valid? (s/keys :req-un [foo]) {})
(s/valid? (s/keys :req-un [nil]) {})
(s/valid? (s/keys :opt-un [false]) {})
(s/conform (s/keys :opt-un [false]) {})"))))

(deftest literal-assoc-keeps-the-integer-representation
  (is (= [false true]
         (mapv #(int? (:n %)) [(assoc {:n 1} :n 1N) (assoc {:n 1N} :n 1)])))
  (is (= [[] ["t/unknown" "t/unknown" "true" "false" "false" "true" "true"
              "false" "boolean?" "boolean?" "43"]]
         (predicate-results "(s/def ::n int?)
(s/def ::row (s/keys :req-un [::n]))
(s/valid? ::row (assoc {} :n 42))
(s/valid? ::row (assoc {} :n 1N))
(s/valid? ::row (assoc {:n 1} :n 1N))
(s/valid? ::row (assoc {:n 1N} :n 1))
(int? (:n (assoc {} :n 42)))
(int? (:n (assoc {} :n 42N)))
(int? (:n (assoc {} :n (if (pos? (rand)) 42 42N))))
(s/valid? ::row (assoc {} :n (if (pos? (rand)) 42 42N)))
(inc (:n (assoc {} :n 42)))"))))

(deftest collection-specs-preserve-order-and-check-each-element
  (is (= [[] ["t/unknown" "true" "false" "false" "false"
              "(s/coll-of #{1 2} :kind vector? :min-count 2 :max-count 2)" "2" "false"
              "(s/coll-of (t/or (s/tuple :n 1) (s/tuple :s \"ok\")) :kind vector? :min-count 2 :max-count 2)"
              "true" "(s/coll-of #{1 2} :kind set? :min-count 2 :max-count 2)"]]
         (predicate-results "(s/def ::xs (s/coll-of int? :kind vector? :min-count 1))
(s/valid? ::xs [1 2])
(s/valid? ::xs [])
(s/valid? ::xs [1 \"s\"])
(s/valid? ::xs (list 1 2))
(s/conform ::xs [1 2])
(inc (first (s/conform ::xs [1 2])))
(s/valid? (s/coll-of string? :distinct true) [\"a\" \"a\"])
(s/conform (s/coll-of (s/or :n int? :s string?) :into []) [1 \"ok\"])
(s/valid? (s/coll-of number? :count 2) #{1 2})
(s/conform (s/coll-of int? :into #{}) [1 1 2])"))))

(deftest collection-specs-use-bounded-count-and-distinguish-sampling
  (let [spec (s/coll-of int? :count 1)]
    (is (s/valid? spec (map inc [0 1])))
    (is (not (s/valid? spec (list 1 2)))))
  (is (= [[] ["true" "false" "false" "true" "false" "false" "false" "false" "true" "false"
              "(s/coll-of #{1 2} :kind vector? :min-count 2 :max-count 2)" "(s/tuple :n 1)"
              "2" "true" "t/never" "boolean?"]]
         (predicate-results "(s/valid? (s/coll-of int? :count 1) (map inc [0 1]))
(s/valid? (s/coll-of int? :count 1) (list 1 2))
(s/valid? (s/coll-of int? :max-count 1) (map inc [0 1]))
(s/valid? (s/coll-of int? :distinct true) (map inc [0 1]))
(s/valid? (s/coll-of int? :distinct true) (mapv inc [1 1]))
(s/valid? (s/coll-of int?) #{1 \"x\"})
(s/valid? (s/coll-of int? :kind list?) (range 2))
(s/valid? (s/coll-of int? :kind sequential?) #{1 2})
(s/valid? (s/coll-of int? :kind list?) (list 1 2))
(s/valid? (s/coll-of any?) [::s/invalid])
(s/conform (s/coll-of int? :into []) '(1 2))
(first (s/conform (s/coll-of (s/or :n int? :s string?) :into []) [1 \"a\"]))
(count (s/conform (s/coll-of int? :into #{}) [1 1 2]))
(s/valid? (s/coll-of boolean?) [false true])
(s/valid? (s/coll-of int?) (throw (Exception.)))
(s/valid? (s/every int?) [1 \"x\"])"))))

(deftest repeated-validation-observes-the-conformed-collection
  (is (= [[] ["false" "true" "true" "true" "true" "false" "2"]]
         (predicate-results "(s/valid? (s/coll-of int? :count 1) (s/conform (s/coll-of int?) (map inc [0 1])))
(s/valid? (s/coll-of int? :kind list?) (s/conform (s/coll-of int?) (range 2)))
(s/valid? (s/coll-of int? :kind list?) (s/conform (s/coll-of int? :kind sequential?) (seq [1 2])))
(vector? (s/conform (s/coll-of int? :kind sequential?) [1 2]))
(s/valid? (s/coll-of int? :kind vector?) (s/conform (s/coll-of int? :into []) (list 1 2)))
(s/valid? (s/coll-of int? :count 1) (s/conform (s/coll-of int? :count 1) (map inc [0 1])))
(inc (first (s/conform (s/coll-of int?) (map inc [0 1]))))")))
  (is (= [[] ["t/unknown" "t/unknown" "t/unknown" "#{2 1}" "#{2 0}" "false"
              "(s/coll-of (s/tuple :a 42) :kind vector? :min-count 1 :max-count 1)" "true" "false"]]
         (predicate-results "(s/def ::xs (s/coll-of int? :kind vector? :min-count 1))
(defn head-int {:t/sig '[t/unknown :-> int?]} [xs] (if (s/valid? ::xs xs) (inc (first xs)) 0))
(defn conformed {:t/sig '[t/unknown :-> int?]} [xs] (let [v (s/conform ::xs xs)] (if (s/invalid? v) 0 (inc (first v)))))
(let [xs (if (pos? (rand)) [1] [\"x\"])] (if (s/valid? ::xs xs) (inc (first xs)) (count (first xs))))
(let [xs (if (pos? (rand)) [1] [])] (if (s/valid? ::xs xs) (inc (first xs)) (count xs)))
(s/valid? (s/coll-of int? :kind vector?) (map inc [0 1]))
(s/conform (s/coll-of (s/tuple keyword? int?) :into []) {:a 42})
(s/valid? (s/coll-of (s/tuple keyword? int?)) {:a 42})
(s/valid? (s/coll-of int? :distinct true) [1 1N])"))))

(deftest map-of-checks-every-entry-and-preserves-known-keys
  (is (= [[] ["t/unknown" "true" "false" "false" "false" "false" "{:a \"ok\"}"
              "[:string {:min 2, :max 2}]" "{:a (s/tuple :num 1), :b (s/tuple :text \"hey\")}"
              "2" "false" "false"]]
         (predicate-results "(s/def ::labels (s/map-of keyword? string? :min-count 1))
(s/valid? ::labels {:a \"ok\"})
(s/valid? ::labels {})
(s/valid? ::labels {:a 1})
(s/valid? ::labels {\"a\" \"ok\"})
(s/valid? ::labels [])
(s/conform ::labels {:a \"ok\"})
(subs (:a (s/conform ::labels {:a \"ok\"})) 0)
(s/conform (s/map-of keyword? (s/or :text string? :num int?)) {:a 1 :b \"hey\"})
(inc (val (:a (s/conform (s/map-of keyword? (s/or :text string? :num int?)) {:a 1 :b \"hey\"}))))
(s/valid? (s/map-of keyword? any?) {:a ::s/invalid})
(s/valid? (s/map-of keyword? any?) {::s/invalid 1})"))))

(deftest map-of-vector-output-conforms-both-slots
  (let [spec (s/map-of (s/or :word keyword?) int? :into [] :conform-keys false)]
    (is (= [[[:word :a] 1]] (s/conform spec {:a 1}))))
  (is (= [[] ["t/unknown" "t/unknown" "1" "(s/tuple :word :a)" "(s/tuple :word :a)"
              ":a" "1" "false" "true" "(s/tuple :word :a)" "false" "true"
              ":clojure.spec.alpha/invalid" "2"]]
         (predicate-results "(s/def ::k (s/or :word keyword? :label string?))
(s/def ::v (s/or :num int? :text string?))
(:a (s/conform (s/map-of ::k int?) {:a 1}))
(first (first (s/conform (s/map-of ::k int? :into []) {:a 1})))
(first (first (s/conform (s/map-of ::k int? :into [] :conform-keys false) {:a 1})))
(key (first (s/conform (s/map-of keyword? int? :into []) {:a 1})))
(val (first (s/conform (s/map-of keyword? int? :into []) {:a 1})))
(map-entry? (first (s/conform (s/map-of ::k int? :into []) {:a 1})))
(map-entry? (first (s/conform (s/map-of keyword? int? :into []) {:a 1})))
(first (keys (s/conform (s/map-of ::k int? :conform-keys true) {:a 1})))
(s/valid? (s/map-of ::k ::v :count 1) {:a 1 :b \"b\"})
(s/valid? (s/map-of ::k ::v :count 1) {:a 1})
(s/conform (s/map-of ::k ::v :count 1) {})
(let [m (if (pos? (rand)) {:n 1} {:n \"ok\"})] (if (s/valid? (s/map-of keyword? int?) m) (inc (:n m)) (count (:n m))))")))
  (is (= [[] ["t/unknown" "true" "false" "nil?" "boolean?" "t/never"]]
         (predicate-results "(s/def ::v (s/nilable (s/or :n int?)))
(map-entry? (first (s/conform (s/map-of keyword? ::v :into []) {:a nil})))
(map-entry? (first (s/conform (s/map-of keyword? ::v :into []) {:a 1})))
(val (first (s/conform (s/map-of keyword? ::v :into []) {:a nil})))
(map-entry? (first (s/conform (s/map-of keyword? ::v :into []) {:a (if (pos? (rand)) nil 1)})))
(s/valid? (s/map-of keyword? int?) (throw (Exception.)))"))))

(deftest merged-specs-check-the-original-input-and-return-the-last-row
  (is (= [[] ["t/unknown" "t/unknown" "t/unknown" "t/unknown" "t/unknown"
              "true" "false" "false" "false" ":clojure.spec.alpha/invalid"
              "2" ":label" "\"ok\"" "2" "3" "#{2 1}"]]
         (predicate-results "(s/def ::v (s/or :n int? :label string?))
(s/def ::id int?)
(s/def ::payload (s/keys :req-un [::v]))
(s/def ::identity (s/keys :req-un [::id]))
(s/def ::row (s/merge ::identity ::payload))
(s/valid? ::row {:id 1 :v \"ok\"})
(s/valid? ::row {:id 1})
(s/valid? ::row {:v 42})
(s/valid? ::row {:id \"bad\" :v 42})
(s/conform ::row {:id 1})
(inc (:id (s/conform ::row {:id 1 :v \"ok\"})))
(key (:v (s/conform ::row {:id 1 :v \"ok\"})))
(:v (s/conform (s/merge ::payload ::identity) {:id 1 :v \"ok\"}))
(:other (s/conform ::row {:id 1 :v \"ok\" :other 2}))
(inc (val (:v (s/conform (s/merge ::row ::payload) {:id 1 :v 2}))))
(let [r (if (pos? (rand)) {:id 1 :v 3} {:id \"x\" :v 3})] (if (s/valid? ::row r) (inc (:id r)) (count (:id r))))"))))

(deftest integer-range-validation-refines-both-branches
  (is (= [[[17 "TSP2554"]]
          ["t/unknown" "true" "false" "false" "1" ":clojure.spec.alpha/invalid" "true"
           "false" "#{2 1}" "true" "false" "false" "#{2 1}" "true" "false" "boolean?"]]
         (predicate-results "(s/def ::small (s/int-in 0 3))
(s/valid? ::small 1)
(s/valid? ::small 3)
(s/valid? ::small 1N)
(s/conform ::small 1)
(s/conform (s/int-in 0 3) 3)
(s/valid? (s/int-in 0 3) 2)
(s/valid? (s/coll-of ::small) [1 2 3])
(let [n (if (pos? (rand)) 1 \"x\")] (if (s/valid? ::small n) (inc n) (count n)))
(s/int-in-range? 0 3 1)
(s/int-in-range? 0 3 nil)
(s/int-in-range? 0 3 1N)
(let [x (if (pos? (rand)) \"x\" 1) b (s/int-in-range? 0 3 x)] (if b (inc x) (count x)))
(let [lo 0 hi 4] (s/valid? (s/int-in lo hi) 2))
(s/int-in-range? 1 1 1)
(s/int-in-range? 0 1)")))
  (is (= [[] ["t/unknown" "t/unknown" "t/unknown" "true" "false" "true" "false"
              "false" "false" "boolean?" "t/never" "true" "false" "true"]]
         (predicate-results "(def lo 1)
(def hi 5)
(s/def ::amount (s/int-in lo hi))
(s/valid? ::amount 1)
(s/valid? ::amount 5)
(s/valid? (s/int-in lo hi) 2)
(s/int-in-range? lo hi 5)
(let [hi 1] (s/int-in-range? lo hi 1))
(s/valid? (s/and (s/int-in -2 3) pos?) 0)
(s/valid? (s/int-in 0 3) (if (pos? (rand)) 1 1N))
(s/int-in-range? 0 3 (throw (Exception.)))
(s/int-in-range? 0 3 (int 1))
(s/int-in-range? 0 3 2M)
(s/valid? (s/int-in 9223372036854775807 9223372036854775808N) 9223372036854775807)")))
  (is (= [[] ["t/unknown" "boolean?" "boolean?"]]
         (predicate-results "(def hi 4)
(with-redefs [hi 0] (s/valid? (s/int-in 1 hi) 2))
(s/int-in-range? 0 hi 2)"))))

(deftest opted-in-validation-is-nominal-and-follows-the-value
  (let [source "(ns validation (:require [clojure.spec.alpha :as s]))
(s/def ::slug (s/and string? #(boolean (re-matches #\"[a-z]+\" %))))
(s/def ::other (s/and string? #(boolean (re-matches #\"[a-z]+\" %))))
(defn publish {:t/sig '[(t/validated ::slug) :-> string?]} [slug] (subs slug 0))
(defn checked [raw] (when (s/valid? ::slug raw) (let [copy raw] (publish copy))))
(defn checked-otherwise [raw] (if (not (s/valid? ::slug raw)) \"bad\" (publish raw)))
(defn wrong-spec [raw] (when (s/valid? ::other raw) (publish raw)))
(defn unchecked {:t/sig '[string? :-> any?]} [raw] (publish raw))
(defn fake {:t/sig '[string? :-> (t/validated ::slug)]} [raw] raw)
(defn transformed [raw] (when (s/valid? ::slug raw) (publish (str raw \"!\"))))
(defn checked-join [a b condition]
  (let [value (if condition (if (s/valid? ::slug a) a (throw (Exception.)))
                           (if (s/valid? ::slug b) b (throw (Exception.))))]
    (publish value)))
(defn unchecked-join [a] (publish (if (s/valid? ::slug a) a \"fallback\")))
(defn branded {:t/sig '[(t/brand string? ::slug) :-> any?]} [raw] (publish raw))
(defn shadowed [raw]
  (when (s/valid? ::slug raw)
    (let [raw \"new\"] (publish raw))))
(def current (atom \"ready\"))
(defn reread []
  (let [snapshot @current]
    (when (s/valid? ::slug snapshot)
      (reset! current \"NOT A SLUG\")
      (publish snapshot)
      (publish @current))))"
        result (check/check-files [(parse/parse-string "validation.clj" source)]
                                  {:validated-specs #{:validation/slug :validation/other} :brands true
                                   ::check/coverage true})
        issues (:diagnostics result)]
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2322"] [10 "TSP2345"]
            [15 "TSP2345"] [16 "TSP2345"] [19 "TSP2345"] [26 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (some #(contains? (set (:trust %)) :spec-registry) (get-in result [:coverage :expressions])))))

(deftest validation-requires-a-single-visible-immutable-spec
  (let [source "(ns validation (:require [clojure.spec.alpha :as s]))
(s/def ::slug string?)
(s/def ::mutable (s/coll-of string?))
(defn rewrite [] (s/def ::slug keyword?))
(defn validate [x]
  (if (s/valid? ::slug x) :slug
      (if (s/valid? ::mutable x) :mutable
          (when (s/valid? ::missing x) :missing))))"
        issues (:diagnostics (check/check-files [(parse/parse-string "validation.clj" source)]
                                                 {:validated-specs #{:validation/slug :validation/mutable :validation/missing}
                                                  :levels {'TSP260-02 :warning}}))
        validation-issues (filter #(= "TSP260-02" (:code %)) issues)]
    (is (= [#{:redefined-spec} #{:unsupported-validation-type} #{:missing-runtime-spec}]
           (mapv :reasons validation-issues))
        (pr-str issues))
    (is (= [4 3] (keep (comp :row :pos first :related) validation-issues)))))

(deftest validation-strengthens-only-the-same-snapshot-and-stable-map-path
  (let [source "(ns validation (:require [clojure.spec.alpha :as s]))
(s/def ::slug string?)
(s/def ::document (s/keys :opt-un [::slug]))
(defn publish {:t/sig '[(t/validated ::slug) :-> string?]} [slug] (subs slug 0))
(defn prior-alias [value]
  (let [alias value] (when (s/valid? ::slug value) (publish alias))))
(defn stable-field {:t/sig '[::document :-> any?]} [document]
  (when (s/valid? ::slug (:slug document)) (publish (:slug document))))
(defn unstable [state]
  (when (s/valid? ::slug @state) (publish @state)))"
        result (check/check-files [(parse/parse-string "validation.clj" source)]
                                  {:strict-nil true :validated-specs #{:validation/slug}
                                   ::check/capture-refinements true})
        proofs (mapcat :refinements (:types result))]
    (is (= [[10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (some #(and (= :trusted (:proof %)) (= ":validation/slug" (:dependency %)) (= [:slug] (:path %))) proofs))
    (is (not-any? #(= 10 (get-in % [:pos :row])) proofs))))

(deftest runtime-spec-redefinitions-invalidate-aliases-without-poisoning-other-keys
  (let [source "(ns mutable-spec (:require [clojure.spec.alpha :as s]))
(s/def ::changed string?)
(s/def ::alias ::changed)
(s/def ::stable string?)
(defn install! [] (s/def-impl '::changed 'keyword? keyword?))
(defn invalidated [value] (when (s/valid? ::alias value) (subs value 0)))
(defn known [value] (when (s/valid? ::stable value) (subs value 0)))"
        result (check/check-files [(parse/parse-string "mutable_spec.clj" source)]
                                  {:levels {'TSP260-02 :warning} ::check/capture-refinements true})
        issues (filter #(#{6 7} (get-in % [:pos :row])) (:diagnostics result))]
    (is (= [[6 "TSP260-02"] [6 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))
    (is (= 5 (get-in (first issues) [:related 0 :pos :row])))
    (is (some #(and (= :checked (:proof %)) (= 7 (get-in % [:pos :row])))
              (mapcat :refinements (:types result))))))

(deftest nested-registration-invalidates-only-the-executed-key
  (let [run (fn [prefix]
              (let [source (str "(ns registry (:require [clojure.spec.alpha :as s]))
(s/def ::value string?)
(s/def ::stable string?)
(defn install! [] [0 [" prefix "(s/def-impl ::value 'keyword? keyword?)]])
(defn read-value [x] (when (s/valid? ::value x) (subs x 0)))
(defn read-stable [x] (when (s/valid? ::stable x) (subs x 0)))")]
                (check/check-files [(parse/parse-string "registry.clj" source)]
                                   {:levels {'TSP260-02 :warning}})))
        quoted (run "'")
        active (run "")]
    (is (empty? (:diagnostics quoted)))
    (is (= #{:registry/value} (set (keys (get-in active [:env :spec-mutations])))))
    (is (= [[5 "TSP260-02"] [5 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics active))))
    (is (= 4 (get-in active [:diagnostics 0 :related 0 :pos :row])))))

(deftest a-computed-spec-registration-stops-runtime-narrowing
  (let [source "(ns mutable-spec (:require [clojure.spec.alpha :as s]))
(s/def ::value string?)
(defn register! [key] (s/def-impl key 'keyword? keyword?))
(defn unchecked [value] (when (s/valid? ::value value) (subs value 0)))"
        result (check/check-files [(parse/parse-string "mutable_spec.clj" source)]
                                  {:validated-specs #{:mutable-spec/value} :levels {'TSP260-02 :warning}})
        issues (filter #(= 4 (get-in % [:pos :row])) (:diagnostics result))]
    (is (= ["TSP260-02" "TSP210-01"] (mapv :code issues)) (pr-str (:diagnostics result)))
    (is (= #{:computed-spec-key} (:reasons (first issues))))
    (is (= :computed-spec-key (get-in result [:env :validation-specs :mutable-spec/value :reason])))))

(deftest a-first-class-spec-registrar-cannot-establish-validation
  (let [source "(ns mutable-spec (:require [clojure.spec.alpha :as s]))
(s/def ::value string?)
(defn install! [] (let [register s/def-impl] (register ::value 'keyword? keyword?)))
(defn unchecked [value] (when (s/valid? ::value value) (subs value 0)))"
        check-source (fn [text]
                       (check/check-files [(parse/parse-string "mutable_spec.clj" text)]
                                          {:levels {'TSP260-02 :warning}}))
        issues (filter #(= 4 (get-in % [:pos :row])) (:diagnostics (check-source source)))
        quoted (str/replace source
                            "(let [register s/def-impl] (register ::value 'keyword? keyword?))"
                            "(quote s/def-impl)")
        renamed (-> source
                    (str/replace ":as s]" ":as s :refer [def-impl] :rename {def-impl register-spec!}]")
                    (str/replace "register s/def-impl" "register register-spec!"))]
    (is (= ["TSP260-02" "TSP210-01"] (mapv :code issues)) (pr-str issues))
    (is (= #{:computed-spec-key} (:reasons (first issues))))
    (is (= 3 (get-in (first issues) [:related 0 :pos :row])))
    (is (= ["TSP260-02" "TSP210-01"] (mapv :code (:diagnostics (check-source renamed)))))
    (is (empty? (:diagnostics (check-source quoted))))))

(def ^:private api
  (parse/parse-string "api.clj"
                      "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::method #(contains? #{:get :post :put :delete :patch :head} %))
(s/def ::middleware #(or (list? %) (vector? %)))
(s/def ::maybe #(clojure.core/contains? #{nil false :ok} %1))
(s/def ::property (s/or :method ::method :middleware ::middleware))
(s/fdef method :args (s/cat :x ::method) :ret any?)
(defn method [x] x)
(s/fdef middleware :args (s/cat :x ::middleware) :ret any?)
(defn middleware [x] x)"))

(deftest conflicting-key-specs-recover-with-unknown-in-every-file-order
  (let [first-file (parse/parse-string "a.clj" "(ns a (:require [clojure.spec.alpha :as s]))
(s/def :contract/id string?)
(s/def :contract/local string?)
(s/def :contract/local number?)")
        last-file (parse/parse-string "z.clj" "(ns z (:require [clojure.spec.alpha :as s]))
(s/def :contract/id int?)")
        caller (parse/parse-string "caller.clj" "(ns caller)
(defn render {:t/sig '[:contract/id :-> string?]} [id] (subs id 0))
{:contract/id :no-winner :contract/local 1}")
        results (mapv #(check/check-files % {:levels {'TSP120-01 :warning}})
                      [[first-file last-file caller] [last-file caller first-file]])
        issues (:diagnostics (first results))]
    (is (= issues (:diagnostics (second results))))
    (is (= [["a.clj" 4 "TSP120-01"] ["caller.clj" 2 "TSP210-01"] ["z.clj" 2 "TSP722-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= "a.clj" (get-in (last issues) [:related 0 :file])))
    (is (= ["a.clj" "z.clj"]
           (mapv :file (get-in (first results) [:env :specs :contract/id :declarations]))))
    (is (= (t/prim :number) (get-in (first results) [:env :specs :contract/local :type])))
    (is (= t/unknown (get-in (first results) [:env :specs :contract/id :type])))))

(deftest unqualified-key-collisions-are-rejected-before-using-the-shape
  (let [file (parse/parse-string "row.clj" "(ns row (:require [clojure.spec.alpha :as s]))
(s/def :source.a/id string?)
(s/def :source.b/id int?)
(s/def ::bad (s/keys :req-un [:source.a/id :source.b/id]))
(defn read-id {:t/sig '[::bad :-> string?]} [row] (subs (:id row) 0))
(defn other {:t/sig '[(s/keys :opt-un [:source.a/id :source.b/id]) :-> any?]} [row] row)")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[4 "TSP120-02"] [5 "TSP210-01"] [6 "TSP120-02"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest qualified-key-contracts-cite-the-declaration-and-strict-reads-require-evidence
  (let [decl (parse/parse-string "decl.clj" "(ns decl (:require [clojure.spec.alpha :as s]))
(s/def :contract/id string?)
(s/def ::row (s/keys :req [:contract/id]))")
        client (parse/parse-string "client.clj" "(ns client (:require [decl :as decl]))
(defn raw {:t/sig '[t/unknown :-> string?]} [row] (subs (:contract/id row) 0))
(defn typed {:t/sig '[::decl/row :-> string?]} [row] (subs (:contract/id row) 0))
(assoc {} :contract/id 42)
(assoc {} :contract/id \"ok\")")
        default (:diagnostics (check/check-files [decl client] {}))
        strict (:diagnostics (check/check-files [decl client] {:strict true}))]
    (is (= [[4 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) default)) (pr-str default))
    (is (= [[2 "TSP210-01"] [4 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) strict)) (pr-str strict))
    (is (= [["decl.clj" [2 8] "key contract"]]
           (mapv (juxt :file (comp :start :range) :message) (:related (main/diag->json (last strict))))))))

(deftest integer-contracts-accept-arbitrary-precision-across-files
  (let [source (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id integer?)
(s/fdef spec-id :args (s/cat :x ::id) :ret ::id)
(defn spec-id [x] x)
(defn pre-id [{:keys [x]}] {:pre [(integer? x)]} x)
(s/fdef fixed-id :args (s/cat :x int?) :ret int?)
(defn fixed-id [x] x)
(defn impossible [x] {:pre [(integer? x) (string? x)]} x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/spec-id (java.math.BigInteger. \"17\")))
(inc (a/spec-id (clojure.lang.BigInt/fromLong 17)))
(a/spec-id 17)
(a/spec-id 1.5)
(inc (a/pre-id {:x (java.math.BigInteger. \"17\")}))
(a/pre-id {:x :wrong})
(a/pre-id {})
(a/fixed-id (java.math.BigInteger. \"17\"))")
        issues (:diagnostics (check/check-files [source client] {}))]
    (is (= [["api.clj" 8 "TSP114-01"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2322"] ["client.clj" 8 "TSP2741"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [values [(byte 17) (short 17) (int 17) 17 (biginteger 17) (bigint 17) 1.5 17M]]
    (is (= [true true true true true true false false] (mapv integer? values)))
    (is (= [true true true true false false false false] (mapv int? values)))))

(deftest fixed-integer-contracts-check-known-jvm-representations
  (let [source (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::fixed int?)
(s/def ::whole integer?)
(s/fdef fixed :args (s/cat :n ::fixed) :ret ::fixed)
(defn fixed [n] n)
(s/fdef whole :args (s/cat :n ::whole) :ret ::whole)
(defn whole [n] n)
(defn pre-fixed [n] {:pre [(int? n)]} n)
(s/fdef other :args (s/cat) :ret ::fixed)
(defn other [] 5N)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/fixed 5)
(a/fixed 5N)
(a/whole 5N)
(a/pre-fixed 5)
(a/pre-fixed 5N)
(a/fixed (java.math.BigInteger. \"5\"))
(defn ambiguous [flag] (a/fixed (if flag 5 5N)))")
        issues (:diagnostics (check/check-files [source client] {}))]
    (is (= [["api.clj" 10 "TSP2322"] ["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (some-> (last issues) :reasons (contains? :integer-representation))))
  (let [require-fixed (fn [n] {:pre [(int? n)]} n)]
    (is (= 5 (require-fixed 5)))
    (is (thrown? AssertionError (require-fixed 5N))))
  (let [wide (t/prim :int)]
    (is (= wide (t/union t/fixed-integer-type wide) (t/union wide t/fixed-integer-type)))
    (is (= t/fixed-integer-type (t/union t/fixed-integer-type t/fixed-integer-type)))))

(deftest integer-range-specs-check-bounds-and-fixed-precision
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::limit (s/int-in 1 5))
(s/def ::narrow (s/int-in 2 4))
(s/def ::config (s/keys :req-un [::limit]))
(s/fdef read-limit :args (s/cat :input ::config) :ret ::limit)
(defn read-limit [{:keys [limit]}] limit)
(s/fdef narrow :args (s/cat :n ::narrow) :ret ::limit)
(defn narrow [n] n)
(s/fdef broken :args (s/cat) :ret ::limit)
(defn broken [] 5)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/read-limit {:limit 1}))
(inc (a/read-limit {:limit 4}))
(inc (a/narrow 3))
(a/read-limit {:limit 0})
(a/read-limit {:limit 5})
(a/read-limit {:limit 2N})
(a/narrow 4)")
        diagnostics (:diagnostics (check/check-files [api client] {}))
        range-spec (s/int-in 1 5)]
    (is (= [["api.clj" 10 "TSP2322"] ["client.clj" 5 "TSP2322"] ["client.clj" 6 "TSP2322"]
            ["client.clj" 7 "TSP2322"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(re-find #"s/int-in" (:message %)) diagnostics))
    (is (= [true true false false false false]
           (mapv #(s/valid? range-spec %) [1 4 0 5 2N 2.0])))))

(deftest spec-conjunction-intersects-named-and-inline-integer-ranges
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::short (s/int-in 1 6))
(s/def ::limit (s/and integer? ::short (s/int-in 3 8)))
(s/def ::body (s/keys :req-un [::limit]))
(s/fdef accept :args (s/cat :body ::body) :ret ::limit)
(defn accept [{:keys [limit]}] limit)
(s/def ::empty (s/and (s/int-in 1 2) (s/int-in 2 3)))
(s/fdef impossible :args (s/cat :value ::empty) :ret any?)
(defn impossible [value] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/accept {:limit 3}))
(inc (a/accept {:limit 5}))
(a/accept {:limit 2})
(a/accept {:limit 6})
(a/accept {:limit 4N})
(a/impossible 1)")
        diagnostics (:diagnostics (check/check-files [api client] {}))
        runtime-range (s/and integer? (s/int-in 1 6) (s/int-in 3 8))]
    (is (= [["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2322"]
            ["client.clj" 6 "TSP2322"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [false true true false false]
           (mapv #(s/valid? runtime-range %) [2 3 5 6 4N])))))

(deftest every-pred-spec-reuses-known-predicate-constraints
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id (every-pred number? pos-int?))
(s/def ::body (s/keys :req-un [::id]))
(s/fdef accept :args (s/cat :body ::body) :ret int?)
(defn accept [{:keys [id]}] id)
(s/fdef wrong :args (s/cat) :ret ::id)
(defn wrong [] 0)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/accept {:id 2}))
(a/accept {:id 0})
(a/accept {:id -2})
(a/accept {:id 2N})")
        diagnostics (:diagnostics (check/check-files [api client] {}))
        runtime-predicate (every-pred number? pos-int?)]
    (is (= [["api.clj" 7 "TSP2322"] ["client.clj" 3 "TSP2322"]
            ["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [true false false false]
           (mapv #(s/valid? runtime-predicate %) [2 0 -2 2N])))
    (is (= t/unknown
           (t/parse-type {:spec? true :defined-symbols #{'every-pred} :fail (constantly nil)}
                         '(every-pred number? pos-int?))))))

(deftest some-fn-spec-unions-truthy-predicate-alternatives
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::tag (some-fn string? #{:auto false nil}))
(s/fdef use-tag :args (s/cat :data (s/tuple ::tag int?)) :ret int?)
(defn use-tag [[tag n]] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/use-tag [\"custom\" 2]))
(inc (a/use-tag [:auto 2]))
(a/use-tag [false 2])
(a/use-tag [nil 2])
(a/use-tag [:wrong 2])")
        diagnostics (:diagnostics (check/check-files [api client] {}))
        runtime-predicate (some-fn string? #{:auto false nil})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [true true false false false]
           (mapv #(s/valid? runtime-predicate %) ["custom" :auto false nil :wrong])))))

(deftest some-fn-spec-reads-quoted-symbol-sets
  (let [source (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::status (some-fn string? '#{open closed false nil}))
(s/def ::alternate (some-fn string? #{'open 'closed}))
(s/def ::nested (s/or :state ::status :number int?))
(s/fdef render :args (s/cat :pair (s/tuple ::status int?)) :ret string?)
(defn render [[status n]] (str (name status) n))
(s/fdef alt :args (s/cat :status ::alternate) :ret string?)
(defn alt [status] (name status))
(def configured 'open)
(s/def ::dynamic (some-fn string? #{configured}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render [\"custom\" 1])
(a/render ['open 2])
(a/render ['typo 3])
(a/render [false 4])
(a/render [nil 5])
(a/alt 'closed)
(a/alt :closed)")
        {:keys [diagnostics env]} (check/check-files [source client] {})
        nested (conform/tagged-result env nil :api/nested)
        state (some #(when (= :state (get-in % [:items 0 :val])) (get-in % [:items 1]))
                    (t/members env nested))]
    (is (= [["api.clj" 10 "TSP9002"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (t/sub? env (t/lit 'open) state))
    (is (= :mismatch (:status (t/sub-result env (t/lit 'typo) state)))))
  (let [predicate (some-fn string? '#{open closed false nil})]
    (is (= [true true true false false false]
           (mapv #(s/valid? predicate %) ["custom" 'open 'closed 'typo false nil])))))

(deftest spec-integer-parity-predicates-check-tuple-elements
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::even (s/and pos-int? even?))
(s/def ::odd #(and (integer? %) (odd? %)))
(s/def ::pair (s/tuple ::even ::odd))
(s/fdef use-pair :args (s/cat :pair ::pair) :ret integer?)
(defn use-pair [[even odd]] (+ even odd))
(s/fdef incorrect :args (s/cat) :ret ::even)
(defn incorrect [] 3)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/use-pair [2 3]))
(inc (a/use-pair [4 3N]))
(a/use-pair [3 3])
(a/use-pair [2 4])
(a/use-pair [0 3])
(a/use-pair [2 3.0])")
        diagnostics (:diagnostics (check/check-files [api client] {}))
        runtime-pair (s/tuple (s/and pos-int? even?) #(and (integer? %) (odd? %)))]
    (is (= [["api.clj" 8 "TSP2322"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [true true false false false false]
           (mapv #(s/valid? runtime-pair %) [[2 3] [4 3N] [3 3] [2 4] [0 3] [2 3.0]])))))

(deftest spec-seq-and-not-empty-refine-known-collection-inputs
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::vector (s/and vector? seq))
(s/def ::labels (s/and (s/coll-of string? :kind vector?) not-empty))
(s/def ::input (s/keys :req-un [::vector ::labels]))
(s/fdef read-entry :args (s/cat :input ::input) :ret string?)
(defn read-entry [{:keys [vector labels]}] (first labels))
(s/fdef wrong :args (s/cat) :ret ::vector)
(defn wrong [] [])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/read-entry {:vector [1] :labels [\"text\"]}) 0)
(a/read-entry {:vector [] :labels [\"text\"]})
(a/read-entry {:vector [1] :labels []})
(a/read-entry {:vector [1] :labels [42]})")
        issues (:diagnostics (check/check-files [api client] {}))
        nonempty-vector (s/and vector? seq)
        nonempty-texts (s/and (s/coll-of string? :kind vector?) not-empty)]
    (is (= [["api.clj" 8 "TSP330-01"] ["client.clj" 3 "TSP2322"]
            ["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= [false true false] (mapv #(s/valid? nonempty-vector %) [[] [1] nil])))
    (is (= [false true false] (mapv #(s/valid? nonempty-texts %) [[] ["text"] [1]])))))

(deftest spec-validation-keeps-an-already-narrower-type
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::broad (s/int-in 1 10))
(s/def ::narrow (s/int-in 3 5))
(s/fdef keep-range :args (s/cat :x ::narrow) :ret ::narrow)
(defn keep-range [x]
  (if (s/valid? ::broad x) x (throw (Exception. \"invalid\"))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/keep-range 3))
(inc (a/keep-range 4))
(a/keep-range 5)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= [true true false] (mapv #(s/valid? (s/int-in 3 5) %) [3 4 5])))))

(deftest spec-validation-refines-a-stable-map-field
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::limit (s/int-in 1 5))
(s/fdef use-limit :args (s/cat :limit ::limit) :ret int?)
(defn use-limit [limit] limit)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/def ::candidate (s/nilable integer?))
(s/def ::input (s/keys :req-un [::candidate]))
(s/fdef checked :args (s/cat :m ::input) :ret (s/nilable int?))
(defn checked [m]
  (when (s/valid? ::a/limit (:candidate m)) (a/use-limit (:candidate m))))
(s/fdef unchecked :args (s/cat :m ::input) :ret int?)
(defn unchecked [m] (a/use-limit (:candidate m)))
(checked {:candidate 3})
(checked {:candidate 7})
(checked {:candidate nil})")
        issues (:diagnostics (check/check-files [api client] {}))
        limits (s/int-in 1 5)
        validated (fn [m] (when (s/valid? limits (:candidate m)) (:candidate m)))]
    (is (= [["client.clj" 8 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= [3 nil nil] (mapv validated [{:candidate 3} {:candidate 7} {:candidate nil}])))))

(deftest spec-predicate-types-agree-with-runtime-on-known-values
  (let [cases (concat
               (for [value [:get :post :put :delete :patch :head :trace "get" nil false]]
                 ["method" (pr-str value) (s/valid? ::http-method value)])
               (for [[form value] [["()" '()]
                                   ["'(:auth)" '(:auth)]
                                   ["(list :auth)" (list :auth)]
                                   ["[]" []]
                                   ["[:auth]" [:auth]]
                                   ["{:a 1}" {:a 1}]
                                   ["#{:auth}" #{:auth}]
                                   ["nil" nil]
                                   ["(clojure.lang.Cons. :auth '(:more))" (cons :auth '(:more))]]]
                 ["middleware" form (s/valid? ::middleware value)]))
        client (parse/parse-string "client.clj"
                                   (str "(ns client (:require [api :as api]))\n"
                                        (apply str (for [[method form] cases]
                                                     (str "(api/" method " " form ")\n")))))
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (keep-indexed (fn [i [_ _ valid?]] (when-not valid? [(+ i 2) "TSP2345"])) cases)
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))))

(deftest symbol-set-specs-check-membership-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::command '#{start stop})
(s/def ::second-command #{'pause 'resume})
(defn execute [command] (name command))
(defn execute-second [command] (name command))
(s/fdef execute :args (s/cat :command ::command) :ret string?)
(s/fdef execute-second :args (s/cat :command ::second-command) :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/execute 'start) 0)
(a/execute 'suspend)
(a/execute :stop)
(a/execute-second 'pause)
(a/execute-second 'stop)")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (s/valid? '#{start stop} 'start))
  (is (s/valid? #{'pause 'resume} 'pause))
  (is (not (s/valid? '#{start stop} :start)))
  (let [source (parse/parse-string "dynamic.clj" "(ns dynamic (:require [clojure.spec.alpha :as s]))
(def value 'start)
(s/def ::command #{value 'stop})")]
    (is (= ["TSP9002"] (mapv :code (:diagnostics (check/check-files [source] {})))))))

(deftest contains-predicate-checks-quoted-symbol-membership
  (let [source (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::state #(contains? '#{start stop false nil} %))
(s/def ::command (fn [x] (contains? #{'pause 'resume} x)))
(s/fdef launch :args (s/cat :state ::state) :ret ::state)
(s/fdef control :args (s/cat :command ::command) :ret ::command)
(defn launch [state] state)
(defn control [command] command)
(s/def ::reader-generated #(contains? '#{%} %))
(s/def ::double-quoted (fn [x] (contains? '#{'pause} x)))
(def computed 'pause)
(s/def ::dynamic #(contains? #{computed 'resume} %))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/launch 'start)
(a/launch false)
(a/launch nil)
(a/launch 'typo)
(a/control 'resume)
(a/control :resume)")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 8 "TSP9002"] ["api.clj" 9 "TSP9002"] ["api.clj" 11 "TSP9002"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= [true true true false]
         (mapv #(s/valid? (fn [x] (contains? '#{start stop false nil} x)) %)
               ['start false nil 'typo])))
  (is (= [true false]
         (mapv #(s/valid? (fn [x] (contains? #{'pause 'resume} x)) %) ['resume :resume]))))

(deftest sampled-spec-validation-asserts-the-collection-kind
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/every-kv keyword? string? :kind map?))
(s/def ::outer (s/keys :req-un [::labels]))
(s/def ::items (s/every string? :kind vector?))
(defn direct [value] (when (s/valid? ::labels value) (subs (get value :title \"fallback\") 0)))
(defn nested [value] (when (s/valid? ::outer value) (subs (get-in value [:labels :title] \"fallback\") 0)))
(defn vector-label [value] (when (s/valid? ::items value) (subs (get value 1 \"fallback\") 0)))
(defn labels? [value] (s/valid? ::labels value))
(defn guarded [value] (when (labels? value) (subs (get value :title \"fallback\") 0)))
(defn with-pre [value] {:pre [(s/valid? ::labels value)]} (subs (get value :title \"fallback\") 0))
(s/fdef declared :args (s/cat :value ::labels) :ret string?)
(defn declared [value] (subs (get value :title \"fallback\") 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/declared {:title \"ready\"})
(a/declared {:title 42})
(a/with-pre (array-map :seed \"ready\" :title 42))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= (conj (mapv #(vector "api.clj" % "TSP210-01") [5 6 7 9 10])
                 ["client.clj" 3 "TSP2345"])
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [spec (s/every-kv keyword? string? :kind map?)
        values (array-map :seed "ready" :title 42)]
    (binding [s/*coll-check-limit* 1]
      (is (s/valid? spec values))
      (is (thrown? ClassCastException
                   (when (s/valid? spec values) (subs (:title values) 0)))))))

(deftest every-kv-preserves-entry-shapes-with-and-without-map-kind
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/every-kv keyword? string? :kind map?))
(s/def ::entries (s/every-kv keyword? string?))
(s/fdef title :args (s/cat :labels ::labels) :ret string?)
(s/fdef total :args (s/cat :entries ::entries) :ret int?)
(defn title [labels] (subs (get labels :title \"fallback\") 0))
(defn total [entries] (count entries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/title {:title \"ready\"})
(a/title {:title 7})
(a/title {\"title\" \"ready\"})
(a/title [[:title \"ready\"]])
(a/total {:title \"ready\"})
(a/total [[:title \"ready\"]])
(a/total [[:title 7]])")
        {:keys [env diagnostics]} (check/check-files [client api] {})]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [3 4 5 8])
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(-> (get-in env [:specs % :type]) meta ::t/unchecked-contract)
                [:api/labels :api/entries])))
  (let [spec (s/every-kv keyword? string?)]
    (is (s/valid? spec [[:title "ready"]]))
    (is (not (s/valid? spec [[:title 7]])))
    (is (binding [s/*coll-check-limit* 1]
          (s/valid? spec (array-map :checked "ready" :unchecked 7))))))

(deftest literal-first-equality-in-spec-predicates
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::mode (some-fn qualified-keyword? #(= :default %)))
(s/def ::label (fn [value] (clojure.core/= \"ready\" value)))
(s/def ::choice (fn [value] (= 'pause value)))
(s/def ::reversed #(= % :default))
(s/def ::reader-symbol #(= '% %))
(s/def ::off #(= false %))
(s/def ::nil-only #(= nil %))
(s/fdef mode :args (s/cat :value ::mode) :ret ::mode)
(s/fdef label :args (s/cat :value ::label) :ret ::label)
(s/fdef choice :args (s/cat :value ::choice) :ret ::choice)
(s/fdef off :args (s/cat :value ::off) :ret ::off)
(s/fdef nil-only :args (s/cat :value ::nil-only) :ret ::nil-only)
(defn mode [value] value)
(defn label [value] value)
(defn choice [value] value)
(defn off [value] value)
(defn nil-only [value] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/mode :default)
(a/mode :domain/ready)
(a/mode :different)
(a/label \"ready\")
(a/label \"wrong\")
(a/choice 'pause)
(a/choice :pause)
(a/off false)
(a/off nil)
(a/nil-only nil)
(a/nil-only false)")
        diagnostics (:diagnostics (check/check-files [api client] {}))]
    (is (= (into [["api.clj" 5 "TSP9002"] ["api.clj" 6 "TSP9002"]]
                 (map #(vector "client.clj" % "TSP2345") [4 6 8 10 12]))
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [custom (proxy [Object] [] (equals [other] (= :default other)))]
    (is (s/valid? #(= % :default) custom))
    (is (not (s/valid? #(= :default %) custom)))
    (is (not (s/valid? #(= '% %) '%)))))

(deftest invoked-sets-in-unary-specs-retain-truthy-members
  (let [states (parse/parse-string "states.clj" "(ns states) (def allowed #{:ready :done false nil})")
        api (parse/parse-string "api.clj" "(ns api (:require [states :as st :refer [allowed]] [clojure.spec.alpha :as s]))
(s/def ::state #(st/allowed %))
(s/def ::label (fn [value] (#{\"go\" \"stop\" false nil} value)))
(s/def ::unqualified (fn [value] (allowed value)))
(s/def ::shadowed (fn [allowed] (allowed allowed)))
(s/fdef start :args (s/cat :state ::state) :ret ::state)
(s/fdef mark :args (s/cat :label ::label) :ret ::label)
(s/fdef run :args (s/cat :state ::unqualified) :ret ::unqualified)
(defn start [state] state)
(defn mark [label] label)
(defn run [state] state)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/start :ready)
(a/start false)
(a/start nil)
(a/start :skip)
(a/mark \"go\")
(a/mark \"retry\")
(a/run :done)
(a/run false)")
        issues (:diagnostics (check/check-files [client api states] {}))]
    (is (= (into [["api.clj" 5 "TSP9002"]] (map #(vector "client.clj" % "TSP2345") [3 4 5 7 9]))
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [allowed #{:ready :done false nil}]
    (is (= [true true false false false]
           (mapv #(s/valid? (fn [x] (allowed x)) %) [:ready :done false nil :skip]))))
  (is (= [true true false false false]
         (mapv #(s/valid? (fn [x] (#{"go" "stop" false nil} x)) %) ["go" "stop" false nil "retry"]))))

(deftest preserves-literal-sets-and-conformed-payload-types
  (let [env (:env (check/check-files [api] {}))
        maybe (t/ref-t :api/maybe)
        conform-type (conform/tagged-result env nil :api/property)
        methods (some (fn [branch]
                        (when (= :method (get-in branch [:items 0 :val]))
                          (get-in branch [:items 1])))
                      (t/members env conform-type))]
    (is (every? #(t/sub? env % maybe) [t/nil-t (t/lit false) (t/lit :ok)]))
    (is (= :mismatch (:status (t/sub-result env (t/lit true) maybe))))
    (is (= :proved (:status (t/sub-result env (t/lit :get) methods))))
    (is (= :mismatch (:status (t/sub-result env (t/lit :trace) methods))))))

(deftest leaves-unresolved-and-shadowed-predicates-opaque
  (let [source (parse/parse-string "schema.clj"
                                   "(ns schema (:require [clojure.spec.alpha :as s]))
(s/def ::local #(contains? #{:ok} %))
(s/def ::dynamic-set #(clojure.core/contains? #{status} %))
(s/def ::other-argument #(clojure.core/contains? #{:ok} %2))
(s/def ::parameter-call (fn [vector?] (vector? vector?)))
(s/def ::mixed #(or (list? %) (custom-predicate %)))
(s/def ::not-the-argument (fn [x] (instance? String value)))
(s/def ::protocol #(vector? %))
(s/def ::hinted (fn [^long x] (clojure.core/contains? #{:ok} x)))
(s/def ::qualified (clojure.core/fn [x] (clojure.core/contains? #{:ok} x)))")
        defs (parse/parse-string "predicates.clj"
                                 "(ns schema)
(defn contains? [_ _] true)
(defprotocol Custom (vector? [x]))")
        excluded (parse/parse-string "excluded.clj"
                                     "(ns excluded (:refer-clojure :exclude [contains?])
                                         (:require [clojure.spec.alpha :as s]))
(s/def ::value #(contains? #{:ok} %))")
        result (check/check-files [source excluded defs] {})
        issues (:diagnostics result)]
    (is (= (into [["excluded.clj" 3 "TSP9002"]]
                 (map #(vector "schema.clj" % "TSP9002") (range 2 10)))
           (mapv (juxt :file (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= #{:ok} (into #{} (map :val) (t/members (:env result) (t/ref-t :schema/qualified)))))))

(deftest spec-predicates-resolve-through-namespace-mappings
  (let [custom (parse/parse-string "custom.clj"
                                  "(ns custom (:refer-clojure :exclude [string?]))
(defn string? [x] (keyword? x))")
        api (parse/parse-string "api.clj"
                               "(ns api (:refer-clojure :rename {string? text?})
  (:require [clojure.spec.alpha :as sp] [custom :refer [string?]]))
(sp/def ::category string?)
(sp/def ::title text?)
(sp/def ::summary #(text? %))
(sp/def ::entry (sp/keys :req-un [::title]))
(sp/fdef category :args (sp/cat :x ::category) :ret any?)
(sp/fdef entry :args (sp/cat :x ::entry :summary ::summary) :ret any?)
(defn category [x] x)
(defn entry [x summary] x)
(defn explicit {:t/sig '[string? :-> string?]} [x] x)
(sp/def ::tagged (sp/or :text text? :other string?))")
        client (parse/parse-string "client.clj"
                                  "(ns client (:require [api :as a]))
(a/category :valid)
(a/entry {:title \"valid\"} \"summary\")
(a/entry {:title 42} \"summary\")
(a/entry {:title \"valid\"} 42)
(a/explicit \"valid\")
(a/explicit :wrong)")
        {:keys [diagnostics env]} (check/check-files [client api custom] {})
        output (conform/tagged-result env nil :api/tagged)
        payloads (into {} (keep (fn [part]
                                 (when-let [[tag payload] (:items part)]
                                   [(:val tag) payload]))) (t/members env output))]
    (is (= [["api.clj" 3 "TSP9002"] ["api.clj" 12 "TSP9002"]
            ["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= {:text (t/prim :string) :other t/unknown} payloads))))

(deftest boolean-literal-predicates-check-spec-fields-and-returns
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::enabled true?)
(s/def ::preview #(clojure.core/false? %))
(s/def ::config (s/keys :req-un [::enabled ::preview]))
(s/fdef start :args (s/cat :config ::config) :ret true?)
(defn start [{:keys [enabled]}] enabled)
(s/fdef stop :args (s/cat) :ret false?)
(defn stop [] true)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/start {:enabled true :preview false})
(api/start {:enabled false :preview false})
(api/start {:enabled true :preview true})
(api/start {:enabled :yes :preview false})")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 8 "TSP2322"] ["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2322"]
            ["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest boolean-coercion-supplies-a-boolean-to-spec-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef enabled? :args (s/cat :value any?) :ret boolean?)
(defn enabled? [value] (boolean value))
(s/fdef label :args (s/cat :enabled boolean?) :ret string?)
(defn label [enabled] (if enabled \"yes\" \"no\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label (boolean :enabled))
(a/label (apply boolean [nil]))
(boolean)
(inc (boolean :enabled))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2554"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= [false false true true] (mapv boolean [nil false 0 :enabled])))))

(deftest literal-spec-sets-use-the-members-truthiness
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::mode #{nil false :auto})
(s/def ::none #{})
(s/def ::tagged (s/or :mode ::mode :count int?))
(s/fdef select-mode :args (s/cat :mode ::mode) :ret ::mode)
(s/fdef reject :args (s/cat :value ::none) :ret any?)
(defn select-mode [mode] mode)
(defn reject [value] value)
(defn literal-type-only {:t/sig '[#{false} :-> #{false}]} [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/select-mode nil)
(a/select-mode false)
(a/select-mode :auto)
(a/select-mode true)
(a/reject :auto)
(a/literal-type-only false)
(a/literal-type-only true)")
        {:keys [diagnostics env]} (check/check-files [client api] {})
        conformed (t/members env (conform/tagged-result env nil :api/tagged))]
    (is (= [["client.clj" 2 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= (t/lit :auto)
           (some #(when (= :mode (get-in % [:items 0 :val])) (get-in % [:items 1])) conformed)))
    (is (= [false false true false] (mapv #(s/valid? #{nil false :auto} %) [nil false :auto true])))
    (is (not (s/valid? #{} :auto)))))

(deftest spec-and-narrows-through-value-preserving-predicates
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::count (s/and number? int? pos?))
(s/def ::label (s/and some? string?))
(s/def ::converted (s/and number? (s/conformer str) string?))
(s/def ::tagged (s/and (s/or :number int? :text string?) vector?))
(s/fdef show :args (s/cat :n ::count :label ::label) :ret string?)
(s/fdef convert :args (s/cat :x ::converted) :ret any?)
(s/fdef tag :args (s/cat :x ::tagged) :ret any?)
(defn show [n label] (subs label n))
(defn convert [x] x)
(defn tag [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/show 1 \"text\")
(a/show 1.5 \"text\")
(a/show 1 :wrong)
(a/show 1 nil)
(a/convert 1.5)
(a/convert \"text\")
(a/tag 1)
(a/tag \"text\")
(a/tag :wrong)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (s/valid? (s/and number? (s/conformer str) string?) 1.5))
    (is (s/valid? (s/and (s/or :number int? :text string?) vector?) 1))))

(deftest jvm-value-predicates-preserve-tuple-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::delimiter #(char? %))
(s/def ::payload bytes?)
(s/def ::kind class?)
(s/fdef describe :args (s/cat :value (s/tuple ::delimiter ::payload ::kind)) :ret string?)
(defn describe [[^Character delimiter ^bytes payload ^Class kind]]
  (str (.charValue delimiter) (alength payload) (.getName kind)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.net URI]))
(a/describe [\\: (byte-array [1 2]) String])
(a/describe [\\: (byte-array [1 2]) URI])
(a/describe [\":\" (byte-array [1 2]) String])
(a/describe [\\: (int-array [1 2]) String])
(a/describe [\\: (byte-array [1 2]) \"String\"])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (s/valid? (s/tuple char? bytes? class?) [\: (byte-array [1]) java.net.URI]))
  (is (not (s/valid? (s/tuple char? bytes? class?) [\: (int-array [1]) java.net.URI]))))

(deftest instance-predicates-resolve-core-vars-and-respect-shadowing
  (let [api (parse/parse-string "api.clj" "(ns api (:refer-clojure :rename {instance? is-instance? partial bind-first})
  (:require [clojure.spec.alpha :as s]))
(defn instance? [_ value] (string? value))
(s/def ::file (bind-first is-instance? java.io.File))
(s/def ::custom (bind-first instance? java.io.File))
(s/def ::object (clojure.core/partial clojure.core/instance? Object))
(s/def ::shadow (fn [String] (is-instance? String String)))
(s/def ::wrong-arity (bind-first is-instance? java.io.File :extra))
(s/fdef file :args (s/cat :value ::file) :ret any?)
(s/fdef custom :args (s/cat :value ::custom) :ret any?)
(s/fdef present :args (s/cat :value ::object) :ret any?)
(defn file [x] x)
(defn custom [x] x)
(defn present [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/file (java.io.File. \"test\"))
(a/file \"not a file\")
(a/custom \"text\")
(a/present false)
(a/present nil)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP9002"] ["api.clj" 7 "TSP9002"] ["api.clj" 8 "TSP9002"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest predicate-conjunctions-retain-known-input-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label #(and (string? %) (< (count %) 8)))
(s/def ::count (fn [n] (and (number? n) (int? n) (pos? n))))
(s/fdef render :args (s/cat :label ::label :count ::count) :ret string?)
(defn render [label count] (str (subs label 0) count))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render \"valid\" 2)
(a/render :wrong 2)
(a/render \"valid\" 2.5)
(a/render \"valid\" 0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 2 "TSP9002"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"\(< \(count %\) 8\)" (:message (first issues))))
    (is (re-find #"0 is not assignable to :api/count \(\(s/and int\? pos\?\)\)" (:message (last issues)))))
  (let [short-text #(and (string? %) (< (count %) 8))]
    (is (= [true false false]
           (mapv #(s/valid? short-text %) ["valid" :wrong "longer-than-limit"])))))

(deftest spec-and-narrows-named-value-preserving-contracts
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [clojure.spec.alpha :as spec]))
(spec/def ::maybe-title (spec/nilable string?))
(spec/def ::alias ::maybe-title)
(spec/def ::tagged (spec/or :number int? :text string?))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [schema :as schema]))
(s/def ::title (s/and ::schema/alias some?))
(s/def ::entry (s/and ::schema/tagged vector?))
(s/fdef title :args (s/cat :x ::title) :ret string?)
(s/fdef entry :args (s/cat :x ::entry) :ret any?)
(defn title [x] (subs x 0))
(defn entry [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/title \"hello\")
(a/title nil)
(a/title 42)
(a/entry 1)
(a/entry \"text\")")
        {:keys [env diagnostics]} (check/check-files [client api schema] {})
        signature (get-in env [:vars 'api/title :type])
        dependencies (contracts/dependency-paths (:specs env) signature)]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [:api/title :schema/alias :schema/maybe-title]
           (get dependencies :schema/maybe-title)))))

(deftest unary-spec-predicates-share-direct-core-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.core :as c]))
(s/def ::price #(c/decimal? %))
(s/def ::identifier (fn [x] (qualified-keyword? x)))
(s/def ::ratios (s/coll-of #(ratio? %) :kind vector?))
(s/def ::deferred (s/nilable #(delay? %)))
(s/fdef price :args (s/cat :x ::price) :ret ::price)
(defn price [x] x)
(s/fdef identifier :args (s/cat :x ::identifier) :ret ::identifier)
(defn identifier [x] x)
(s/fdef ratios :args (s/cat :x ::ratios))
(defn ratios [x] x)
(s/fdef deferred :args (s/cat :x ::deferred))
(defn deferred [x] x)")
        shadow (parse/parse-string "shadow.clj"
                 "(ns shadow (:refer-clojure :exclude [decimal?]) (:require [clojure.spec.alpha :as s]))
(defn decimal? [value] (keyword? value))
(s/def ::custom #(decimal? %))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/price 1.25M)
(a/price 1.25)
(a/identifier :shop/item)
(a/identifier :item)
(a/ratios [1/2 2/3])
(a/ratios [1])
(a/deferred nil)
(a/deferred (delay 7))
(a/deferred 7)")
        issues (:diagnostics (check/check-files [client api shadow] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 10 "TSP2345"] ["shadow.clj" 3 "TSP9002"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-literal-set-vars-distinguish-lookup-from-membership
  (let [options (parse/parse-string "options.clj" "(ns options)
(def states #{:idle :ready false nil 'sleep})
(def ^:dynamic *mutable* #{:ready})
(def overridden #{:ready})")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [options :as o :refer [states]]))
(s/def ::lookup states)
(s/def ::membership #(contains? o/states %))
(s/def ::alternative (some-fn o/states string?))
(s/def ::mutable o/*mutable*)
(s/def ::overridden o/overridden)
(s/def ::shadow (fn [states] (contains? states states)))
(s/fdef lookup :args (s/cat :state ::lookup))
(defn lookup [state] state)
(s/fdef membership :args (s/cat :state ::membership))
(defn membership [state] state)
(s/fdef alternative :args (s/cat :state ::alternative))
(defn alternative [state] state)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [options :as o]))
(a/lookup :ready)
(a/lookup 'sleep)
(a/lookup false)
(a/lookup nil)
(a/lookup :pending)
(a/membership :idle)
(a/membership false)
(a/membership nil)
(a/membership :pending)
(a/alternative \"custom\")
(a/alternative :idle)
(a/alternative nil)
(with-redefs [o/overridden #{:pending}] :done)")
        issues (:diagnostics (check/check-files [client options api] {}))]
    (is (= [["api.clj" 5 "TSP9002"] ["api.clj" 6 "TSP9002"] ["api.clj" 7 "TSP9002"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 13 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-var-can-hold-a-finite-set-from-hash-set
  (let [options (parse/parse-string "options.clj" "(ns options (:refer-clojure :rename {hash-set enum-set}))
(def flags (enum-set :ready false nil))
(defonce modes (clojure.core/hash-set 'start (quote stop)))
(def ^:dynamic *dynamic* (enum-set :ready))
(def replaced (enum-set :ready))
(defn replace! [] (alter-var-root #'replaced (constantly #{:waiting})))
(def numeric (enum-set 1))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [options :as o]))
(s/def ::flag o/flags)
(s/def ::present #(contains? o/flags %))
(s/def ::mode o/modes)
(s/def ::dynamic o/*dynamic*)
(s/def ::replaced o/replaced)
(s/def ::numeric o/numeric)
(s/fdef start :args (s/cat :flag ::flag :present ::present :mode ::mode))
(defn start [flag present mode] [flag present mode])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/start :ready false 'start)
(a/start :ready nil 'stop)
(a/start false :ready 'start)
(a/start :ready :other 'start)
(a/start :ready nil 'other)")
        override (parse/parse-string "override.clj" "(ns override)
(with-redefs [clojure.core/hash-set (fn [& _] #{:other})] :done)")
        issues (:diagnostics (check/check-files [client options api] {}))]
    (is (= [["api.clj" 5 "TSP9002"] ["api.clj" 6 "TSP9002"] ["api.clj" 7 "TSP9002"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (let [issues (:diagnostics (check/check-files [options api override] {}))]
      (is (= (vec (repeat 6 "TSP9002")) (mapv :code issues)) (pr-str issues)))))

(deftest spec-var-can-hold-a-quoted-literal-set
  (let [options (parse/parse-string "options.clj" "(ns options)
(def states '#{pending workflow/ready false nil})
(defonce regions (quote #{north south}))
(def ^:dynamic *dynamic-states* '#{ready})
(def replaced '#{ready})
(defn replace! [] (alter-var-root #'replaced (constantly '#{other})))
(def quoted-member '#{'ready})")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [options :as o]))
(s/def ::state o/states)
(s/def ::present #(contains? o/states %))
(s/def ::region o/regions)
(s/def ::dynamic o/*dynamic-states*)
(s/def ::replacement o/replaced)
(s/def ::quoted-member o/quoted-member)
(s/fdef register :args (s/cat :state ::state :present ::present :region ::region))
(defn register [state present region] [state present region])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/register 'workflow/ready nil 'south)
(a/register 'pending false 'north)
(a/register false 'pending 'south)
(a/register 'stopped nil 'north)
(a/register 'pending 'unknown 'south)
(a/register 'pending nil 'east)")
        issues (:diagnostics (check/check-files [client options api] {}))]
    (is (= [["api.clj" 5 "TSP9002"] ["api.clj" 6 "TSP9002"] ["api.clj" 7 "TSP9002"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-integer-ranges-read-stable-var-bounds
  (let [limits (parse/parse-string "limits.clj" "(ns limits)
(def ^:const lower 3)
(def ^Long upper 12)
(def ^:dynamic *dynamic-limit* 12)
(def overridden 12)")
        api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s] [limits :as l :refer [lower]]))
(s/def ::amount (s/int-in lower l/upper))
(s/def ::strict (s/and (s/int-in lower l/upper) (s/int-in 5 20)))
(s/def ::dynamic (s/int-in 0 l/*dynamic-limit*))
(s/def ::overridden (s/int-in 0 l/overridden))
(s/fdef amount :args (s/cat :value ::amount) :ret ::amount)
(defn amount [value] value)
(s/fdef strict :args (s/cat :value ::strict))
(defn strict [value] value)
(s/fdef dynamic :args (s/cat :value ::dynamic))
(defn dynamic [value] value)
(s/fdef overridden :args (s/cat :value ::overridden))
(defn overridden [value] value)
(s/fdef direct :args (s/cat :value (s/int-in lower l/upper)))
(defn direct [value] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [limits :as l]))
(a/amount 3)
(a/amount 11)
(a/amount 2)
(a/amount 12)
(a/amount 6N)
(a/strict 5)
(a/strict 4)
(binding [l/*dynamic-limit* 20] (a/dynamic 15))
(with-redefs [l/overridden 20] (a/overridden 15))
(a/direct 11)
(a/direct 12)")
        issues (:diagnostics (check/check-files [client limits api] {}))]
    (is (= [["api.clj" 4 "TSP9002"] ["api.clj" 5 "TSP9002"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 12 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest rational-number-predicates-check-spec-fields-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::amount decimal?)
(s/def ::weight ratio?)
(s/def ::line (s/keys :req-un [::amount ::weight]))
(s/fdef line :args (s/cat :value ::line) :ret (s/tuple ::amount ::weight))
(defn line [{:keys [amount weight]}] [amount weight])
(s/fdef rational :args (s/cat :value rational?) :ret rational?)
(defn rational [value] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/line {:amount 4.25M :weight 3/4})
(a/line {:amount 4.25 :weight 3/4})
(a/line {:amount 4.25M :weight 3})
(a/rational 4.25M)
(a/rational 3/4)
(a/rational 3N)
(a/rational (biginteger 3))
(a/rational 3.0)
(a/rational (float 3.0))
(a/rational :bad)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2322"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [values [4.25M 3/4 3N (biginteger 3) 3 3.0 (float 3.0) :bad]]
    (is (= [true false false false false false false false] (mapv #(s/valid? decimal? %) values)))
    (is (= [false true false false false false false false] (mapv #(s/valid? ratio? %) values)))
    (is (= [true true true true true false false false] (mapv #(s/valid? rational? %) values)))))

(deftest primitive-casts-check-inputs-and-export-result-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef numeric-code :args (s/cat :value (t/or number? char?)) :ret int?)
(defn numeric-code [value] (long value))
(defn approximate [^long value] (double value))
(s/fdef consume-double :args (s/cat :value double?) :ret double?)
(defn consume-double [value] value)
(s/fdef character :args (s/cat :value number?) :ret char?)
(defn character [value] (char value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/numeric-code \\a))
(a/consume-double (a/approximate 2))
(a/character 65)
(inc (short \\a))
(inc (float 2/3))
(long \"invalid\")
(double \\a)
(float \\a)
(char \"invalid\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= [97 97 \A] [(long \a) (short \a) (char 65)]))
  (is (double? (double 2/3)))
  (is (instance? Float (float 2/3)))
  (is (thrown? ClassCastException (float \a))))

(deftest checked-integral-casts-preserve-result-bounds-and-boxes
  (let [source (parse/parse-string "casts.clj" "(ns casts (:require [clojure.spec.alpha :as s]))
(defn arbitrary-byte {:t/sig '[number? :-> (s/int-in -128 128)]} [n]
  (byte n))
(defn boxed-short {:t/sig '[number? :-> java.lang.Short]} [n]
  (apply short [n]))
(defn narrowed-int {:t/sig '[(s/int-in -12 42) :-> (s/int-in -12 42)]} [n]
  (int n))
(defn widened-long {:t/sig '[(s/int-in -12 42) :-> (s/int-in -12 42)]} [n]
  (long n))
(defn may-wrap {:t/sig '[(s/int-in 120 132) :-> (s/int-in -128 128)]} [n]
  (byte n))
(let [f byte] (f 5))
(apply short [9])
(int 2147483648)
(byte 9223372036854775808N)
(long 9223372036854775808N)
(short 1.5)
(int :wrong)")
        rebound (parse/parse-string "rebound.clj" "(ns casts-rebound)
(with-redefs-fn {#'int (fn [_] :replaced)} (fn [] nil))
(int 7)")
        r (check/check-files [source] {})]
    (is (= [[16 "TSP2345"] [18 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/int-in 5 6)" "(s/int-in 9 10)" "(s/int-in -2147483648 2147483648)"
            "(s/int-in -128 128)" "t/never" "(s/int-in 1 2)"]
           (mapv #(main/type-at r "casts.clj" % 1) (range 12 18))))
    (is (= "int?" (main/type-at (check/check-files [rebound] {}) "rebound.clj" 3 1))))
  (is (= [Byte Short Integer Long] (mapv class [(byte 5) (short 9) (int 12) (long 42)]))))

(deftest reversible-predicates-export-contracts-and-narrow-through-local-tests
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::reversible reversible?)
(s/fdef backwards :args (s/cat :x ::reversible) :ret (s/nilable seq?))
(defn backwards [x] (rseq x))
(s/def ::vector-or-label (s/or :xs (s/coll-of int? :kind vector? :min-count 1) :label string?))
(s/fdef guarded :args (s/cat :x ::vector-or-label) :ret (s/nilable (s/coll-of int? :kind seq? :min-count 1)))
(defn guarded [x]
  (let [supported? (reversible? x)]
    (when supported? (rseq x))))
(s/def ::wrapped #(reversible? %))
(s/fdef wrapped :args (s/cat :x ::wrapped) :ret (s/nilable seq?))
(defn wrapped [x] (rseq x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/backwards [1 2])
(a/backwards (sorted-map :a 1))
(a/wrapped [1 2])
(a/backwards {:a 1})
(a/wrapped \"invalid\")
(a/guarded [1 2])
(a/guarded \"skip\")
(a/guarded :invalid)
(reversible?)")
        shadow (parse/parse-string "shadow.clj" "(ns shadow (:refer-clojure :exclude [reversible?])
  (:require [clojure.spec.alpha :as s]))
(defn reversible? [_] true)
(s/fdef invalid :args (s/cat :text string?) :ret any?)
(defn invalid [text] (when (reversible? text) (rseq text)))")
        issues (:diagnostics (check/check-files [client shadow api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2554"]
            ["shadow.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest renamed-core-vars-keep-signatures-and-narrowing-at-calls
  (let [api (parse/parse-string "api.clj" "(ns api
  (:refer-clojure :rename {bigint to-big bigdec to-decimal string? text? subs cut inc bump})
  (:require [clojure.spec.alpha :as s]))
(def amount (to-big 42))
(s/fdef measure :args (s/cat :value (s/or :str text? :n int?)) :ret int?)
(defn measure [value]
  (if (text? value) (count (cut value 0)) (bump value)))
(s/fdef load-value :args (s/cat) :ret integer?)
(defn load-value [] (apply to-big [42]))
(defn scale [] (.scale (to-decimal \"3.14\")))
(s/fdef original-name :args (s/cat) :ret #{'clojure.core/subs})
(defn original-name [] (symbol #'cut))
(cut 42 0)
(apply cut [42 0])
(let [cut (constantly 3)] (bump (cut :anything)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/measure \"abcd\"))
(inc (a/measure 4))
(inc (a/load-value))
(subs a/amount 0)
(a/measure :invalid)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 13 "TSP2345"] ["api.clj" 14 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest large-number-conversions-check-inputs-and-preserve-jvm-classes
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef exact-int :args (s/cat :n integer?) :ret integer?)
(defn exact-int [n] n)
(s/fdef scale :args (s/cat :n #(instance? java.math.BigDecimal %)) :ret int?)
(defn scale [^java.math.BigDecimal n] (.scale n))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/exact-int (bigint \"12345678901234567890\"))
(a/exact-int (biginteger (byte-array [1 2])))
(a/exact-int (bigint 5/2))
(a/scale (bigdec (char-array \"3.14\")))
(a/scale (bigdec 2/5))
(inc (.scale (bigdec 1.25)))
(a/exact-int (bigint :bad))
(biginteger \\A)
(bigdec (byte-array [1]))
(a/exact-int (bigdec 1.0))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [8 9 10 11])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (instance? clojure.lang.BigInt (bigint 5/2)))
  (is (instance? java.math.BigInteger (biginteger (byte-array [1 2]))))
  (is (= 2 (.scale (bigdec (char-array "3.14")))))
  (is (thrown? IllegalArgumentException (bigdec (byte-array [1])))))

(deftest arithmetic-preserves-integer-results-across-jvm-representations
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef sum :args (s/cat :x integer? :y integer?) :ret integer?)
(defn sum [x y] (+ x y))
(s/fdef expect-integer :args (s/cat :x integer?) :ret integer?)
(defn expect-integer [x] x)
(s/fdef expect-fixed :args (s/cat :x int?) :ret int?)
(defn expect-fixed [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/expect-integer (a/sum 2 4N))
(a/expect-integer (+ 2 4N))
(a/expect-integer (- 6N))
(a/expect-integer (* 2 (java.math.BigInteger. \"3\")))
(a/expect-integer (inc 5N))
(a/expect-integer (dec 5N))
(a/expect-integer (apply + [2 4N]))
(a/expect-fixed (+ 2 4))
(a/expect-fixed (+ 2 4N))
(a/expect-integer (+ 4N 0.25))
(a/expect-integer (/ 2N 3))
(a/expect-integer (* 2 3M))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [10 11 12 13])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest promoting-arithmetic-preserves-precision-and-checked-literals
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef exact :args (s/cat :n integer?) :ret integer?)
(defn exact [n] n)
(s/fdef fixed :args (s/cat :n int?) :ret int?)
(defn fixed [n] n)
(s/fdef advance :args (s/cat :n integer?) :ret integer?)
(defn advance [n] (inc' n))
(s/fdef empty-value :args (s/cat) :ret nil?)
(defn empty-value [] (+' nil))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/exact (+' Long/MAX_VALUE 1))
(a/exact (-' Long/MIN_VALUE))
(a/exact (*' Long/MAX_VALUE 2))
(a/exact (dec' Long/MIN_VALUE))
(a/exact (apply +' [2N 3]))
(a/exact (a/advance 5N))
(a/fixed (+' Long/MAX_VALUE 1))
(a/exact (+' 1.5M 2))
(inc' :wrong)
(a/fixed (+' 1 2))
(a/fixed (inc' 1))
(a/fixed (apply *' [2 3]))
(a/fixed (*' 9223372036854775807 2))
(a/fixed (dec' -9223372036854775808))
(a/fixed ((partial +' 1) 2))
(subs ((comp str inc') 1) 0)
(a/fixed ((comp str inc') 1))
(nil? (*' nil))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [8 9 10 14 15 18])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= 3 (+' 1 2)))
  (is (instance? clojure.lang.BigInt (*' Long/MAX_VALUE 2)))
  (is (nil? (+' nil))))

(deftest promoting-arithmetic-checks-bounded-integer-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counter (s/int-in 0 10))
(s/def ::step (s/int-in 3 6))
(s/def ::sum (s/int-in 3 15))
(s/fdef bump :args (s/cat :x ::counter) :ret (s/int-in 1 11))
(defn bump [x] (inc' x))
(s/fdef add-speed :args (s/cat :x ::counter :y ::step) :ret ::sum)
(defn add-speed [x y] (apply +' [x y]))
(s/fdef difference :args (s/cat :x ::counter :y ::step) :ret (s/int-in -6 6))
(defn difference [x y] (dec' (-' x y)))
(s/fdef negate-distance :args (s/cat :x ::step) :ret (s/int-in -5 -2))
(defn negate-distance [x] (-' x))
(s/fdef product :args (s/cat :x (s/int-in -2 2) :step ::step) :ret (s/int-in -10 6))
(defn product [x step] (*' x step))
(s/fdef too-high :args (s/cat :x (s/int-in 9223372036854775807 9223372036854775808N)) :ret int?)
(defn too-high [x] (+' x 1 -1))
(s/fdef too-narrow :args (s/cat :x ::counter) :ret (s/int-in 1 10))
(defn too-narrow [x] (inc' x))
(s/fdef pick :args (s/cat :x ::sum) :ret int?)
(defn pick [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/pick (a/add-speed 8 5))
(a/pick (a/add-speed 9 5))
(a/pick (a/add-speed 9 6))
(inc (a/bump 9))
(a/bump 10)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= #{["api.clj" 16 "TSP2322"] ["api.clj" 18 "TSP2322"]
             ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]}
           (into #{} (map (juxt :file (comp :row :pos) :code)) issues))
        (pr-str issues))
    (is (= 4 (count issues))))
  (is (int? (inc' 9)))
  (is (instance? clojure.lang.BigInt (+' Long/MAX_VALUE 1 -1)))
  (is (instance? clojure.lang.BigInt (*' Long/MAX_VALUE 2 0))))

(deftest extrema-preserve-unary-values-and-integer-precision
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef at-most :args (s/cat :x integer? :y integer?) :ret integer?)
(defn at-most [x y] (min x y))
(s/fdef at-least :args (s/cat :x integer? :y integer?) :ret integer?)
(defn at-least [x y] (max x y))
(s/fdef exact :args (s/cat :x integer?) :ret integer?)
(defn exact [x] x)
(s/fdef fixed :args (s/cat :x int?) :ret int?)
(defn fixed [x] x)
(s/fdef default-key :args (s/cat) :ret keyword?)
(defn default-key [] (min :default))
(s/fdef empty-value :args (s/cat) :ret nil?)
(defn empty-value [] (max nil))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/exact (a/at-most 2N 3))
(a/exact (a/at-least 1N 3))
(a/exact ((fnil min Long/MAX_VALUE Long/MAX_VALUE) nil 2N))
(a/fixed (max 2 6 1))
(a/fixed (min 2N 3))
(a/exact (max 2.5M 3))
(max 1 :wrong)
(min)
(subs (apply max [\"label\"]) 0)
(subs ((partial min \"label\")) 0)
(subs ((comp str min) :label) 0)
(a/fixed (min :default))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2554"]
            ["client.clj" 13 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= :default (min :default)))
  (is (nil? (max nil)))
  (is (instance? clojure.lang.BigInt ((fnil min Long/MAX_VALUE Long/MAX_VALUE) nil 2N))))

(deftest quotient-and-remainder-preserve-integer-results
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef parts :args (s/cat :n integer?) :ret (s/tuple integer? integer? integer? integer?))
(defn parts [n] [(abs n) (quot n 3) (rem n 3) (mod n 3)])
(s/fdef fixed :args (s/cat :n int?) :ret int?)
(defn fixed [n] n)
(s/fdef exact :args (s/cat :n integer?) :ret integer?)
(defn exact [n] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(let [[m q r d] (a/parts 73N)] (+ m q r d))
(a/exact (abs (java.math.BigInteger. \"-123\")))
(a/exact (apply quot [17N 4]))
(a/exact (mod -5 2N))
(a/fixed (rem 17 4))
(a/fixed (rem 17N 4))
(a/exact (abs 1.25M))
(a/exact (mod 1.5 2))
(rem \"wrong\" 2)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [7 8 9 10])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (every? integer? [(abs (biginteger -123)) (quot 17N 4) (rem 17N 4) (mod -5 2N)]))
  (is (= 1N (mod -5 2N)))
  (is (not (integer? (mod 1.5 2)))))

(deftest fixed-integer-division-refines-runtime-result-ranges
  (let [source (parse/parse-string "division.clj" "(ns division (:require [clojure.spec.alpha :as s]))
(defn quotient {:t/sig '[(s/int-in -20 21) (s/int-in 2 5) :-> (s/int-in -10 11)]} [n d]
  (quot n d))
(defn mixed-divisor {:t/sig '[(s/int-in 10 16) (s/int-in -4 4) :-> (s/int-in -15 16)]} [n d]
  (quot n d))
(defn negative-remainder {:t/sig '[(s/int-in -20 0) (s/int-in 2 6) :-> (s/int-in -4 1)]} [n d]
  (rem n d))
(defn positive-modulus {:t/sig '[int? :-> (s/int-in 0 7)]} [n]
  (mod n 7))
(defn negative-modulus {:t/sig '[int? :-> (s/int-in -6 1)]} [n]
  (mod n -7))
(let [rounded quot] (rounded 17 4))
(apply rem [-17 4])
(mod -17 4)
(defn zero-divisor {:t/sig '[(s/int-in 0 1) :-> any?]} [d]
  (quot 17 d))")
        rebound (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs-fn {#'mod (fn [_ _] :other)} (fn [] nil))
(mod -17 4)")
        r (check/check-files [source] {})]
    (is (= [[16 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["4" "-1" "3"] (mapv #(main/type-at r "division.clj" % 1) [12 13 14])))
    (is (= "int?" (main/type-at (check/check-files [rebound] {}) "rebound.clj" 3 1))))
  (is (= [-4 -1 3 -1] [(quot -17 4) (rem -17 4) (mod -17 4) (mod -17 -4)]))
  (is (thrown? ArithmeticException (quot 17 0))))

(deftest rand-int-infers-bounds-without-evaluating-random-calls
  (let [source (parse/parse-string "random.clj" "(ns random (:require [clojure.spec.alpha :as s]))
(defn hour {:t/sig '[:-> (s/int-in 0 24)]} [] (rand-int 24))
(defn negative {:t/sig '[:-> (s/int-in -2 1)]} [] (rand-int -3))
(defn zero {:t/sig '[:-> (s/int-in 0 1)]} [] (rand-int 0))
(defn alias {:t/sig '[:-> (s/int-in 0 60)]} [] (let [r rand-int] (r 60)))
(defn spread {:t/sig '[:-> (s/int-in 0 2)]} [] (apply rand-int [2]))
(defn mixed {:t/sig '[(s/int-in -3 6) :-> (s/int-in -2 5)]} [n] (rand-int n))
(inc (hash nil))
(inc (hash {:key 1}))
(+ (rand) (rand 10M))
(let [rand-int identity hash identity] (subs (rand-int (hash \"x\")) 0))
(subs (hash :key) 0)
(rand-int \"24\")
(rand :x)
(hash)
(rand 1 2)
(rand-int)")
        result (check/check-files [source] {})]
    (is (= [[12 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"]
            [15 "TSP2554"] [16 "TSP2554"] [17 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [source (parse/parse-string "limits.clj" "(ns limits (:require [clojure.spec.alpha :as s]))
(defn late {:t/sig '[:-> (s/int-in 1 24)]} [] (rand-int 24))
(defn short {:t/sig '[:-> (s/int-in -1 1)]} [] (rand-int -3))")]
    (is (= ["TSP2322" "TSP2322"] (mapv :code (:diagnostics (check/check-files [source] {}))))))
  (is (= 0 (rand-int 0) (rand-int 1) (rand-int -1)))
  (is (instance? Integer (hash nil)))
  (is (double? (rand 10M))))

(deftest fixed-integer-extrema-propagate-bounds-through-calls
  (let [source (parse/parse-string "extrema.clj" "(ns extrema (:require [clojure.spec.alpha :as s]))
(defn clamp {:t/sig '[int? :-> (s/int-in 0 11)]} [n]
  (min 10 (max 0 n)))
(defn spread {:t/sig '[(s/tuple (s/int-in 2 4) (s/int-in 5 7)) :-> (s/int-in 2 4)]} [inputs]
  (apply min inputs))
(defn alias {:t/sig '[(s/int-in -2 5) :-> (s/int-in 0 5)]} [n]
  (let [greatest max] (greatest n 0 -1)))
(defn count-clamped {:t/sig '[int? :-> (s/int-in 0 3)]} [n]
  (count (repeat (min 2 (max 0 n)) :value)))")
        r (check/check-files [source] {})]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))))

(deftest unchecked-fixed-integer-arithmetic-preserves-proven-results
  (let [source (parse/parse-string "unchecked.clj" "(ns unchecked (:require [clojure.spec.alpha :as s]))
(unchecked-inc 9223372036854775807)
(unchecked-dec -9223372036854775808)
(unchecked-negate -9223372036854775808)
(unchecked-add 9223372036854775807 2)
(unchecked-subtract -9223372036854775808 1)
(unchecked-multiply 9223372036854775807 2)
(apply unchecked-add [9223372036854775807 1])
(let [subtract unchecked-subtract] (subtract 9 4))
(unchecked-negate 9223372036854775808N)
(unchecked-multiply 1.5 2.0)
(defn ranged {:t/sig '[(s/int-in -4 6) (s/int-in 2 4) :-> (s/tuple (s/int-in -3 7) (s/int-in -5 5) (s/int-in -5 5) (s/int-in -2 9) (s/int-in -7 4) (s/int-in -12 16))]} [n m]
  [(unchecked-inc n) (unchecked-dec n) (unchecked-negate n)
   (unchecked-add n m) (unchecked-subtract n m) (unchecked-multiply n m)])
(defn wrapped {:t/sig '[(s/int-in 9223372036854775806 9223372036854775808N) :-> int?]} [n]
  (unchecked-inc n))
(unchecked-inc \"invalid\")")
        rebound (parse/parse-string "rebound.clj" "(ns unchecked-rebound)
(with-redefs-fn {#'unchecked-inc (fn [_] :replaced)} (fn [] nil))
(unchecked-inc 7)")
        r (check/check-files [source] {})]
    (is (= [[17 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["-9223372036854775808" "9223372036854775807" "-9223372036854775808"
            "-9223372036854775807" "9223372036854775807" "-2" "-9223372036854775808" "5"
            "integer?" "number?"]
           (mapv #(main/type-at r "unchecked.clj" % 1) (range 2 12))))
    (is (= "int?" (main/type-at r "unchecked.clj" 16 3)))
    (is (= "int?" (main/type-at (check/check-files [rebound] {}) "rebound.clj" 3 1))))
  (is (= [Long/MIN_VALUE Long/MAX_VALUE Long/MIN_VALUE -2]
         [(unchecked-inc Long/MAX_VALUE) (unchecked-dec Long/MIN_VALUE)
          (unchecked-negate Long/MIN_VALUE) (unchecked-multiply Long/MAX_VALUE 2)])))

(deftest fixed-integer-bitwise-calls-preserve-exact-results
  (let [source (parse/parse-string "bits.clj" "(ns bits)
(apply bit-and [15 10 12])
(bit-or 1 2 8)
(bit-xor 7 3 2)
(bit-and-not 15 3 8)
(bit-not 0)
(bit-test -1 127)
(bit-test 0 63)
(bit-set 0 64)
(bit-clear 3 -64)
(bit-flip 0 63)
(bit-shift-left 1 9223372036854775807)
(let [shift bit-shift-right] (shift -8 -9223372036854775808))
(unsigned-bit-shift-right -1 65)
(bit-not 1N)
(bit-shift-right 1 9223372036854775808N)
(bit-set 0 1.0)")
        r (check/check-files [source] {})]
    (is (= [[15 "TSP2345"] [16 "TSP2345"] [17 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["8" "11" "6" "4" "-1" "true" "false" "1" "2" "-9223372036854775808"
            "-9223372036854775808" "-8" "9223372036854775807"]
           (mapv #(main/type-at r "bits.clj" % 1) (range 2 15)))))
  (is (= [Long/MIN_VALUE -8 Long/MAX_VALUE]
         [(bit-shift-left 1 Long/MAX_VALUE) (bit-shift-right -8 Long/MIN_VALUE)
          (unsigned-bit-shift-right -1 65)])))

(deftest fixed-integer-bitwise-operations-propagate-proven-bounds
  (let [source (parse/parse-string "ranges.clj" "(ns bits-ranges (:require [clojure.spec.alpha :as s]))
(defn masked {:t/sig '[int? (s/int-in 3 9) :-> (s/int-in 0 9)]} [n mask]
  (bit-and n 15 mask))
(defn complement {:t/sig '[(s/int-in -4 9) :-> (s/int-in -9 4)]} [n]
  (bit-not n))
(defn shifted {:t/sig '[(s/int-in -16 16) :-> (s/int-in -8 8)]} [n]
  (bit-shift-right n 65))
(defn unsigned-mixed {:t/sig '[(s/int-in -4 9) :-> (s/int-in 0 4611686018427387904)]} [n]
  (unsigned-bit-shift-right n 66))
(defn unsigned-zero {:t/sig '[(s/int-in -4 9) :-> (s/int-in -4 9)]} [n]
  (unsigned-bit-shift-right n -64))
(defn unsigned-negative {:t/sig '[(s/int-in -16 -8) :-> (s/int-in 9223372036854775800 9223372036854775804)]} [n]
  (unsigned-bit-shift-right n 1))
(defn variable-distance {:t/sig '[(s/int-in -4 9) (s/int-in 63 66) :-> int?]} [n distance]
  (unsigned-bit-shift-right n distance))")
        rebound (parse/parse-string "rebound.clj" "(ns bits-rebound)
(with-redefs-fn {#'bit-not (fn [_] :replaced)} (fn [] nil))
(bit-not 0)")
        r (check/check-files [source] {})]
    (is (empty? (:diagnostics r)) (pr-str (:diagnostics r)))
    (is (= "int?" (main/type-at r "ranges.clj" 15 3)))
    (is (= "int?" (main/type-at (check/check-files [rebound] {}) "rebound.clj" 3 1)))))

(deftest arithmetic-preserves-guaranteed-floating-point-results
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn radians ^double [^double degrees] (* degrees (/ Math/PI 180.0)))
(s/fdef combine :args (s/cat :x number?) :ret double?)
(defn combine [x] (+ x 1.25))
(defn adjust [^double x] (- 2M x))
(s/fdef approximate :args (s/cat :x double?) :ret double?)
(defn approximate [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/approximate (a/radians 1.0))
(a/approximate (a/combine 1M))
(a/approximate (a/adjust 1.0))
(a/approximate (/ 1 2))
(a/approximate (+ 1M 2))
(+ \"invalid\" 1.0)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (double? (* 1.0 (/ Math/PI 180.0))))
  (is (double? (+ 1M 1.25)))
  (is (ratio? (/ 1 2))))

(deftest floating-arithmetic-results-survive-higher-order-calls
  (let [file (parse/parse-string "floating.clj" "(ns floating (:require [clojure.spec.alpha :as s]))
(s/fdef total :args (s/cat :items (s/coll-of number?)) :ret double?)
(defn total [items] (transduce (map double) + 0.0 items))
(instance? Double (apply + [1M 1.25]))
(let [addition +] (instance? Double (addition 1/3 1.0)))
(instance? Float (+ (float 1.25)))
(instance? Double (+ (float 1.25) 2))
(defn offset ^double [x] (+ 1.0 x))")
        checked (check/check-files [file] {})]
    (is (= [[8 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics checked)))
        (pr-str (:diagnostics checked)))
    (is (= ["true" "true" "true" "true"]
           (mapv #(main/type-at checked "floating.clj" % 1) [4 5 6 7]))))
  (is (instance? Double (transduce (map double) + 0.0 [1M 1/3])))
  (is (instance? Float (+ (float 1.25)))))

(deftest ratios-and-big-decimals-do-not-satisfy-floating-point-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef approximate :args (s/cat :x double?) :ret double?)
(defn approximate [x] {:pre [(double? x)]} x)
(s/fdef exact :args (s/cat :x number?) :ret number?)
(defn exact [x] x)
(defn ratio [] 2/3)
(defn decimal [] 1.25M)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/approximate 1.25)
(a/exact 2/3)
(a/exact 1.25M)
(a/approximate 2/3)
(a/approximate 1.25M)
(a/approximate (a/ratio))
(a/approximate (a/decimal))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (s/valid? double? 1.25))
  (is (not (s/valid? double? 2/3)))
  (is (not (s/valid? double? 1.25M))))

(deftest numeric-spec-predicates-check-known-values
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::id pos-int?)
(s/def ::offset nat-int?)
(s/def ::adjustment neg-int?)
(s/def ::retries (s/and int? pos?))
(s/def ::response (s/keys :req-un [::id ::offset ::adjustment ::retries]))")
        api (parse/parse-string "api.clj" "(ns api (:require [domain :as d] [clojure.spec.alpha :as s]))
(s/fdef process-response :args (s/cat :response ::d/response) :ret int?)
(defn process-response [{:keys [id offset adjustment retries]}] (+ id offset adjustment retries))
(s/fdef wrong-result :args (s/cat) :ret ::d/id)
(defn wrong-result [] 0)
(s/fdef consume :args (s/cat :value (s/and number? neg?)) :ret number?)
(defn consume [value] value)
(s/fdef tolerance :args (s/cat :value (s/and number? zero?)) :ret number?)
(defn tolerance [value] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/process-response {:id 1 :offset 0 :adjustment -1 :retries 2})
(a/process-response {:id 0 :offset 0 :adjustment -1 :retries 2})
(a/process-response {:id 1 :offset -1 :adjustment -1 :retries 2})
(a/process-response {:id 1 :offset 0 :adjustment 1 :retries 2})
(a/process-response {:id 1 :offset 0 :adjustment -1 :retries -2})
(a/process-response {:id 1N :offset 0 :adjustment -1 :retries 2})
(a/consume -0.5)
(a/consume -0.0)
(a/tolerance -0.0)
(a/tolerance 0.1)")
        issues (:diagnostics (check/check-files [client api domain] {}))]
    (is (= (concat [["api.clj" 5 "TSP2322"]]
                   (map #(vector "client.clj" % "TSP2322") (range 3 8))
                   [["client.clj" 9 "TSP2345"] ["client.clj" 11 "TSP2345"]])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"\(s/and int\? pos\?\)" (:message (nth issues 4)))))
  (is (= [true false false]
         (mapv #(s/valid? pos-int? %) [1 0 1N])))
  (is (= [true true false]
         (mapv #(s/valid? zero? %) [0 -0.0 0.1]))))

(deftest fixed-sign-spec-predicates-check-computed-integer-ranges
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::positive pos-int?)
(s/def ::natural nat-int?)
(s/def ::negative neg-int?)
(s/fdef id :args (s/cat :value ::positive) :ret string?)
(defn id [value] (str value))
(s/fdef unsafe :args (s/cat :value (s/int-in -5 6)) :ret string?)
(defn unsafe [value] (id value))
(s/fdef safe :args (s/cat :value (s/int-in 1 6)) :ret string?)
(defn safe [value] (id value))
(s/fdef invalid-result :args (s/cat :value (s/int-in -4 0)) :ret ::natural)
(defn invalid-result [value] value)
(s/fdef natural :args (s/cat :value ::positive) :ret ::natural)
(defn natural [value] value)
(s/fdef negative :args (s/cat :value (s/int-in -4 0)) :ret ::negative)
(defn negative [value] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/id 5)
(a/id 5N)
(a/id 0)
(a/safe 4)
(a/safe -1)
(a/natural 4)
(a/negative -1)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["api.clj" 12 "TSP2322"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-and-applies-shape-contracts-after-value-preserving-predicates
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::record (s/and map? (s/keys :req-un [::id])))
(s/def ::pair (s/and vector? (s/tuple string? int?)))
(s/fdef sum-id :args (s/cat :row ::record :pair ::pair) :ret int?)
(defn sum-id [{:keys [id]} [label suffix]] (+ id suffix))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/sum-id {:id 1} [\"good\" 2])
(a/sum-id {} [\"good\" 2])
(a/sum-id {:id \"1\"} [\"good\" 2])
(a/sum-id {:id 1} [\"good\" \"2\"])
(a/sum-id {:id 1} [\"short\"])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2741"] ["client.clj" 4 "TSP2322"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP330-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= [true false false]
         (mapv #(s/valid? (s/and vector? (s/tuple string? int?)) %)
               [["good" 2] ["good" "2"] ["short"]]))))

(deftest spec-and-imports-named-map-and-tuple-input-shapes
  (let [schema (parse/parse-string "schema.clj" "(ns schema (:require [clojure.spec.alpha :as spec]))
(spec/def ::id int?)
(spec/def ::row (spec/keys :req-un [::id]))
(spec/def ::row-alias ::row)
(spec/def ::pair (spec/tuple string? int?))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [schema :as schema]))
(s/def ::record (s/and map? ::schema/row-alias))
(s/def ::entry (s/and vector? ::schema/pair))
(s/fdef total :args (s/cat :row ::record :entry ::entry) :ret int?)
(defn total [{:keys [id]} [_ count]] (+ id count))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/total {:id 1} [\"valid\" 2])
(a/total {} [\"valid\" 2])
(a/total {:id \"1\"} [\"valid\" 2])
(a/total {:id 1} [\"valid\" \"2\"])")
        {:keys [env diagnostics]} (check/check-files [client api schema] {})
        signature (get-in env [:vars 'api/total :type])
        dependencies (contracts/dependency-paths (:specs env) signature)]
    (is (= [["client.clj" 3 "TSP2741"] ["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [:api/record :schema/row-alias :schema/row] (get dependencies :schema/row)))
    (is (= [:api/entry :schema/pair] (get dependencies :schema/pair)))))

(deftest spec-count-preserves-set-size-when-items-are-unchanged
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/and (s/coll-of int? :kind set?) #(= 2 (count %))))
(s/def ::size-two (s/coll-of int? :kind set? :count 2))
(s/def ::collapse (s/and (s/coll-of (s/coll-of int? :kind vector? :into #{}) :kind set?)
                        #(= 1 (count %))))
(s/fdef size-of :args (s/cat :x ::pair) :ret #{2})
(defn size-of [x] (count x))
(s/fdef conformed-size :args (s/cat :x any?) :ret #{2})
(defn conformed-size [x]
  (let [items (s/conform ::size-two x)] (if (s/invalid? items) 2 (count items))))
(s/fdef collapsed :args (s/cat :x ::collapse) :ret keyword?)
(defn collapsed [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/size-of #{1 2})
(a/size-of #{1})
(a/size-of #{1 2 3})
(a/size-of #{1 :bad})
(inc (a/conformed-size #{1 2}))
(a/collapsed #{[1] [1 1]})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-count-applies-to-maps-with-unchanged-conformed-keys
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::key (s/nilable keyword?))
(s/def ::pair (s/and (s/map-of ::key (s/or :i int? :s string?) :conform-keys true :into {})
                    #(= 2 (count %))))
(s/fdef size-of :args (s/cat :m ::pair) :ret #{2})
(defn size-of [m] (count m))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/size-of {nil 1 :b \"two\"})
(a/size-of {nil 1})
(a/size-of {nil 1 :b 2 :c 3})
(a/size-of {nil 1 :b :bad})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-count-checks-distinct-vectors-conformed-to-a-set
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/and (s/coll-of int? :kind vector? :distinct true :into #{})
                    #(= 2 (count %))))
(s/def ::collapse (s/and (s/coll-of (s/coll-of int? :kind vector? :into #{})
                                  :kind vector? :distinct true :into #{})
                        #(= 1 (count %))))
(s/fdef size-of :args (s/cat :x ::pair) :ret #{2})
(defn size-of [x] (count x))
(s/fdef collapsed :args (s/cat :x ::collapse) :ret keyword?)
(defn collapsed [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/size-of [1 2])
(a/size-of [1])
(a/size-of [1 2 3])
(a/size-of [1 1])
(a/collapsed [[1] [1 1]])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-count-checks-maps-when-required-keys-fill-the-size
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::label string?)
(s/def ::base (s/keys :req [::id] :opt [::label]))
(s/def ::single (s/and ::base #(= 1 (count %))))
(s/def ::impossible (s/and ::base #(zero? (count %))))
(s/fdef size-of :args (s/cat :m ::single) :ret #{1})
(defn size-of [m] (count m))
(s/fdef impossible :args (s/cat :m ::impossible) :ret keyword?)
(defn impossible [_] :ok)
(s/fdef conformed-size :args (s/cat :raw any?) :ret #{1})
(defn conformed-size [raw]
  (let [m (s/conform ::single raw)] (if (s/invalid? m) 1 (count m))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/size-of {:api/id 1})
(a/size-of {:api/id 1 :extra true})
(a/size-of {:api/id 1 :api/label \"extra\"})
(a/size-of {:api/id \"bad\"})
(a/impossible {:api/id 1})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2322"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-count-keeps-vector-input-size-through-transformed-elements
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/and (s/coll-of (s/or :i int? :s string?) :kind vector? :into [])
                    #(= 2 (count %))))
(s/fdef size-of :args (s/cat :pair ::pair) :ret #{2})
(defn size-of [pair] (count pair))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/size-of [1 \"two\"])
(a/size-of [1])
(a/size-of [1 2 3])
(a/size-of [1 :bad])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-count-refines-dictionaries-that-preserve-their-keys
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::rows (s/map-of keyword? (s/or :one int? :word string?)))
(s/def ::pair (s/and ::rows #(= 2 (count %))))
(s/def ::collapsed (s/and (s/map-of (s/coll-of int? :kind vector? :into #{})
                                    int? :conform-keys true)
                         #(= 1 (count %))))
(s/fdef size-of :args (s/cat :m ::pair) :ret #{2})
(defn size-of [m] (count m))
(s/fdef collapsed :args (s/cat :m ::collapsed) :ret keyword?)
(defn collapsed [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/size-of {:a 1 :b \"two\"})
(a/size-of {:a 1})
(a/size-of {:a 1 :b 2 :c 3})
(a/size-of {:a 1 :b :bad})
(a/collapsed {[1] 1 [1 1] 2})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-count-constraints-and-some-preserve-each-others-facts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::data (s/and (s/coll-of int? :kind vector?) some? #(= 2 (count %))))
(s/fdef label :args (s/cat :x ::data) :ret int?)
(defn label [x] (get x 1))
(s/def ::present (s/and (s/nilable (s/coll-of int? :kind vector?)) #(zero? (count %)) some?))
(s/fdef empty-size :args (s/cat :x ::present) :ret #{0})
(defn empty-size [x] (count x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label [1 2])
(a/label [1])
(a/label [1 2 3])
(a/label [1 \"bad\"])
(a/empty-size [])
(a/empty-size nil)
(a/empty-size [1])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP330-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest consecutive-spec-count-constraints-intersect-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::allowed (s/and (s/coll-of int? :kind vector?) #(< 1 (count %)) #(<= (count %) 4)))
(s/def ::impossible (s/and vector? #(>= (count %) 2) #(zero? (count %))))
(s/fdef second-of :args (s/cat :v ::allowed) :ret int?)
(defn second-of [v] (get v 1))
(s/fdef impossible :args (s/cat :v ::impossible) :ret keyword?)
(defn impossible [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/second-of [1 2])
(a/second-of [1])
(a/second-of [1 2 3 4 5])
(a/impossible [])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nested-spec-count-constraints-intersect-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::minimum (s/and (s/coll-of int? :kind vector?) #(<= 2 (count %))))
(s/def ::bounded (s/and ::minimum #(<= (count %) 4)))
(s/def ::impossible (s/and ::minimum #(<= (count %) 1)))
(s/fdef label :args (s/cat :x ::bounded) :ret int?)
(defn label [x] (get x 1))
(s/fdef impossible :args (s/cat :x ::impossible) :ret keyword?)
(defn impossible [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label [1 2 3])
(a/label [1])
(a/label [1 2 3 4 5])
(a/impossible [1 2 3])")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest spec-count-checks-fixed-tuple-lengths
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/tuple int? string?))
(s/def ::same (s/and ::pair #(= 2 (count %))))
(s/def ::impossible (s/and ::pair #(= 3 (count %))))
(s/fdef length-two :args (s/cat :x ::same) :ret string?)
(defn length-two [[_ label]] label)
(s/fdef length-three :args (s/cat :x ::impossible) :ret keyword?)
(defn length-three [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/length-two [1 \"ok\"]) 0)
(a/length-three [1 \"ok\"])
(a/length-two [1 :bad])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-count-follows-spec-and-generator-wrappers
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::source (s/coll-of int? :kind vector?))
(s/def ::sized (s/and (s/with-gen (s/spec ::source) (fn [] (throw (ex-info \"generator called\" {}))))
                     #(= 2 (count %))))
(s/fdef pick :args (s/cat :values ::sized) :ret int?)
(defn pick [values] (get values 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/pick [1 2])
(a/pick [1])
(a/pick [1 2 3])
(a/pick [1 \"bad\"])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-count-refines-nullable-collection-inputs
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::vector (s/coll-of string? :kind vector?))
(s/def ::present (s/and (s/nilable ::vector) #(pos? (count %))))
(s/def ::empty (s/and (s/nilable ::vector) #(zero? (count %))))
(s/fdef label :args (s/cat :x ::present) :ret string?)
(defn label [x] (get x 0))
(s/fdef measure :args (s/cat :x ::empty) :ret #{0})
(defn measure [x] (count x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label [\"ok\"])
(a/label nil)
(a/label [])
(a/measure nil)
(a/measure [])
(a/measure [\"bad\"])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP330-01"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-count-inspects-nonconforming-collection-inputs
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::input (s/nonconforming (s/coll-of int? :kind vector? :into #{})))
(s/def ::pair (s/and ::input #(= 2 (count %))))
(s/def ::output (s/and (s/coll-of int? :kind vector? :into #{}) #(= 2 (count %))))
(s/fdef second-of :args (s/cat :x ::pair) :ret int?)
(defn second-of [x] (get x 1))
(s/fdef accept-output :args (s/cat :values ::output) :ret keyword?)
(defn accept-output [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/second-of [1 1])
(a/second-of [1 2])
(a/second-of [1])
(a/second-of [1 1 2])
(a/accept-output [1 1 2])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP330-01"] ["client.clj" 5 "TSP330-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-and-count-predicates-preserve-exact-vector-lengths
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]) (:refer-clojure :rename {count size}))
(s/def ::pair (s/and vector? #(= 2 (size %))))
(s/def ::numbers (s/coll-of int? :kind vector?))
(s/def ::typed (s/and ::numbers (fn [values] (= (clojure.core/count values) 2))))
(s/def ::conforming (s/and (s/coll-of int? :kind vector? :into #{}) #(= 2 (size %))))
(s/fdef inspect :args (s/cat :values ::pair) :ret int?)
(defn inspect [values] (size values))
(s/fdef read-second :args (s/cat :values ::typed) :ret int?)
(defn read-second [values] (get values 1))
(s/fdef allow-duplicates :args (s/cat :values ::conforming) :ret keyword?)
(defn allow-duplicates [_] :ok)")
        shadowed (parse/parse-string "shadowed.clj" "(ns shadowed (:require [clojure.spec.alpha :as s]) (:refer-clojure :exclude [count]))
(defn count [_] 2)
(s/fdef accept :args (s/cat :v (s/and vector? #(= 2 (count %)))) :ret keyword?)
(defn accept [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [shadowed :as s]))
(a/inspect [1 \"a\"])
(a/inspect [1])
(a/inspect [1 2 3])
(a/read-second [1 2])
(a/read-second [1])
(a/read-second [1 \"wrong\"])
(a/allow-duplicates [1 1 2])
(s/accept [1])")
        diagnostics (:diagnostics (check/check-files [client api shadowed] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 6 "TSP330-01"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-and-count-comparisons-refine-vector-length-intervals
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::values (s/and (s/coll-of int? :kind vector?) #(<= 2 (count %) 4)))
(s/def ::limited (s/and vector? #(> 3 (count %))))
(s/def ::present (s/and vector? #(>= (count %) 1)))
(s/def ::restricted (s/and (s/coll-of int? :kind vector? :max-count 2) #(< 0 (count %) 4)))
(s/fdef second-of :args (s/cat :values ::values) :ret int?)
(defn second-of [values] (get values 1))
(s/fdef limited :args (s/cat :values ::limited) :ret keyword?)
(defn limited [_] :ok)
(s/fdef present :args (s/cat :values ::present) :ret keyword?)
(defn present [_] :ok)
(s/fdef restricted :args (s/cat :values ::restricted) :ret keyword?)
(defn restricted [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/second-of [1 2 3])
(a/second-of [1])
(a/second-of [1 2 3 4 5])
(a/limited [1 2])
(a/limited [1 2 3])
(a/present [1])
(a/present [])
(a/restricted [1 2])
(a/restricted [1 2 3])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[3 "TSP330-01"] [4 "TSP330-01"] [6 "TSP330-01"] [8 "TSP330-01"] [10 "TSP330-01"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-count-bounds-string-length-in-utf16
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair (s/and string? #(= 2 (count %))))
(s/def ::short (s/and string? #(<= 1 (count %) 3)))
(s/fdef second-char :args (s/cat :text ::pair) :ret char?)
(defn second-char [text] (get text 1))
(s/fdef first-char :args (s/cat :text ::short) :ret char?)
(defn first-char [text] (get text 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/second-char \"ab\")
(a/second-char \"😀\")
(a/second-char \"a\")
(a/second-char \"long\")
(a/first-char \"é\")
(a/first-char \"\")
(a/first-char \"long\")")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-count-sign-tests-refine-empty-and-nonempty-inputs
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::nonempty (s/and (s/coll-of string? :kind vector?) #(pos? (count %))))
(s/def ::empty-text (s/and string? (fn [x] (zero? (count x)))))
(s/def ::impossible (s/and vector? #(neg? (count %))))
(s/fdef first-label :args (s/cat :xs ::nonempty) :ret string?)
(defn first-label [xs] (get xs 0))
(s/fdef measure :args (s/cat :x ::empty-text) :ret #{0})
(defn measure [x] (count x))
(s/fdef impossible :args (s/cat :x ::impossible) :ret keyword?)
(defn impossible [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/first-label [\"content\"])
(a/first-label [])
(a/measure \"\")
(a/measure \"nonempty\")
(a/impossible [])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP330-01"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-count-checks-map-and-set-cardinality
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::pair-map (s/and map? #(= 2 (count %))))
(s/def ::small-set (s/and set? #(<= 1 (count %) 2)))
(s/fdef size-of :args (s/cat :m ::pair-map) :ret #{2})
(defn size-of [m] (count m))
(s/fdef take-set :args (s/cat :x ::small-set) :ret keyword?)
(defn take-set [_] :ok)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/size-of {:first 1 :second 2})
(a/size-of {:first 1})
(a/size-of {:a 1 :b 2 :c 3})
(a/take-set #{:a :b})
(a/take-set #{:a})
(a/take-set #{})
(a/take-set #{:a :b :c})")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[3 "TSP330-01"] [4 "TSP330-01"] [7 "TSP330-01"] [8 "TSP330-01"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-and-preserves-homogeneous-collection-inputs
  (let [domain (parse/parse-string "domain.clj" "(ns domain
  (:refer-clojure :exclude [vector?])
  (:require [clojure.spec.alpha :as spec]))
(defn vector? [x] (map? x))
(spec/def ::by-name (spec/map-of string? int?))
(spec/def ::counts (spec/coll-of int? :kind clojure.core/vector? :min-count 1))
(spec/def ::custom (spec/coll-of any? :kind vector?))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/fdef read-index :args (s/cat :m (s/and map? ::d/by-name)) :ret int?)
(defn read-index [m] (count m))
(s/fdef read-counts :args (s/cat :v (s/and vector? ::d/counts)) :ret int?)
(defn read-counts [v] (count v))
(s/fdef read-custom :args (s/cat :m (s/and coll? ::d/custom)) :ret int?)
(defn read-custom [m] (count m))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/read-index {\"n\" 1})
(a/read-index {\"n\" \"one\"})
(a/read-counts [2])
(a/read-counts [\"two\"])
(a/read-counts [])
(a/read-custom {:n 1})")
        diagnostics (:diagnostics (check/check-files [client api domain] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP330-01"]
            ["domain.clj" 7 "TSP9002"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-and-combines-map-checks-when-earlier-specs-preserve-values
  (let [base (parse/parse-string "base.clj" "(ns base (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::identity (s/keys :req-un [::id]))
(s/def ::unchanged (s/nonconforming ::identity))")
        details (parse/parse-string "details.clj" "(ns details (:require [clojure.spec.alpha :as s]))
(s/def ::name string?)
(s/def ::named (s/keys :req-un [::name]))")
        api (parse/parse-string "api.clj" "(ns api (:require [base :as b] [details :as d] [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/def ::row (s/and ::b/unchanged ::d/named))
(s/def ::prefixed (s/and map? (s/nonconforming ::b/identity) ::d/named))
(s/fdef render :args (s/cat :m ::row) :ret string?)
(defn render [{:keys [id name]}] (str (inc id) (str/trim name)))
(s/fdef prefixed :args (s/cat :m ::prefixed) :ret string?)
(defn prefixed [{:keys [id name]}] (str (inc id) (str/trim name)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render {:id 1 :name \"Ada\"})
(a/render {:id 1})
(a/render {:name \"Ada\"})
(a/render {:id 1 :name 42})
(a/prefixed {:id 1 :name \"Ada\"})
(a/prefixed {:id 1})")
        {:keys [env diagnostics]} (check/check-files [client api details base] {})
        signature (get-in env [:vars 'api/render :type])
        dependencies (contracts/dependency-paths (:specs env) signature)]
    (is (= [["client.clj" 3 "TSP2741"] ["client.clj" 4 "TSP2741"]
            ["client.clj" 5 "TSP2322"] ["client.clj" 7 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [:api/row :base/unchanged :base/identity] (get dependencies :base/identity)))
    (is (= [:api/row :details/named] (get dependencies :details/named)))))

(deftest spec-and-combines-map-checks-for-untouched-fields
  (let [base (parse/parse-string "base.clj" "(ns base (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::identity (s/keys :req-un [::id]))
(s/def ::status keyword?)
(s/def ::marked (s/keys :req [::status]))
(s/def ::tagged-id (s/or :number int? :name string?))
(s/def ::transforms-id (s/keys :req-un [::tagged-id]))")
        details (parse/parse-string "details.clj" "(ns details (:require [clojure.spec.alpha :as s]))
(s/def ::name string?)
(s/def ::named (s/keys :req-un [::name]))
(s/def ::tagged-id vector?)
(s/def ::expects-tag (s/keys :req-un [::tagged-id]))")
        api (parse/parse-string "api.clj" "(ns api (:require [base :as b] [details :as d] [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/def ::person (s/and ::b/identity ::d/named))
(s/def ::marked-person (s/and map? ::b/marked ::b/identity ::d/named))
(s/def ::tagged (s/and ::b/transforms-id ::d/expects-tag))
(s/fdef render :args (s/cat :person ::person) :ret string?)
(defn render [{:keys [id name]}] (str (inc id) (str/trim name)))
(s/fdef render-marked :args (s/cat :person ::marked-person) :ret string?)
(defn render-marked [{:keys [id name] ::b/keys [status]}] (str status (inc id) (str/trim name)))
(s/fdef transformable :args (s/cat :x ::tagged) :ret any?)
(defn transformable [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render {:id 1 :name \"Ada\"})
(a/render {:id 1})
(a/render {:name \"Ada\"})
(a/render {:id 1 :name 42})
(a/render-marked {:base/status :ready :id 1 :name \"Ada\"})
(a/render-marked {:base/status :ready :name \"Ada\"})
(a/render-marked {:base/status :ready :id 1})
(a/transformable {:tagged-id 1})
(a/transformable {:tagged-id [1]})")
        {:keys [diagnostics env]} (check/check-files [client api details base] {})
        signature (get-in env [:vars 'api/render-marked :type])
        dependencies (contracts/dependency-paths (:specs env) signature)]
    (is (= [[3 "TSP2741"] [4 "TSP2741"] [5 "TSP2322"]
            [7 "TSP2741"] [8 "TSP2741"] [10 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(= "client.clj" (:file %)) diagnostics))
    (is (= [:api/marked-person :details/named] (get dependencies :details/named)))))

(deftest collection-kind-resolves-in-the-spec-namespace
  (let [api (parse/parse-string "api.clj" "(ns api
  (:refer-clojure :exclude [vector?] :rename {set? allowed-set?})
  (:require [clojure.spec.alpha :as s] [clojure.core :as core]))
(defn vector? [x] (map? x))
(s/def ::custom (s/coll-of any? :kind vector?))
(s/def ::counts (s/coll-of int? :kind allowed-set?))
(s/def ::indices (s/every int? :kind core/vector?))
(s/def ::letters (s/coll-of char? :kind string? :into []))
(s/fdef emit :args (s/cat :custom ::custom :counts ::counts :indices ::indices :letters ::letters) :ret any?)
(defn emit [custom counts indices letters] [custom counts indices letters])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/emit {:n 1} #{1} [1] \"abc\")
(a/emit {:n 1} [1] [1] \"abc\")
(a/emit {:n 1} #{1} #{1} \"abc\")")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP9002"] ["api.clj" 8 "TSP9002"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest collection-kind-distinguishes-list-and-seq
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::integers (s/coll-of int? :kind list?))
(s/def ::sequence (s/every int? :kind seq?))
(s/fdef list-total :args (s/cat :values ::integers) :ret int?)
(defn list-total [values] (count values))
(s/fdef seq-total :args (s/cat :values ::sequence) :ret int?)
(defn seq-total [values] (count values))
(s/fdef next-list :args (s/cat :values ::integers) :ret ::integers)
(defn next-list [values] values)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(a/list-total (list 1 2))
(a/list-total '(1 2))
(a/list-total '())
(a/list-total (map identity [1 2]))
(a/seq-total (map identity [1 2]))
(a/list-total '(1 \"2\"))
(a/list-total [1 2])
(a/list-total (a/next-list '(1 2)))
(s/fdef has-list :args (s/cat :items list?) :ret int?)
(defn has-list [items] (a/list-total items))
(defn unknown-list [^clojure.lang.ISeq items] (a/list-total items))
(s/fdef grow :args (s/cat :items ::a/integers) :ret int?)
(defn grow [items] (a/list-total (conj items 3)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[5 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]
            [11 "TSP210-01"] [12 "TSP210-01"] [14 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))
    (is (= [#{:collection-elements} #{:sequence-kind} #{:sequence-kind}]
           (mapv :reasons (drop 3 issues)))))
  (let [custom (reify clojure.lang.IPersistentList
                 (seq [_] (seq [1]))
                 (count [_] 1)
                 (peek [_] 1)
                 (pop [_] ())
                 (cons [_ value] [value 1])
                 (empty [_] ())
                 (equiv [this other] (identical? this other)))]
    (is (s/valid? (s/coll-of int? :kind list?) custom))
    (is (not (s/valid? (s/coll-of int? :kind seq?) custom)))
    (is (= [2 1] (conj custom 2))))
  (is (not (s/valid? (s/coll-of int? :kind list?) (map identity [1 2])))))

(deftest collection-distinctness-rejects-proven-repeats
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::tags (s/coll-of keyword? :kind vector? :distinct true))
(s/def ::numbers (s/every number? :kind vector? :distinct true))
(s/def ::list (s/coll-of int? :kind list? :distinct true))
(s/def ::loose (s/coll-of int? :kind vector? :distinct false))
(s/fdef tags :args (s/cat :values ::tags) :ret ::tags)
(defn tags [values] values)
(s/fdef numbers :args (s/cat :values ::numbers) :ret int?)
(defn numbers [values] (count values))
(s/fdef list-length :args (s/cat :values ::list) :ret int?)
(defn list-length [values] (count values))
(s/fdef loose :args (s/cat :values ::loose) :ret int?)
(defn loose [values] (count values))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/tags [:one :two])
(a/tags [])
(a/tags [:one :one])
(a/tags (a/tags [:one :two]))
(defn repeated [x] (a/tags [:one x :one]))
(a/numbers [1 1.0])
(a/numbers [1 1])
(a/list-length '(1 2))
(a/list-length '(1 2 1))
(a/loose [1 1])
(defn unproven [x] (a/tags [x :one]))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 10 "TSP2345"] ["client.clj" 12 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "collection must contain distinct elements" (:message %)) (take 4 issues))))
  (let [spec (s/every number? :kind vector? :distinct true)]
    (is (= [true true false] (mapv #(s/valid? spec %) [[] [1 1.0] [1 1]])))))

(deftest spec-wrappers-keep-cross-namespace-input-constraints
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::row (s/nonconforming (s/keys :req-un [::id])))
(s/def ::pair (s/with-gen (s/tuple string? int?) #(throw (ex-info \"generator not invoked\" {}))))
(s/def ::broken (s/with-gen string?))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/fdef serve :args (s/cat :row ::d/row :pair ::d/pair) :ret int?)
(defn serve [{:keys [id]} [_ n]] (+ id n))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/serve {:id 2} [\"ok\" 3])
(a/serve {:id \"2\"} [\"ok\" 3])
(a/serve {} [\"ok\" 3])
(a/serve {:id 2} [\"ok\" \"3\"])")
        diagnostics (:diagnostics (check/check-files [client api domain] {}))]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2741"] ["client.clj" 5 "TSP2345"]
            ["domain.clj" 5 "TSP9002"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest map-of-kind-checks-entry-collections
  (let [api (parse/parse-string "api.clj" "(ns api
  (:refer-clojure :rename {vector? entries?})
  (:require [clojure.spec.alpha :as s]))
(s/def ::pairs (s/map-of string? int? :kind entries?))
(s/def ::index (s/map-of string? int?))
(s/fdef entries :args (s/cat :pairs ::pairs) :ret int?)
(defn entries [pairs] (count pairs))
(s/fdef index :args (s/cat :pairs ::index) :ret int?)
(defn index [pairs] (count pairs))
(s/def ::pairs-only (s/and entries? ::pairs))
(s/fdef checked-entries :args (s/cat :pairs ::pairs-only) :ret int?)
(defn checked-entries [pairs] (count pairs))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/entries [[\"good\" 1]])
(a/entries {\"bad\" 1})
(a/entries [[\"wrong\" \"2\"]])
(a/index {\"good\" 1})
(a/index [[\"wrong\" 1]])
(a/checked-entries [[\"valid\" 1]])
(a/checked-entries [[\"wrong\"]])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest spec-conjunction-reads-input-shapes-through-wrappers
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::name string?)
(s/def ::request (s/keys :req-un [::id ::name]))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/def ::wrapped (s/and map? (s/spec ::d/request :gen #(s/gen ::d/request))))
(s/def ::nonconforming (s/and map? (s/nonconforming ::d/request)))
(s/def ::configured (s/and map? (s/with-gen ::d/request #(s/gen ::d/request))))
(s/fdef display :args (s/cat :request ::wrapped) :ret string?)
(defn display [{:keys [id name]}] (str name (inc id)))
(s/fdef safe :args (s/cat :request ::nonconforming) :ret string?)
(defn safe [{:keys [name]}] (subs name 1))
(s/fdef configured-name :args (s/cat :request ::configured) :ret string?)
(defn configured-name [{:keys [name]}] (subs name 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/display {:id 1 :name \"A\"})
(a/display {:id \"1\" :name \"A\"})
(a/display {:id 1})
(a/safe {:id 1 :name \"A\"})
(a/safe {})
(a/configured-name {:id 1 :name \"A\"})
(a/configured-name {:id true :name \"A\"})")
        {:keys [diagnostics env]} (check/check-files [client api domain] {})]
    (is (= [[3 "TSP2322"] [4 "TSP2741"] [6 "TSP2741"] [6 "TSP2741"] [8 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(= "client.clj" (:file %)) diagnostics))
    (is (= [:api/wrapped :domain/request]
           (get (contracts/dependency-paths (:specs env) (t/ref-t :api/wrapped)) :domain/request)))))

(deftest spec-conjunction-retains-nullable-structural-inputs
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::name string?)
(s/def ::request (s/keys :req-un [::id ::name]))
(s/def ::maybe-request (s/nilable ::request))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/def ::present (s/and some? ::d/maybe-request))
(s/def ::optional (s/and any? ::d/maybe-request))
(s/def ::map-only (s/and map? (s/nilable ::d/request)))
(s/fdef present-name :args (s/cat :request ::present) :ret string?)
(defn present-name [{:keys [name]}] name)
(s/fdef maybe-name :args (s/cat :request ::optional) :ret (s/nilable string?))
(defn maybe-name [request] (:name request))
(s/fdef map-name :args (s/cat :request ::map-only) :ret string?)
(defn map-name [{:keys [name]}] (subs name 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/present-name {:id 1 :name \"A\"})
(a/present-name {:id 1 :name 2})
(a/present-name {:id 1})
(a/present-name nil)
(a/maybe-name {:id 1 :name \"A\"})
(a/maybe-name nil)
(a/maybe-name \"not-a-map\")
(a/map-name {:id 1 :name \"A\"})
(a/map-name {:id \"1\" :name \"A\"})
(a/map-name nil)")
        {:keys [diagnostics env]} (check/check-files [client api domain] {})]
    (is (= [[3 "TSP2322"] [4 "TSP2741"] [5 "TSP2345"] [8 "TSP2345"] [10 "TSP2322"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(= "client.clj" (:file %)) diagnostics))
    (is (= [:api/present :domain/maybe-request]
           (get (contracts/dependency-paths (:specs env) (t/ref-t :api/present)) :domain/maybe-request)))))

(deftest spec-conjunction-uses-tagged-alternatives-as-input-shapes
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::text string?)
(s/def ::value int?)
(s/def ::message (s/keys :req-un [::text]))
(s/def ::metric (s/keys :req-un [::value]))
(s/def ::event (s/or :message ::message :metric ::metric))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/def ::event (s/and map? ::d/event (s/tuple keyword? map?)))
(s/fdef payload-size :args (s/cat :event ::event) :ret int?)
(defn payload-size [event] (count event))
(s/fdef make-message :args (s/cat :text string?) :ret ::event)
(defn make-message [text] {:text text})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/payload-size {:text \"ok\"})
(a/payload-size {:value 2})
(a/payload-size (a/make-message \"ok\"))
(a/payload-size {:text 2})
(a/payload-size {:value \"2\"})
(a/payload-size {})
(a/payload-size \"string\")")
        {:keys [diagnostics env]} (check/check-files [client api domain] {})]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [5 6 7 8])
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= {:domain/event [:api/event :domain/event]
            :domain/message [:api/event :domain/message]}
           (select-keys (contracts/dependency-paths (:specs env) (t/ref-t :api/event))
                        [:domain/event :domain/message])))))

(deftest spec-conjunction-retains-merged-map-inputs
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::label string?)
(s/def ::header (s/keys :req-un [::id]))
(s/def ::content (s/keys :req-un [::label]))
(s/def ::message (s/merge ::header (s/nonconforming ::content)))")
        api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/def ::request (s/and map? (s/spec ::d/message)))
(s/fdef display :args (s/cat :request ::request) :ret string?)
(defn display [{:keys [id label]}] (str (subs label 0) (inc id)))
(s/fdef make-request :args (s/cat :label string?) :ret ::request)
(defn make-request [label] {:id 1 :label label})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/display {:id 1 :label \"ok\"})
(a/display (a/make-request \"ok\"))
(a/display {:label \"missing\"})
(a/display {:id 1})
(a/display {:id \"1\" :label \"ok\"})
(a/display {:id 1 :label 2})
(a/display nil)")
        {:keys [diagnostics env]} (check/check-files [client api domain] {})]
    (is (= [[4 "TSP2741"] [5 "TSP2741"] [6 "TSP2322"] [7 "TSP2322"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(= "client.clj" (:file %)) diagnostics))
    (is (= [:api/request :domain/message]
           (get (contracts/dependency-paths (:specs env) (t/ref-t :api/request)) :domain/message)))))

(deftest collection-specs-check-maps-as-entry-collections
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::entry (s/tuple keyword? int?))
(s/def ::entries (s/coll-of ::entry :min-count 1 :max-count 2))
(s/def ::mapped (s/map-of keyword? int? :min-count 1 :max-count 2))
(s/fdef total :args (s/cat :entries ::entries) :ret number?)
(defn total [entries] (reduce + (map (fn [[_ value]] value) entries)))
(s/fdef relay :args (s/cat :entries ::mapped) :ret number?)
(defn relay [entries] (total entries))
(s/fdef wrap :args (s/cat) :ret ::entries)
(defn wrap [] {:good 1})
(s/fdef vector-only :args (s/cat :entries (s/coll-of ::entry :kind vector?)) :ret int?)
(defn vector-only [entries] (count entries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/total {:a 1 :b 2})
(a/total {\"bad\" 2})
(a/total {:a \"2\"})
(a/total {})
(a/total {:a 1 :b 2 :c 3})
(a/total [[:a 1]])
(a/total [[:a \"2\"]])
(a/total \"bad\")
(a/total nil)
(a/vector-only [[:a 1]])
(a/vector-only {:a 1})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [3 4 5 6 8 9 10 12])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-kind-collection-specs-use-named-entry-tuples
  (let [domain (parse/parse-string "domain.clj" "(ns domain (:require [clojure.spec.alpha :as s]))
(s/def ::entry (s/tuple string? int?))
(s/def ::entry-alias ::entry)")
        api (parse/parse-string "api.clj" "(ns api (:refer-clojure :rename {map? index?})
  (:require [clojure.spec.alpha :as s] [domain :as d]))
(s/def ::index (s/and index? (s/coll-of ::d/entry-alias :kind index? :count 1)))
(s/def ::sampled (s/every (s/spec (s/tuple string? int?)) :kind index? :min-count 1))
(s/fdef total :args (s/cat :entries ::index) :ret number?)
(defn total [entries] (reduce + (vals entries)))
(s/fdef sampled :args (s/cat :entries ::sampled) :ret int?)
(defn sampled [entries] (count entries))
(s/fdef make-index :args (s/cat) :ret ::index)
(defn make-index [] {\"good\" 1})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/total {\"a\" 1})
(a/total {:a 1})
(a/total {\"a\" \"1\"})
(a/total {})
(a/total {\"a\" 1 \"b\" 2})
(a/total [[\"a\" 1]])
(a/sampled {\"a\" 1 \"b\" 2})
(a/sampled {\"a\" nil})
(a/sampled [])
(a/total (a/make-index))")
        {:keys [diagnostics env]} (check/check-files [client api domain] {})
        specs (:specs env)]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP330-01"] ["client.clj" 6 "TSP330-01"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [:api/index :domain/entry-alias :domain/entry]
           (get (contracts/dependency-paths specs (t/ref-t :api/index)) :domain/entry)))))

(deftest seqable-spec-checks-arrays-and-jvm-collection-interfaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::input clojure.core/seqable?)
(s/fdef length :args (s/cat :values ::input) :ret int?)
(defn length [values] (count (seq values)))
(s/fdef wrapped :args (s/cat :values #(seqable? %)) :ret int?)
(defn wrapped [values] (count (seq values)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/length nil)
(a/length {:a 1})
(a/length (int-array [1 2]))
(a/length (into-array String [\"a\"]))
(a/length (StringBuilder. \"ab\"))
(a/length (java.util.ArrayList.))
(a/length 42)
(a/length (java.util.Date.))
(a/length (.iterator (java.util.ArrayList.)))
(a/wrapped (boolean-array [true]))
(a/wrapped true)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"]
            ["client.clj" 12 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= "42 is not assignable to :api/input (seqable?)" (:message (first diagnostics))))
    (is (= "true is not assignable to seqable?" (:message (peek diagnostics))))))

(deftest counted-spec-distinguishes-constant-time-counting-from-count
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::fast counted?)
(s/def ::wrapped #(clojure.core/counted? %))
(s/fdef length :args (s/cat :value ::fast) :ret int?)
(defn length [value] (count value))
(s/fdef wrapped :args (s/cat :value ::wrapped) :ret int?)
(defn wrapped [value] (count value))
(s/fdef has-count :args (s/cat :value any?) :ret boolean?)
(defn has-count [value] (counted? value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/length {}))
(inc (a/length [1]))
(inc (a/length '(1)))
(inc (a/wrapped #{1}))
(a/length (map inc [1]))
(a/length (java.util.ArrayList.))
(a/length nil)
(a/wrapped (int-array 2))
(defn by-kind [^clojure.lang.ISeq x] (a/length x))
(a/has-count :value)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (counted? '(1)))
  (is (not (counted? (map inc [1]))))
  (is (not (counted? (int-array 2)))))

(deftest sequential-spec-checks-the-jvm-marker-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::ordered sequential?)
(s/def ::wrapped #(clojure.core/sequential? %))
(s/fdef preserve :args (s/cat :value ::ordered) :ret ::ordered)
(defn preserve [value] value)
(s/fdef render :args (s/cat :value ::wrapped) :ret string?)
(defn render [value] (str value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/preserve [1 2])
(a/preserve '(1 2))
(a/preserve (map inc [1 2]))
(a/preserve {:a 1})
(a/preserve #{1})
(a/render [1])
(a/render #{1})
(a/preserve (java.util.ArrayList.))
(defn by-kind [^clojure.lang.ISeq x] (a/preserve x))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= #{:sequence-kind} (:reasons (peek diagnostics)))))
  (is (sequential? (map inc [1 2])))
  (is (not (sequential? {:a 1})))
  (is (not (sequential? (java.util.ArrayList.)))))

(deftest associative-and-indexed-specs-check-collection-capabilities
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::entries #(associative? %))
(s/fdef copy-value :args (s/cat :x ::entries) :ret ::entries)
(defn copy-value [x] x)
(s/fdef read-first :args (s/cat :x indexed?) :ret any?)
(defn read-first [x] (nth x 0 nil))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/copy-value {:id 1})
(a/copy-value [1])
(a/copy-value #{1})
(a/copy-value (java.util.HashMap.))
(a/read-first [1])
(a/read-first {:id 1})
(a/read-first \"one\")")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest qualified-key-writes-preserve-checked-value-types-across-files
  (let [contracts (parse/parse-string "contracts.clj" "(ns contracts (:require [clojure.spec.alpha :as s]))
(s/def :item/label (s/nilable string?))
(s/def :item/choice (s/or :pair (s/tuple string? int?) :category keyword?))
(s/fdef require-label :args (s/cat :label string?) :ret string?)
(defn require-label [label] (subs label 0))")
        producer (parse/parse-string "producer.clj" "(ns producer (:require [contracts]))
(defn make-item [] (assoc {} :item/label \"ready\"))
(defn edited [] (update {:item/label nil} :item/label (constantly \"ready\")))
(defn picked [] (assoc {} :item/choice [\"one\" 1]))
(defn unset [] (assoc {} :item/label nil))
(defn wrong-write [] (assoc {} :item/label 7))")
        client (parse/parse-string "client.clj" "(ns client (:require [producer :as p] [contracts :as c]))
(c/require-label (:item/label (p/make-item)))
(c/require-label (:item/label (p/edited)))
(let [[label n] (:item/choice (p/picked))] (c/require-label label) (inc n))
(c/require-label (:item/label (p/unset)))")
        diagnostics (:diagnostics (check/check-files [client producer contracts] {}))]
    (is (= [["client.clj" 5 "TSP2531"] ["producer.clj" 6 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest an-unknown-qualified-key-write-remains-inconclusive
  (let [client (parse/parse-string "client.clj"
                                   "(ns client (:require [api]))
(defn- store [method] {:api/method method})
(defn- bad [] {:api/method :trace})")
        issues (fn [opts] (:diagnostics (check/check-files [client api] opts)))
        default (issues {})]
    (is (= [[2 "TSP210-01" :warning] [3 "TSP2322" :error]]
           (mapv (juxt (comp :row :pos) :code :severity) default)) (pr-str default))
    (is (= #{:unknown} (:reasons (first default))))
    (is (= ["TSP210-01" :error] ((juxt :code :severity) (first (issues {:strict true})))))))

(deftest unknown-qualified-key-writes-do-not-prove-reads-in-another-file
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def :job/label string?)
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (subs value 0))
(defn from-literal [value] {:job/label value})
(defn from-assoc [value] (assoc {} :job/label value))
(defn from-update [value] (update {:job/label \"old\"} :job/label (constantly value)))
(defn from-path [value] (assoc-in {} [:job :job/label] value))
(defn from-good [] (assoc {} :job/label \"ready\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label (:job/label (a/from-literal 42)))
(a/label (:job/label (a/from-assoc 42)))
(a/label (:job/label (a/from-update 42)))
(a/label (get-in (a/from-path 42) [:job :job/label]))
(a/label (:job/label (a/from-good)))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5] ["api.clj" 6] ["api.clj" 7] ["api.clj" 8]
            ["client.clj" 2] ["client.clj" 3] ["client.clj" 4] ["client.clj" 5]]
           (mapv (juxt :file (comp :row :pos)) diagnostics))
        (pr-str diagnostics))
    (is (every? #(and (= "TSP210-01" (:code %)) (= #{:unknown} (:reasons %)))
                diagnostics))))

(deftest primitive-double-hints-convert-numeric-call-arguments
  (let [api (parse/parse-string "tiles.clj" "(ns tiles)
(defn coord [^double x ^double y ^long zoom]
  {:x (* x zoom) :y (* y zoom)})
(defn boxed {:t/sig '[double? :-> double?]} [x] x)
(coord 1 2 3)
(coord 1/2 1M 3)
(apply coord [1 2 3])
(coord :bad 2 3)
(coord nil 2 3)
(boxed 1)
((fn [^double x] x) 1)
((fn [^double x] x) :bad)
(let [coordinate (fn [^double x] x)] (apply coordinate [1]))")
        result (check/check-files [api] {})
        issues (:diagnostics result)]
    (is (= [[8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "double" (main/type-at result "tiles.clj" 3 10)))))

(deftest absolute-values-preserve-fixed-ranges-and-long-overflow
  (let [source (parse/parse-string "absolute.clj" "(ns absolute (:require [clojure.spec.alpha :as s]))
(defn amount {:t/sig '[(s/int-in -5 4) :-> (s/int-in 0 6)]} [n] (abs n))
(defn short-range {:t/sig '[(s/int-in -5 4) :-> (s/int-in 0 5)]} [n] (abs n))
(defn offset {:t/sig '[(s/int-in -9 -1) :-> (s/int-in 2 10)]} [n] (apply abs [n]))
(defn shifted {:t/sig '[(s/int-in -9 -1) :-> (s/int-in 3 10)]} [n] (apply abs [n]))
(defn natural {:t/sig '[nat-int? :-> nat-int?]} [n] n)
(natural (abs (int -2147483648)))
(natural (abs -9223372036854775808))
(let [f abs] (f -8))
(abs -9223372036854775808)
(abs -1N)
(abs -0.5)")
        rebound (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs-fn {#'abs identity} (fn [] nil))
(abs -7)")
        result (check/check-files [source] {})]
    (is (= [[3 "TSP2322"] [5 "TSP2322"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result))) (pr-str (:diagnostics result)))
    (is (= ["8" "-9223372036854775808" "integer?" "number?"]
           (mapv #(main/type-at result "absolute.clj" % 1) (range 9 13))))
    (is (= "int?" (main/type-at (check/check-files [rebound] {}) "rebound.clj" 3 1)))
    (is (= [2147483648 Long/MIN_VALUE] [(abs Integer/MIN_VALUE) (abs Long/MIN_VALUE)]))))

(deftest unknown-absolute-values-trace-a-single-input
  (let [source (parse/parse-string "absolute.clj" "(ns absolute)
(defn untyped [x] (odd? (abs x)))
(defn typed [^long x] (odd? (abs x)))
(defn multiple [x y] (odd? (max (abs x) (abs y))))")
        issues (:diagnostics (check/check-files [source] {}))
        sites (group-by #(get-in % [:pos :row]) issues)]
    (is (= {"TSP210-01" 7} (frequencies (map :code issues))) (pr-str issues))
    (is (empty? (sites 3)))
    (is (= ["x" "x"] (mapv #(get-in % [:unknown-origin :symbol]) (sites 2))))
    (is (= [nil "x" "x" "y" "y"] (mapv #(get-in % [:unknown-origin :symbol]) (sites 4))))))

(deftest unchecked-arithmetic-checks-operands-before-wrapping
  (let [source (parse/parse-string "int.clj" "(ns ints (:require [clojure.spec.alpha :as s]))
(unchecked-int \\a)
(unchecked-byte 257)
(unchecked-long \\a)
(unchecked-add-int 2147483647 1)
(unchecked-divide-int 1 0)
(let [f unchecked-subtract-int] (f 1 :x))
(apply unchecked-remainder-int [1 0])
(unchecked-inc-int 2147483648)
(unchecked-char 97)
(unchecked-float 1)
(unchecked-double 2)
(unchecked-dec-int -2147483648)
(unchecked-negate-int -2147483648)
(unchecked-multiply-int 65536 65536)
((partial unchecked-add-int 2147483647) 1)
(apply unchecked-divide-int [-2147483648 -1])
(unchecked-remainder-int -7 3)
(unchecked-short 65535)
(unchecked-long 9223372036854775808N)
(unchecked-int 2147483648)
(unchecked-inc-int 1.5)
(unchecked-divide-int 5 0.5)
(unchecked-subtract-int 5 6)
(unchecked-int :k)
(unchecked-add-int 1)
(unchecked-char \\b)
(unchecked-int (unchecked-char 65))
(let [f unchecked-byte] (f -129))
(defn bounded {:t/sig '[(s/int-in 1 10) :-> (s/int-in 2 20)]} [x]
  (unchecked-multiply-int x 2))
(assoc! (transient []) (unchecked-byte 0) 1)
(assoc! (transient []) (unchecked-int 0) 1)")
        r (check/check-files [source] {:strict-nil true})]
    (is (= [[4 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"]
            [23 "TSP2345"] [25 "TSP2345"] [26 "TSP2554"] [32 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["97" "1" "int?" "-2147483648" "t/never" "int?" "t/never" "t/never"
            "java.lang.Character" "java.lang.Float" "double?" "2147483647" "-2147483648" "0"
            "-2147483648" "-2147483648" "-1" "-1" "-9223372036854775808" "-2147483648"
            "2" "t/never" "-1" "int?" "int?" "java.lang.Character" "65" "127"]
           (mapv #(main/type-at r "int.clj" % 1) (range 2 30)))))
  (let [source (parse/parse-string "rebound.clj" "(ns ints)
(with-redefs-fn {#'unchecked-inc-int identity #'unchecked-int identity} (fn [] nil))
(unchecked-inc-int 1)
(unchecked-int 1)")
        r (check/check-files [source] {})]
    (is (= ["int?" "int?"] (mapv #(main/type-at r "rebound.clj" % 1) [3 4]))))
  (is (= Integer/MIN_VALUE (unchecked-inc-int 2147483647) (unchecked-int 2147483648)))
  (is (thrown? ArithmeticException (unchecked-inc-int 2147483648)))
  (is (thrown? ArithmeticException (unchecked-divide-int 5 0.5)))
  (is (thrown? ClassCastException (unchecked-long \a))))

(deftest exact-division-checks-zero-at-the-step-that-uses-it
  (let [source (parse/parse-string "divide.clj" "(ns divide)
(num 1)
(num nil)
(rationalize 1.5)
(numerator 1/2)
(denominator 42)
(numerator (/ 1 3))
(denominator (rationalize 0.25))
(/ 1 2)
(/ 4 2)
(/ 1 0)
(/ 0)
(/ 1 0.0)
(apply / [1 0.0])
(quot 1 0.0)
(rem 1/2 0)
(mod 0.5 0)
(rationalize nil)
(num :x)
(rationalize :x)
(/ 1 0 1.0)
(/ 1 1.0 0)
(/ 0.0)
(/ 2)
(/ 2 3 4)")
        r (check/check-files [source] {:strict-nil true})]
    (is (= [6 11 12 14 15 16 17 19 20 21 23] (mapv (comp :row :pos) (:diagnostics r))))
    (is (every? #(= "TSP2345" (:code %)) (:diagnostics r)))
    (is (= ["1" "nil?" "3/2" "1" "1" "4" "1/2" "2" "t/never" "t/never" "double?"
            "t/never" "t/never" "t/never" "t/never" "nil?" "t/never" "double?" "t/never" "1/2" "1/6"]
           (mapv #(main/type-at r "divide.clj" % 1)
                 [2 3 4 5 7 8 9 10 11 12 13 14 15 16 17 18 21 22 23 24 25]))))
  (is (thrown? ArithmeticException (/ 1 0 1.0)))
  (is (= ##Inf (/ 1 1.0 0)))
  (is (thrown? ArithmeticException (apply / [1 0.0])))
  (is (thrown? ArithmeticException (quot 1 0.0)))
  (is (= 4 (denominator (rationalize 0.25))))
  (is (nil? (num nil)))
  (is (nil? (rationalize nil))))

(deftest rational-results-and-indirect-division-respect-the-call-site
  (let [source (parse/parse-string "fractions.clj" "(ns fractions)
(let [d /] (d 1 0.0))
((partial / 1) 0.0)
(apply / [1.0 0])
(let [d /] (d 1 2))
((partial / 1) 0)
(denominator (/ 4 2))
(numerator (rationalize 1.25M))
(rationalize 2.0)
(num 1/2)
(num 3M)
(num nil)
(defn f {:t/sig '[int? :-> number?]} [n] (/ n 0))
(defn g {:t/sig '[number? :-> number?]} [n] (/ n 0))
(defn frac {:t/sig '[ratio? :-> ratio?]} [x] x)
(frac (/ 1 3))
(frac (/ 4 2))
(denominator (/ 1N 3N))
(denominator (/ 1.0 3.0))")
        r (check/check-files [source] {:strict-nil true})]
    (is (= [2 3 4 6 7 13 17 19] (mapv (comp :row :pos) (:diagnostics r))))
    (is (every? #(= "TSP2345" (:code %)) (:diagnostics r)))
    (is (= ["1/2" "5" "2N" "1/2" "3M" "nil?" "ratio?" "3"]
           (mapv #(main/type-at r "fractions.clj" % 1) [5 8 9 10 11 12 16 18]))))
  (let [source (parse/parse-string "rebound.clj" "(ns rebound)
(with-redefs-fn {#'/ (fn [_ _] 1) #'rationalize identity} (fn [] nil))
(/ 1 0)
(rationalize 1.25)")
        r (check/check-files [source] {})]
    (is (empty? (:diagnostics r)))
    (is (= ["number?" "number?"] (mapv #(main/type-at r "rebound.clj" % 1) [3 4])))))

(deftest arithmetic-retains-exact-results-and-checks-intermediate-values
  (let [source (parse/parse-string "arithmetic.clj" "(ns arithmetic)
(+)
(*)
(+' nil)
(apply * [nil])
(+ 1 2 3)
(- 8 3 2)
(* 6 7)
(/ 1 (- 2 2))
(rem 1 (dec 1))
(quot 3 (* 42 0))
(denominator (+ 1/3 1/3))
(inc' 1/3)
((partial * 3) 1/2)
(let [op -] (op 5/6 1/2))
(inc 1.5)
(dec 1.5)
(+ nil 1)
(* :bad)
(inc 9223372036854775807)
(apply inc [9223372036854775807])
(let [plus +] (plus 9223372036854775807 1 -1))
((partial * 9223372036854775807) 2 0)
(+' 9223372036854775807 1 -1)
(+ 9223372036854775807 1 -1)")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [9 10 11 18 19 21 22 23] (mapv (comp :row :pos) (:diagnostics result))))
    (is (every? #(= "TSP2345" (:code %)) (:diagnostics result)))
    (is (= ["0" "1" "nil?" "nil?" "6" "3" "42" "t/never" "t/never" "t/never"
            "3" "4/3" "3/2" "1/3" "double?" "double?" "int?" "t/never" "t/never"
            "t/never" "9223372036854775807N" "int?"]
           (mapv #(main/type-at result "arithmetic.clj" % 1) (concat (range 2 18) (range 20 26))))))
  (is (nil? (+ nil)))
  (is (nil? (* nil)))
  (is (thrown? ArithmeticException (apply + [Long/MAX_VALUE 1 -1])))
  (is (thrown? ArithmeticException ((partial * Long/MAX_VALUE) 2 0)))
  (is (= 3 (denominator (+ 1/3 1/3)))))

(deftest ordinary-arithmetic-proves-ranges-and-respects-redefinitions
  (let [source (parse/parse-string "bounded.clj" "(ns bounded (:require [clojure.spec.alpha :as s]))
(defn add {:t/sig '[(s/int-in 0 4) :-> (s/int-in 2 6)]} [x] (+ x 2))
(defn neg {:t/sig '[(s/int-in -1 2) :-> (s/int-in -1 2)]} [x] (- x))
(defn diff {:t/sig '[(s/int-in 0 4) :-> (s/int-in -2 2)]} [x] (apply - [x 2]))
(defn product {:t/sig '[(s/int-in -1 2) :-> (s/int-in -2 3)]} [x] ((partial * -2) x))
(defn too-small {:t/sig '[(s/int-in 0 4) :-> (s/int-in 2 5)]} [x] (+ x 2))
(defn sum {:t/sig '[(s/coll-of int?) :-> int?]} [xs] (apply + xs))
(defn maybe {:t/pure true :t/sig '[:-> nil?]} [] (* nil))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [[6 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (let [source (parse/parse-string "replaced.clj" "(ns replaced)
(with-redefs-fn {#'+ - #'- + #'inc dec} (fn [] nil))
(+ 1 2)
(- 4 3)
(inc 3)")
        result (check/check-files [source] {})]
    (is (= ["int?" "int?" "int?"] (mapv #(main/type-at result "replaced.clj" % 1) [3 4 5])))))

(deftest arithmetic-reductions-preserve-order-and-converge-for-growing-ranges
  (let [source (parse/parse-string "fold.clj" "(ns fold)
(reduce + (range 4))
(reduce + 0 (range 200))
(reduce - [10 3 1])
(reduce * 1 [3 4 5])
(reduce / [1 2 3])
(apply reduce [+ 0 [1 2 3]])
(let [sum +] (reduce sum [1 2 3]))
((partial reduce +) [1 2 3])
(reduce + (range 1000))
(reduce + [9223372036854775807 1 -1])
(reduce / [1 0 2])
(reduce + (range 25))
(reduce + (range 17))")
        r (check/check-files [source] {:strict-nil true})]
    (is (= [[11 "TSP2345"] [12 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r))))
    (is (= ["6" "int?" "6" "60" "1/6" "6" "6" "6" "int?" "t/never" "t/never" "int?" "int?"]
           (mapv #(main/type-at r "fold.clj" % 1) (range 2 15)))))
  (is (= 1/6 (reduce / [1 2 3])))
  (is (thrown? ArithmeticException (reduce + [Long/MAX_VALUE 1 -1]))))

(deftest character-codes-survive-capture-composition-and-branch-joins
  (let [source (parse/parse-string "chars.clj" "(ns chars)
((partial int \\a))
((comp long identity) \\a)
(int (char 65))
(int (unchecked-char -1))
(unchecked-int (char 65535))
(int (if (pos? (rand)) \\a \\b))
(int (if (pos? (rand)) \\b \\a))
(int (if (pos? (rand)) \\a \\a))
(apply char [65536])
(let [f char] (f -1))
(char 65536)
((comp byte identity) \\uFFFF)
(int (first [\\a \\b]))
(int \\newline)
(int (char 1/2))")
        r (check/check-files [source] {:strict-nil true})]
    (is (= [[10 "TSP2345"] [11 "TSP2345"] [13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["(s/int-in 97 98)" "(s/int-in 97 98)" "(s/int-in 65 66)"
            "(s/int-in 65535 65536)" "65535" "(s/int-in 97 99)" "(s/int-in 97 99)"
            "(s/int-in 97 98)" "t/never" "t/never" "java.lang.Character" "t/never"
            "(s/int-in 97 98)" "(s/int-in 10 11)" "(s/int-in 0 1)"]
           (mapv #(main/type-at r "chars.clj" % 1) (range 2 17))))))

(deftest sign-ranges-use-core-predicate-names
  (doseq [predicate '[pos-int? nat-int? neg-int?]]
    (let [range-type (t/fixed-integer-predicate-range predicate)]
      (is (= (str predicate) (t/show range-type)))
      (is (= range-type (t/builtin-predicate-type (symbol (t/show range-type)))))))
  (is (= "(s/int-in 1 9223372036854775807)" (t/show (t/fixed-int-range 1 Long/MAX_VALUE))))
  (is (= "(s/int-in -10 0)" (t/show (t/fixed-int-range -10 0))))
  (is (= "(s/and pos-int? even?)"
         (t/show (assoc (t/fixed-integer-predicate-range 'pos-int?) :numeric-predicates #{'even?}))))
  (let [source "(ns ids)
(defn lookup {:t/sig '[pos-int? :-> pos-int?]} [id] id)
(defn read-id {:t/sig '[(s/nilable (t/or pos-int? string?)) :-> pos-int?]} [id] (lookup id))"
        result (check/check-files [(parse/parse-string "ids.clj" source)] {})]
    (is (= ["id can be (s/nilable string?), which is not assignable to pos-int?"]
           (mapv :message (filter #(= :error (:severity %)) (:diagnostics result)))))))

(deftest union-errors-isolate-incompatible-local-alternatives
  (let [source "(ns alternatives)
(defn number-only {:t/sig '[number? :-> number?]} [x] x)
(defn row {:t/sig '[(t/or int? (s/coll-of boolean? :kind sequential?)) :-> number?]} [bottom]
  (number-only bottom))
(defn none {:t/sig '[(t/or keyword? string?) :-> number?]} [x] (number-only x))
(defn maybe {:t/sig '[(s/nilable int?) :-> number?]} [x] (number-only x))"
        result (check/check-files [(parse/parse-string "alternatives.clj" source)] {})
        [mixed all-bad nullable :as issues] (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= ["TSP2345" "TSP2345" "TSP2531"] (mapv :code issues)) (pr-str issues))
    (is (= "bottom can be (s/coll-of boolean? :kind sequential?), which is not assignable to number?"
           (:message mixed)))
    (is (str/starts-with? (:message all-bad) "(t/or "))
    (is (str/starts-with? (:message nullable) "x may be nil"))))

(deftest union-errors-link-repeated-uses-to-the-same-expression
  (let [source "(ns choices)
(defn number-only {:t/sig '[number? :-> number?]} [x] x)
(defn choose [flag]
  (let [id (if flag 1 \"bad\")
        alias id]
    (number-only id)
    (number-only alias)
    (let [id (if flag 1 :bad)] (number-only id))))
(defn nullable [flag] (let [id (if flag 1 nil)] (number-only id)))"
        issues (filter #(= :error (:severity %))
                       (:diagnostics (check/check-files [(parse/parse-string "choices.clj" source)] {})))]
    (is (= ["TSP2345" "TSP2345" "TSP2345" "TSP2531"] (mapv :code issues)) (pr-str issues))
    (is (= [4 4 8 9] (mapv #(get-in % [:related 0 :pos :row]) issues)) (pr-str issues))
    (is (= "this expression supplies the local value" (get-in (first issues) [:related 0 :message])))
    (is (= "this expression can produce nil" (get-in (last issues) [:related 0 :message])))))

(deftest union-errors-name-rejected-call-results-and-link-the-definition
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn clean {:t/sig '[any? :-> (s/nilable (t/or string? number? boolean?))]} [x]
  (if (number? x) x (str x)))
(defn maybe {:t/sig '[any? :-> (t/or int? string?)]} [x] (if x 1 \"bad\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn read-it [x] (count (a/clean x)))
(defn use-it [x] (inc (a/maybe x)))
(defn nested [x] (inc (if x 1 \"bad\")))
(defn shadow [x] (let [maybe (fn [_] (if x 1 \"bad\"))] (inc (maybe x))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [2 3 4 5] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= "TSP2345" (:code %)) issues))
    (is (= "the return type of a/clean includes (t/or number? boolean?), which is not assignable to t/count-input"
           (:message (first issues))))
    (is (= "the return type of a/maybe includes string?, which is not assignable to number?" (:message (second issues))))
    (is (= [["api.clj" 2 7] ["api.clj" 4 7] nil nil]
           (mapv (fn [issue]
                   (when-let [{:keys [file pos]} (first (:related issue))]
                     [file (:row pos) (:col pos)]))
                 issues)))))

(deftest sign-guards-narrow-boxed-fixed-integers
  (let [file (parse/parse-string "ids.clj" "(ns ids)
(defn take-id {:t/sig '[pos-int? :-> string?]} [x] (str x))
(defn boxed [^Integer x] (when (pos? x) (take-id x)))
(defn java [s] (let [x (Integer/parseInt s)] (if (pos? x) (take-id x) (take-id x))))
(defn zero [^Long x] (when (zero? x) (take-id x)))
(defn short-id [^Short x] (when (neg? x) (take-id x)))
(defn bad [^Integer x] (when (neg? x) (take-id x)))")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))

(deftest ordered-boxed-integers-retain-both-sides-of-the-comparison
  (let [file (parse/parse-string "ordered.clj" "(ns ordered)
(defn take-id {:t/sig '[pos-int? :-> string?]} [x] (str x))
(defn gt [^Integer x] (if (> x 0) (take-id x) (take-id x)))
(defn rev [^Byte x] (if (< 0 x) (take-id x) (take-id x)))
(defn pred [^Short x] (if (pos-int? x) (take-id x) (take-id x)))
(defn java [s] (let [x (Long/parseLong s)] (if (>= x 1) (take-id x) (take-id x))))")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))))
