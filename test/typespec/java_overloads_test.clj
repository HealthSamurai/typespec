(ns typespec.java-overloads-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.java :as java]
            [typespec.main :as main]
            [typespec.parse :as parse]))

(deftest missing-subclass-contracts-are-local-to-the-positive-branch
  (let [source "(ns pool (:import [missing.jdbc Pool] [javax.sql DataSource]))
(defn guarded [^DataSource ds]
  (if (instance? Pool ds)
    (.poolSize ^Pool ds)
    (.poolSize ds)))
(defn alias [^DataSource ds]
  (when-let [^Pool pool (when (instance? Pool ds) ds)]
    (.poolSize pool)))
(defn inherited [^DataSource ds]
  (when (instance? Pool ds) (.getConnection ds 1)))
(defn known [^java.util.Collection xs]
  (when (instance? java.util.ArrayList xs) (.ensureCapacitty xs 1)))
(defn shadow [^DataSource ds ^DataSource other]
  (when (instance? Pool ds) (let [ds other] (.poolSize ds))))
(defn explicit-owner [^DataSource ds]
  (when (instance? Pool ds) (DataSource/.poolSize ds)))
(defn shadow-class [^DataSource ds ^Class Pool]
  (when (instance? Pool ds) (.poolSize ds)))"
        opts {:levels {'TSP510-01 :warning}}
        issues (:diagnostics (check/check-files [(parse/parse-string "pool.clj" source)] opts))]
    (is (= [[4 "TSP510-01"] [5 "TSP2339"] [8 "TSP510-01"]
            [10 "TSP2554"] [12 "TSP2339"] [14 "TSP2339"]
            [16 "TSP2339"] [18 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= [#{:class-not-found} #{:class-not-found}]
           (mapv :reasons (filter #(= "TSP510-01" (:code %)) issues))))))

(deftest clojure-default-imports-support-interop
  (let [source "(ns default-imports)
(instance? BigDecimal 1M)
(Class/.getName BigInteger)
(Class/.getName BigInteger/1)
(Class/.getName Callable)
(let [BigDecimal String] (instance? BigDecimal \"label\"))
(defn invoke-task [^Callable callback] (.call callback))
(BigInteger. 42)"
        result (check/check-files [(parse/parse-string "default-imports.clj" source)] {})
        issues (:diagnostics result)]
    (is (= [[8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["true" "\"java.math.BigInteger\"" "\"[Ljava.math.BigInteger;\""
            "\"java.util.concurrent.Callable\"" "true"]
           (mapv #(main/type-at result "default-imports.clj" % 1) (range 2 7))))))

(deftest literal-var-references-retain-their-compiler-class
  (let [provider (parse/parse-string "provider.clj" "(ns var-provider)
(declare pending)")
        file "var-receivers.clj"
        client (parse/parse-string file "(ns var-receivers (:require [var-provider :as p :refer [pending]]))
(.hasRoot #'p/pending)
(.isBound (var p/pending))
(let [pending :local, root #'pending] (.hasRoot root))
(let [root (var p/pending)] (.isBound root))
(defn lookup [] #'p/pending)
(.hasRoot (lookup))")
        result (check/check-files [client provider] {})
        issues (:diagnostics result)]
    (is (= [[7 "TSP7023"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= (repeat 4 "boolean") (map #(main/type-at result file % 1) (range 2 6))))))

(deftest compatible-expression-hints-preserve-clojure-value-shapes
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::payload (s/tuple int? string?))
(s/def ::label string?)
(s/def ::entry (s/keys :req-un [::label]))
(s/def ::two (s/and string? #(= 2 (count %))))
(s/fdef payload :args (s/cat) :ret ::payload)
(defn payload [] ^clojure.lang.IPersistentVector (vector 7 \"ready\"))
(s/fdef entry :args (s/cat) :ret ::entry)
(defn entry [] ^clojure.lang.IPersistentMap (assoc {} :label \"ready\"))
(s/fdef text :args (s/cat :flag boolean?) :ret (s/nilable ::two))
(defn text [flag] ^CharSequence (if flag (str \"😀\") nil))
(s/fdef bad-payload :args (s/cat) :ret ::payload)
(defn bad-payload [] ^clojure.lang.IPersistentVector (vector \"wrong\" 7))
(defn bad-hint [] ^String (vector 7 \"ready\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(let [[number text] (a/payload)] [(inc number) (subs text 0)])
(let [{:keys [label]} (a/entry)] (subs label 0))
(.length ^CharSequence (str \"😀\"))
(subs (a/text true) 0)
(inc (second (a/payload)))
(defn maybe-length [flag] (.length ^CharSequence (if flag (str \"😀\") nil)))")
        issues (:diagnostics (check/check-files [client api] {:strict-nil true}))]
    (is (= [["api.clj" 13 "TSP2322"] ["api.clj" 14 "TSP2322"]
            ["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"vector element 0" (:message (first issues))))))

(deftest source-classes-expose-overloads-from-multiple-java-interfaces
  (let [api (parse/parse-string "api.clj" "(ns api)
(defrecord Lookup [value]
  java.util.function.Supplier
  (get [_] value))
(defn lookup [] (->Lookup \"ready\"))
(deftype Receiver []
  java.util.function.IntConsumer
  (^void accept [_ ^int x] nil)
  java.util.function.Consumer
  (^void accept [_ ^Object x] nil))
(defn receiver [] (->Receiver))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [api Lookup Receiver]))
(.get ^Lookup (a/lookup))
(.get ^Lookup (a/lookup) :value)
(.get ^Lookup (a/lookup) :one :two)
(.accept ^Receiver (a/receiver) (int 7))
(.accept ^Receiver (a/receiver) \"ready\")
(.accept ^Receiver (a/receiver))
(.accept ^java.util.function.IntConsumer (a/receiver) \"bad\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2554"] ["client.clj" 7 "TSP2554"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest chained-java-access-checks-each-step-and-exports-its-result
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.net URI]))
(defn link [^URI base ^String part] (.. base (resolve part) toString))
(defn wrong-overload [^URI base] (.. base (resolve 7) toString))
(defn wrong-member [^URI base] (.. base (resolve \"part\") missing))
(defrecord Counter [^long value])
(defn value [] (.. (->Counter 3) -value))
(defn root-tag [] (.. java.util.Locale -ROOT toLanguageTag))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.net URI]))
(subs (a/link (URI. \"https://example.org/\") \"item\") 0)
(inc (a/link (URI. \"https://example.org/\") \"item\"))
(inc (a/value))
(subs (a/value) 0)
(subs (a/root-tag) 0)
(.. (URI. \"https://example.org/\"))
(.. \"string\" :member)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 3 "TSP2345"] ["api.clj" 4 "TSP2339"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2554"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= "https://example.org/item" (.. (java.net.URI. "https://example.org/") (resolve "item") toString)))
  (is (= "und" (.. java.util.Locale -ROOT toLanguageTag))))

(deftest primitive-character-parameters-require-character-values
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(deftype Unit [^char letter])
(s/fdef high-surrogate :args (s/cat :letter char?) :ret boolean?)
(defn high-surrogate [letter] (Character/isHighSurrogate letter))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [api Unit]))
(a/high-surrogate (Character/valueOf \\a))
(Character/isHighSurrogate (Character/highSurrogate 65536))
(Character/isHighSurrogate (Character/valueOf \\A))
(Unit. (Character/valueOf \\A))
(Character/isHighSurrogate (StringBuilder. \"x\"))
(Character/isHighSurrogate (Object.))
(Character/isHighSurrogate 65)
(Unit. (StringBuilder. \"x\"))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") (range 6 10))
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (Character/isHighSurrogate (Character/highSurrogate 65536)))
  (is (thrown? ClassCastException (Character/isHighSurrogate (StringBuilder. "x")))))

(deftest identical-compiler-classes-survive-a-conditional-receiver
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef length-of :args (s/cat :flag boolean?) :ret int?)
(defn length-of [flag]
  (let [builder (if flag (StringBuilder. \"left\") (new StringBuilder \"right\"))
        alias builder]
    (.length alias)))
(defn inline-length [flag]
  (.length (if flag (StringBuilder. \"left\") (new StringBuilder \"right\"))))
(defn mixed-length [flag]
  (let [value (if flag (StringBuilder. \"left\") (StringBuffer. \"right\"))]
    (inc (.length value))))
(defn bad-method [flag]
  (.missing (if flag (StringBuilder.) (new StringBuilder))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/length-of true))
(inc (a/inline-length false))
(a/length-of :not-boolean)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 11 "TSP210-01"] ["api.clj" 13 "TSP2339"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest vector-literals-distinguish-compiler-and-runtime-java-classes
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef length-of :args (s/cat :x int?) :ret int?)
(defn length-of [x] (.length [x 1]))
(defn inline-size [] (.size [1 2]))
(defn local-size [x] (let [v [x]] (.size v)))
(defn bad-method [] (.substring [1 2] 0))
(defn bad-arity [] (.contains [1 2] 1 2))
(defn bad-param [] (.get [1 2] \"x\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/length-of 1))
(inc (a/inline-size))
(inc (a/local-size 1))
(subs (a/inline-size) 0)
(a/length-of \"invalid\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP7023"] ["api.clj" 6 "TSP2339"] ["api.clj" 7 "TSP2554"]
            ["api.clj" 8 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest known-collection-classes-drive-java-receiver-checks
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.io File] [java.util Iterator]))
(defn files [^File root] (file-seq root))
(defn from-iterator [^Iterator values] (iterator-seq values))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a])
  (:import [java.io File] [java.util Iterator] [clojure.lang LazySeq]))
(defn good [^File root] (.first ^LazySeq (a/files root)))
(defn missing [^File root] (.missingMethod (a/files root)))
(defn wrong-arity [^File root] (.first (a/files root) 42))
(defn maybe-empty [^Iterator values] (.first (a/from-iterator values)))
(defn present [^Iterator values]
  (when-some [items (a/from-iterator values)] (.first ^LazySeq items)))
(defn literal-list [] (.missingMethod (list 1 2)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[4 "TSP2339"] [5 "TSP2554"] [5 "TSP7023"]
            [6 "TSP7023"] [6 "TSP2531"] [9 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))
    (is (re-find #"clojure\.lang\.LazySeq" (:message (first issues))))
    (is (re-find #"clojure\.lang\.PersistentList" (:message (last issues))))))

(deftest eager-vector-transforms-retain-persistent-vector-class
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [clojure.lang PersistentVector]))
(s/fdef index :args (s/cat :values #(instance? PersistentVector %)) :ret int?)
(defn index [^PersistentVector values] (.indexOf values 2))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a])
  (:import [clojure.lang PersistentVector]))
(a/index (mapv inc nil))
(a/index (mapv inc [1 2]))
(a/index (mapv + [1 2] [2 3]))
(a/index (mapv + [1 2] [2 3] [4 5] [6 7]))
(a/index (filterv pos? [-1 1 2]))
(let [values (mapv inc [1 2])] (.indexOf ^PersistentVector values 2))
(a/index (list 1 2))
(inc (first (mapv str [1])))
(subs (first (filterv string? [\"x\" 1])) 0)
(defn maybe-text [x] (subs (first (filterv string? [x 1])) 0))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"] ["client.clj" 12 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest reify-checks-unambiguous-java-method-inputs-and-bodies
  (let [helpers (parse/parse-string "helpers.clj" "(ns helpers (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (str value))")
        client (parse/parse-string "client.clj" "(ns client (:require [helpers :as h])
  (:import [java.util.function IntUnaryOperator] [java.util Comparator]))
(reify IntUnaryOperator
  (applyAsInt [_ x] (inc x)))
(reify IntUnaryOperator
  (applyAsInt [_ x] (h/label x) (inc x)))
(reify Runnable
  (run [_] (inc \"broken\")))
(reify Comparator
  (compare [_ a b] (if (string? a) (count (h/label a)) 0)))
(reify Object
  (toString [_] (h/label 4)))")
        issues (:diagnostics (check/check-files [client helpers] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2345"] ["client.clj" 12 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest reify-checks-java-method-result-values
  (let [helpers (parse/parse-string "helpers.clj" "(ns helpers (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (str value))")
        client (parse/parse-string "client.clj" "(ns client (:require [helpers :as h])
  (:import [java.util.function IntSupplier BooleanSupplier DoubleSupplier Supplier]))
(reify IntSupplier (getAsInt [_] (identity 1.5)))
(reify IntSupplier (getAsInt [_] (h/label \"invalid\")))
(reify IntSupplier (getAsInt [_] \\A))
(reify IntSupplier (getAsInt [_] nil))
(reify BooleanSupplier (getAsBoolean [_] false))
(reify BooleanSupplier (getAsBoolean [_] :truthy))
(reify DoubleSupplier (getAsDouble [_] 1/2))
(reify Object (toString [_] (h/label \"ok\")))
(reify Object (toString [_] :wrong))
(reify Object (toString [_] nil))
(reify Supplier (get [_] nil))
(reify Runnable (run [_] 42))")
        issues (:diagnostics (check/check-files [client helpers] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2322") [4 5 6 8 11])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"IntSupplier.getAsInt" (:message (first issues))))))

(deftest reify-checks-compiler-primitive-result-compatibility
  (let [file (parse/parse-string "app.clj" "(ns app
  (:import [java.util.function IntSupplier LongSupplier DoubleSupplier]))
(reify IntSupplier (getAsInt [_] 1))
(reify IntSupplier (getAsInt [_] 1.5))
(reify IntSupplier (getAsInt [_] (identity 1.5)))
(reify IntSupplier (getAsInt [_] (double 1)))
(reify LongSupplier (getAsLong [_] (int 2)))
(reify LongSupplier (getAsLong [_] (short 2)))
(reify DoubleSupplier (getAsDouble [_] 1))
(reify DoubleSupplier (getAsDouble [_] 1.5))
(reify DoubleSupplier (getAsDouble [_] (float 1)))
(reify DoubleSupplier (getAsDouble [_] 1/2))
(reify Runnable (run [_] (double 1)))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= (mapv #(vector % "TSP2322") [4 6 8 9])
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"primitive result double cannot implement return type int"
                 (:message (first issues))))))

(deftest reify-parameters-retain-compiler-classes
  (let [file (parse/parse-string "app.clj" "(ns app
  (:import [java.io FilenameFilter] [java.util.function IntToDoubleFunction]))
(set! *warn-on-reflection* true)
(reify FilenameFilter
  (accept [_ directory filename]
    (and (.isDirectory directory)
         (.endsWith filename \".edn\"))))
(reify FilenameFilter
  (accept [_ _ filename]
    (.endsWith filename 23)))
(reify IntToDoubleFunction (applyAsDouble [_ n] (double n)))
(reify IntToDoubleFunction (applyAsDouble [_ n] n))")
        issues (:diagnostics (check/check-files [file] {}))
        strict-issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[10 "TSP2345"] [12 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= [6 7 10] (mapv (comp :row :pos) (filter #(= "TSP2531" (:code %)) strict-issues)))
        (pr-str strict-issues))))

(deftest reify-selects-java-overloads-with-complete-hints
  (let [helpers (parse/parse-string "helpers.clj" "(ns helpers (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :value string?) :ret string?)
(defn label [value] (str value))")
        client (parse/parse-string "client.clj" "(ns client (:require [helpers :as h]) (:import [java.util Comparator]))
(defn adapter []
  (let [builder (StringBuilder.)]
    (reify Appendable
      (^Appendable append [_ ^char x] (.append builder x))
      (^Appendable append [_ ^CharSequence x] (.append builder x))
      (^Appendable append [_ ^CharSequence x ^int start ^int end] (.append builder x start end)))))
(reify Appendable
  (^Appendable append [_ ^CharSequence x] (h/label (.length x)) nil)
  (^Appendable append [_ ^char x] (inc \"wrong\") nil))
(reify Appendable
  (^Appendable append [_ ^CharSequence _x] 42))
(reify Comparator
  (^int compare [_ a b] 0))")
        issues (:diagnostics (check/check-files [client helpers] {}))]
    (is (= [["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"] ["client.clj" 12 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest reify-values-retain-their-java-interface-and-iobj
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util Iterator] [clojure.lang IObj]))
(s/fdef available? :args (s/cat :cursor #(instance? Iterator %)) :ret boolean?)
(defn available? [^Iterator cursor] (.hasNext cursor))
(s/fdef metadata :args (s/cat :value #(instance? IObj %)) :ret any?)
(defn metadata [^IObj value] (.meta value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.util Iterator]))
(a/available? (reify Iterator (hasNext [_] false) (next [_] nil)))
(a/metadata ^{:mark true} (reify Iterator (hasNext [_] false) (next [_] nil)))
(a/available? (reify Runnable (run [_] nil)))
(reify Iterable (iterator [_] (reify Iterator (hasNext [_] false) (next [_] nil))))
(defn source []
  (reify Iterator (hasNext [_] false) (next [_] 1)))
(a/available? (source))
(.hasNext (reify Iterator (hasNext [_] false) (next [_] nil)))
(let [cursor (reify Iterator (hasNext [_] false) (next [_] nil))]
  (.meta cursor))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest reify-retains-each-declared-java-interface-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn operation []
  (reify java.util.function.IntSupplier
    (getAsInt [this] (.run this) 7)
    Runnable
    (run [_] nil)))
(defn receiver []
  (reify java.util.function.IntConsumer
    (^void accept [_ ^int x] nil)
    java.util.function.Consumer
    (^void accept [_ ^Object x] nil)))
(s/fdef read-value :args (s/cat :x java.util.function.IntSupplier) :ret int?)
(defn read-value [^java.util.function.IntSupplier x] (.getAsInt x))
(s/fdef run-value :args (s/cat :x Runnable) :ret any?)
(defn run-value [^Runnable x] (.run x))
(s/fdef meta-of :args (s/cat :x clojure.lang.IObj) :ret any?)
(defn meta-of [^clojure.lang.IObj x] (.meta x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/read-value (a/operation)))
(a/run-value (a/operation))
(a/meta-of (a/operation))
(a/read-value (reify Runnable (run [_] nil)))
(.accept (a/receiver) (int 7))
(.accept (a/receiver) \"ready\")
(.accept (a/receiver))
(.accept ^java.util.function.IntConsumer (a/receiver) \"bad\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP7023"] ["client.clj" 7 "TSP7023"]
            ["client.clj" 8 "TSP2554"] ["client.clj" 8 "TSP7023"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(empty? (:fixes %)) issues))))

(deftest java-reify-methods-know-their-receiver
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util Iterator]))
(s/fdef available? :args (s/cat :cursor #(instance? Iterator %)) :ret boolean?)
(defn available? [^Iterator cursor] (.hasNext cursor))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.util Iterator]))
(reify Iterator
  (hasNext [_] true)
  (next [this] (if (.hasNext this) (a/available? this) nil)))
(reify Iterator
  (hasNext [_] true)
  (next [this] (.missingMethod this)))
(reify Appendable
  (^Appendable append [this ^char x] this)
  (^Appendable append [this ^CharSequence x] this)
  (^Appendable append [this ^CharSequence x ^int start ^int end] this))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 7 "TSP2339"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest metadata-map-tags-participate-in-interop-and-project-contracts
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn upper ^{:tag String} [^{:tag String} ^Long text]
  (.toUpperCase text))
(defn wrong-return ^{:tag String} [] 42)
(defn local []
  (let [^{:tag String} text (identity 42)]
    (.toUpperCase text)))
(defn cleared [^{:tag nil} ^String x] x)
(defn label-count [^{:tag \"[Ljava.lang.String;\"} labels] (alength labels))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(api/upper \"good\")
(api/upper 42)
(api/cleared 42)
(api/label-count (into-array String [\"good\"]))
(api/label-count (int-array [42]))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 4 "TSP2322"] ["api.clj" 6 "TSP2322"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "String" (main/type-at result "client.clj" 2 1)))))

(deftest string-tags-function-metadata-and-primitive-arity-follow-clojure
  (let [file (parse/parse-string "hints.clj" "(ns hints)
(defn label {:tag 'String} [^\"String\" x] x)
(defn other ([x] 1) {:tag String})
(label 42)
((fn ^String [] 42))
(fn [^int x] x)
(defn variadic ^long [x & more] 1)
(fn ^long [a b c d e] 1)
(defn four ^long [^long a b c d] a)")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[3 "TSP2322"] [4 "TSP2345"] [5 "TSP2322"]
            [6 "TSP111-03"] [7 "TSP111-03"] [8 "TSP7025"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest hint-overlap-uses-the-possible-runtime-class-and-retains-known-values
  (let [file (parse/parse-string "hints.clj" "(ns hints (:require [clojure.spec.alpha :as s]))
(s/fdef work :args (s/cat :x java.io.Closeable) :ret any?)
(defn work [^Runnable x] (.run x))
(let [^Runnable x (Object.)] (.run x))
(let [x 42] (identity ^String x))
(let [x \"valid\"] (.length ^String x))
(defn comparator [a b] (compare a b))
(java.util.PriorityQueue. ^java.util.Comparator comparator)")
        issues (:diagnostics (check/check-files [file] {:levels {'TSP111-02 :warning}}))]
    (is (= [[3 "TSP111-02"] [4 "TSP2322"] [5 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))

(deftest return-hints-on-defn-names-must-agree-with-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat) :ret int?)
(defn ^String label [] 42)
(s/fdef good :args (s/cat) :ret string?)
(defn ^String good [] \"text\")
(s/fdef per-arity :args (s/cat) :ret int?)
(defn ^String per-arity ^long [] 42)
(defn ^String declared {:t/sig '[:-> int?]} [] 42)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/label))
(.length (a/good))
(.length (a/label))")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 3 7 "TSP2322"] ["api.clj" 8 7 "TSP2322"] ["client.clj" 4 2 "TSP2339"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest a-subclass-can-implement-an-unrelated-interface
  (let [file (parse/parse-string "overlap.clj" "(ns overlap)
(defn worker [^java.io.InputStream x] (let [^Runnable r x] r))
(defn stream [^Runnable x] (let [^java.io.InputStream s x] s))
(defn concrete [^java.util.ArrayList x] (let [^Runnable r x] r))
(let [^Runnable r (java.util.ArrayList.)] r)
(defn final-type [^java.net.URI x] (let [^Runnable r x] r))
(defn unrelated [^java.io.InputStream x] (let [^java.util.ArrayList r x] r))")
        diagnostics (fn [opts]
                      (mapv (juxt (comp :row :pos) :code)
                            (:diagnostics (check/check-files [file] opts))))
        errors [[5 "TSP2322"] [6 "TSP2322"] [7 "TSP2322"]]]
    (is (= errors (diagnostics {})))
    (is (= (into [[2 "TSP111-02"] [3 "TSP111-02"] [4 "TSP111-02"]] errors)
           (diagnostics {:levels {'TSP111-02 :warning}}))))
  (let [stream (proxy [java.io.InputStream Runnable] [] (read [] -1) (run [] nil))]
    (is (instance? java.io.InputStream stream))
    (is (instance? Runnable stream))))

(deftest unrelated-jvm-interfaces-can-overlap-in-type-hints
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::resource (partial instance? java.io.Closeable))
(s/fdef run-with :args (s/cat :resource ::resource) :ret any?)
(defn run-with [^Runnable resource] (.run resource))
(s/fdef return-worker :args (s/cat :resource ::resource) :ret ::resource)
(defn return-worker ^Runnable [x] x)
(s/fdef broken :args (s/cat :resource ::resource) :ret any?)
(defn broken [^String resource] (.length resource))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn start [^java.io.Closeable worker] (a/run-with worker))
(a/run-with \"wrong\")")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 8 "TSP2322"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest a-compatible-union-member-prevents-a-hint-contradiction
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label (s/or :number int? :text string?))
(s/fdef size :args (s/cat :label ::label) :ret int?)
(defn size [^CharSequence text] (.length text))
(s/fdef label :args (s/cat) :ret ::label)
(defn ^CharSequence label [] \"ready\")
(s/fdef wrong :args (s/cat :label ::label) :ret any?)
(defn wrong [^Runnable work] (.run work))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/size \"valid\"))
(a/size :wrong)")
        result (check/check-files [client api] {})]
    (is (= [["api.clj" 8 "TSP2322"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest clojure-functions-adapt-to-java-interfaces-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef make-future :args (s/cat) :ret java.util.concurrent.CompletableFuture)
(defn make-future [] (java.util.concurrent.CompletableFuture/completedFuture 3))
(defn stringify [x] (str x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api])
  (:import [java.util.concurrent CompletableFuture] [java.util.concurrent.atomic AtomicInteger]))
(.thenApply ^CompletableFuture (api/make-future) api/stringify)
(.thenApply ^CompletableFuture (api/make-future) (fn [x & more] (str x)))
(.thenApply ^CompletableFuture (api/make-future) (fn [] 1))
(.thenApply ^CompletableFuture (api/make-future) 42)
(.updateAndGet (AtomicInteger. 3) (fn [x] 4))
(.updateAndGet (AtomicInteger. 3) (fn [x] \\A))
(.updateAndGet (AtomicInteger. 3) (fn [x] \"wrong\"))
(.filter (java.util.stream.IntStream/range 0 3) (fn [x] true))
(java.util.stream.IntStream/.filter (java.util.stream.IntStream/range 0 3) (fn [x] \"wrong\"))
(.setURIResolver (javax.xml.transform.TransformerFactory/newInstance) (fn [href base] nil))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2554"] ["client.clj" 6 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 11 "TSP2345"] ["client.clj" 12 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (re-find #"callback accepting 1 argument" (:message (first ds))))
    (is (re-find #"callback returning .* for applyAsInt" (:message (nth ds 2))))))

(deftest java-functional-interface-adaptation-on-the-jvm
  (let [^java.util.concurrent.CompletableFuture f (java.util.concurrent.CompletableFuture/completedFuture 3)]
    (is (= "3" (.join (.thenApply f (fn [x] (str x))))))
    (is (instance? clojure.lang.ArityException
                   (try (.join (.thenApply f (fn [] 1)))
                        (catch java.util.concurrent.CompletionException ex (ex-cause ex))))))
  (let [^java.util.concurrent.atomic.AtomicInteger cell (java.util.concurrent.atomic.AtomicInteger. 3)]
    (is (= 65 (.updateAndGet cell (fn [_] \A))))
    (is (thrown? ClassCastException (.updateAndGet cell (fn [_] "wrong")))))
  (let [^java.util.stream.IntStream stream (java.util.stream.IntStream/range 0 3)]
    (is (thrown? ClassCastException (.count (.filter stream (fn [_] "truthy")))))))

(deftest java-functional-interface-inputs-contextualize-and-check-callbacks
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn add-one [^long x] (inc x))
(defn string-size [^String x] (count x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api])
  (:import [java.util.concurrent.atomic AtomicInteger]))
(.updateAndGet (AtomicInteger. 3) #(inc %))
(.updateAndGet (AtomicInteger. 3) api/add-one)
(.updateAndGet (AtomicInteger. 3) api/string-size)
(java.util.Arrays/setAll (int-array 2) (fn [i] (inc i)))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= "java.util.concurrent.atomic.AtomicInteger.updateAndGet passes int? to callback parameter 1 for applyAsInt, which expects String"
           (:message (first ds))))))

(deftest native-java-interfaces-check-clojure-function-contracts
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn ordered [a b] false)
(defn task [] :finished)
(defn wrong-task [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(java.util.TreeSet. api/ordered)
(java.util.TreeSet. (fn [x y] 0))
(java.util.TreeSet. (fn [x] 0))
(java.util.TreeSet. (fn [x y] nil))
(java.util.TreeSet. (java.util.Comparator/naturalOrder))
(Thread. api/task)
(Thread. api/wrong-task)
(java.util.concurrent.FutureTask. api/task)
(java.util.concurrent.FutureTask. api/wrong-task)")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2554"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 8 "TSP2554"] ["client.clj" 10 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds)))
  (let [ordered (java.util.TreeSet. (fn [x y] (< x y)))]
    (.add ordered 2)
    (.add ordered 1)
    (is (= [1 2] (vec ordered))))
  (is (thrown? clojure.lang.ArityException (.run (Thread. (fn [x] x))))))

(deftest java-callbacks-distinguish-primitive-hints-from-spec-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef only-doubles :args (s/cat :x double?) :ret int?)
(defn only-doubles [x] (if (double? x) 1 (throw (IllegalArgumentException. \"expected Double\"))))
(defn hinted-double [^double x] (long x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(.updateAndGet (java.util.concurrent.atomic.AtomicInteger. 7) api/hinted-double)
(.updateAndGet (java.util.concurrent.atomic.AtomicInteger. 7) api/only-doubles)")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2345"]] (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (re-find #"passes int\? to callback parameter 1 .* expects double\?" (:message (first ds))))))

(deftest other-java-arguments-select-the-callback-context-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef integers :args (s/cat) :ret #(instance? int/1 %))
(defn integers [] (int-array [1 2 3]))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(java.util.Arrays/parallelPrefix (api/integers) (fn [a x] (+ a x)))
(java.util.Arrays/parallelPrefix (double-array 2) (fn [a x] (+ a x)))
(java.util.Arrays/parallelPrefix (api/integers) (fn [a x] (str a x)))")
        ds (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"]] (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest direct-java-overloads-need-a-unique-functional-target
  (let [source "(ns sample.choices (:import [java.io File FileFilter FilenameFilter]))
(.listFiles (File. \".\") (fn [_] false))
(defn two [^File f] (.listFiles f (fn [_ _] false)))
(^[FileFilter] File/.listFiles (File. \".\") (fn [_] false))
(^[FilenameFilter] File/.listFiles (File. \".\") (fn [_ _] false))
(defn reflective [f] (.listFiles f (fn [_] false)))"
        ds (:diagnostics (check/check-files [(parse/parse-string "choices.clj" source)] {}))]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [6 "TSP7020"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (every? #(re-find #"java.io.FileFilter, java.io.FilenameFilter" (:message %)) (take 2 ds))))
  (is (try (eval '(.listFiles (java.io.File. ".") (fn [_] false)))
           false
           (catch clojure.lang.Compiler$CompilerException ex
             (re-find #"More than one matching method" (ex-message (ex-cause ex)))))))

(deftest reference-hints-on-loop-initializers-guide-jvm-method-resolution
  (let [source "(ns loop-hints (:import [clojure.lang IPersistentCollection]))
(defn hinted [init again?]
  (loop [x ^IPersistentCollection init
         n (.count x)
         again again?]
    (if again (recur (.cons x n) n false)
        x)))
(defn plain [init]
  (loop [x init] (.cons x :a)))
(defn broad [^String init]
  (loop [x ^Object init] (.length x)))"
        result (check/check-files [(parse/parse-string "loop-hints.clj" source)] {})
        issues (:diagnostics result)]
    (is (= [[9 "TSP7020"] [11 "TSP7023"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/unknown" (main/type-at result "loop-hints.clj" 7 9)))))

(deftest inherited-loop-hint-controls-overload-after-receiver-narrowing
  (let [source "(ns loop-overload)
(defn remove-value [source]
  (loop [x ^java.util.Collection source]
    (if (instance? java.util.ArrayList x)
      (.remove x (int 0))
      false)))"
        result (check/check-files [(parse/parse-string "loop-overload.clj" source)] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= "boolean" (main/type-at result "loop-overload.clj" 5 7)))))

(deftest java-overloads-check-the-whole-argument-list
  (let [source "(ns example.overloads)
(java.util.Arrays/equals (byte-array [1]) (byte-array [1]))
(java.util.Arrays/equals (int-array [1]) (int-array [1]))
(java.util.Arrays/equals (byte-array [1]) (int-array [1]))
(java.util.Arrays/equals (byte-array [1]) :bad)
(defn same-array [flag]
  (let [values (if flag (byte-array [1]) (int-array [1]))]
    (java.util.Arrays/equals values values)))
(defn format-or-fail [flag]
  (String/format \"%s\" (if flag (object-array [\"ok\"]) [\"bad\"])))"
        result (check/check-files [(parse/parse-string "overloads.clj" source)] {})
        diagnostics (:diagnostics result)]
    (is (= [[4 1 "TSP2345"] [5 43 "TSP2345"] [10 23 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= (str "No overload of java.util.Arrays.equals accepts these arguments. "
                "(byte[], byte[]) rejects argument 2. (int[], int[]) rejects argument 1")
           (:message (first diagnostics))))))

(deftest java-overload-mismatches-list-parameter-types-in-a-stable-order
  (let [file (parse/parse-string "invalid-overload.clj"
                                "(ns invalid-overload)\n(Math/abs :bad)")
        issues #(:diagnostics (check/check-files [file] {}))
        methods java/methods-named
        reversed? (volatile! false)
        expected (issues)]
    (is (= [["TSP2345" "Argument 1 of Math.abs has type :bad, expected one of double, float, int, long"]]
           (mapv (juxt :code :message) expected)))
    (with-redefs [java/methods-named (fn [class-name method & options]
                                      (let [result (apply methods class-name method options)]
                                        (if (and (= class-name "java.lang.Math") (= method "abs"))
                                          (do (vreset! reversed? true) (vec (reverse result)))
                                          result)))]
      (is (= expected (issues)))
      (is @reversed?))))

(deftest java-overloads-check-destructured-array-specs-across-namespaces
  (let [files [(parse/parse-string
                "provider.clj"
                "(ns provider (:require [clojure.spec.alpha :as s]))
(s/fdef arrays :args (s/cat) :ret (s/tuple #(instance? byte/1 %) #(instance? int/1 %)))
(defn arrays [] [(byte-array [1]) (int-array [1])])")
               (parse/parse-string
                "consumer.clj"
                "(ns consumer (:require [provider :as p]))
(let [[bytes ints] (p/arrays)]
  (java.util.Arrays/equals bytes bytes)
  (java.util.Arrays/equals ints ints)
  (java.util.Arrays/equals bytes ints))")]
        result (check/check-files files {})]
    (is (= [["consumer.clj" 5 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest qualified-instance-calls-use-the-class-in-the-method-name
  (let [source "(ns example.qualified (:import [java.io InputStream ByteArrayInputStream]))
(defn stream [] (ByteArrayInputStream. (byte-array [7])))
(InputStream/.read (stream))
(java.io.InputStream/.read (stream) (byte-array 2) 0 1)
(CharSequence/.length \"text\")
(Class/.getName String)
(InputStream/.read (stream) \"bad-buffer\")
(InputStream/.read (stream) 1 2)
(InputStream/.read \"bad-receiver\")
(InputStream/.read nil)
(InputStream/.read)
(Object/.length \"text\")
(InputStream/.raed (stream))
(Integer/.intValue 1)
(Integer/.intValue (Integer/valueOf \"1\"))
(CharSequence/.getClass \"text\")"
        result (check/check-files [(parse/parse-string "qualified.clj" source)] {})
        ds (:diagnostics result)]
    (is (= [[7 "TSP2345"] [8 "TSP2554"] [9 "TSP2345"] [10 "TSP2531"]
            [11 "TSP2554"] [12 "TSP2339"] [13 "TSP2339"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= ["int" "int" "int" "\"java.lang.String\"" "int" "Class"]
           (mapv #(main/type-at result "qualified.clj" % 1) [3 4 5 6 15 16])))))

(deftest java-primitive-arguments-reject-nil
  (let [source (parse/parse-string "primitive.clj" "(ns primitive (:require [clojure.spec.alpha :as s]))
(Long/toString 1)
(Long/toString nil)
(Integer/toString nil)
(Math/abs nil)
(^[Object] String/valueOf nil)
(s/fdef text :args (s/cat :value (s/nilable int?)))
(defn text [value] (Long/toString value))
(s/fdef guarded :args (s/cat :value (s/nilable int?)))
(defn guarded [value] (when (some? value) (Long/toString value)))")
        issues (:diagnostics (check/check-files [source] {}))]
    (is (= [[3 "TSP2531"] [4 "TSP2531"] [5 "TSP2531"] [8 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= "1" (Long/toString 1)))
  (is (thrown? NullPointerException (Long/toString nil))))

(deftest java-parameter-tags-select-static-overloads
  (let [source (parse/parse-string "static.clj" "(ns static)
(^[String] Integer/parseInt \"42\")
(^[CharSequence] Integer/parseInt \"42\")
(^{:param-tags [Object]} String/valueOf nil)
(^[int] String/valueOf \"label\")
(^[_] String/valueOf \"label\")")
        issues (:diagnostics (check/check-files [source] {}))]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest qualified-instance-parameter-tags-select-a-single-jvm-overload
  (let [source "(ns example.param-tags (:import [java.io InputStream ByteArrayInputStream]))
(defn stream [] (ByteArrayInputStream. (byte-array [7])))
(^[] InputStream/.read (stream))
(^[bytes] InputStream/.read (stream) (byte-array 2))
(^[_ int int] InputStream/.read (stream) (byte-array 2) 0 1)
(^{:param-tags [byte/1]} InputStream/.read (stream) (byte-array 2))
(^[\"[B\"] InputStream/.read (stream) (byte-array 2))
(^{:param-tags nil} InputStream/.read (stream))
(^[String] String/.indexOf \"abc\" \"b\")
(^[String] String/.indexOf \"abc\" 98)
(^[bytes] InputStream/.read (stream))
(^[_] String/.indexOf \"abc\" \"b\")
(^[String] InputStream/.read (stream) \"bad\")
(^{:param-tags :wrong} InputStream/.read (stream))"
        result (check/check-files [(parse/parse-string "params.clj" source)] {})
        ds (:diagnostics result)]
    (is (= [[10 "TSP2345"] [11 "TSP2554"] [12 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= (repeat 7 "int") (map #(main/type-at result "params.clj" % 1) (range 3 10))))))

(deftest qualified-instance-methods-use-receiver-specs-across-namespaces
  (let [provider (parse/parse-string
                   "streams.clj"
                   "(ns sample.streams (:require [clojure.spec.alpha :as s])
                     (:import [java.io InputStream ByteArrayInputStream]))
(s/fdef open :args (s/cat) :ret InputStream)
(defn open [] (ByteArrayInputStream. (byte-array [7])))
(s/fdef text :args (s/cat) :ret string?)
(defn text [] \"no stream\")")
        client (parse/parse-string
                 "client.clj"
                 "(ns sample.client (:require [sample.streams :as src]) (:import [java.io InputStream]))
(InputStream/.read (src/open))
(InputStream/.read (src/text))")
        ds (:diagnostics (check/check-files [provider client] {}))]
    (is (= [["client.clj" 3 20 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) ds))
        (pr-str ds))))

(deftest receiver-hints-remain-available-after-map-narrowing
  (let [source "(ns example.hints)
(defn items [^Iterable value]
  (when (map? value)
    (.iterator value)))
(defn alias-items [^Iterable value]
  (let [alias value]
    (when (map? alias) (. alias iterator))))
(defn from-expression [value]
  (let [alias ^Iterable value]
    (when (map? alias) (.iterator alias))))
(defn entries [^Iterable value]
  (when (map? value) (.entrySet value)))
(defn wrong-arity [^Iterable value]
  (when (map? value) (.iterator value 42)))
(defn missing [^Iterable value]
  (when (map? value) (.missingMethod value)))
(defn shadowed [^Iterable value]
  (let [value \"text\"] (.iterator value)))
(defn use-site [value]
  (when (map? value) (.iterator ^Iterable value)))"
        result (check/check-files [(parse/parse-string "hints.clj" source)] {})
        ds (:diagnostics result)]
    (is (= [[14 "TSP2554"] [16 "TSP2339"] [18 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (= "java.util.Iterator" (main/type-at result "hints.clj" 4 5)))
    (is (= "map?" (main/type-at result "hints.clj" 4 16)))))

(deftest a-narrowed-receiver-can-satisfy-an-exported-spec
  (let [provider (parse/parse-string
                   "maps.clj"
                   "(ns sample.maps (:require [clojure.spec.alpha :as s]) (:import [java.util Iterator]))
(s/fdef entries :args (s/cat :value Iterable) :ret (s/nilable Iterator))
(defn entries [^Iterable value]
  (when (map? value) (.iterator value)))")
        client (parse/parse-string
                 "client.clj"
                 "(ns sample.client (:require [sample.maps :as m]))
(m/entries {:item 1})
(m/entries \"not iterable\")")
        ds (:diagnostics (check/check-files [provider client] {}))]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest java-constructors-check-arity-and-arguments
  (let [source "(ns constructors (:import [java.io File InputStream]))
(StringBuilder. \"text\")
(new StringBuilder \"text\")
(StringBuilder. :bad)
(new StringBuilder :bad)
(StringBuilder. \"text\" \"extra\")
(new StringBuilder 8)
(File. (File. \"parent\") \"child\")
(new File \"parent\" false)
(ProcessBuilder. (into-array String [\"echo\"]))
(new ProcessBuilder [\"echo\"])
(ProcessBuilder. \"echo\")
(new ProcessBuilder \"echo\" \"hi\")
(new InputStream)
(new Runnable)
(Object.)
(clojure.lang.Cons. :auth '(:more))
(new clojure.lang.Cons :auth '())"
        result (check/check-files [(parse/parse-string "constructors.clj" source)] {})]
    (is (= [[4 17 "TSP2345"] [5 20 "TSP2345"] [6 1 "TSP2554"] [9 20 "TSP2345"]
            [12 18 "TSP2345"] [13 1 "TSP2554"] [14 1 "TSP2345"] [15 1 "TSP2339"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["java.lang.StringBuilder" "java.lang.StringBuilder" "java.lang.StringBuilder"
            "java.io.File" "java.lang.ProcessBuilder" "java.lang.ProcessBuilder" "java.lang.Object"
            "clojure.lang.Cons" "clojure.lang.Cons"]
           (mapv #(main/type-at result "constructors.clj" % 1) [2 3 7 8 10 11 16 17 18])))))

(deftest java-constructor-arguments-cross-namespace-contracts
  (let [files [(parse/parse-string
                "provider.clj"
                "(ns provider (:require [clojure.spec.alpha :as s]))
(s/fdef command :args (s/cat) :ret (s/tuple #(instance? String/1 %) #(instance? byte/1 %)))
(defn command [] [(into-array String [\"echo\"]) (byte-array [1])])")
               (parse/parse-string
                "consumer.clj"
                "(ns consumer (:require [provider :as p]))
(let [[words bytes] (p/command)]
  (ProcessBuilder. words)
  (new ProcessBuilder bytes))")]
        result (check/check-files files {})]
    (is (= [["consumer.clj" 4 23 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest bare-thread-steps-use-compiler-return-hints
  (let [source "(ns threaded-hints)
(defn bare [x] (when (some? x) (-> x class .getName)))
(defn qualified [x] (when (some? x) (->> x clojure.core/class .getName)))
(defn list-step [x] (when (some? x) (-> x (class) .getName)))
(defn shadowed [x class] (-> x class .getName))
(defn nilable [x] (-> x class .getName))"
        issues (:diagnostics (check/check-files [(parse/parse-string "threaded-hints.clj" source)] {}))]
    (is (= [[5 "TSP7020"] [6 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest doto-retains-the-compiler-class-of-its-constructor-receiver
  (let [source "(ns doto-hints (:import [java.util HashMap Map]))
(defn direct [input]
  (let [fm (doto (HashMap.) (.putAll ^Map input))]
    (.get fm :item)))
(defn inline [] (.get (doto (new HashMap) (.put :item 1)) :item))
(defn unknown [input] (.get (doto input) :item))
(defn make-map [] (HashMap.))
(defn reflected [] (.get (doto (make-map)) :item))"
        issues (:diagnostics (check/check-files [(parse/parse-string "doto-hints.clj" source)] {}))]
    (is (= [[6 "TSP7020"] [8 "TSP7023"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest loop-retains-compiler-class-of-uniquely-resolved-java-method-results
  (let [source "(ns loop-java-returns (:import [java.util.regex Matcher]))
(defn direct [^Class k]
  (loop [sk (.getSuperclass k)]
    (if (and sk (not= sk Object))
      (recur (.getSuperclass sk))
      sk)))
(defn reflective [k]
  (when (instance? Class k)
    (loop [sk (.getSuperclass k)]
      (when sk (.getSuperclass sk)))))
(defn nullable [^Class k]
  (loop [sk (.getSuperclass k)]
    (.getName sk)))
(defn zero-arg-overload [^Matcher matcher]
  (loop [group (.group matcher)]
    (when group (.length group))))"
        issues (:diagnostics (check/check-files [(parse/parse-string "loop-java-returns.clj" source)] {}))]
    (is (= [[9 "TSP7023"] [10 "TSP7023"] [13 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest loop-methods-check-definitely-incompatible-recur-receivers
  (let [source "(ns loop-receiver-casts)
(defn incompatible [^Class cls]
  (loop [value (.getSuperclass cls) again? true]
    (if again?
      (recur \"text\" false)
      (when (string? value) (.getName value)))))
(defn possibly-compatible [^Class cls alternative again?]
  (loop [value (.getSuperclass cls) again? again?]
    (if again?
      (recur alternative false)
      (when value (.getName value)))))
(defn inherited-object-method [^Class cls]
  (loop [value (.getSuperclass cls) again? true]
    (if again?
      (recur \"text\" false)
      (when (string? value) (.getClass value)))))"
        result (check/check-files [(parse/parse-string "loop-receiver-casts.clj" source)] {})
        issues (:diagnostics result)]
    (is (= [[6 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest logical-expressions-preserve-a-shared-compiler-receiver-class
  (let [file "logical-receivers.clj"
        source "(ns logical-receivers (:import [java.time Period] [java.util Collection ArrayList]))
(defn inline-call [^Period left ^Period right]
  (.getDays (or left right)))
(defn destructured [m]
  (let [{^Period left :left ^Period right :right} m
        period (clojure.core/or left nil right)]
    (when period (.getDays period))))
(defn conjunction [^Period left ^Period right]
  (let [period (and left right)]
    (when period (.getDays period))))
(defn narrowed [^Collection left ^Collection right]
  (let [values (or left right) alias values]
    (when (instance? ArrayList alias)
      (.remove alias (int 0)))))
(defn reflective-member [^Collection left ^Collection right]
  (let [values (or left right)]
    (when (instance? ArrayList values)
      (.ensureCapacity values (int 2)))))
(defn mixed [^Period left ^Object right]
  (let [period (or left right)]
    (when (instance? Period period) (.getDays period))))
(defn shadowed [^Period value or]
  (let [period (or value value)]
    (when (instance? Period period) (.getDays period))))
(defn recur-value [^Period left ^Period right again?]
  (loop [period (or left right)]
    (when period
      (if again? (recur (Period/ofDays 1)) (.getDays period)))))"
        result (check/check-files [(parse/parse-string file source)] {})
        issues (:diagnostics result)]
    (is (= [[18 "TSP7023"] [21 "TSP7023"] [24 "TSP7023"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "boolean" (main/type-at result file 14 7)))))

(deftest primitive-char-values-fit-boxed-character-contracts
  (let [file "java-chars.clj"
        source "(ns java-chars)
(defn convert {:t/sig '[string? :-> Character]} [^String text] (char (.charAt text 0)))
(defn consume {:t/sig '[Character :-> Character]} [value] value)
(consume (.charAt \"word\" 0))
(consume (Character/highSurrogate 65536))
(consume 65)"
        result (check/check-files [(parse/parse-string file source)] {:strict-nil true})
        issues (:diagnostics result)]
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= \w (char (.charAt "word" 0)))))

(deftest constructor-tags-do-not-replace-the-compiler-class
  (let [file "constructor-tags.clj"
        source "(ns constructor-tags (:import (java.io Reader) (java.util Scanner)))
(.next (Scanner. \"ready\") ^Reader (String. \"ready\"))
(.next (Scanner. \"ready\") ^Reader (new String \"ready\"))
(.next (Scanner. \"ready\") ^Object (String. \"ready\"))
(.next (Scanner. \"ready\") ^Reader (StringBuilder. \"ready\"))
(.next ^Reader (Scanner. \"ready\"))
(let [^Reader value (String. \"ready\")] (.read value))"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (= [[2 "TSP2322"] [3 "TSP2322"] [5 "TSP2322"] [5 "TSP2345"] [6 "TSP2322"] [7 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest a-required-clojure-namespace-takes-precedence-over-its-aot-class
  (let [source (parse/parse-string "repl.clj" "(ns repl (:require clojure.main))
(clojure.main/root-cause (Exception.))
(java.lang.String/valueOf 1)
(java.lang.String/noSuchStaticMember 1)")
        issues (:diagnostics (check/check-files [source] {}))]
    (is (= [[4 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest the-empty-list-literal-is-a-java-collection
  (let [source "(ns empty-list)
(let [^java.util.Collection empty ()] (.iterator empty))
(let [^java.util.Collection wrong {}] (.iterator wrong))"
        result (check/check-files [(parse/parse-string "empty_list.clj" source)] {})]
    (is (= [[3 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest interop-messages-show-the-threaded-receiver
  (let [source "(ns receivers)
(defn class-name [x] (-> x class .getName))
(defn unknown [x] (-> x .readValue))
(defn nested [x] (-> x (-> class .getName)))
(defn shadowed [x] (let [__threaded x] (-> __threaded class .getName)))
(defn quiet [x] (doto x .close))
(defn last-step [x] (->> x clojure.core/class .getName))
(defn cond-step [x] (cond-> x true class true .getName))
(defn safe [x] (some-> x class .getName))
(defn known [^java.io.Closeable x] (when x (doto x .close)))"
        issues (:diagnostics (check/check-files [(parse/parse-string "receivers.clj" source)] {:strict-nil true}))]
    (is (= [[2 "TSP2531" "(-> x class) may be nil"]
            [3 "TSP7020" "reflective call: the type of x is unknown"]
            [4 "TSP2531" "(-> x class) may be nil"]
            [5 "TSP2531" "(-> __threaded class) may be nil"]
            [6 "TSP7020" "reflective call: the type of x is unknown"]
            [7 "TSP2531" "(->> x clojure.core/class) may be nil"]
            [8 "TSP2531" "(cond-> x true class) may be nil"]
            [8 "TSP7023" "reflective call, but (cond-> x true class) is known to be Class"]]
           (mapv (juxt (comp :row :pos) :code :message) issues)) (pr-str issues))))

(deftest reflection-follows-the-compiler-class-of-the-threaded-result
  (let [source "(ns return-hints)
(defn f [x] (str x \"!\"))
(defn ^String g [x] (str x \"!\"))
(defn initial [x] (cond-> (f x) true .length))
(defn plain [x] (-> x f .length))
(defn hinted [x] (-> x ^String f .length))
(defn last-step [x] (->> x ^String f .length))
(defn nullable [x] (some-> x ^String f .length))
(defn joined [x] (cond-> x true ^String f true .length))
(defn unknown-arm [x] (cond-> x true g true .length))
(defn same-class [^String x c] (cond-> x c g true .length))
(defn different [^String x] (cond-> x false f true .length))
(defn builtin [^String x] (cond-> x true (str) true .length))
(defn last-joined [x] (cond->> x true (str) true .length))
(defn shadow [^String x str] (cond-> x true ^String str true .length))"
        issues (:diagnostics (check/check-files [(parse/parse-string "return_hints.clj" source)] {}))]
    (is (= [[4 true] [5 true] [9 false] [10 false] [12 false] [14 false]]
           (mapv (juxt (comp :row :pos) (comp boolean :fixes)) issues)) (pr-str issues))
    (is (every? #(= "TSP7023" (:code %)) issues))))

(deftest memfn-checks-java-dispatch-through-callbacks-and-partials
  (let [source "(ns methods)
((memfn ^String length) \"abc\")
((clojure.core/memfn ^String indexOf ch) \"abc\" \"b\")
(map (memfn ^String length) [\"abc\"])
(let [f (memfn ^String substring start)] (f \"abc\" :bad))
(apply (memfn ^String substring start) [\"abc\" :bad])
((partial (memfn ^String substring start) \"abc\") :bad)
(let [f (memfn ^String substring i)] ((partial f \"abc\") :bad))
((memfn ^String substring receiver) \"abc\" 2)
((memfn ^String indexOf ch) \"abc\" :bad)
((memfn ^String length))
((memfn ^String missing) \"abc\")
((memfn ^String length) nil)
(let [memfn (fn [x] x)] (memfn 42))
(memfn)
(memfn :length)
(memfn ^String substring 1)"
        r (check/check-files [(parse/parse-string "methods.clj" source)] {:strict-nil true})]
    (is (= ["int" "int" "(s/coll-of int :kind seq? :min-count 1 :max-count 1)"
            "(s/nilable String)" "int?"]
           (mapv #(main/type-at r "methods.clj" % 1) [2 3 4 9 14])))
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]
            [10 "TSP2345"] [11 "TSP2554"] [12 "TSP2339"] [13 "TSP2531"]
            [15 "TSP2554"] [16 "TSP2345"] [17 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r))))
  (is (= 3 ((memfn ^String length) "abc")))
  (is (= "c" ((memfn ^String substring receiver) "abc" 2))))

(deftest memfn-vars-recheck-the-method-at-call-sites
  (let [api (parse/parse-string "api.clj" "(ns api)
(def cut (memfn ^String substring start))
(def len (memfn ^String length))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/cut \"abc\" :bad)
(a/len :bad)
(a/len \"x\")
(a/len nil)
(a/len)
((partial a/cut \"abc\") :bad)
(map a/cut [\"x\"] [:bad])")
        r (check/check-files [client api] {:strict-nil true})]
    (is (= "int" (main/type-at r "client.clj" 4 1)))
    (is (every? #(= "client.clj" (:file %)) (:diagnostics r)))
    (is (= [[2 14 "TSP2345"] [3 8 "TSP2345"] [5 8 "TSP2531"] [6 1 "TSP2554"]
            [7 24 "TSP2345"] [8 6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics r)))))
  (let [file (parse/parse-string "rebound.clj" "(ns rebound)
(def len (memfn ^String length))
(with-redefs [len (fn [_] :ok)] (len 2))")]
    (is (empty? (:diagnostics (check/check-files [file] {}))))))

(deftest memfn-reflection-hints-need-review-for-shared-receivers
  (let [file (parse/parse-string "methods.clj" "(ns methods)
(let [f (memfn length)] [(f \"a\") (f (StringBuilder.))])")
        r (check/check-files [file] {})
        ds (:diagnostics r)]
    (is (= ["TSP7023" "TSP7023"] (mapv :code ds)))
    (is (= #{"^String " "^StringBuilder "} (set (map #(get-in % [:fixes 0 :edits 0 :text]) ds))))
    (doseq [d ds]
      (is (= "review" (get-in d [:fixes 0 :risk])))
      (is (= {:start [2 16] :end [2 16]} (get-in d [:fixes 0 :edits 0 :range])))
      (is (not (re-find #"receiver__\d+" (:message d)))))))

(deftest threaded-receiver-hints-apply-only-to-the-tagged-input
  (let [file (parse/parse-string "dates.clj" "(ns dates (:import [java.time OffsetDateTime] [java.time.temporal Temporal]))
(defn direct [^Temporal t] (.toInstant ^OffsetDateTime t))
(defn via-thread [^Temporal t] (-> ^OffsetDateTime t .toInstant .toEpochMilli))
(defn via-some [^Temporal t] (some-> ^OffsetDateTime t .toInstant .toEpochMilli))
(defn via-last [^Temporal t] (some->> ^OffsetDateTime t .toInstant))
(defn untouched [^Temporal t] (some-> t .toInstant))
(defn no-leak [^Temporal t] (some-> ^OffsetDateTime t .toInstant .toLocalDate))
(defn wrong [^Temporal t] (some-> ^OffsetDateTime t .noSuchMethod))")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[6 "TSP2339"] [7 "TSP2339"] [8 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) ds))) (pr-str ds))))
