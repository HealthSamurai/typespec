(ns typespec.platform-nullability-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.java :as java]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(def ^:private api
  "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::parent #(instance? java.io.File %))
(s/def ::settings (s/keys :req-un [::parent]))
(s/def ::settings-list (s/coll-of ::settings :kind vector?))
(s/def ::pair (s/tuple int? ::parent))
(s/fdef consume :args (s/cat :m ::settings) :ret any?)
(defn consume [m] m)
(s/fdef consume-list :args (s/cat :xs ::settings-list) :ret any?)
(defn consume-list [xs] xs)
(s/fdef consume-pair :args (s/cat :p ::pair) :ret any?)
(defn consume-pair [p] p)")

(defn- run-project [consumer opts]
  (check/check-files [(parse/parse-string "client.clj"
                                          (str "(ns client (:require [api :as api] [clojure.spec.alpha :as s]))\n"
                                               consumer))
                      (parse/parse-string "api.clj" api)]
                     opts))

(defn- issue [diagnostic]
  ((juxt :file (comp :row :pos) :code :type-path) diagnostic))

(deftest nullable-methods-match-the-owner-and-overload
  (is (java/nullable-return? "java.lang.System" "getProperty" ["java.lang.String"]))
  (is (java/nullable-return? "java.util.Properties" "getProperty" ["java.lang.String"]))
  (is (false? (java/nullable-return? "java.util.Properties" "getProperty" ["java.lang.String" "java.lang.String"])))
  (is (java/nullable-return? "java.util.HashMap" "get" ["java.lang.Object"]))
  (is (false? (java/nullable-return? "java.util.ArrayList" "get" ["int"]))))

(deftest get-property-with-default-follows-fallback-nullability
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.util Properties]))
(defn system-text [^String key] (System/getProperty key \"fallback\"))
(defn system-maybe [^String key] (System/getProperty key nil))
(defn properties-text [^Properties props ^String key] (.getProperty props key \"fallback\"))
(defn properties-maybe [^Properties props ^String key] (.getProperty props key nil))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util Properties]))
(s/fdef sys-size :args (s/cat :key string?) :ret int?)
(defn sys-size [key] (.length ^String (a/system-text key)))
(s/fdef props-size :args (s/cat :key string?) :ret int?)
(defn props-size [key] (.length ^String (a/properties-text (Properties.) key)))
(s/fdef must-have :args (s/cat :key string?) :ret string?)
(defn must-have [key] (a/properties-maybe (Properties.) key))
(s/fdef guard-system :args (s/cat :key string?) :ret (s/nilable int?))
(defn guard-system [key] (when-let [value (a/system-maybe key)] (.length ^String value)))
(sys-size \"key\")
(sys-size 42)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 8 "TSP2322" nil] ["client.clj" 12 "TSP2345" nil]]
           (mapv issue diagnostics))
        (pr-str diagnostics))
    (is (str/includes? (:message (first diagnostics)) "may return nil"))))

(deftest properties-get-property-may-return-nil-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.util Properties]))
(defn property [^Properties props ^String key] (.getProperty props key))
(defn with-fallback [^Properties props ^String key ^String fallback]
  (.getProperty props key fallback))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util Properties]))
(s/fdef load-required :args (s/cat :prefs #(instance? Properties %)) :ret string?)
(defn load-required [prefs] (a/property prefs \"key\"))
(s/fdef load-default :args (s/cat :prefs #(instance? Properties %)) :ret string?)
(defn load-default [prefs] (a/with-fallback prefs \"key\" \"\"))
(s/fdef guarded :args (s/cat :prefs #(instance? Properties %)) :ret (s/nilable int?))
(defn guarded [prefs] (when-some [value (a/property prefs \"key\")] (.length ^String value)))
(load-default (Properties.))
(load-default \"bad\")")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2322" nil] ["client.clj" 10 "TSP2345" nil]]
           (mapv issue diagnostics))
        (pr-str diagnostics))
    (is (str/includes? (:message (first diagnostics)) "may return nil"))))

(deftest map-remove-nullability-follows-the-selected-overload
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util Map]))
(s/fdef remove-if-matches :args (s/cat :entries #(instance? Map %) :key string? :value string?) :ret boolean?)
(defn remove-if-matches [^Map entries key value] (.remove entries key value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util HashMap]))
(s/fdef drop-text :args (s/cat) :ret boolean?)
(defn drop-text [] (a/remove-if-matches (HashMap.) \"k\" \"v\"))
(a/remove-if-matches (HashMap.) \"k\" 42)
(.length ^String (.remove ^java.util.Map (HashMap.) \"missing\"))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345" nil] ["client.clj" 6 "TSP2531" nil]]
           (mapv issue diagnostics))
        (pr-str diagnostics))
    (is (str/includes? (:message (second diagnostics)) "Map.remove may return null"))))

(deftest getenv-nullability-follows-the-selected-overload
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn environment [] (System/getenv))
(s/fdef read-key :args (s/cat :name string?) :ret (s/nilable string?))
(defn read-key [name] (System/getenv name))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util Map]))
(s/fdef entries :args (s/cat) :ret int?)
(defn entries [] (.size ^Map (a/environment)))
(s/fdef text-length :args (s/cat :key string?) :ret int?)
(defn text-length [key] (.length ^String (a/read-key key)))
(s/fdef guarded-length :args (s/cat :key string?) :ret (s/nilable int?))
(defn guarded-length [key]
  (when-let [text (a/read-key key)]
    (.length ^String text)))
(entries)
(a/read-key 42)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2531" nil] ["client.clj" 12 "TSP2345" nil]]
           (mapv issue diagnostics))
        (pr-str diagnostics))))

(deftest sequence-elements-of-platform-arrays-respect-strict-nil
  (let [source "(let [dir (java.io.File. \".\")]
  (mapv #(.getName ^java.io.File %) (.listFiles dir)))"
        strict (:diagnostics (run-project source {:strict-nil true}))]
    (is (empty? (:diagnostics (run-project source {}))))
    (is (= [["client.clj" 3 "TSP2531" nil]] (mapv issue strict))
        (pr-str strict))))

(deftest java-builder-returns-keep-the-receiver-non-null
  (let [opts {:strict-nil true}
        append "(.append (StringBuilder.) \"value\")"
        valid (str "(.length " append ")\n"
                   "(.. (java.time.format.DateTimeFormatterBuilder.) "
                   "parseCaseInsensitive (appendPattern \"yyyy-MM-dd\") toFormatter)")
        nullable (str "(.length ^StringBuilder (when (System/getProperty \"typespec.test\") "
                      append "))")
        diagnostics (:diagnostics (run-project nullable opts))]
    (is (empty? (:diagnostics (run-project valid opts))))
    (is (= [["client.clj" 2 "TSP2531" nil]] (mapv issue diagnostics))
        (pr-str diagnostics))))

(deftest string-branch-joins-keep-the-nil-receiver-diagnostic
  (let [source (fn [alternate]
                 (str "(defn size-of [flag]\n"
                      "  (let [target (if flag (str \"ready\") " alternate ")]\n"
                      "    (.length ^String target)))"))
        opts {:strict-nil true}
        valid (:diagnostics (run-project (source "(str \"ready\")") opts))
        invalid (:diagnostics (run-project (source "nil") opts))]
    (is (empty? valid) (pr-str valid))
    (is (= [["client.clj" 4 "TSP2531" nil]] (mapv issue invalid)) (pr-str invalid))))

(deftest java-methods-report-receivers-proved-to-be-nil
  (let [source "(.length \"ok\")
(.length nil)
(.charValue (second \"x\"))
(.charValue (first (next \"x\")))
(let [target nil] (.toString target))"]
    (doseq [opts [{} {:strict-nil true}]]
      (let [ds (:diagnostics (run-project source opts))]
        (is (= [[3 "TSP2531" "Receiver is nil"]
                [4 "TSP2531" "(second \"x\") is nil"]
                [5 "TSP2531" "(first (next \"x\")) is nil"]
                [6 "TSP2531" "target is nil"]]
               (mapv (juxt (comp :row :pos) :code :message) ds))
            (pr-str ds))))))

(deftest expression-hints-preserve-nil-from-project-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :flag boolean?) :ret (s/nilable string?))
(defn label [flag] (when flag \"hello\"))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef bad :args (s/cat :flag boolean?))
(defn bad [flag] (.length ^String (a/label flag)))
(s/fdef good :args (s/cat :flag boolean?))
(defn good [flag]
  (when-let [label (a/label flag)] (.length ^String (identity label))))
(.length ^String (identity nil))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2531" "(a/label flag) may be nil"]
            ["client.clj" 7 "TSP2531" "(identity nil) is nil"]]
           (mapv (juxt :file (comp :row :pos) :code :message) diagnostics))
        (pr-str diagnostics))))

(deftest local-and-receiver-hints-preserve-known-nil
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :flag boolean?) :ret (s/nilable java.lang.CharSequence))
(defn label [flag] (when flag \"hello\"))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef local :args (s/cat :flag boolean?) :ret int?)
(defn local [flag] (let [^String text (a/label flag)] (.length text)))
(s/fdef receiver :args (s/cat :flag boolean?) :ret int?)
(defn receiver [flag] (let [text (a/label flag)] (.length ^String text)))
(s/fdef guarded :args (s/cat :flag boolean?) :ret int?)
(defn guarded [flag]
  (if-some [^String text (a/label flag)] (.length text) 0))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2531"] ["client.clj" 5 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(str/includes? (:message %) "a/label returns (s/nilable java.lang.CharSequence)")
                diagnostics))))

(deftest platform-values-in-maps-and-tuples-are-checked-across-namespaces
  (let [client "(api/consume {:parent (.getParentFile (java.io.File. \"file\"))})
(api/consume-pair [1 (.getParentFile (java.io.File. \"file\"))])
(api/consume-list [{:parent (.getParentFile (java.io.File. \"file\"))}])
(when-let [parent (.getParentFile (java.io.File. \"file\"))]
  (api/consume {:parent parent})
  (api/consume-pair [1 parent])
  (api/consume-list [{:parent parent}]))
(when-let [parent (.getParentFile (java.io.File. \"file\"))]
  (api/consume {:parent (.getParentFile (java.io.File. \"file\"))}))"
        strict (:diagnostics (run-project client {:strict-nil true}))
        source-lines (str/split-lines client)]
    (is (nil? (.getParentFile (java.io.File. "file"))))
    (is (empty? (:diagnostics (run-project client {}))))
    (is (= [["client.clj" 2 "TSP2531" [:parent]]
            ["client.clj" 3 "TSP2531" [1]]
            ["client.clj" 4 "TSP2531" [0 :parent]]
            ["client.clj" 10 "TSP2531" [:parent]]]
           (mapv issue strict)) (pr-str strict))
    (is (= (mapv #(inc (str/index-of (nth source-lines %) "(.getParentFile")) [0 1 2 8])
           (mapv #(get-in % [:pos :col]) strict)))
    (is (every? #(str/includes? (:message %) "may be nil") strict))))

(deftest return-contracts-walk-nested-fields-and-positions
  (let [source "(s/fdef settings :args (s/cat) :ret ::api/settings)
(defn settings [] {:parent (.getParentFile (java.io.File. \"file\"))})
(s/fdef pair :args (s/cat) :ret ::api/pair)
(defn pair [] [1 (.getParentFile (java.io.File. \"file\"))])
(defn stored [] {:parent (.getParentFile (java.io.File. \"file\"))})
(api/consume (stored))
(s/fdef guarded :args (s/cat) :ret (s/nilable ::api/settings))
(defn guarded []
  (when-some [parent (.getParentFile (java.io.File. \"file\"))]
    {:parent parent}))"
        strict (:diagnostics (run-project source {:strict-nil true}))]
    (is (empty? (:diagnostics (run-project source {}))))
    (is (= [["client.clj" 3 "TSP2322" [:parent]]
            ["client.clj" 5 "TSP2322" [1]]
            ["client.clj" 7 "TSP2531" [:parent]]]
           (mapv issue strict)) (pr-str strict))))

(deftest merging-branches-preserves-the-platform-alternative-in-both-orders
  (let [source "(defn checked [flag]
  (api/consume {:parent (if flag (java.io.File. \"file\")
                             (.getParentFile (java.io.File. \"file\")))}))
(defn reversed [flag]
  (api/consume {:parent (if flag (.getParentFile (java.io.File. \"file\"))
                             (java.io.File. \"file\"))}))"
        strict (:diagnostics (run-project source {:strict-nil true}))]
    (is (= [["client.clj" 3 "TSP2531" [:parent]]
            ["client.clj" 6 "TSP2531" [:parent]]]
           (mapv issue strict)) (pr-str strict))
    (is (empty? (:diagnostics (run-project source {})))))
  (let [file (t/class-type "java.io.File")
        platform (t/platform file "File")
        platform-union (assoc (t/union file (t/prim :string)) :platform true)]
    (is (every? #(t/nilable? {:strict-nil true} %)
                [(t/union file platform) (t/union platform file)
                 (t/union (t/prim :int) platform-union)]))
    (is (not (t/nilable? {} (t/union file platform))))))

(deftest inference-through-a-generic-tuple-does-not-erase-nil
  (let [source "(defn unbox {:t/sig '(t/all [a] [(s/tuple a) :-> a])} [[value]] value)
(clojure.string/upper-case (unbox [(.getParent (java.io.File. \"file\"))]))
(when-let [value (unbox [(.getParent (java.io.File. \"file\"))])]
  (clojure.string/upper-case value))"
        strict (:diagnostics (run-project source {:strict-nil true}))]
    (is (= [["client.clj" 3 "TSP2531" nil]] (mapv issue strict)) (pr-str strict))
    (is (empty? (:diagnostics (run-project source {}))))))

(deftest recursive-maps-retain-the-path-to-a-platform-value
  (let [source "(s/def ::children (s/coll-of ::node :kind vector?))
(s/def ::node (s/keys :opt-un [::api/parent ::children]))
(s/fdef tree :args (s/cat :node ::node) :ret any?)
(defn tree [node] node)
(tree {:children [{:parent (.getParentFile (java.io.File. \"file\"))}]})"
        strict (:diagnostics (run-project source {:strict-nil true}))]
    (is (= [["client.clj" 6 "TSP2531" [:children 0 :parent]]]
           (mapv issue strict)) (pr-str strict))
    (is (empty? (:diagnostics (run-project source {}))))))

(deftest nullable-targets-and-stable-local-guards-accept-platform-values
  (let [source "(s/def ::nullable (s/nilable ::api/parent))
(s/def ::settings (s/keys :req-un [::nullable]))
(s/fdef settings :args (s/cat) :ret ::settings)
(defn settings [] {:nullable (.getParentFile (java.io.File. \"file\"))})
(defn hint-guard [^java.io.File parent]
  (if (some? parent)
    (api/consume {:parent parent})
    nil))
(let [settings {:parent (.getParentFile (java.io.File. \"file\"))}]
  (when (some? (:parent settings))
    (api/consume settings)))"
        strict (:diagnostics (run-project source {:strict-nil true}))]
    (is (empty? strict) (pr-str strict))))

(deftest sax-factory-results-are-present-through-stable-wrapper-hints
  (let [source (parse/parse-string "xml.clj" "(ns xml (:import [javax.xml.parsers SAXParser SAXParserFactory]))
(defn parser ^SAXParser []
  (.. (doto (SAXParserFactory/newInstance) (.setNamespaceAware true))
      (newSAXParser)))
(.isNamespaceAware (parser))
(defn optional-parser ^SAXParser [enabled?]
  (when enabled? (.newSAXParser (SAXParserFactory/newDefaultInstance))))
(.isNamespaceAware (optional-parser false))
(.newValidator (.getSchema (SAXParserFactory/newDefaultInstance)))")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))
        errors (filter #(= :error (:severity %)) diagnostics)]
    (is (= [["xml.clj" 8 "TSP2531" nil] ["xml.clj" 9 "TSP2531" nil]]
           (mapv issue errors))
        (pr-str diagnostics))))

(deftest runtime-factories-and-date-parsing-follow-documented-returns
  (let [source (parse/parse-string "factories.clj" "(ns factories
  (:import [java.text ParsePosition SimpleDateFormat]
           [java.util.concurrent ThreadLocalRandom] [javax.crypto Cipher Mac]))
(.availableProcessors (Runtime/getRuntime))
(.nextInt (ThreadLocalRandom/current) 3)
(.getMacLength (Mac/getInstance \"HmacSHA256\"))
(.getBlockSize (Cipher/getInstance \"AES\"))
(.getTime (.parse (SimpleDateFormat. \"yyyy-MM-dd\") \"2026-12-06\"))
(.getTime (.parse (SimpleDateFormat. \"yyyy-MM-dd\") \"bad\" (ParsePosition. 0)))")]
    (doseq [opts [{} {:strict-nil true}]]
      (let [result (check/check-files [source] opts)]
        (is (= [["factories.clj" 9 "TSP2531" nil]]
               (mapv issue (:diagnostics result)))
            (pr-str (:diagnostics result)))))))

(deftest java-iterator-contract-proves-the-container-only
  (let [source (parse/parse-string "iterators.clj" "(ns iterators)
(defn has-items? [^Iterable items]
  (when items (.hasNext (.iterator items))))
(let [items (java.util.LinkedList.)]
  (.hasNext (.iterator items)))
(defn maybe-has-items? [enabled?]
  (let [items (when enabled? (java.util.LinkedList.))]
    (.hasNext (.iterator items))))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["iterators.clj" 8 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))


(deftest java-time-and-current-thread-prove-only-documented-results
  (let [source (parse/parse-string "runtime.clj" "(ns runtime
  (:import [java.time Clock Instant Duration ZoneOffset] [java.util Date]))
(.isInterrupted (Thread/currentThread))
(.getTime (Date/from (.plusSeconds (Instant/now) 10)))
(.getEpochSecond (.plus (Instant/now (Clock/systemUTC)) (Duration/ofSeconds 1)))
(.getEpochSecond (.instant (Clock/fixed Instant/EPOCH ZoneOffset/UTC)))
(.getName (.getThreadGroup (Thread.)))
(.getResource (.getContextClassLoader (Thread/currentThread)) \"config.edn\")")]
    (doseq [opts [{} {:strict-nil true}]]
      (let [result (check/check-files [source] opts)]
        (is (= [["runtime.clj" 7 "TSP2531" nil] ["runtime.clj" 8 "TSP2531" nil]]
               (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
            (pr-str (:diagnostics result)))))))

(deftest date-duration-and-temporary-file-methods-prove-their-results
  (let [source (parse/parse-string "dates.clj" "(ns dates
  (:import [java.io File] [java.time LocalDate Duration Instant]
           [java.nio.file Files] [java.nio.file.attribute FileAttribute]))
(.name (.getDayOfWeek (LocalDate/now)))
(.getSeconds (Duration/between Instant/EPOCH (Instant/now)))
(.getAbsolutePath (File/createTempFile \"data-\" nil))
(.toFile (Files/createTempDirectory \"data-\" (make-array FileAttribute 0)))
(.getAbsolutePath (.getParentFile (File. \"leaf\")))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["dates.clj" 8 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))


(deftest clojure-bigint-conversions-preserve-present-results
  (let [source (parse/parse-string "ratio.clj" "(ns ratio
  (:import [java.math BigInteger] [clojure.lang BigInt Numbers]))
(.longValue (Numbers/reduceBigInt (BigInt/fromBigInteger (BigInteger. \"42\"))))
(.longValue (Numbers/reduceBigInt (BigInt/fromLong 2)))
(Numbers/reduceBigInt \"wrong\")")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["ratio.clj" 5 "TSP2345" nil]]
           (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest file-paths-and-streams-keep-successful-results-present
  (let [source (parse/parse-string "paths.clj" "(ns paths
  (:import [java.io File] [java.nio.file Files Path Paths OpenOption FileVisitOption]))
(let [path (.toAbsolutePath (Path/of \"data.txt\" (make-array String 0)))]
  (with-open [input (Files/newInputStream path (make-array OpenOption 0))]
    (.read input)))
(with-open [paths (Files/walk (.toPath (File. \".\")) (make-array FileVisitOption 0))]
  (.hasNext (.iterator paths)))
(.isAbsolute (Paths/get \"data.txt\" (make-array String 0)))
(.isAbsolute (.getParent (Path/of \"data.txt\" (make-array String 0))))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["paths.clj" 9 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))


(deftest private-array-inputs-are-proved-at-every-reference
  (let [source (parse/parse-string "arrays.clj" "(ns arrays)
(defn- store [k ^objects elements ^longs counts]
  (aset elements 0 k)
  (aset counts 0 1))
(defn collect [k]
  (letfn [(label [] k)]
    (let [elements (object-array 1), counts (long-array 1)]
      (loop [i 0]
        (when (zero? i)
          (store (label) elements counts)
          (recur (long 1)))))))
(defn- shadowed [^objects elements] (aset elements 0 :bad))
(defn shadow [input]
  (let [input (object-array 1)]
    (shadowed input)
    (let [input nil] (shadowed input))))
(defn- escaped [^objects elements] (aset elements 0 :bad))
(defn escape []
  (let [elements (object-array 1)]
    (escaped elements)
    #'escaped))
(defn- replaced [^objects elements] (aset elements 0 :bad))
(defn moving []
  (let [elements (object-array 1)]
    (loop [elements elements, first? true]
      (if first? (recur nil false) (replaced elements)))))
(defn- mixed [^objects elements ^longs counts]
  (aset elements 0 :ok)
  (aset counts 0 1))
(defn select [a]
  (let [elements (object-array 1), counts (long-array 1)]
    (if a (mixed elements counts) (mixed elements nil))))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["arrays.clj" 12 "TSP2531" nil]
            ["arrays.clj" 17 "TSP2531" nil]
            ["arrays.clj" 22 "TSP2531" nil]
            ["arrays.clj" 29 "TSP2531" nil]]
           (mapv issue (filter #(= "TSP2531" (:code %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest a-hinted-factory-preserves-all-interfaces-of-its-reify-result
  (let [source (parse/parse-string "resource.clj" "(ns resource (:import [java.io Closeable] [clojure.lang IDeref]))
(defn open ^Closeable [value]
  (let [saved value] (reify IDeref (deref [_] saved) Closeable (close [_]))))
(with-open [resource (open {:a 1})] @resource)
(defn single ^Closeable [] (reify Closeable (close [_])))
(with-open [resource (single)] @resource)
(defn rebindable ^Closeable [] (reify IDeref (deref [_] 1) Closeable (close [_])))
(with-redefs [rebindable single] (with-open [resource (rebindable)] @resource))
(defn shadowed ^Closeable []
  (let [reify (fn [& _] nil)] (reify Closeable IDeref)))
(with-open [resource (shadowed)] @resource)
(with-redefs-fn (identity {#'open single})
  (fn [] (with-open [resource (open {})] @resource)))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["resource.clj" 6 "TSP2345" nil]
            ["resource.clj" 8 "TSP2531" nil]
            ["resource.clj" 8 "TSP2345" nil]
            ["resource.clj" 11 "TSP2531" nil]
            ["resource.clj" 11 "TSP2345" nil]
            ["resource.clj" 13 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest stax-factories-return-readers-and-writers-on-success
  (let [source (parse/parse-string "xml.clj" "(ns xml
  (:import [java.io StringReader StringWriter] [javax.xml.stream XMLInputFactory XMLOutputFactory]))
(.getEventType (.createXMLStreamReader (XMLInputFactory/newInstance) (StringReader. \"<tag/>\")))
(.writeStartDocument (.createXMLStreamWriter (XMLOutputFactory/newInstance) (StringWriter.)))
(.resolveEntity (.getXMLResolver (XMLInputFactory/newInstance)) nil nil nil nil)")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["xml.clj" 5 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest a-hinted-wrapper-can-return-present-only-for-truthy-inputs
  (let [source (parse/parse-string "case.clj" "(ns casing (:import [java.util Locale]))
(defn lower ^String [value] (when value (.toLowerCase (str value) Locale/US)))
(.length (lower \"ID\"))
(.length (lower nil))
(.length (lower false))
(defn nullable ^String [value] (when value (System/getProperty (str value))))
(.length (nullable \"missing-property\"))
(defn with-shadow [when]
  (let [lower (fn ^String [x] (when x \"ignored\"))]
    (.length (lower \"ID\"))))")
        issues (:diagnostics (check/check-files [source] {:strict-nil true}))]
    (is (= [["case.clj" 4 "TSP2531" nil] ["case.clj" 5 "TSP2531" nil]
            ["case.clj" 7 "TSP2531" nil] ["case.clj" 10 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest documented-runtime-factories-produce-nonnil-results
  (let [source (parse/parse-string "runtime.clj" "(ns runtime
  (:import [clojure.lang RT] [java.security MessageDigest]
           [java.text Normalizer Normalizer$Form] [java.util Calendar]
           [java.util.concurrent Executors]))
(.hasNext (RT/iter [1 2]))
(.hasNext (RT/iter nil))
(.shutdown (Executors/newSingleThreadScheduledExecutor))
(.shutdown (Executors/newCachedThreadPool))
(.digest (MessageDigest/getInstance \"SHA-256\") (byte-array [1 2]))
(.length (Normalizer/normalize \"test\" Normalizer$Form/NFKD))
(.getTimeInMillis (Calendar/getInstance))
(.intValue (Integer/valueOf \"7\"))
(.getName (Class/forName \"java.lang.String\" false (ClassLoader/getSystemClassLoader)))
(.getName (Class/forName (.getModule String) \"missing.QualifiedType\"))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["runtime.clj" 14 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest thread-stack-traces-are-present-even-when-empty
  (let [source (parse/parse-string "stack.clj" "(ns stack)
(alength (.getStackTrace (Thread/currentThread)))
(alength (.getStackTrace (Thread.)))
(.getName (.getThreadGroup (Thread/currentThread)))
(.length (.getMessage (Exception.)))")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))]
    (is (= [["stack.clj" 4 "TSP2531" nil] ["stack.clj" 5 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))))

(deftest temporal-conversions-return-present-values-on-success
  (let [source (parse/parse-string "temporal.clj" "(ns temporal
  (:import [java.sql Timestamp] [java.text ParsePosition] [java.util Date]
           [java.time LocalDateTime ZoneOffset]
           [java.time.format DateTimeFormatter] [java.time.temporal ChronoField]))
(.getYear (.atZone (.toInstant (Date. 0)) ZoneOffset/UTC))
(.getYear (.atZone (.toInstant (Timestamp. 0)) ZoneOffset/UTC))
(.getYear (.atZone (LocalDateTime/parse \"2026-12-06T00:00:00\") ZoneOffset/UTC))
(.isSupported (.parseUnresolved DateTimeFormatter/ISO_LOCAL_DATE \"invalid\" (ParsePosition. 0))
              ChronoField/YEAR)")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))]
    (is (= [["temporal.clj" 8 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))))

(deftest sql-date-start-of-day-conversions-preserve-present-results
  (let [source (parse/parse-string
                "sql-date.clj"
                "(ns sql-date
  (:require [clojure.spec.alpha :as s])
  (:import [java.sql Date] [java.time Instant LocalDate ZoneId]))
(.getEpochSecond (.toInstant (.atStartOfDay (.toLocalDate (Date. 0)) (ZoneId/systemDefault))))
(.getHour (.atStartOfDay (LocalDate/now)))
(.getId (ZoneId/systemDefault))
(defn from-maybe {:t/sig '[(s/nilable Date) :-> Instant]} [^Date date]
  (.toInstant (.atStartOfDay (.toLocalDate date) (ZoneId/systemDefault))))")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))]
    (is (= [["sql-date.clj" 8 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))
    (is (= "date may be nil" (:message (first diagnostics))))))

(deftest nullable-throwable-cause-keeps-exit-from-the-loop-reachable
  (let [source (parse/parse-string
                "causes.clj"
                "(ns causes)
(defn messages [^Throwable e]
  (loop [ex e messages []]
    (if ex
      (recur (.getCause ex) (conj messages (.getMessage ex)))
      (seq (remove nil? messages)))))
(messages (Exception. \"x\"))
(defn guarded [^Throwable e]
  (when e (when-let [cause (.getCause e)] (.getMessage cause))))
(defn unguarded [^Throwable e]
  (when e (.getMessage (.getCause e))))")]
    (doseq [strict-nil [false true]]
      (let [result (check/check-files [source] {:strict-nil strict-nil})
            diagnostics (:diagnostics result)]
        (is (= [["causes.clj" 11 "TSP2531" nil]]
               (mapv issue (filter #(= :error (:severity %)) diagnostics)))
            (pr-str diagnostics))
        (is (= "(s/nilable (s/coll-of String :kind seq? :min-count 1))"
               (main/type-at result "causes.clj" 7 1)))))))

(deftest a-saved-when-result-is-present-after-the-same-local-tests-truthy
  (let [source (parse/parse-string "files.clj" "(ns files (:require [clojure.java.io :as io]))
(defn check-path [root ensure]
  (let [target (when ensure (io/file root ensure))]
    (and ensure (not (.exists ^java.io.File target)))))
(defn inverted [root ensure]
  (let [target (when ensure (io/file root ensure))]
    (and (not ensure) (.exists ^java.io.File target))))
(defn nullable [ensure]
  (let [target (when ensure (io/resource \"path\"))]
    (and ensure (.getPath ^java.net.URL target))))
(defn shadowed [root ensure]
  (let [target (when ensure (io/file root ensure))
        ensure true]
    (and ensure (.exists ^java.io.File target))))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [["files.clj" 7 "TSP2531" nil] ["files.clj" 10 "TSP2531" nil] ["files.clj" 14 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest class-vector-multimethods-refine-present-dispatch-arguments
  (let [source (parse/parse-string "dispatch.clj" "(ns dispatch (:import [java.util.regex Pattern]))
(defmulti direct (fn [x y] [(type x) (class y)]))
(defmethod direct [String String] [_ ^String value] (.length value))
(defmulti conditional (fn [x y] (if (vector? x) [(mapv type x) (type y)] [(type x) (type y)])))
(defmethod conditional [[Class Pattern] Throwable] [[klass pattern] ^Throwable value]
  (.length (.getMessage value)))
(defmethod conditional :default [_ ^Throwable value] (.getMessage value))
(defmulti custom (fn [x] [(type x)]) :hierarchy (atom (make-hierarchy)))
(defmethod custom [String] [^String value] (.length value))")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))
        overridden (parse/parse-string "override.clj" "(ns override)
(with-redefs [clojure.core/type (constantly Throwable)] (identity nil))")
        after-override (:diagnostics (check/check-files [source overridden] {:strict-nil true}))]
    (is (= [["dispatch.clj" 6 "TSP2531" nil] ["dispatch.clj" 7 "TSP2531" nil]
            ["dispatch.clj" 9 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))
    (is (= 2 (count (filter #(and (= :error (:severity %)) (= 6 (get-in % [:pos :row])))
                            after-override)))
        (pr-str after-override))))

(deftest documented-buffer-lock-and-factory-results-are-present
  (let [source (parse/parse-string "java-results.clj" "(ns java-results
  (:import [java.io File] [java.net URL] [java.nio ByteBuffer]
           [java.util.concurrent ExecutorService Future]
           [java.util.concurrent.locks ReentrantReadWriteLock] [java.util.zip ZipEntry ZipFile]
           [javax.net.ssl TrustManagerFactory]))
(.capacity (.asFloatBuffer (ByteBuffer/wrap (byte-array 4))))
(.capacity (ByteBuffer/allocate 4))
(.lock (.readLock (ReentrantReadWriteLock.)))
(defn done? [^ExecutorService executor]
  (when executor (.isDone (.submit executor ^Runnable (fn [] nil)))))
(.length (.getPath (File. \"leaf\")))
(.length (.getName (ZipEntry. \"leaf\")))
(.getName (.getDeclaredField Integer \"MAX_VALUE\"))
(.getAlgorithm (TrustManagerFactory/getInstance \"PKIX\"))
(defn matcher [^java.nio.file.FileSystem fs]
  (when fs (.matches (.getPathMatcher fs \"glob:*\") (java.nio.file.Paths/get \"leaf\" (into-array String [])))))
(.length (.getParent (File. \"leaf\")))
(defn checked-result [^Future pending]
  (.length ^String (.get pending)))
(defn checked-url [^URL url] (.length (.getFile url)))
(defn missing-entry [^ZipFile file]
  (when file
    (.getName (.getEntry file \"missing\"))))")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))
        errors (filter #(= :error (:severity %)) diagnostics)]
    (is (= #{17 19 20 23} (set (map #(get-in % [:pos :row]) errors)))
        (pr-str errors))))

(deftest stack-frame-names-and-file-names-preserve-nullability
  (let [source (parse/parse-string "names.clj" "(ns names (:import [java.io File]))
(let [frame (StackTraceElement. \"sample.Code\" \"run\" nil -1)]
  (.length (.getClassName frame))
  (.length (.getMethodName frame))
  (.length (.getFileName frame)))
(.length (.getName (File. \"/\")))")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))]
    (is (= [["names.clj" 5 "TSP2531" nil]]
           (mapv issue (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))))

(deftest a-positive-saved-when-result-narrows-its-lexical-inputs
  (let [file (parse/parse-string "saved_conditional.clj" "(ns saved-conditional (:require [clojure.spec.alpha :as s]
                                [clojure.string :as str]))
(s/def ::word (s/nilable string?))
(defn guarded {:t/sig '[::word ::word :-> string?]} [first-part last-part]
  (let [^String combined (when (and first-part last-part) (str first-part last-part))]
    (if combined (str/trim last-part) \"\")))
(defn one-test {:t/sig '[::word :-> string?]} [text]
  (let [formatted (when text (str text))]
    (if formatted (str/trim text) \"\")))
(defn disjunction {:t/sig '[::word ::word :-> string?]} [first-part last-part]
  (let [combined (when (or first-part last-part) (str first-part last-part))]
    (if combined (str/trim last-part) \"\")))
(defn shadowed {:t/sig '[::word ::word :-> string?]} [first-part last-part]
  (let [combined (when last-part (str last-part))
        last-part first-part]
    (if combined (str/trim last-part) \"\")))
(defn else-branch {:t/sig '[::word :-> string?]} [text]
  (let [formatted (when text (str text))]
    (if formatted \"\" (str/trim text))))
(defn body-can-be-false {:t/sig '[::word boolean? :-> string?]} [text flag]
  (let [answer (when text flag)]
    (if answer (str/trim text) \"\")))
(defn some-result {:t/sig '[::word :-> string?]} [text]
  (let [answer (when text false)]
    (if (some? answer) (str/trim text) \"\")))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[12 "TSP2531"] [16 "TSP2531"] [19 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest temporal-factories-check-inputs-and-preserve-non-null-results
  (let [source (parse/parse-string "dates.clj" "(ns dates
  (:import [java.time LocalDate LocalTime LocalDateTime Instant Month ZoneOffset Period Duration]
           [java.time.format DateTimeFormatter]))
(.getYear (.plusDays (LocalDate/of 2025 1 1) 3))
(.getMonth (.minusMonths (LocalDate/of 2026 Month/MARCH 2) 1))
(.getDayOfMonth (LocalDateTime/of LocalDate/EPOCH LocalTime/NOON))
(.getHour (LocalDateTime/of 2025 Month/JULY 1 10 20 30 40))
(.getDayOfYear (LocalDate/parse \"2026-02-01\" DateTimeFormatter/ISO_LOCAL_DATE))
(.getMinute (LocalTime/parse \"12:34\"))
(.getYear (LocalDate/ofInstant (Instant/ofEpochMilli 0) ZoneOffset/UTC))
(.getSeconds (Duration/ofNanos 1))
(.getMonths (Period/of 1 2 3))
(.getTotalSeconds (ZoneOffset/ofHours 2))
(LocalDate/of 2020 nil 1)
(LocalDate/parse nil)
(LocalDateTime/of nil nil)
(Instant/parse nil)
(LocalTime/parse \"12:34\" nil)
(LocalDate/ofInstant Instant/EPOCH nil)")
        r (check/check-files [source] {:strict-nil true})]
    (is (= [[14 "TSP2531"] [15 "TSP2531"] [16 "TSP2531"] [16 "TSP2531"]
            [17 "TSP2531"] [18 "TSP2531"] [19 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest known-jdk-constants-can-be-used-as-receivers
  (let [source (parse/parse-string "constants.clj" "(ns constants)
(.intValue java.math.BigDecimal/ZERO)
(.bitLength java.math.BigInteger/TEN)
((memfn ^java.math.BigInteger shiftLeft n) java.math.BigInteger/ONE 1)
((memfn ^java.time.LocalDate plusDays n) (java.time.LocalDate/of 2025 1 1) 1)
(.getEpochSecond java.time.Instant/EPOCH)
(.getYear java.time.LocalDateTime/MAX)
(.getSeconds java.time.Duration/ZERO)
(.getYears java.time.Period/ZERO)
(.length (System/getProperty \"maybe\"))")
        r (check/check-files [source] {:strict-nil true})]
    (is (= [[10 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest saved-when-disjunction-needs-one-original-truthy-operand
  (let [source (parse/parse-string "flags.clj" "(ns flags)
(defn flags [a b]
  (let [needed (or a b)
        value (when needed 42)
        direct (when (or a b) 42)
        maybe (when needed (when b 42))]
    (when a (inc value))
    (when b (inc value))
    (when b (inc direct))
    (when a (inc maybe))
    (when-not a (inc value))
    (let [b true] (when b (inc value)))
    (when (some? a) (inc value))))")
        result (check/check-files [source] {:strict-nil true})]
    (is (= [[10 "TSP2531"] [11 "TSP2531"] [12 "TSP2531"] [13 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest a-saved-some-thread-result-depends-on-every-step-being-present
  (let [source (parse/parse-string "thread.clj" "(ns thread (:require [clojure.spec.alpha :as s]))
(s/def ::text (s/nilable string?))
(s/fdef use-text :args (s/cat :x string?))
(defn use-text [x] x)
(s/fdef check-it :args (s/cat :x ::text))
(defn check-it [x]
  (let [direct (some-> x str)
        multi (some->> x str (str \"p\"))
        nullable (some-> x parse-long str)
        final (some-> x not-empty)]
    (when x (use-text direct))
    (when (some? x) (use-text multi))
    (when x (use-text nullable))
    (when x (use-text final))
    (use-text direct)
    (let [x \"another\"] (when x (use-text direct)))))")
        ds (:diagnostics (check/check-files [source] {:strict-nil true}))]
    (is (= [13 14 15 16] (mapv #(get-in % [:pos :row]) (filter #(= "TSP2531" (:code %)) ds)))
        (pr-str ds))))
