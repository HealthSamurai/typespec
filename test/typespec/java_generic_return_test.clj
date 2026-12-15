(ns typespec.java-generic-return-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is use-fixtures]]
            [typespec.check :as check]
            [typespec.java :as java]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.types :as t])
  (:import [java.net URL URLClassLoader]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [javax.tools ToolProvider]))

(def ^:private owner "typespec.fixture.GenericReturns")
(def ^:private builder (str owner "$Builder"))
(def ^:private product (str owner "$Product"))

(deftest fixed-thread-pool-factories-have-non-null-results
  (let [file (parse/parse-string "pool.clj" "(ns pool
  (:import [java.util.concurrent Executors]))
(defn one []
  (let [executor (Executors/newFixedThreadPool 2)] (.isShutdown executor)))
(defn two []
  (let [factory (reify java.util.concurrent.ThreadFactory
                  (newThread [_ runnable] (Thread. ^Runnable runnable)))
        executor (Executors/newFixedThreadPool 2 factory)]
    (.isShutdown executor)))
(defn conditional [enabled?]
  (let [executor (when enabled? (Executors/newFixedThreadPool 2))]
    (.isShutdown executor)))")
        diagnostics (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[12 "TSP7023"] [12 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest date-formatters-and-constants-are-non-null
  (let [file (parse/parse-string "formatting.clj" "(ns formatting
  (:import [java.time ZoneId]
           [java.time.format DateTimeFormatter DateTimeFormatterBuilder FormatStyle]
           [java.util Locale]))
(.getZone (.withZone (DateTimeFormatter/ofPattern \"yyyy-MM-dd\") (ZoneId/of \"UTC\")))
(.getLocale (.withLocale (DateTimeFormatter/ofLocalizedTime FormatStyle/SHORT) Locale/US))
(.getLocale (DateTimeFormatter/ofPattern \"yyyy-MM-dd\" Locale/US))
(.getLocale (.toFormatter (DateTimeFormatterBuilder.)))
(.getLocale (.toFormatter (DateTimeFormatterBuilder.) Locale/US))
(.getLocale DateTimeFormatter/ISO_LOCAL_DATE_TIME)
(.getId (.getZone DateTimeFormatter/ISO_LOCAL_DATE_TIME))")
        diagnostics (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[11 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))))

(deftest stable-java-var-initializers-provide-checked-nullness
  (let [file (parse/parse-string "roots.clj" "(ns roots
  (:import [java.time ZoneId]
           [java.time.format DateTimeFormatter DateTimeFormatterBuilder]))
(defonce ^DateTimeFormatter configured
  (-> (DateTimeFormatter/ofPattern \"yyyy-MM-dd\") (.withZone (ZoneId/of \"UTC\"))))
(def ^DateTimeFormatter builder (-> (DateTimeFormatterBuilder.) (.appendPattern \"yyyy-MM-dd\") .toFormatter))
(.getLocale configured)
(.getLocale builder)
(def ^DateTimeFormatter nullable (when (pos? (rand-int 2)) (DateTimeFormatter/ofPattern \"yyyy-MM-dd\")))
(.getLocale nullable)
(def ^DateTimeFormatter mutable (DateTimeFormatter/ofPattern \"yyyy-MM-dd\"))
(with-redefs [mutable nil] (.getLocale mutable))
(def ^:dynamic ^DateTimeFormatter *dynamic* (DateTimeFormatter/ofPattern \"yyyy-MM-dd\"))
(binding [*dynamic* nil] (.getLocale *dynamic*))")
        diagnostics (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[10 "TSP2531"] [12 "TSP2531"] [14 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))))

(deftest source-interface-methods-check-without-classfiles
  (let [provider (parse/parse-string "provider.clj" "(ns interface-provider)
(definterface Parser (^int readCode []) (^int step [^int n]))
(deftype ParserImpl [] Parser
  (readCode [_] (int 7))
  (step [_ n] (int (inc n))))
(defn read-code [^Parser parser] (.readCode parser))
(defn bad-method [^Parser parser] (.missing parser))")
        consumer (parse/parse-string "consumer.clj" "(ns interface-consumer (:require [interface-provider :as p])
  (:import [interface_provider Parser]))
(inc (p/read-code (p/->ParserImpl)))
(inc (Parser/.readCode (p/->ParserImpl)))
(p/read-code \"wrong\")
(defn wrong-argument [^Parser parser] (.step parser \"wrong\"))
(Parser.)")
        result (check/check-files [provider consumer] {})
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (nil? (t/load-class "interface_provider.Parser")))
    (is (= [["consumer.clj" 5 "TSP2345"] ["consumer.clj" 6 "TSP2345"]
            ["consumer.clj" 7 "TSP2339"] ["provider.clj" 7 "TSP2339"]]
           (mapv (juxt :file (comp :row :pos) :code) errors))
        (pr-str (:diagnostics result)))
    (is (= "int?" (main/type-at result "consumer.clj" 4 1)))))

(deftest successful-java-dereferences-refine-the-same-local-afterwards
  (let [file (parse/parse-string "flow.clj" "(ns flow (:import java.lang.Integer))
(defn chain [^String text]
  (.length text)
  (.trim text))
(defn binding [^String text]
  (let [count (. text length)] (.trim text)))
(defn caught [^String text]
  (try (.length text) (catch Exception _ nil))
  (.trim text))
(defn static [^String Integer]
  (. Integer parseInt \"1\")
  (.trim Integer))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [3 6 8 9 12]
           (mapv (comp :row :pos) (filter #(= "TSP2531" (:code %)) issues)))
        (pr-str issues))))

(deftest string-subsequence-retains-the-concrete-jvm-result
  (let [file (parse/parse-string "text.clj" "(ns text (:import java.io.StringReader))
(defn string-reader [^String text]
  (when text (StringReader. (.subSequence text 0 1))))
(defn arbitrary-reader [^CharSequence text]
  (when text (StringReader. (.subSequence text 0 1))))")
        errors (filter #(= :error (:severity %)) (:diagnostics (check/check-files [file] {:strict-nil true})))]
    (is (= [[5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str errors))))

(deftest return-hints-can-narrow-platform-references-with-an-incomplete-proof
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn hinted ^java.util.AbstractList []
  (java.util.Arrays/asList (into-array String [\"value\"])))
(s/fdef declared :args (s/cat) :ret java.util.AbstractList)
(defn declared []
  (java.util.Arrays/asList (into-array String [\"value\"])))
(defn wrong ^String []
  (java.util.Arrays/asList (into-array String [\"value\"])))
(defn wrong-exact ^java.util.ArrayList [] (java.util.LinkedList.))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :value java.util.AbstractList) :ret int?)
(defn size [value] (count value))
(size (a/hinted))
(size \"invalid\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 3 "TSP210-01" :warning] ["api.clj" 6 "TSP2322" :error]
            ["api.clj" 8 "TSP2322" :error] ["api.clj" 9 "TSP2322" :error]
            ["client.clj" 5 "TSP2345" :error]]
           (mapv (juxt :file (comp :row :pos) :code :severity) issues))
        (pr-str issues))
    (is (= #{:java-downcast} (:reasons (first issues))))))

(deftest source-return-hints-select-the-java-overload-for-the-called-arity
  (let [provider (parse/parse-string "option_provider.clj" "(ns option-provider)
(defn ^java.util.Map options
  (^java.util.Properties [] (java.util.Properties.))
  ([key] (java.util.Properties.)))
(defn variadic ^java.util.Properties [key & args] (java.util.Properties.))")
        client (parse/parse-string "client.clj" "(ns client
  (:require [option-provider :as provider])
  (:import typespec.fixture.GenericReturns))
(GenericReturns/valueFromOptions (provider/options))
(GenericReturns/valueFromOptions (provider/options :key))
(let [opts (provider/options)] (GenericReturns/valueFromOptions opts))
(GenericReturns/valueFromOptions (provider/variadic :key 1))")
        result (check/check-files [client provider] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["String" "int" "String" "String"]
           (mapv #(main/type-at result "client.clj" % 1) [4 5 6 7])))))

(deftest static-return-contracts-select-an-erased-overload
  (let [file (parse/parse-string "calendar.clj"
               "(ns calendar (:require [clojure.spec.alpha :as s]))
(s/fdef with-locale :args (s/cat) :ret java.util.GregorianCalendar)
(defn with-locale [] (java.util.Calendar/getInstance java.util.Locale/US))
(s/fdef without-locale :args (s/cat) :ret java.util.GregorianCalendar)
(defn without-locale [] (java.util.Calendar/getInstance))
(s/fdef either :args (s/cat :arg (t/or java.util.Locale java.util.TimeZone)) :ret (s/nilable java.util.Calendar))
(defn either [arg] (java.util.Calendar/getInstance arg))")
        contract {:class "java.util.GregorianCalendar" :nullability :non-null}
        result (check/check-files [file] {:strict-nil true
                                         :java-static-returns
                                         {'java.util.Calendar/getInstance
                                          {["java.util.Locale"] contract}}})
        issues (:diagnostics result)]
    (is (= [[5 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= "java.util.GregorianCalendar" (main/type-at result "calendar.clj" 3 22)))
    (is (instance? java.util.GregorianCalendar (java.util.Calendar/getInstance java.util.Locale/US)))))

(deftest static-return-contracts-preserve-known-nullability
  (let [file (parse/parse-string "nullable.clj"
                                "(ns nullable)
(System/getenv \"TYPESPEC_TEST_KEY\")")
        result (check/check-files [file] {:java-static-returns
                                         {'java.lang.System/getenv
                                          {["java.lang.String"] {:class "java.lang.String"}}}})]
    (is (= "(s/nilable string?)" (main/type-at result "nullable.clj" 2 1)))))

(deftest static-return-contracts-check-the-declared-signature
  (let [file (parse/parse-string "calendar.clj" "(ns calendar)")
        opts {:java-static-returns {'java.util.Calendar/getInstance
                                    {["java.lang.String"] {:class "java.util.GregorianCalendar"}
                                     ["java.util.Locale"] {:class "java.lang.String"}
                                     [] '(broken shape here)}}}
        issues (:diagnostics (check/check-files [file] opts))]
    (is (= ["TSP9004" "TSP9004" "TSP9004"] (mapv :code issues)) (pr-str issues))
    (is (every? #(= "typespec.edn" (:file %)) issues))
    (is (some #(re-find #"cannot refine java.util.Calendar" (:message %)) issues))
    (is (some #(re-find #"no declared public static JVM signature" (:message %)) issues))))

(deftest reduce-kv-uses-java-map-key-and-value-classes
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn variables [] (System/getenv))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(reduce-kv (fn [acc key value] (str acc (subs key 0) (subs value 0))) \"\" (a/variables))
(reduce-kv (fn [acc key _] (+ acc key)) 0 (a/variables))
(reduce-kv (fn [acc _ value] (+ acc value)) 0 (a/variables))")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= "namevalue" (reduce-kv (fn [acc key value] (str acc key value))
                               "" (java.util.HashMap. {"name" "value"})))))

(deftest assignable-from-a-runtime-class-refines-the-tested-value
  (let [file (parse/parse-string "assign.clj" "(ns assign (:import [java.util Collection List]))
(defn use-list [^List xs] (.size xs))
(defn dispatch [^Collection x]
  (when (.isAssignableFrom List (class x)) (use-list x))
  (when (.isAssignableFrom List (.getClass x)) (use-list x))
  (when (Class/.isAssignableFrom List (class x)) (use-list x))
  (let [c List ok (. c isAssignableFrom (class x))]
    (when ok (use-list x)))
  (let [class (constantly List)]
    (when (.isAssignableFrom List (class x)) (use-list x)))
  (when (.isAssignableFrom (class x) List) (use-list x))
  (when (.isAssignableFrom List (class x)) (let [x (java.util.HashSet.)] (use-list x)))
  (use-list x))")
        diagnostics (:diagnostics (check/check-files [file] {}))]
    (is (= [[10 "TSP210-01"] [11 "TSP210-01"] [12 "TSP2345"] [13 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (.isAssignableFrom java.util.List (class (java.util.ArrayList.))))
  (is (not (.isAssignableFrom (class (java.util.ArrayList.)) java.util.List))))

(deftest argument-hints-can-require-a-jvm-downcast
  (let [api (parse/parse-string "api.clj" "(ns api
  (:require [clojure.spec.alpha :as s])
  (:import [java.util.concurrent Callable] [clojure.lang IFn]))
(defn wrap [^Callable task] {:pre [(some? task)]} (bound-fn* task))
(s/fdef declared :args (s/cat :task Callable))
(defn declared [task] (bound-fn* task))
(defn safe [^IFn task] (bound-fn* task))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
((a/wrap (fn [] :result)))
((a/safe (fn [] :result)))
(a/safe \"not callable\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 4 "TSP210-01" :warning] ["api.clj" 6 "TSP2345" :error]
            ["client.clj" 4 "TSP2345" :error]]
           (mapv (juxt :file (comp :row :pos) :code :severity) issues))
        (pr-str issues))
    (is (= #{:java-downcast} (:reasons (first issues)))))
  (let [wrap (fn [^java.util.concurrent.Callable task] (bound-fn* task))]
    (is (= :result ((wrap (fn [] :result)))))
    (is (thrown? ClassCastException
                 ((wrap (reify java.util.concurrent.Callable (call [_] :result))))))))

(deftest java-require-non-null-preserves-its-argument-type
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util Objects]))
(s/fdef required :args (s/cat :value (s/nilable string?)))
(defn required [value] (Objects/requireNonNull value))
(s/fdef required-msg :args (s/cat :value (s/nilable string?)))
(defn required-msg [value] (Objects/requireNonNull value \"missing\"))
(s/fdef stop :args (s/cat) :ret int?)
(defn stop [] (if (Objects/requireNonNull nil) :wrong 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :value (s/nilable string?)) :ret int?)
(defn size [value] (.length ^String (a/required value)))
(s/fdef wrong :args (s/cat :value (s/nilable string?)) :ret number?)
(defn wrong [value] (inc (a/required-msg value)))
(inc (a/stop))
(size \"ok\")
(size 42)")
        result (check/check-files [api client] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/never" (main/type-at result "api.clj" 8 15)))))

(deftest java-require-non-null-else-combines-reachable-result-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util Objects]))
(s/fdef choose :args (s/cat :value (s/nilable string?)))
(defn choose [value] (Objects/requireNonNullElse value \"fallback\"))
(s/fdef chosen-number :args (s/cat :value (s/nilable string?)))
(defn chosen-number [value] (Objects/requireNonNullElse value 7))
(s/fdef stop :args (s/cat) :ret int?)
(defn stop [] (if (Objects/requireNonNullElse nil nil) :wrong 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :value (s/nilable string?)) :ret int?)
(defn size [value] (count (a/choose value)))
(s/fdef wrong :args (s/cat :value (s/nilable string?)) :ret number?)
(defn wrong [value] (inc (a/chosen-number value)))
(inc (a/stop))
(size nil)
(size 42)")
        result (check/check-files [api client] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "t/never" (main/type-at result "api.clj" 8 15)))))

(deftest java-map-get-preserves-its-nullable-value-type-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn environment [] (System/getenv))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util Map]))
(s/fdef prefix :args (s/cat :key string?) :ret (s/nilable string?))
(defn prefix [key]
  (when-let [value (.get ^Map (a/environment) key)]
    (subs value 0)))
(s/fdef wrong :args (s/cat :key string?) :ret (s/nilable number?))
(defn wrong [key]
  (when-let [value (.get ^Map (a/environment) key)]
    (inc value)))
(s/fdef unguarded :args (s/cat :key string?) :ret string?)
(defn unguarded [key] (.get ^Map (a/environment) key))
(prefix \"PATH\")
(prefix 42)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 10 "TSP2345"] ["client.clj" 12 "TSP2322"] ["client.clj" 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"may return nil" (:message (second issues))))
    (let [raw (t/class-type "java.util.Map")
          typed (assoc raw :java-map-classes ["java.lang.String" "java.lang.String"])
          joined (t/union typed raw)]
      (is (= raw (dissoc joined :java-write-argument-types)))
      (is (= {0 #{"java.lang.String"} 1 #{"java.lang.String"}} (:java-write-argument-types joined)))
      (is (= joined (t/union typed joined) (t/union joined typed))))))

(deftest java-map-get-or-default-combines-value-and-fallback-types
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn environment [] (System/getenv))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util Map]))
(s/fdef prefix :args (s/cat :key string?) :ret string?)
(defn prefix [key] (subs (.getOrDefault ^Map (a/environment) key \"\") 0))
(s/fdef option :args (s/cat :key string?) :ret (s/or :str string? :missing #{:unset}))
(defn option [key] (.getOrDefault ^Map (a/environment) key :unset))
(s/fdef wrong :args (s/cat :key string?) :ret number?)
(defn wrong [key] (inc (.getOrDefault ^Map (a/environment) key 0)))
(s/fdef possibly-null :args (s/cat :key string?) :ret string?)
(defn possibly-null [key] (.getOrDefault ^Map (a/environment) key nil))
(prefix \"PATH\")
(prefix 42)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 8 "TSP2345"] ["client.clj" 10 "TSP2322"] ["client.clj" 12 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"may return nil" (:message (second issues))))))

(deftest java-map-remove-returns-the-nullable-value-type
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn traces [] (Thread/getAllStackTraces))
(s/fdef stack-size :args (s/cat :trace #(instance? StackTraceElement/1 %)) :ret int?)
(defn stack-size [^StackTraceElement/1 trace] (alength trace))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util Map]))
(s/fdef stack-size :args (s/cat :thread #(instance? Thread %)) :ret (s/nilable int?))
(defn stack-size [thread]
  (when-let [stack (.remove ^Map (a/traces) thread)]
    (a/stack-size stack)))
(s/fdef wrong :args (s/cat :thread #(instance? Thread %)) :ret (s/nilable string?))
(defn wrong [thread]
  (when-let [stack (.remove ^Map (a/traces) thread)]
    (subs stack 0)))
(s/fdef unchecked :args (s/cat :thread #(instance? Thread %)) :ret #(instance? StackTraceElement/1 %))
(defn unchecked [thread] (.remove ^Map (a/traces) thread))
(stack-size (Thread/currentThread))
(stack-size \"bad\")")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 10 "TSP2345"] ["client.clj" 12 "TSP2322"] ["client.clj" 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"may return nil" (:message (second issues))))))

(deftest java-map-values-preserve-value-types-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn traces [] (Thread/getAllStackTraces))
(s/fdef stack-size :args (s/cat :trace #(instance? StackTraceElement/1 %)) :ret int?)
(defn stack-size [^StackTraceElement/1 trace] (alength trace))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util Map Collection Iterator]))
(s/fdef sizes :args (s/cat) :ret (s/coll-of int? :kind vector?))
(defn sizes [] (mapv #(a/stack-size %) (.values ^Map (a/traces))))
(defn wrong [] (mapv #(subs % 0) (.values ^Map (a/traces))))
(defn next-size []
  (a/stack-size (.next ^Iterator (.iterator ^Collection (.values ^Map (a/traces))))))
(defn next-wrong []
  (subs (.next ^Iterator (.iterator ^Collection (.values ^Map (a/traces)))) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-map-key-set-preserves-key-types-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn traces [] (Thread/getAllStackTraces))
(s/fdef thread-name :args (s/cat :thread #(instance? Thread %)) :ret string?)
(defn thread-name [^Thread thread] (.getName thread))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.util Map Set Iterator]))
(s/fdef names :args (s/cat) :ret (s/coll-of string? :kind vector?))
(defn names [] (mapv #(a/thread-name %) (.keySet ^Map (a/traces))))
(defn wrong [] (mapv #(subs % 0) (.keySet ^Map (a/traces))))
(defn next-name []
  (a/thread-name (.next ^Iterator (.iterator ^Set (.keySet ^Map (a/traces))))))
(defn next-wrong []
  (subs (.next ^Iterator (.iterator ^Set (.keySet ^Map (a/traces)))) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest core-map-views-preserve-java-key-and-value-types
  (let [file (parse/parse-string "views.clj" "(ns views)
(defn names []
  (->> (Thread/getAllStackTraces) keys
       (filter #(= (.getName %) \"main\"))
       (mapv (fn [thread] (.getName thread)))))
(defn sizes [] (mapv #(alength %) (vals (Thread/getAllStackTraces))))
(defn bad-keys [] (mapv inc (keys (Thread/getAllStackTraces))))
(defn bad-values [] (mapv #(subs % 0) (vals (Thread/getAllStackTraces))))")
        result (check/check-files [file] {})
        issues (filter #(not= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))
    (is (= "(s/coll-of int? :kind vector?)" (main/type-at result "views.clj" 6 16)))))

(deftest java-map-for-each-contextualizes-key-and-value-parameters
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn traces [] (Thread/getAllStackTraces))
(s/fdef stack-size :args (s/cat :trace #(instance? StackTraceElement/1 %)) :ret int?)
(defn stack-size [^StackTraceElement/1 trace] (alength trace))
(s/fdef thread-name :args (s/cat :thread #(instance? Thread %)) :ret string?)
(defn thread-name [^Thread thread] (.getName thread))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a])
  (:import [java.util Map]))
(.forEach ^Map (a/traces)
  (fn [thread trace] (a/thread-name thread) (a/stack-size trace)))
(.forEach ^Map (a/traces)
  (fn [thread trace] (a/stack-size thread) (a/thread-name trace)))
(.forEach ^Map (a/traces) #(do (a/thread-name %1) (a/stack-size %2)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [[6 36 "TSP2345"] [6 59 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) issues))
        (pr-str issues))))

(deftest java-collection-streams-retain-elements-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.nio.file Files Path] [java.util List]))
(defn lines [^Path path] (Files/readAllLines path))
(defn line-stream [^Path path] (.stream ^List (lines path)))
(defn parallel-lines [^Path path] (.parallelStream ^List (lines path)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str])
  (:import [java.nio.file Path] [java.util.stream Stream]))
(defn good [^Path path]
  (with-open [source (a/line-stream path)]
    (let [filtered (.filter ^Stream source #(str/starts-with? % \"typed\"))]
      (mapv #(subs % 0) (iterator-seq (.iterator ^Stream filtered))))))
(defn wrong [^Path path]
  (with-open [source (a/parallel-lines path)]
    (mapv inc (iterator-seq (.iterator ^Stream source)))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-stream-filter-checks-the-predicate-and-keeps-result-elements
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.nio.file Files Path]))
(defn lines [^Path path] (Files/lines path))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str])
  (:import [java.nio.file Path] [java.util.stream Stream]))
(defn good [^Path path]
  (with-open [lines (a/lines path)]
    (let [filtered (.filter ^Stream lines #(str/starts-with? % \"typed\"))]
      (mapv #(subs % 0) (iterator-seq (.iterator ^Stream filtered))))))
(defn wrong-predicate [^Path path]
  (with-open [lines (a/lines path)]
    (let [filtered (.filter ^Stream lines #(pos? %))]
      (.count ^Stream filtered))))
(defn wrong-result [^Path path]
  (with-open [lines (a/lines path)]
    (let [filtered (.filter ^Stream lines #(str/starts-with? % \"typed\"))]
      (mapv inc (iterator-seq (.iterator ^Stream filtered))))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2345"] ["client.clj" 14 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-iterable-foreach-contextualizes-inline-callbacks
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.nio.file FileSystems Path]))
(defn roots [] (.getRootDirectories (FileSystems/getDefault)))
(defn views [] (.supportedFileAttributeViews (FileSystems/getDefault)))
(defn name-count [^Path root] (.getNameCount root))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.forEach ^Iterable (a/roots) (fn [p] (a/name-count p)))
(.forEach ^Iterable (a/roots) (fn [p] (subs p 0)))
(.forEach ^Iterable (a/views) #(subs % 0))
(.forEach ^Iterable (a/views) #(inc %))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-stream-iterators-propagate-elements-through-with-open
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.nio.file Files Path]))
(defn lines [^Path path] (Files/lines path))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s])
  (:import [java.nio.file Path] [java.util.stream Stream] [java.util Iterator]))
(s/fdef render :args (s/cat :path #(instance? Path %)) :ret (s/coll-of string? :kind vector?))
(defn render [^Path path]
  (with-open [lines (a/lines path)]
    (mapv #(subs % 0) (iterator-seq (.iterator ^Stream lines)))))
(defn wrong [^Path path]
  (with-open [lines (a/lines path)]
    (mapv inc (iterator-seq (.iterator ^Stream lines)))))
(defn first-line [^Path path]
  (with-open [lines (a/lines path)]
    (subs (.next ^Iterator (.iterator ^Stream lines)) 0)))
(defn wrong-next [^Path path]
  (with-open [lines (a/lines path)]
    (inc (.next ^Iterator (.iterator ^Stream lines)))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2345"] ["client.clj" 15 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-list-iterators-preserve-both-direction-element-types
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.nio.file Files Path] [java.util List]))
(defn lines [^Path path] (Files/readAllLines path))
(defn forward [^Path path] (.listIterator ^List (lines path)))
(defn reverse-one [^Path path] (.listIterator ^List (lines path) 1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.nio.file Path] [java.util ListIterator]))
(defn start [^Path path] (subs (.next ^ListIterator (a/forward path)) 0))
(defn back [^Path path] (subs (.previous ^ListIterator (a/reverse-one path)) 0))
(defn wrong-next [^Path path] (inc (.next ^ListIterator (a/forward path))))
(defn wrong-previous [^Path path] (inc (.previous ^ListIterator (a/reverse-one path))))
(defn render [^Path path] (mapv #(subs % 0) (iterator-seq (a/forward path))))
(defn wrong-seq [^Path path] (mapv inc (iterator-seq (a/forward path))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [4 5 7])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-list-get-preserves-the-element-result-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.nio.file Files Path] [java.util List]))
(defn lines [^Path path] (Files/readAllLines path))
(s/fdef first-line :args (s/cat :path #(instance? Path %)) :ret string?)
(defn first-line [^Path path] (.get ^List (lines path) 0))
(defn inferred-line [^Path path] (.get ^List (lines path) 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.nio.file Path] [java.util List]))
(defn render [^Path path] (subs (.get ^List (a/lines path) 0) 0))
(defn wrong [^Path path] (inc (.get ^List (a/lines path) 0)))
(defn wrong-inferred [^Path path] (inc (a/inferred-line path)))
(defn bad-index [^Path path] (.get ^List (a/lines path) \"bad\"))
(a/first-line \"bad\")
(defn wrong-qualified [^Path path] (inc (List/.get (a/lines path) 0)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [3 4 5 6 7])
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest iterators-from-generic-collections-preserve-elements-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.nio.file FileSystems Path]))
(defn roots [] (.getRootDirectories (FileSystems/getDefault)))
(defn views [] (.supportedFileAttributeViews (FileSystems/getDefault)))
(defn root-iterator [] (.iterator ^Iterable (roots)))
(defn view-iterator [] (.iterator ^Iterable (views)))
(defn name-count [^Path root] (.getNameCount root))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.util Iterator]))
(a/name-count (.next ^Iterator (a/root-iterator)))
(subs (.next ^Iterator (a/view-iterator)) 0)
(inc (.next ^Iterator (a/view-iterator)))
(mapv #(subs % 0) (iterator-seq (a/view-iterator)))
(mapv #(subs % 0) (iterator-seq (a/root-iterator)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest compatible-expression-hints-preserve-java-element-types
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.nio.file FileSystems Path]))
(defn roots [] (.getRootDirectories (FileSystems/getDefault)))
(defn views [] (.supportedFileAttributeViews (FileSystems/getDefault)))
(defn name-count [^Path root] (.getNameCount root))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(for [p ^Iterable (a/roots)] (a/name-count p))
(for [p ^Iterable (a/roots)] (subs p 0))
(mapv #(subs % 0) ^Iterable (a/views))
(mapv #(inc %) ^Iterable (a/views))
(let [^Iterable roots (a/roots)] (for [p roots] (a/name-count p)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-iterable-returns-preserve-element-types-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:import [java.nio.file FileSystems Path]))
(defn roots [] (.getRootDirectories (FileSystems/getDefault)))
(defn views [] (.supportedFileAttributeViews (FileSystems/getDefault)))
(defn name-count [^Path root] (.getNameCount root))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(for [p (a/roots)] (a/name-count p))
(for [p (a/roots)] (subs p 0))
(doseq [view (a/views)] (subs view 0))
(doseq [view (a/views)] (inc view))
(mapv #(subs % 0) (a/views))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(use-fixtures :once
  (fn [test]
    (let [root (.toFile (Files/createTempDirectory "typespec-java-return-" (make-array FileAttribute 0)))
          compiler (ToolProvider/getSystemJavaCompiler)
          sources ["test/fixtures/java/typespec/fixture/GenericReturns.java"
                   "test/fixtures/java/org/jspecify/annotations/Nullable.java"
                   "test/fixtures/java/org/jspecify/annotations/NonNull.java"
                   "test/fixtures/java/org/jspecify/annotations/NullMarked.java"
                   "test/fixtures/java/org/jspecify/annotations/NullUnmarked.java"]
          thread (Thread/currentThread)
          original (.getContextClassLoader thread)]
      (try
        (when-not (and compiler
                       (zero? (.run compiler nil nil nil (into-array String (into ["-d" (str root)] sources)))))
          (throw (ex-info "Could not compile the generic return fixture" {:sources sources})))
        (with-open [loader (URLClassLoader. (into-array URL [(.toURL (.toURI root))]) original)]
          (.setContextClassLoader thread loader)
          (try (test)
               (finally (.setContextClassLoader thread original))))
        (finally
          (doseq [file (reverse (file-seq root))]
            (io/delete-file file true)))))))

(defn- checked
  ([source] (checked source {}))
  ([source opts]
   (check/check-files [(parse/parse-string "interop.clj"
                                          (str "(ns interop (:import " owner "))\n" source))]
                      opts)))

(deftest classfile-proofs-follow-the-exact-jvm-receiver
  (let [source (parse/parse-string "fluent.clj" "(ns fluent
  (:import [typespec.fixture GenericReturns$Fluent GenericReturns$NullFluent]))
(.. (GenericReturns$Fluent.) again again size)
(.size (.finalAgain (GenericReturns$NullFluent.)))
(.size (.again (GenericReturns$NullFluent.)))
(.size (.maybe (GenericReturns$Fluent.) true))
(defn inherited [^GenericReturns$Fluent value]
  (when value (.size (.again value))))")
        diagnostics (:diagnostics (check/check-files [source] {:strict-nil true}))]
    (is (= [[5 "TSP2531"] [6 "TSP2531"] [8 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) diagnostics)))
        (pr-str diagnostics))))

(deftest java-enum-constants-are-non-null
  (let [file (parse/parse-string "enum.clj" "(ns fixture (:import typespec.fixture.GenericReturns$Choice))
(.ordinal GenericReturns$Choice/PRESENT)
(.ordinal GenericReturns$Choice/ABSENT)")
        diagnostics (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[3 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest explicit-java-container-types-check-concrete-arguments-invariantly
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn append-valid {:t/sig '[(t/class java.util.List String) :-> boolean?]}
  [labels] (.add ^java.util.List labels \"ready\"))
(defn append-bad {:t/sig '[(t/class java.util.List String) :-> boolean?]}
  [labels] (.add ^java.util.List labels 42))
(defn widen {:t/sig '[(t/class java.util.List String) :-> (t/class java.util.List Object)]}
  [labels] labels)
(defn lookup {:t/sig '[(t/class java.util.Map String String) :-> int?]}
  [labels] (if-some [v (.get ^java.util.Map labels \"title\")] (.length ^String v) 0))
(defn expose {:t/sig '[:-> (t/class java.util.List String)]}
  [] (GenericReturns/mutableLabels))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import typespec.fixture.GenericReturns))
(a/append-valid (GenericReturns/mutableLabels))
(a/append-valid (java.util.ArrayList.))
(a/append-valid (GenericReturns/integerValues))
(a/lookup (GenericReturns/mutableEntries))
(a/lookup (GenericReturns/nullableEntries))
(a/lookup (System/getProperties))
(a/append-valid (a/expose))
(a/append-valid (GenericReturns/wildcardLabels))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP2345"] ["api.clj" 7 "TSP2322"]
            ["client.clj" 3 "TSP210-01"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (every? #(= #{:java-type-arguments} (:reasons %))
                (filter #(= "TSP210-01" (:code %)) diagnostics)))))

(deftest nested-java-container-arguments-survive-lookup-and-inheritance
  (let [api (parse/parse-string "api.clj"
              "(ns api (:import java.util.Map java.util.List typespec.fixture.GenericReturns))
(defn read-label {:t/sig '[(t/class Map String (t/class List String)) :-> int?]}
  [^Map labels]
  (if-some [xs (.get labels 42)] (.length ^String (.get ^List xs 0)) 0))
(defn replace-labels {:t/sig '[(t/class Map String (t/class List String)) :-> any?]}
  [^Map labels] (.put labels \"labels\" (.get (GenericReturns/nestedIntegers) 0)))
(defn labels ^Map [] (GenericReturns/nestedEntries))
(defn inherited ^Map [] (.fromInterface (GenericReturns/nestedProvider)))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]) (:import java.util.Map java.util.List typespec.fixture.GenericReturns))
(a/read-label (a/labels))
(a/read-label (a/inherited))
(a/read-label (System/getProperties))
(if-some [xs (.get ^Map (a/labels) \"labels\")] (inc (.get ^List xs 0)) 0)
(if-some [xs (.get ^Map (a/labels) \"labels\")] (.add ^List xs 42) false)
(if-some [xs (.get ^Map (GenericReturns/nestedNullableEntries) \"labels\")]
  (.length ^String (.get ^List xs 0)) 0)
(if-some [xs (.get ^Map (GenericReturns/nestedNullableEntries) \"labels\")]
  (if-some [text (.get ^List xs 0)] (.length ^String text) 0) 0)")
        result (check/check-files [client api] {})
        issues (:diagnostics result)]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (some #(re-find #"\(t/class java.util.Map java.lang.String \(t/class java.util.List java.lang.String\)\)" %)
              (main/sig-lines result 'api)))))

(deftest custom-java-generics-flow-through-pagination
  (let [api (parse/parse-string "api.clj"
              "(ns api (:import [typespec.fixture GenericReturns GenericReturns$Page]))
(defn text-page ^GenericReturns$Page [] (GenericReturns/textPage))
(defn values {:t/sig '[(t/class GenericReturns$Page String) :-> (t/class java.lang.Iterable String)]}
  [^GenericReturns$Page page] (.getValues page))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]) (:import [typespec.fixture GenericReturns GenericReturns$Page]))
(mapv #(subs % 0) (.getValues (a/text-page)))
(mapv inc (.getValues (a/text-page)))
(if-some [page (.getNextPage (a/text-page))] (mapv inc (.getValues page)) [])
(.setValue (a/text-page) 42)
(.setValue (a/text-page) nil)
(.length ^String (.getValue (GenericReturns/nullableTextPage)))
(mapv #(subs % 0) (.getValues (GenericReturns/nullableTextPage)))
(a/values (GenericReturns/textPage))
(a/values (GenericReturns/integerPage))
(a/values (GenericReturns/rawPage))
(a/values (GenericReturns/wildcardPage))
(defn unrelated [] (.unrelatedValue ^GenericReturns$Page (a/text-page)))")
        result (check/check-files [client api] {:strict-nil true})
        diagnostics (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2531"]
            ["client.clj" 7 "TSP2531"] ["client.clj" 8 "TSP2531"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP210-01"]
            ["client.clj" 12 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str (:diagnostics result)))
    (is (= "any?" (main/type-at result "client.clj" 13 21))))
  (let [invalid (atom [])
        ctx {:fail #(swap! invalid conj %)}
        forms '[(t/class java.lang.Enum String) (t/class java.util.List String Integer)]]
    (is (= [t/unknown t/unknown] (mapv #(t/parse-type ctx %) forms)))
    (is (= forms @invalid))))

(deftest concrete-receiver-arguments-follow-annotated-java-parents
  (let [result (checked "(subs (.read (GenericReturns/textPort)) 0)
(inc (.read (GenericReturns/textPort)))
(.write (GenericReturns/textPort) 42)
(.write (GenericReturns/textPort) nil)
(.write (GenericReturns/nullablePort) nil)
(.length ^String (.read (GenericReturns/nullablePort)))
(if-some [value (.read (GenericReturns/nullablePort))] (subs value 0) \"\")
(.length ^String (.get (.read (GenericReturns/nestedPort)) 0))
(.read (GenericReturns/rawPort))
(inc (typespec.fixture.GenericReturns$Port/.read (GenericReturns/textPort)))
(mapv #(subs % 0) (.values (.get (.entries (GenericReturns/nullablePort)) 0)))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2531"]
            [7 "TSP2531"] [9 "TSP2531"] [11 "TSP2345"] [12 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))
    (is (= "any?" (main/type-at result "interop.clj" 10 1)))))

(deftest java-class-objects-retain-checked-cast-targets
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn target ^Class [] String)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn direct [value] (when-some [text (cast String value)] (subs text 0)))
(defn java-cast [value] (when-some [text (.cast (a/target) value)] (subs text 0)))
(inc (.cast (a/target) \"label\"))
(inc (cast String nil))
(cast String 42)
(let [target (Class/forName \"java.lang.String\")] (inc (.cast target \"label\")))
(defn raw [^Class target] (subs (cast target \"label\") 0))")
        result (check/check-files [client api] {})
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[4 "TSP2345"] [5 "TSP2531"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (nil? (cast String nil)))
  (is (= "label" (cast CharSequence "label")))
  (is (thrown? ClassCastException (cast String 42))))

(deftest generic-java-arrays-use-the-resolved-component
  (let [result (checked "(let [buffer (typespec.fixture.GenericReturns$TextBuffer.)]
  (when-some [label (aget (.read buffer) 0)] (subs label 0))
  (when-some [label (aget (.read buffer) 0)] (inc label))
  (aset (.-values buffer) 0 42)
  (set! (.-values buffer) (object-array 1))
  (.replace buffer (object-array 1))
  (.replace buffer (into-array String [\"text\"])))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[4 "TSP2345"] [5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest broad-java-hints-preserve-stable-clojure-collections
  (let [result (checked "(def ^java.util.List labels [\"ready\"])
(GenericReturns/requireLabels labels)
(let [^java.util.List labels [\"local\"]] (GenericReturns/requireLabels labels))
(defn labels-fn ^java.util.List [] [\"result\"])
(GenericReturns/requireLabels (labels-fn))
(def ^java.util.List changed [\"initial\"])
(alter-var-root #'changed (fn [_] [42]))
(GenericReturns/requireLabels changed)")]
    (is (= [[9 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest fixed-arity-java-list-of-tracks-the-immutable-contents
  (let [result (checked "(defn labels ^java.util.List [] (java.util.List/of \"label\"))
(GenericReturns/requireLabels (labels))
(GenericReturns/requireLabels (java.util.List/of))
(GenericReturns/requireLabels (java.util.List/of 42))
(inc (.get (java.util.List/of \"label\") 0))
(mapv inc (java.util.List/of \"label\"))
(java.util.List/of nil)
(count (java.util.List/of \"one\" \"two\"))
(let [cell (atom (java.util.List/of \"label\"))]
  (reset! cell (java.util.List/of 42))
  (GenericReturns/requireLabels @cell))
(defn size-with-unknown-element [element] (count (java.util.List/of element)))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2531"] [12 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "2" (main/type-at result "interop.clj" 9 1)))))

(deftest joined-java-containers-check-typed-writes-across-alternatives
  (let [result (checked "(defn alternatives [flag]
  (let [labels (if flag (GenericReturns/mutableLabels) (GenericReturns/integerValues))]
    (.add labels \"text\")
    (.add labels (Integer/valueOf (int 1)))
    (.add (.listIterator labels) \"third\")))
(defn shared [flag]
  (let [labels (if flag (GenericReturns/mutableLabels) (GenericReturns/characterSequences))]
    (.add labels \"valid\")
    (.add labels (StringBuilder. \"invalid\"))))
(defn map-alternatives [flag]
  (let [entries (if flag (GenericReturns/mutableEntries) (GenericReturns/integerEntries))]
    (.put entries \"key\" \"bad\")
    (mapv #(subs % 0) (keys entries))
    (mapv inc (keys entries))
    (doseq [entry (.entrySet entries)] (.setValue ^java.util.Map$Entry entry \"bad\"))))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= (mapv #(vector % "TSP2345") [4 5 6 10 13 15 16])
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest joined-java-containers-check-null-writes-across-alternatives
  (let [result (checked "(defn list-flow [flag]
  (let [values (if flag (GenericReturns/mutableLabels) (GenericReturns/nullableLabels))]
    (.set values 0 nil)
    (subs (.get values 0) 0)
    (let [iterator (.listIterator values)]
      (.next iterator)
      (.set iterator nil))))
(defn map-flow [flag]
  (let [entries (if flag (GenericReturns/mutableEntries) (GenericReturns/nullableEntries))]
    (.put entries \"key\" nil)
    (.put entries nil \"value\")
    (doseq [entry (.entrySet entries)]
      (.setValue ^java.util.Map$Entry entry nil))))
(.set (GenericReturns/nullableLabels) 0 nil)")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[4 "TSP2531"] [5 "TSP2531"] [8 "TSP2531"] [11 "TSP2531"] [12 "TSP2531"] [14 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-parameterized-inputs-check-declared-nested-nullness
  (let [result (checked "(GenericReturns/requireNonNullLabels (GenericReturns/labels))
(GenericReturns/requireNonNullLabels (GenericReturns/nullableLabels))
(GenericReturns/requireNullableLabels (GenericReturns/mutableLabels))
(GenericReturns/requireNullableLabels (GenericReturns/nullableLabels))
(GenericReturns/requireNonNullEntries (GenericReturns/nestedNullableEntries))
(GenericReturns/requireNonNullLabels [nil])
(GenericReturns/requireNullableLabels [nil])")
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [6 "TSP2345"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (some #(re-find #"type argument 2\.1" (:message %)) issues))))

(deftest nested-persistent-collections-prove-java-parameterized-arguments
  (let [result (checked "(GenericReturns/requireNestedLabels [[\"valid\"] []])
(GenericReturns/requireNestedLabels [[42]])
(GenericReturns/requireNonNullEntries {\"words\" [\"valid\"]})
(GenericReturns/requireNonNullEntries {\"words\" [nil]})
(GenericReturns/requireNonNullEntries {\"words\" nil})
(GenericReturns/requireNonNullEntries {:words [\"valid\"]})
(GenericReturns/requireNonNullEntries {\"words\" (GenericReturns/nullableLabels)})
(GenericReturns/requireNonNullEntries {\"words\" (GenericReturns/mutableLabels)})")
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [5 "TSP2531"] [6 "TSP2531"] [7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest parameterized-java-callbacks-check-their-inputs-and-results
  (let [result (checked "(GenericReturns/testLabel (fn [label] (pos? (count label))))
(GenericReturns/testLabel (fn [label] (do (inc label) true)))
(GenericReturns/fromSupplier (fn [] 42))
(GenericReturns/fromSupplier (fn [] \"label\"))
(defn numeric? {:t/sig '[number? :-> boolean?]} [n] (pos? n))
(GenericReturns/testLabel numeric?)
(GenericReturns/testLabel (reify java.util.function.Predicate (test [_ label] (pos? (count label)))))
(GenericReturns/testLabel (reify java.util.function.Predicate (test [_ label] (do (inc label) true))))
(GenericReturns/fromSupplier (reify java.util.function.Supplier (get [_] 42)))
(GenericReturns/testLabel (reify java.util.function.Predicate))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [7 "TSP2345"] [9 "TSP2345"] [10 "TSP2322"] [11 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest wildcard-java-callbacks-use-bounds-for-context
  (let [result (checked "(GenericReturns/testBoundedLabel (fn [label] (= \"valid\" (subs label 0))))
(GenericReturns/testBoundedLabel (fn [label] (do (inc label) true)))
(GenericReturns/testNullableBoundedLabel (fn [label] (some? (subs label 0))))
(GenericReturns/fromBoundedSupplier (fn [] \"valid\"))
(GenericReturns/fromBoundedSupplier (fn [] 42))
(GenericReturns/fromBoundedSupplier (fn [] nil))
(GenericReturns/fromBoundedSupplier (reify java.util.function.Supplier (get [_] \"valid\")))
(GenericReturns/fromBoundedSupplier (reify java.util.function.Supplier (get [_] 42)))
(defn numeric? {:t/sig '[number? :-> boolean?]} [n] (pos? n))
(GenericReturns/testBoundedLabel numeric?)")
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [4 "TSP2531"] [6 "TSP2345"] [7 "TSP2531"] [9 "TSP2322"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-callback-inputs-survive-an-unresolved-method-return-parameter
  (let [result (checked "(GenericReturns/mapLabel (fn [label] (subs label 0)))
(GenericReturns/mapLabel (fn [label] (inc label)))
(GenericReturns/mapLabelExact (fn [label] (subs label 0)))
(GenericReturns/mapLabelExact (fn [label] (inc label)))
(GenericReturns/mapLabel (reify java.util.function.Function (apply [_ label] (subs label 0))))
(GenericReturns/mapLabel (reify java.util.function.Function (apply [_ label] (inc label))))
(GenericReturns/mapLabel (fn [_] 42))
(.map (.stream (GenericReturns/mutableLabels)) (fn [label] (subs label 0)))
(.map (.stream (GenericReturns/mutableLabels)) (fn [label] (inc label)))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [7 "TSP2345"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-method-type-variables-follow-the-proven-callback-result
  (let [result (checked "(subs (GenericReturns/mapLabel (fn [label] (subs label 0))) 0)
(inc (GenericReturns/mapLabelExact (fn [label] (subs label 0))))
(inc (GenericReturns/readNumber (fn [] 42)))
(GenericReturns/readNumber (fn [] \"wrong\"))
(GenericReturns/labelOr 42 (fn [_] \"can be a string\"))
(let [labels (.stream (GenericReturns/mutableLabels))]
  (when-some [value (first (.toList (.map labels (fn [label] (subs label 0)))))]
    (subs value 0)))
(let [labels (.stream (GenericReturns/mutableLabels))]
  (when-some [value (first (.toList (.map labels (fn [label] (subs label 0)))))]
    (inc value)))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "any?" (main/type-at result "interop.clj" 6 1)))))

(deftest java-methods-check-declared-parameterized-inputs
  (let [result (checked "(GenericReturns/requireLabels (GenericReturns/labels))
(GenericReturns/requireLabels (GenericReturns/integerValues))
(GenericReturns/requireNestedLabels (GenericReturns/nestedIntegers))
(GenericReturns/requireTextClass String)
(GenericReturns/requireTextClass Integer)
(.writeValues (typespec.fixture.GenericReturns$FixedTextPort.) (GenericReturns/integerValues))
(GenericReturns/fromSupplier (fn [] \"text\"))
(GenericReturns/requireLabels [\"text\"])
(GenericReturns/requireLabels [42])
(GenericReturns/requireSettings {\"limit\" 42})
(GenericReturns/requireSettings {:limit 42})")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [10 "TSP2345"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-constructors-check-declared-parameterized-inputs-and-callbacks
  (let [result (checked "(typespec.fixture.GenericReturns$LabelRequest. [\"valid\"] (fn [label] (pos? (count label))))
(new typespec.fixture.GenericReturns$LabelRequest [\"valid\"] (fn [label] (pos? (count label))))
(typespec.fixture.GenericReturns$LabelRequest. (GenericReturns/integerValues) (fn [_] true))
(typespec.fixture.GenericReturns$LabelRequest. [nil] (fn [_] true))
(typespec.fixture.GenericReturns$LabelRequest. [\"valid\"] (fn [label] (do (inc label) true)))")
        issues (:diagnostics result)]
    (is (= [[4 "TSP2345"] [5 "TSP2531"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "A collection element may be nil" (:message (second issues))))))

(deftest java-collection-parameters-check-wildcard-variance
  (let [result (checked "(GenericReturns/requireSequences (GenericReturns/mutableLabels))
(GenericReturns/requireSequences (GenericReturns/integerValues))
(GenericReturns/requireSequences (GenericReturns/nullableLabels))
(GenericReturns/requireSequences [\"valid\"])
(GenericReturns/requireSequences [42])
(GenericReturns/requireSequences [nil])
(GenericReturns/requireNullableSequences (GenericReturns/nullableLabels))
(GenericReturns/requireTextSink (GenericReturns/nullableLabels))
(GenericReturns/requireTextSink (GenericReturns/nullableObjects))
(GenericReturns/requireTextSink (GenericReturns/mutableLabels))
(GenericReturns/requireTextSink (GenericReturns/integerValues))
(GenericReturns/requireSequenceValues {42 \"valid\"})
(GenericReturns/requireSequenceValues {:key 42})
(GenericReturns/requireNestedSequences [[\"valid\"]])
(GenericReturns/requireNestedSequences (GenericReturns/nestedNullableLabels))")
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [6 "TSP2345"] [7 "TSP2531"] [11 "TSP2345"]
            [12 "TSP2345"] [14 "TSP2345"] [16 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (some #(re-find #"type argument 1\.1" (:message %)) issues))))

(deftest java-wildcard-results-keep-their-bounds-at-following-calls
  (let [result (checked "(GenericReturns/requireSequences (GenericReturns/nonNullWildcardLabels))
(GenericReturns/requireNullableSequences (GenericReturns/nullableWildcardLabels))
(GenericReturns/requireSequences (GenericReturns/nullableWildcardLabels))
(GenericReturns/requireTextSink (GenericReturns/nullableSequenceSink))
(GenericReturns/requireTextSink (GenericReturns/textSink))
(GenericReturns/requireTextSink GenericReturns/TEXT_SINK)
(GenericReturns/requireSequenceCollection (GenericReturns/capturedArrayList))
(let [^java.util.Collection xs (GenericReturns/capturedArrayList)] (GenericReturns/requireSequenceCollection xs))
(GenericReturns/requireSequenceValues (GenericReturns/nonNullWildcardEntries))
(GenericReturns/requireSequences (GenericReturns/textSink))
(GenericReturns/requireLabels (GenericReturns/nonNullWildcardLabels))
(GenericReturns/requireSequences (.subList (GenericReturns/nonNullWildcardLabels) 0 1))
(defn incomplete [flag]
  (GenericReturns/requireSequences (if flag (GenericReturns/nonNullWildcardLabels) (java.util.ArrayList. 1))))")
        issues (:diagnostics result)]
    (is (= [[4 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"] [11 "TSP2345"] [12 "TSP2345"] [15 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:java-type-argument-nullness} (:reasons (first issues))))))

(deftest typed-java-receivers-check-bulk-writes-through-their-declarations
  (let [result (checked "(.addAll (GenericReturns/mutableLabels) [\"valid\"])
(.addAll (GenericReturns/mutableLabels) [42])
(.addAll (GenericReturns/mutableLabels) [nil])
(.addAll (GenericReturns/mutableLabels) 0 (GenericReturns/integerValues))
(.addAll (GenericReturns/mutableLabels) (GenericReturns/nullableLabels))
(.putAll (GenericReturns/mutableEntries) {\"key\" \"valid\"})
(.putAll (GenericReturns/mutableEntries) {:key \"valid\"})
(.putAll (GenericReturns/mutableEntries) {\"key\" 42})
(.putAll (GenericReturns/mutableEntries) (GenericReturns/nullableEntries))
(.offer (GenericReturns/textQueue) 42)
(.offer (GenericReturns/textQueue) \"valid\")
(if-some [text (.poll (GenericReturns/textQueue))] (subs text 0) \"\")")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [4 "TSP2531"] [5 "TSP2345"] [6 "TSP2345"] [8 "TSP2345"]
            [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-bulk-writes-keep-constraints-from-joined-and-captured-receivers
  (let [result (checked "(defn joined [flag]
  (.addAll (if flag (GenericReturns/mutableLabels) (GenericReturns/integerValues)) [\"valid\"]))
(defn joined-nil [flag]
  (.addAll (if flag (GenericReturns/mutableLabels) (GenericReturns/nullableLabels)) [nil]))
(.addAll (GenericReturns/textSink) [42])
(.addAll (GenericReturns/nullableTextSink) [nil])
(.addAll (GenericReturns/wildcardLabels) [\"unsafe\"])
(.addAll (GenericReturns/wildcardLabels) [nil])
(.addAll (GenericReturns/nonNullWildcardLabels) [nil])
(.addAll (GenericReturns/nonNullWildcardLabels) java.util.Collections/EMPTY_LIST)
(defn joined-map [flag]
  (.putAll (if flag (GenericReturns/mutableEntries) (GenericReturns/integerEntries)) {\"key\" \"value\"}))
(.putAll (GenericReturns/entrySink) {22 \"value\"})")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [5 "TSP2531"] [6 "TSP2345"] [8 "TSP2345"] [10 "TSP2531"]
            [13 "TSP2345"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-queues-preserve-joined-write-constraints-and-empty-reads
  (let [result (checked "(defn offer [flag]
  (.offer (if flag (GenericReturns/textQueue) (GenericReturns/integerQueue)) \"value\"))
(defn push [flag]
  (.push (if flag (GenericReturns/textDeque) (GenericReturns/nullableDeque)) nil))
(subs (.peekFirst (GenericReturns/textDeque)) 0)
(when-some [last (.pollLast (GenericReturns/textDeque))] (subs last 0))
(defn put [flag]
  (.putLast (if flag (GenericReturns/textBlockingDeque) (GenericReturns/integerBlockingDeque)) \"value\"))
(defn timed-offer [flag]
  (.offerLast (if flag (GenericReturns/textBlockingDeque) (GenericReturns/integerBlockingDeque)) \"value\" 0 java.util.concurrent.TimeUnit/SECONDS))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [5 "TSP2531"] [6 "TSP2531"] [9 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-immutable-empty-collections-prove-length-and-generic-arguments
  (let [result (checked "(count java.util.Collections/EMPTY_MAP)
(count java.util.Collections/EMPTY_LIST)
(count (java.util.Collections/emptySet))
(GenericReturns/requireSequenceValues java.util.Collections/EMPTY_MAP)
(GenericReturns/requireSequenceValues (java.util.Collections/emptyNavigableMap))
(GenericReturns/requireLabels java.util.Collections/EMPTY_LIST)
(GenericReturns/requireNonNullLabels (java.util.Collections/emptyList))
(java.nio.file.FileSystems/newFileSystem (java.net.URI. \"jar:file:/no-example.jar\") java.util.Collections/EMPTY_MAP)
(defn uncertain [flag]
  (let [^java.util.Map options (if flag java.util.Collections/EMPTY_MAP (java.util.HashMap. {\"key\" 1}))]
    (count options)))"
                        {:strict-nil true})]
    (is (= ["0" "0" "0"] (mapv #(main/type-at result "interop.clj" % 1) [2 3 4])))
    (is (= "int?" (main/type-at result "interop.clj" 12 5)))
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))))

(deftest immutable-java-lists-preserve-positions-through-views
  (let [result (checked "(.get (java.util.List/of \"head\" :tail) 0)
(.getLast (java.util.List/of :head \"last\"))
(.get (.subList (java.util.List/of \"head\" :middle 42) 1 2) 0)
(.get (.reversed (java.util.List/of \"head\" :tail)) 0)
(count (.subList (java.util.List/of \"head\" :middle 42) 0 2))
(.get (java.util.List/of \"head\" :tail) 2)
(.subList (java.util.List/of \"head\" :tail) 1 3)
(.getFirst (java.util.Collections/emptyList))
(defn labeled ^java.util.List [] (java.util.List/of \"label\" 42))
(subs (.get (labeled) 0) 0)
(count (labeled))
(defn chosen [flag]
  (subs (.get (if flag (java.util.List/of \"first\" :last) (java.util.List/of \"second\" 42)) 0) 0))
(.getFirst (java.util.Collections/singletonList nil))
(first (.reversed (java.util.List/of \"head\" :tail)))
(first (rest (java.util.List/of \"head\" :tail)))
(last (java.util.List/of :head \"tail\"))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["\"head\"" "\"last\"" ":middle" ":tail" "2" "2" "nil?" ":tail" ":tail" "\"tail\""]
           (mapv #(main/type-at result "interop.clj" % 1) [2 3 4 5 6 12 15 16 17 18])))
    (is (= [[7 "TSP330-02"] [8 "TSP330-02"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-boxed-parameters-reject-incompatible-known-number-classes
  (let [result (checked "(GenericReturns/boxedInteger 1)
(GenericReturns/boxedInteger (int 1))
(GenericReturns/boxedInteger (byte 1))
(let [x (int 1)] (GenericReturns/boxedInteger x))
(GenericReturns/boxedInteger (java.lang.reflect.Array/getInt (int-array 1) 0))
(GenericReturns/boxedInteger (Long/parseLong \"1\"))
(GenericReturns/boxedDouble (float 1))
(GenericReturns/boxedDouble (double 1))
(GenericReturns/boxedInteger nil)")]
    (is (= [[2 "TSP2345"] [4 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest java-map-factories-preserve-keys-values-and-lookup-defaults
  (let [result (checked "(.get (java.util.Map/of \"a\" 1 \"b\" :value) \"a\")
(get (java.util.Map/of :a \"value\") :a :fallback)
(:a (java.util.Map/of :a \"value\"))
(get (java.util.Map/of :a \"value\") :missing :fallback)
(.containsKey (java.util.Map/of \"a\" 1) \"missing\")
(.getOrDefault (java.util.Map/of \"a\" 1) \"a\" :fallback)
(get (java.util.Collections/singletonMap nil nil) nil :fallback)
(count (java.util.Map/of :a 1 :b 2))
(.get (java.util.Map/of 1 :long (count [:item]) :integer) (count [:item]))
(java.util.Map/of \"duplicate\" 1 \"duplicate\" 2)
(java.util.Map/of :a nil)
(get-in (java.util.Map/of :nested {:a \"value\"}) [:nested :a] :fallback)
(let [^java.util.Map m (java.util.Map/of :a \"value\")] (.get m :a))
(get (java.util.Map/of) (rand) :fallback)
(get (if (rand-nth [true false]) (java.util.Map/of :a \"one\") (java.util.Map/of :a \"two\")) :a :fallback)
(.getOrDefault (java.util.Collections/singletonMap nil nil) nil :fallback)")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["1" "\"value\"" "\"value\"" ":fallback" "false" "1" "nil?" "2" ":integer" "\"value\""]
           (mapv #(main/type-at result "interop.clj" % 1) [2 3 4 5 6 7 8 9 10 13])))
    (is (= ["\"value\"" ":fallback" "#{\"one\" \"two\"}" "nil?"]
           (mapv #(main/type-at result "interop.clj" % 1) [14 15 16 17])))
    (is (= [[11 "TSP2345"] [12 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= :integer (.get (java.util.Map/of 1 :long (count [:item]) :integer) (count [:item]))))
  (is (nil? (get (java.util.Collections/singletonMap nil nil) nil :fallback))))

(deftest java-map-copy-and-read-operations-preserve-factory-content
  (let [result (checked "(.get (java.util.Map/copyOf {:a \"copied\"}) :a)
(get (java.util.Map/copyOf (java.util.Map/of :a \"copied\")) :a :fallback)
(.size (java.util.Map/copyOf {:a 1 :b 2}))
(.isEmpty (java.util.Map/of))
(contains? (java.util.Map/of :a \"value\") :a)
(contains? (java.util.Map/of :a \"value\") :missing)
(val (find (java.util.Map/of :a \"value\") :a))
(find (java.util.Map/of :a \"value\") :missing)
(.put (java.util.Map/of :a \"value\") :a \"replacement\")
(.clear (java.util.Map/copyOf {:a 1}))
(java.util.Map/copyOf {:a nil})
(java.util.Map/copyOf (java.util.Collections/singletonMap nil \"value\"))
(GenericReturns/requireLongEntries (java.util.Map/of \"number\" 1))
(GenericReturns/requireLongEntries (java.util.Map/of \"number\" (count [:item])))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["\"copied\"" "\"copied\"" "2" "true" "true" "false" "\"value\"" "nil?"]
           (mapv #(main/type-at result "interop.clj" % 1) (range 2 10))))
    (is (= [[10 "TSP2345"] [11 "TSP2345"] [12 "TSP2531"] [13 "TSP2531"] [15 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= [:a "value"] (vec (find (java.util.Map/of :a "value") :a))))
  (is (thrown? UnsupportedOperationException (.clear (java.util.Map/copyOf {:a 1})))))

(deftest java-entry-factories-preserve-immutable-fields-and-array-inputs
  (let [result (checked "(.getKey (java.util.Map/entry :a \"value\"))
(.getValue (java.util.Map/entry :a \"value\"))
(val (java.util.Map/entry :a \"value\"))
(nth (java.util.Map/entry :a \"value\") 1)
(let [[_ v] (java.util.Map/entry :a \"value\")] v)
(get (java.util.Map/ofEntries (into-array java.util.Map$Entry [(java.util.Map/entry :a \"value\")])) :a :fallback)
(count (java.util.Map/ofEntries (into-array java.util.Map$Entry [])))
(.setValue (java.util.Map/entry :a \"value\") \"replacement\")
(java.util.Map/entry :a nil)
(java.util.Map/ofEntries (into-array java.util.Map$Entry [nil]))
(java.util.Map/ofEntries (into-array java.util.Map$Entry [(java.util.Map/entry :a 1) (java.util.Map/entry :a 2)]))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [":a" "\"value\"" "\"value\"" "\"value\"" "\"value\"" "\"value\"" "0"]
           (mapv #(main/type-at result "interop.clj" % 1) (range 2 9))))
    (is (= [[9 "TSP2345"] [10 "TSP2531"] [11 "TSP2531"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= "value" (nth (java.util.Map/entry :a "value") 1)))
  (is (thrown? UnsupportedOperationException (.setValue (java.util.Map/entry :a "value") "replacement"))))

(deftest java-map-factory-content-reaches-views-and-reducers
  (let [result (checked "(key (first (java.util.Map/of :a \"value\")))
(first (vals (java.util.Map/of :a \"value\")))
(first (.values (java.util.Map/of :a \"value\")))
(.next (.iterator (.keySet (java.util.Map/of :a \"value\"))))
(first (for [[_ value] (java.util.Map/of :a \"value\")] value))
(reduce-kv (fn [_ _ value] value) nil (java.util.Map/of :a \"value\"))
(.getValue (.next (.iterator (.entrySet (java.util.Map/of :a \"value\")))))
(.forEach (java.util.Map/of :a \"value\") (fn [_ value] (subs value 0)))
(doseq [e (.entrySet (java.util.Map/of :a \"value\"))] (.setValue ^java.util.Map$Entry e \"other\"))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [":a" "\"value\"" "\"value\"" ":a" "string?" "\"value\"" "\"value\""]
           (mapv #(main/type-at result "interop.clj" % 1) (range 2 9))))
    (is (= [[10 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= [:a "value"] (reduce-kv (fn [_ k v] [k v]) nil (java.util.Map/of :a "value")))))

(deftest java-random-access-factories-support-clojure-nth
  (let [result (checked "(nth (java.util.List/of \"head\" :tail) 1)
(nth (.subList (java.util.List/of \"head\" :middle 42) 1 2) 0)
(nth (java.util.List/of \"head\") 1 :missing)
(nth (java.util.List/of \"head\") 1)
(nth (java.util.List/copyOf [\"source\" :tail]) 0)
(count (java.util.List/copyOf [\"source\" :tail]))
(java.util.List/copyOf [\"source\" nil])
(nth (java.util.Arrays/asList (into-array String [\"head\"])) 1)
(defn ready ^java.util.List [] (java.util.List/copyOf [\"head\" :tail]))
(nth (ready) 0)")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [":tail" ":middle" ":missing" "\"source\"" "2" "\"head\""]
           (mapv #(main/type-at result "interop.clj" % 1) [2 3 4 6 7 11])))
    (is (= [[5 "TSP330-02"] [8 "TSP2531"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= :tail (nth (java.util.List/of "head" :tail) 1)))
  (is (= :middle (nth (.subList (java.util.List/of "head" :middle 42) 1 2) 0)))
  (is (thrown? NullPointerException (java.util.List/copyOf ["source" nil]))))

(deftest java-list-contracts-check-known-sizes-and-unmodifiable-writes
  (let [result (checked "(.size (java.util.List/of \"head\" :tail))
(.isEmpty (.subList (java.util.List/copyOf [\"head\" :tail]) 1 1))
(.isEmpty (java.util.Arrays/asList (into-array String [\"head\"])))
(.get (java.util.Arrays/asList (into-array String [\"head\"])) 1)
(.getFirst (java.util.Arrays/asList (into-array String [])))
(.subList (java.util.Arrays/asList (into-array String [\"head\"])) 0 2)
(.add (java.util.List/of \"head\") \"next\")
(.set (.subList (java.util.List/copyOf [\"head\"]) 0 1) 0 \"next\")
(.set (java.util.Arrays/asList (into-array String [\"head\"])) 0 \"next\")
(.size (.reversed (java.util.Arrays/asList (into-array String [\"head\"]))))
(.get [\"head\" :tail] 1)
(.size (if (rand-nth [true false]) (java.util.List/of) (java.util.List/of \"one\")))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["2" "true" "false" "1" ":tail" "#{0 1}"]
           (mapv #(main/type-at result "interop.clj" % 1) [2 3 4 11 12 13])))
    (is (= [[5 "TSP330-02"] [6 "TSP330-02"] [7 "TSP330-02"] [8 "TSP2345"] [9 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (thrown? UnsupportedOperationException (.add (java.util.List/of "head") "next")))
  (is (= "head" (.set (java.util.Arrays/asList (into-array String ["head"])) 0 "next"))))

(deftest java-optional-factories-preserve-present-values-and-fallbacks
  (let [result (checked "(.get (java.util.Optional/of \"ready\"))
(.orElse (java.util.Optional/ofNullable nil) :fallback)
(.orElse (java.util.Optional/of :value) :fallback)
(.isEmpty (java.util.Optional/empty))
(.isPresent (java.util.Optional/ofNullable nil))
(.orElseThrow (java.util.Optional/of {:value 1}))
(.get (java.util.Optional/empty))
(java.util.Optional/of nil)
(defn candidate ^java.util.Optional [] (java.util.Optional/of \"value\"))
(.get (candidate))
(let [o (if (rand-nth [true false]) (java.util.Optional/of :value) (java.util.Optional/empty))]
  (.orElse o :fallback))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["\"ready\"" ":fallback" ":value" "true" "false" "(s/keys :req [:value])" "\"value\"" "#{:value :fallback}"]
           (mapv #(main/type-at result "interop.clj" % 1) [2 3 4 5 6 7 11 12])))
    (is (= [[8 "TSP2345"] [9 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= :fallback (.orElse (java.util.Optional/ofNullable nil) :fallback)))
  (is (thrown? java.util.NoSuchElementException (.get (java.util.Optional/empty)))))

(deftest java-optional-presence-refines-direct-and-captured-branches
  (let [result (checked "(defn direct [flag]
  (let [o (java.util.Optional/ofNullable (when flag \"ready\"))]
    (if (.isPresent o) (subs (.orElse o 0) 0) (inc (.orElse o 0)))))
(defn captured [flag]
  (let [o (java.util.Optional/ofNullable (when flag \"ready\"))
        empty (. o (isEmpty))]
    (if empty (inc (.orElse o 0)) (subs (.orElse o 0) 0))))
(defn bad [flag]
  (let [o (java.util.Optional/ofNullable (when flag \"ready\"))]
    (when (java.util.Optional/.isEmpty o) (.get o))))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[11 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-optional-callbacks-use-present-values-and-supplier-paths
  (let [result (checked "(.get (.map (java.util.Optional/of \"ready\") (fn [value] (count value))))
(.isEmpty (.map (java.util.Optional/of \"ready\") (fn [_] nil)))
(let [o (.map (java.util.Optional/of \"ready\") (fn [s] {:label s}))]
  (subs (:label (.get o)) 0))
(.orElseGet (java.util.Optional/empty) (fn [] :fallback))
(.orElseGet (java.util.Optional/of :present) nil)
(.orElseGet (java.util.Optional/empty) nil)
(.isEmpty (.filter (java.util.Optional/of \"ready\") (fn [_] false)))
(.isPresent (.filter (java.util.Optional/of \"ready\") (fn [_] true)))
(.filter (java.util.Optional/of \"ready\") (fn [_] nil))
(.map (java.util.Optional/empty) nil)")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["5" "true" "[:string {:min 5, :max 5}]" ":fallback" ":present" "true" "true"]
           (mapv #(main/type-at result "interop.clj" % 1) [2 3 4 6 7 9 10])))
    (is (= [[8 "TSP2531"] [11 "TSP2345"] [12 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= :present (.orElseGet (java.util.Optional/of :present) nil)))
  (is (thrown? NullPointerException (.filter (java.util.Optional/of "ready") (fn [_] nil)))))

(deftest java-optional-flat-map-and-or-use-the-callback-on-the-right-path
  (let [result (checked "(.get (.flatMap (java.util.Optional/of \"ready\") (fn [s] (java.util.Optional/of (count s)))))
(.isEmpty (.flatMap (java.util.Optional/empty) (fn [_] nil)))
(.isEmpty (.flatMap (java.util.Optional/of :x) (fn [_] (java.util.Optional/empty))))
(.get (.or (java.util.Optional/empty) (fn [] (java.util.Optional/of :fallback))))
(.get (.or (java.util.Optional/of :ready) (fn [] nil)))
(.flatMap (java.util.Optional/of :x) (fn [_] nil))
(.or (java.util.Optional/empty) (fn [] \"not an Optional\"))
(.flatMap (java.util.Optional/empty) nil)
(.or (java.util.Optional/of :ready) nil)
(defn choose [flag]
  (.get (.or (java.util.Optional/ofNullable (when flag :ready))
             (fn [] (java.util.Optional/of :fallback)))))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["5" "true" "true" ":fallback" ":ready"]
           (mapv #(main/type-at result "interop.clj" % 1) (range 2 7))))
    (is (= "#{:ready :fallback}" (main/type-at result "interop.clj" 12 3)))
    (is (= [[7 "TSP2531"] [8 "TSP2345"] [9 "TSP2531"] [10 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (.isEmpty (.flatMap (java.util.Optional/empty) (fn [_] nil))))
  (is (thrown? NullPointerException (.flatMap (java.util.Optional/of :x) (fn [_] nil))))
  (is (= :ready (.get (.or (java.util.Optional/of :ready) (fn [] nil))))))

(deftest java-stream-factories-and-terminal-operations-preserve-content
  (let [result (checked "(.count (java.util.stream.Stream/empty))
(.count (java.util.stream.Stream/of \"ready\"))
(.count (java.util.stream.Stream/ofNullable nil))
(.get (.findFirst (.stream (java.util.Optional/of :ready))))
(.isEmpty (.findAny (.stream (java.util.Optional/empty))))
(.getFirst (.toList (java.util.stream.Stream/ofNullable \"ready\")))
(.count (.stream (.values (java.util.Map/of :a 1 :b 2))))
(first (.toList (.stream (java.util.List/of :ready))))
(.isEmpty (.toList (java.util.stream.Stream/empty)))
(.add (.toList (java.util.stream.Stream/of :ready)) :invalid)
(.findFirst (.stream (.values (java.util.Collections/singletonMap :a nil))))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["0" "1" "0" ":ready" "true" "\"ready\"" "2" ":ready" "true"]
           (mapv #(main/type-at result "interop.clj" % 1) (range 2 11))))
    (is (= [[11 "TSP2345"] [12 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= :ready (.get (.findFirst (.stream (java.util.Optional/of :ready))))))
  (is (thrown? NullPointerException
               (.findFirst (.stream (.values (java.util.Collections/singletonMap :a nil)))))))

(deftest java-stream-intermediate-operations-preserve-types-and-bounds
  (let [result (checked "(.get (.findFirst (.map (java.util.stream.Stream/of \"ready\") (fn [s] (count s)))))
(.count (.filter (java.util.stream.Stream/of :ready) (fn [_] false)))
(.count (.filter (java.util.stream.Stream/of \"ready\") (fn [s] (some? s))))
(.isEmpty (.findFirst (.filter (.stream (.values (java.util.Collections/singletonMap :a nil))) some?)))
(.get (.findAny (.limit (java.util.stream.Stream/ofNullable :ready) 1)))
(.count (.skip (java.util.stream.Stream/ofNullable :ready) 1))
(.getFirst (.toList (.map (java.util.stream.Stream/of :ready) (fn [_] nil))))
(.limit (java.util.stream.Stream/empty) -1)
(.filter (java.util.stream.Stream/empty) nil)
(.map (java.util.stream.Stream/empty) nil)
(mapv inc (iterator-seq (.iterator (java.util.stream.Stream/of \"text\"))))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["5" "0" "1" "true" ":ready" "0" "nil?"]
           (mapv #(main/type-at result "interop.clj" % 1) (range 2 9))))
    (is (= [[9 "TSP2345"] [10 "TSP2531"] [11 "TSP2531"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= [nil] (.toList (.map (java.util.stream.Stream/of :ready) (fn [_] nil)))))
  (is (thrown? IllegalArgumentException (.limit (java.util.stream.Stream/empty) -1))))

(deftest java-objects-null-tests-and-lazy-fallback-preserve-flow
  (let [result (checked "(java.util.Objects/isNull nil)
(java.util.Objects/nonNull false)
(java.util.Objects/requireNonNullElseGet :present nil)
(java.util.Objects/requireNonNullElseGet nil (fn [] :fallback))
(java.util.Objects/requireNonNullElseGet nil (fn [] nil))
(defn check-direct [flag]
  (let [text (when flag \"ready\")]
    (if (java.util.Objects/nonNull text) (subs text 1) \"\")))
(defn check-captured [flag]
  (let [text (when flag \"ready\") missing? (. java.util.Objects isNull text)]
    (if missing? \"\" (subs text 1))))
(defn check-during-body [flag]
  (let [text (when flag \"ready\")]
    (java.util.Objects/requireNonNull text)
    (subs text 1)))
(defn check-during-binding [flag]
  (let [text (when flag \"ready\") _ (java.util.Objects/requireNonNull text)]
    (subs text 1)))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["true" "true" ":present" ":fallback"]
           (mapv #(main/type-at result "interop.clj" % 1) (range 2 6))))
    (is (= [[6 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= :present (java.util.Objects/requireNonNullElseGet :present nil)))
  (is (thrown? NullPointerException (java.util.Objects/requireNonNullElseGet nil (fn [] nil)))))

(deftest java-objects-index-checks-preserve-valid-results-and-reject-bad-ranges
  (let [result (checked "(java.util.Objects/checkIndex 1 3)
(java.util.Objects/checkFromToIndex 3 3 3)
(java.util.Objects/checkFromIndexSize 2 1 3)
(defn check-one [i] (java.util.Objects/checkIndex i 3))
(check-one 1)
(java.util.Objects/checkIndex -1 3)
(java.util.Objects/checkIndex 3 3)
(defn no-index [i] (java.util.Objects/checkIndex i 0))
(java.util.Objects/checkFromToIndex 2 1 3)
(java.util.Objects/checkFromToIndex 0 4 3)
(java.util.Objects/checkFromIndexSize 0 -1 3)
(java.util.Objects/checkFromIndexSize 9223372036854775807 1 9223372036854775807)")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["1" "3" "2" "(s/int-in 0 3)"]
           (mapv #(main/type-at result "interop.clj" % 1) [2 3 4 6])))
    (is (= (mapv #(vector % "TSP330-02") (range 7 14))
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues)))
  (is (= 3 (java.util.Objects/checkFromToIndex 3 3 3)))
  (is (thrown? IndexOutOfBoundsException
               (java.util.Objects/checkFromIndexSize Long/MAX_VALUE 1 Long/MAX_VALUE))))

(deftest system-arraycopy-checks-definite-range-and-component-failures
  (let [source (parse/parse-string "array_copy.clj" "(ns array-copy (:require [clojure.spec.alpha :as s]))
(System/arraycopy (int-array 2) 2 (int-array 2) 2 0)
(System/arraycopy (int-array 2) 0 (long-array 2) 0 0)
(System/arraycopy (int-array 2) 0 (object-array 2) 0 0)
(System/arraycopy (into-array String [nil]) 0 (into-array Long [nil]) 0 1)
(System/arraycopy (int-array 2) -1 (int-array 2) 0 0)
(System/arraycopy (int-array 2) 0 (int-array 2) -1 0)
(System/arraycopy (int-array 2) 0 (int-array 2) 0 -1)
(System/arraycopy (int-array 1) 2147483647 (int-array 1) 0 2147483647)
(defn short-source {:t/sig '[(s/int-in 1 3) (s/int-in 2 4) (s/int-in 1 3) :-> any?]} [capacity start size]
  (System/arraycopy (int-array capacity) (int start) (int-array 10) 0 (int size)))
(defn short-destination {:t/sig '[(s/int-in 1 3) (s/int-in 2 4) (s/int-in 1 3) :-> any?]} [capacity start size]
  (System/arraycopy (int-array 10) 0 (int-array capacity) (int start) (int size)))
(defn maybe-valid-range {:t/sig '[(s/int-in -2 3) :-> nil?]} [start]
  (System/arraycopy (int-array 2) (int start) (int-array 1) 0 1))
(defn maybe-valid-component [flag]
  (System/arraycopy (if flag (int-array 1) (byte-array 1)) 0 (int-array 1) 0 1))
(defn incompatible-components [flag]
  (System/arraycopy (if flag (int-array 1) (byte-array 1)) 0 (long-array 1) 0 0))
(defn neither-source-fits [flag]
  (System/arraycopy (if flag (int-array 0) (int-array 1)) 2 (int-array 1) 0 0))
(defn one-source-fits [flag]
  (System/arraycopy (if flag (int-array 1) (int-array 2)) 2 (int-array 1) 0 0))
(defn negative-size {:t/sig '[(s/int-in -4 0) :-> any?]} [size]
  (System/arraycopy (int-array 1) 0 (int-array 1) 0 (int size)))
(System/arraycopy (int-array 1) 0 (int-array 1) 0)
(System/arraycopy (int-array 1) \"bad\" (int-array 1) 0 -1)
(System/arraycopy \"text\" 0 (int-array 1) 0 0)
(System/arraycopy (int-array 1) 0 nil 0 0)")
        result (check/check-files [source] {})
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [6 "TSP330-02"] [7 "TSP330-02"] [8 "TSP330-02"]
            [9 "TSP330-02"] [11 "TSP330-02"] [13 "TSP330-02"] [19 "TSP2345"] [21 "TSP330-02"]
            [25 "TSP330-02"] [26 "TSP2554"] [27 "TSP2345"] [28 "TSP2345"] [29 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= (repeat 5 "nil?")
           (map (fn [[row column]] (main/type-at result "array_copy.clj" row column))
                [[2 1] [5 1] [15 3] [17 3] [23 3]])))
    (is (= "t/never" (main/type-at result "array_copy.clj" 9 1))))
  (let [items (int-array [1 2 3])]
    (is (nil? (System/arraycopy items 0 items 1 2)))
    (is (= [1 1 2] (vec items)))
    (is (nil? (System/arraycopy items 3 items 3 0))))
  (is (thrown? ArrayStoreException (System/arraycopy (int-array 1) 0 (long-array 1) 0 0)))
  (is (thrown? ArrayStoreException (System/arraycopy "text" 0 (int-array 1) 0 0)))
  (is (thrown? NullPointerException (System/arraycopy (int-array 1) 0 nil 0 0)))
  (is (thrown? IndexOutOfBoundsException
               (System/arraycopy (int-array 1) Integer/MAX_VALUE (int-array 1) 0 Integer/MAX_VALUE))))

(deftest java-sized-streams-and-collection-views-retain-count-intervals
  (let [result (checked "(defn count-optional [flag]
  (.count (java.util.stream.Stream/ofNullable (when flag :item))))
(count-optional true)
(defn list-size [flag]
  (.size (.toList (java.util.stream.Stream/ofNullable (when flag :item)))))
(list-size true)
(.size (.entrySet (java.util.Map/of :a 1 :b 2)))
(.isEmpty (.values (java.util.Map/of)))
(instance? Integer (.size (.entrySet (java.util.Map/of :a 1))))
(instance? Long (.count (java.util.stream.Stream/empty)))
(let [i (rand-int 4)] (java.util.Objects/checkIndex i 1))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= ["(s/int-in 0 2)" "(s/int-in 0 2)" "2" "true" "true" "true" "0"]
           (mapv #(main/type-at result "interop.clj" % 1) [4 7 8 9 10 11 12])))
    (is (empty? issues) (pr-str issues)))
  (is (= 2 (.size (.entrySet (java.util.Map/of :a 1 :b 2))))))

(deftest array-backed-interop-results-preserve-bounded-source-lengths
  (let [source (parse/parse-string "array_views.clj" "(ns array-views (:require [clojure.spec.alpha :as s]))
(defn vector-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (count (clojure.lang.LazilyPersistentVector/createOwning (object-array n))))
(defn list-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (.size (java.util.Arrays/asList (object-array n))))
(defn stream-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (.count (java.util.stream.Stream/of (object-array n))))
(defn stream-list-empty? {:t/sig '[(s/int-in 2 5) :-> #{false}]} [n]
  (.isEmpty (.toList (java.util.stream.Stream/of (object-array n)))))
(defn replace-item {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (let [items (java.util.Arrays/asList (object-array n))]
    (.set items 0 :updated)
    (.size items)))
(defn out-of-bounds {:t/sig '[(s/int-in 2 5) :-> any?]} [n]
  (.get (java.util.Arrays/asList (object-array n)) 4))")
        result (check/check-files [source] {})
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[15 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["(s/int-in 2 5)" "(s/int-in 2 5)" "(s/int-in 2 5)" "false"
            "(s/int-in 2 5)" "t/never"]
           (mapv #(main/type-at result "array_views.clj" % 3) [3 5 7 9 11 15]))))
  (let [array (object-array [:first :tail])
        backed (java.util.Arrays/asList array)]
    (is (= 2 (count (clojure.lang.LazilyPersistentVector/createOwning array))))
    (is (= 2 (.count (java.util.stream.Stream/of ^objects array))))
    (is (= :first (.set backed 0 :updated)))
    (is (= 2 (.size backed)))
    (is (thrown? UnsupportedOperationException (.add backed :extra)))))

(deftest compatible-array-hints-preserve-runtime-length-and-component-facts
  (let [source (parse/parse-string "array_hints.clj" "(ns array-hints (:require [clojure.spec.alpha :as s]))
(defn sized {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (alength ^ints (int-array n)))
(defn stream-size {:t/sig '[(s/int-in 2 5) :-> (s/int-in 2 5)]} [n]
  (.count (java.util.stream.Stream/of ^objects (object-array n))))
(alength ^objects (make-array String 2))
(let [^objects values ^objects (into-array String [\"old\"]) alias values]
  (aset alias 0 42))
(aset ^objects (object-array 2) 1 :ready)
(alength ^ints (object-array 2))
(defn fixed ^objects [] (into-array String [\"a\" \"b\"]))
(alength (fixed))
(defn branch-size [flag]
  (.size (java.util.Arrays/asList ^objects (if flag (make-array String 2) (make-array CharSequence 4)))))")
        result (check/check-files [source] {})
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[8 "TSP2345"] [10 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= ["2" ":ready" "int?" "2"] (mapv #(main/type-at result "array_hints.clj" % 1) [6 9 10 12])))
    (is (= (repeat 3 "(s/int-in 2 5)") (map #(main/type-at result "array_hints.clj" % 3) [3 5 14])))))

(deftest java-sequenced-views-carry-joined-write-constraints
  (let [result (checked "(defn sub-list [flag]
  (.add (.subList (if flag (GenericReturns/mutableLabels) (GenericReturns/integerValues)) 0 1) \"invalid\"))
(.add (.subList (GenericReturns/nonNullWildcardLabels) 0 1) nil)
(.add (.reversed (GenericReturns/textSink)) 42)
(defn reversed-queue [flag]
  (.offerFirst (.reversed (if flag (GenericReturns/textDeque) (GenericReturns/nullableDeque))) nil))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [4 "TSP2531"] [5 "TSP2345"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest persistent-java-arguments-keep-number-boxes-in-known-positions
  (let [result (checked "(GenericReturns/requireIntegers [(int 1)])
(GenericReturns/requireIntegers [1])
(GenericReturns/requireIntegers [nil])
(GenericReturns/requireIntegers [])
(GenericReturns/requireIntegers java.util.Collections/EMPTY_LIST)
(GenericReturns/requireLongEntries {\"count\" 1})
(GenericReturns/requireLongEntries {\"count\" 1.5})
(defn unknown-box {:t/sig '[int? :-> any?]} [value]
  (GenericReturns/requireIntegers [value]))")
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [4 "TSP2531"] [8 "TSP2345"] [10 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-arguments-check-the-initial-contents-of-fresh-collections
  (let [result (checked "(GenericReturns/requireLabels (java.util.ArrayList.))
(GenericReturns/requireLabels (doto (java.util.ArrayList.) (.addAll [\"ready\"])))
(GenericReturns/requireLabels (doto (java.util.ArrayList.) (.addAll [42])))
(let [queue (java.util.concurrent.ArrayBlockingQueue. 4)]
  (java.util.concurrent.ThreadPoolExecutor. 1 1 0 java.util.concurrent.TimeUnit/SECONDS queue))
(let [queue (java.util.concurrent.ArrayBlockingQueue. 4)]
  (.add queue \"not a task\")
  (java.util.concurrent.ThreadPoolExecutor. 1 1 0 java.util.concurrent.TimeUnit/SECONDS queue))
(let [values (java.util.ArrayList.)]
  (typespec.fixture.GenericReturns$LabelRequest.
   values (do (.add values 42) (fn [_] true))))
(GenericReturns/requireLabels (doto (java.util.ArrayList.) (.ensureCapacity 5)))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[4 "TSP2345"] [9 "TSP210-01"] [12 "TSP210-01"] [13 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest concrete-java-receivers-check-inherited-generic-parameters
  (let [result (checked "(let [port (typespec.fixture.GenericReturns$FixedTextPort.)]
  (.write port \"valid\")
  (.write port 42)
  (.write port nil)
  (subs (.read port) 0))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[4 "TSP2345"] [5 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest generic-java-writes-preserve-the-box-of-numeric-literals
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn integer-values ^java.util.List [] (GenericReturns/integerValues))
(defn float-values ^java.util.List [] (GenericReturns/floatValues))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.add (a/integer-values) 42)
(.add (a/integer-values) (Integer/valueOf (int 42)))
(.add (a/float-values) 1.5)
(.add (a/float-values) (Float/valueOf (float 1.5)))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 2 "TSP2345" "Long cannot be stored as Integer"]
            ["client.clj" 4 "TSP2345" "Double cannot be stored as Float"]]
           (mapv (juxt :file (comp :row :pos) :code :message) diagnostics))
        (pr-str diagnostics))))

(deftest mutation-results-retain-the-previous-java-element-type
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn labels ^java.util.Map [] (GenericReturns/mutableEntries))
(defn names ^java.util.List [] (GenericReturns/mutableLabels))
(defn nullable-names ^java.util.List [] (GenericReturns/nullableLabels))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.length ^String (.put (a/labels) \"missing\" \"new\"))
(.length ^String (.putIfAbsent (a/labels) \"missing\" \"new\"))
(.length ^String (.replace (a/labels) \"missing\" \"new\"))
(when-let [old (.replace (a/labels) \"done\" \"new\")] (.length ^String old))
(when-let [old (.put (a/labels) \"done\" \"new\")] (inc old))
(.length ^String (.set (a/names) 0 \"new\"))
(.length ^String (.set (a/nullable-names) 1 \"new\"))
(when-some [old (.set (a/nullable-names) 0 \"new\")] (.length ^String old))
(if (.replace (a/labels) \"done\" \"ready\" \"new\") :replaced :missing)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(into ["client.clj"] %) [[2 "TSP2531"] [3 "TSP2531"] [4 "TSP2531"]
                                           [6 "TSP2345"] [8 "TSP2531"]])
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest map-writes-check-key-and-value-types-and-do-not-restrict-lookups
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn labels ^java.util.Map [] (GenericReturns/mutableEntries))
(defn nullable-labels ^java.util.Map [] (GenericReturns/nullableEntries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.put (a/labels) \"title\" \"valid\")
(.put (a/labels) :title \"ready\")
(.put (a/labels) \"title\" nil)
(.putIfAbsent (a/labels) \"other\" 42)
(.replace (a/labels) \"title\" \"ready\" 42)
(.replace (a/labels) \"title\" :old \"ready\")
(.replace (a/labels) nil \"ready\")
(.put (a/nullable-labels) nil nil)
(.remove (a/labels) :title)
(.remove (a/labels) :title 42)
(.get (a/labels) 42)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(into ["client.clj"] %) [[3 "TSP2345"] [4 "TSP2531"] [5 "TSP2345"]
                                           [6 "TSP2345"] [7 "TSP2345"] [8 "TSP2531"]])
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest collection-writes-check-the-element-type-after-erased-overload-selection
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn names ^java.util.List [] (GenericReturns/mutableLabels))
(defn nullable-names ^java.util.List [] (GenericReturns/nullableLabels))
(defn raw-names ^java.util.List [] (java.util.ArrayList.))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.add (a/names) \"valid\")
(.add (a/names) 42)
(.add (a/names) 0 42)
(.set (a/names) 0 nil)
(.set (a/nullable-names) 0 nil)
(.set (a/nullable-names) 0 :bad)
(.add (a/raw-names) 42)
(.remove (a/names) (Object.))
(.set (a/names) \"wrong-index\" \"valid\")
(when-let [cursor (.listIterator (a/names))] (.add ^java.util.ListIterator cursor nil))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(into ["client.clj"] %) [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2531"]
                                           [7 "TSP2345"] [10 "TSP2345"] [11 "TSP2531"]])
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest jspecify-map-entry-nullability-reaches-views-and-reducers
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn maybe [] (GenericReturns/nullableEntries))
(defn ready [] (GenericReturns/presentEntries))
(defn mixed [flag] (if flag (maybe) (ready)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(doseq [label (.values ^java.util.Map (a/maybe))] (.length ^String label))
(doseq [label (.keySet ^java.util.Map (a/maybe))] (.length ^String label))
(doseq [label (.values ^java.util.Map (a/maybe))] (when (some? label) (.length ^String label)))
(doseq [label (.values ^java.util.Map (a/ready))] (.length ^String label))
(.forEach ^java.util.Map (a/maybe) (fn [k v] (+ (.length ^String k) (.length ^String v))))
(reduce-kv (fn [acc k v] (+ acc (.length ^String k) (.length ^String v))) 0 (a/maybe))
(.length ^String (.getOrDefault ^java.util.Map (a/maybe) \"done\" \"fallback\"))
(.length ^String (.getOrDefault ^java.util.Map (a/ready) \"missing\" \"fallback\"))
(.length ^String (.get ^java.util.Map (a/ready) \"missing\"))
(doseq [label (.values ^java.util.Map (a/mixed true))] (.length ^String label))
(.length ^String (get (a/maybe) \"done\" \"fallback\"))
(.length ^String (get (a/ready) \"missing\" \"fallback\"))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector "client.clj" % "TSP2531") [2 3 6 6 7 7 8 10 11 12])
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [:nullable :nullable] (-> (java/methods-named owner "nullableEntries" true) first :map-nullness)))
    (is (= [:non-null :non-null] (-> (java/methods-named owner "presentEntries" true) first :map-nullness)))))

(deftest java-map-entries-check-value-mutations-and-the-previous-value
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn ready ^java.util.Map [] (GenericReturns/mutableEntries))
(defn maybe ^java.util.Map [] (GenericReturns/nullableEntries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(doseq [e (a/ready)] (.setValue ^java.util.Map$Entry e \"updated\"))
(doseq [e (a/ready)] (.setValue ^java.util.Map$Entry e 42))
(doseq [e (a/ready)] (.setValue ^java.util.Map$Entry e nil))
(doseq [e (a/maybe)] (.setValue ^java.util.Map$Entry e nil))
(doseq [e (a/ready)] (.length ^String (.setValue ^java.util.Map$Entry e \"updated\")))
(doseq [e (.entrySet (a/maybe))] (.length ^String (.setValue ^java.util.Map$Entry e \"updated\")))
(doseq [e (a/maybe) :let [old (.setValue ^java.util.Map$Entry e \"updated\")] :when (some? old)]
  (.length ^String old))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2531"] ["client.clj" 7 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest nth-on-a-java-map-entry-checks-the-two-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn ready ^java.util.Map [] (GenericReturns/presentEntries))
(defn maybe ^java.util.Map [] (GenericReturns/nullableEntries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(for [entry (a/ready)] (subs (nth entry 0) 0))
(for [entry (a/ready)] (inc (nth entry 1)))
(for [entry (a/ready)] (nth entry 2))
(for [entry (a/ready)] (subs (nth entry 2 \"fallback\") 0))
(for [entry (a/maybe)] (.length ^String (nth entry 1 \"fallback\")))
(for [entry (a/maybe) :let [value (nth entry 1)] :when (some? value)] (subs value 0))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP330-02"] ["client.clj" 6 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest java-map-entry-set-preserves-fields-through-iteration
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn ready ^java.util.Map [] (GenericReturns/presentEntries))
(defn maybe ^java.util.Map [] (GenericReturns/nullableEntries))
(defn entries ^java.util.Set [] (.entrySet (maybe)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(for [[k v] (.entrySet (a/ready))] (str (subs k 0) (subs v 0)))
(for [entry (.entrySet (a/ready))] (inc (.getValue ^java.util.Map$Entry entry)))
(doseq [entry (a/entries)] (.length ^String (.getValue ^java.util.Map$Entry entry)))
(doseq [[k _] (a/entries)] (.length ^String k))
(let [cursor (.iterator ^java.util.Set (a/entries))
      entry (.next ^java.util.Iterator cursor)]
  (.length ^String (.getKey ^java.util.Map$Entry entry)))
(for [[_ value] (a/entries) :when (some? value)] (.length ^String value))
(for [entry (iterator-seq (.iterator ^java.util.Set (a/entries))) :when (some? (val entry))]
  (str (val entry)))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2531"]
            ["client.clj" 5 "TSP2531"] ["client.clj" 8 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest java-entry-accessors-retain-known-key-and-value-nullability
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn ready ^java.util.Map [] (GenericReturns/presentEntries))
(defn maybe ^java.util.Map [] (GenericReturns/nullableEntries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(for [entry (a/ready)] (subs (.getKey ^java.util.Map$Entry entry) 0))
(for [entry (a/ready)] (inc (.getValue ^java.util.Map$Entry entry)))
(doseq [entry (a/maybe)] (.length ^String (.getKey ^java.util.Map$Entry entry)))
(doseq [entry (a/maybe)] (.length ^String (.getValue ^java.util.Map$Entry entry)))
(for [entry (a/maybe) :let [value (.getValue ^java.util.Map$Entry entry)] :when (some? value)]
  (.length ^String value))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2531"] ["client.clj" 5 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest java-map-sequences-preserve-the-types-of-destructured-entry-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn ready ^java.util.Map [] (GenericReturns/presentEntries))
(defn maybe ^java.util.Map [] (GenericReturns/nullableEntries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(for [[k v] (a/ready)] (str (subs k 0) (subs v 0)))
(doseq [[k _] (a/ready)] (inc k))
(doseq [[_ v] (a/maybe)] (.length ^String v))
(doseq [[_ v] (a/maybe) :when (some? v)] (.length ^String v))
(for [entry (seq (a/ready))] (subs (key entry) 0))
(for [entry (seq (a/ready))] (inc (val entry)))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2531"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest find-on-java-maps-preserves-the-entry-for-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn maybe ^java.util.Map [] (GenericReturns/nullableEntries))
(defn ready ^java.util.Map [] (GenericReturns/presentEntries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(when-let [[_ value] (find (a/maybe) \"done\")] (.length ^String value))
(when-let [[_ value] (find (a/maybe) \"done\")] (when (some? value) (.length ^String value)))
(when-let [[key value] (find (a/ready) \"done\")] (+ (.length ^String key) (.length ^String value)))
(when-let [[_ value] (find (a/ready) \"done\")] (inc value))
(when-let [entry (find (a/maybe) nil)] (.length ^String (key entry)))
(.length ^String (val (find (a/ready) \"missing\")))
(when-let [[_ value] (find (java.util.HashMap.) \"unknown\")] (str value))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(into ["client.clj"] %) [[2 "TSP2531"] [5 "TSP2345"] [6 "TSP2531"] [7 "TSP2531"]])
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest compatible-function-return-hints-retain-java-generic-facts
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn labels ^java.lang.Iterable [] (GenericReturns/nullableLabels))
(defn maybe ^java.util.Map [] (GenericReturns/nullableEntries))
(defn ready ^java.util.Map [] (GenericReturns/presentEntries))
(defn wrong ^java.util.Map [] (java.util.ArrayList.))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(doseq [label (a/labels)] (.length ^String label))
(doseq [label (a/labels) :when (some? label)] (.length ^String label))
(doseq [label (.values (a/maybe))] (.length ^String label))
(doseq [label (.values (a/ready))] (.length ^String label))
(.length ^String (.getOrDefault (a/maybe) \"done\" \"fallback\"))
(.length ^String (.get (a/ready) \"missing\"))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP2322"]
            ["client.clj" 2 "TSP2531"] ["client.clj" 4 "TSP2531"]
            ["client.clj" 6 "TSP2531"] ["client.clj" 7 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest jspecify-return-annotations-check-nullable-results-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn maybe-text [] (GenericReturns/maybeText))
(defn text [] (GenericReturns/text))
(defn object-result [] (GenericReturns/maybeObject))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.length ^String (a/text))
(when-let [x (a/maybe-text)] (.length ^String x))
(.length ^String (a/maybe-text))
(.toString ^Object (a/object-result))")]
    (doseq [opts [{} {:strict-nil true}]]
      (let [issues (:diagnostics (check/check-files [client api] opts))]
        (is (= [["client.clj" 4 "TSP2531"] ["client.clj" 5 "TSP2531"]]
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (is (= :nullable (-> (java/methods-named owner "nullableArray" true) first :return-nullness)))
  (is (nil? (-> (java/methods-named owner "nullableElements" true) first :return-nullness))))

(deftest jspecify-return-defaults-follow-the-method-declaration
  (let [marked (str owner "$Marked")
        nullness (fn [name static?] (-> (java/methods-named marked name static?) first :return-nullness))
        file (parse/parse-string "scope.clj" "(ns scope (:import [typespec.fixture GenericReturns$Marked]))
(.length ^String (GenericReturns$Marked/text))
(.length ^String (GenericReturns$Marked/unspecified))
(.length ^String (GenericReturns$Marked/maybe))
(when-let [label (GenericReturns$Marked/maybe)] (.length ^String label))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [:non-null nil :nullable nil nil]
           [(nullness "text" true) (nullness "unspecified" true) (nullness "maybe" true)
            (nullness "inherited" false) (nullness "typeVariable" true)]))
    (is (= [[3 "TSP2531"] [4 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest jspecify-field-nullability-survives-hints-and-namespace-boundaries
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn nullable-text [] GenericReturns/nullableText)
(defn text [] GenericReturns/presentText)")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]) (:import typespec.fixture.GenericReturns))
(.length ^String (a/text))
(.length ^String (a/nullable-text))
(when-let [label (a/nullable-text)] (.length ^String label))
(.length ^String (.-nullableLabel (GenericReturns.)))
(.length ^String (. GenericReturns nullableText))")]
    (doseq [opts [{} {:strict-nil true}]]
      (let [issues (:diagnostics (check/check-files [client api] opts))]
        (is (= [["client.clj" 3 "TSP2531"] ["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2531"]]
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest jspecify-collection-element-nullability-reaches-callers
  (let [api (parse/parse-string "api.clj" "(ns api (:import typespec.fixture.GenericReturns))
(defn nullable-labels [] (GenericReturns/nullableLabels))
(defn labels [] (GenericReturns/labels))
(defn nullable-list [] (GenericReturns/nullableList))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.length ^String (.get ^java.util.List (a/nullable-labels) 1))
(doseq [label (a/nullable-labels)] (.length ^String label))
(when-let [cursor (.iterator ^java.util.List (a/nullable-labels))]
  (doseq [label (iterator-seq cursor)] (.length ^String label)))
(doseq [label (a/nullable-labels) :when (some? label)] (.length ^String label))
(.length ^String (.get ^java.util.List (a/labels) 0))
(defn choose [flag]
  (doseq [label (if flag (a/labels) (a/nullable-labels))] (.length ^String label)))
(when-let [values (a/nullable-list)]
  (doseq [label values] (.length ^String label)))")]
    (doseq [opts [{} {:strict-nil true}]]
      (let [issues (:diagnostics (check/check-files [client api] opts))]
        (is (= [[2 "TSP2531"] [3 "TSP2531"] [5 "TSP2531"] [9 "TSP2531"] [11 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest jspecify-field-writes-check-nullability
  (let [file (parse/parse-string "writes.clj"
               "(ns writes (:require [clojure.spec.alpha :as s]) (:import typespec.fixture.GenericReturns))
(set! GenericReturns/presentText \"ready\")
(set! GenericReturns/nullableText nil)
(set! GenericReturns/presentText nil)
(set! GenericReturns/presentText 7)
(s/fdef unsafe :args (s/cat :value (s/nilable string?)))
(defn unsafe [value] (set! GenericReturns/presentText value))
(s/fdef guarded :args (s/cat :value (s/nilable string?)))
(defn guarded [value] (when (some? value) (set! GenericReturns/presentText value)))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[4 "TSP2531"] [5 "TSP2345"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest jspecify-argument-checks-follow-java-overload-selection
  (let [source (parse/parse-string "interop.clj"
                 "(ns interop (:import [typespec.fixture GenericReturns GenericReturns$Marked GenericReturns$Required]))
(GenericReturns/required \"ready\")
(GenericReturns/required nil)
(GenericReturns$Marked/size nil)
(GenericReturns$Marked/optionalSize nil)
(GenericReturns/.select (GenericReturns.) nil)
(^[String] GenericReturns/.select (GenericReturns.) nil)
(^[CharSequence] GenericReturns/.select (GenericReturns.) nil)
(GenericReturns$Required. \"ready\")
(GenericReturns$Required. nil)
(defn platform [^String input] (GenericReturns/required input))
(defn guarded [^String input] (when (some? input) (GenericReturns/required input)))")
        issues (fn [opts] (:diagnostics (check/check-files [source] opts)))]
    (is (= [[3 "TSP2531"] [4 "TSP2531"] [6 "TSP2531"] [7 "TSP2531"] [10 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (issues {})))
        (pr-str (issues {})))
    (is (= [[3 "TSP2531"] [4 "TSP2531"] [6 "TSP2531"] [7 "TSP2531"] [10 "TSP2531"] [11 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (issues {:strict-nil true})))
        (pr-str (issues {:strict-nil true}))))
  (is (nil? (-> (java/methods-named (str owner "$Required") "equals" false)
                first :parameter-nullness))))

(deftest inherits-class-variables-through-classes-and-interfaces
  (let [result (checked "(-> (GenericReturns/builder) (.settings nil) .fromInterface .build)")]
    (is (not-any? #(= :error (:severity %)) (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= product (main/type-at result "interop.clj" 2 1))))
  (is (= builder (:ret (first (java/methods-named builder "settings" false)))))
  (is (= builder (:ret (first (java/methods-named builder "fromInterface" false))))))

(deftest preserves-erasure-when-the-contract-does-not-prove-more
  (is (= (str owner "$Base") (:ret (first (java/methods-named (str owner "$Raw") "settings" false)))))
  (is (= (str owner "$Base") (:ret (first (java/methods-named builder "baseView" false)))))
  (is (= "java.lang.Object" (:ret (first (java/methods-named builder "methodVariable" false)))))
  (is (= "java.util.List"
         (:ret (first (java/methods-named (str owner "$NamedList") "fromInterface" false)))))
  (is (= "java.lang.Object"
         (:ret (first (java/methods-named (str owner "$RawList") "fromInterface" false)))))
  (let [result (checked "(-> (GenericReturns/builder) (.settings nil) .missingMethod)
                          (-> (GenericReturns/builder) .baseView .build)")]
    (is (= ["TSP2339" "TSP2339"] (mapv :code (:diagnostics result))) (pr-str (:diagnostics result)))))

(deftest prefers-the-covariant-method-over-its-bridge
  (let [methods (.getMethods ^Class (t/load-class builder))]
    (is (some #(and (= "build" (.getName ^java.lang.reflect.Method %))
                    (.isBridge ^java.lang.reflect.Method %)) methods))
    (is (= [product] (mapv :ret (java/methods-named builder "build" false))))))

(deftest generic-return-keeps-its-nullability-policy
  (let [lookup (checked "(.get (GenericReturns/products) \"missing\")")]
    (is (empty? (:diagnostics lookup)))
    (is (= (str "(s/nilable " product ")") (main/type-at lookup "interop.clj" 2 1))))
  (let [result (checked "(let [builder (GenericReturns/builder)]
                            (when (some? builder) (.build (.settings builder nil))))"
                        {:strict-nil true})]
    (is (= ["TSP2531"] (mapv :code (:diagnostics result))) (pr-str (:diagnostics result)))))

(deftest substituted-map-values-can-be-absent
  (let [result (checked "(.length ^String (.get (GenericReturns/genericMap) \"missing\"))
(.length ^String (.put (GenericReturns/genericMap) \"fresh\" \"value\"))
(.length ^String (.remove (GenericReturns/genericMap) \"missing\"))
(if-some [old (.put (GenericReturns/genericMap) \"fresh\" \"value\")] (subs old 0) \"\")")]
    (is (= [[2 "TSP2531"] [3 "TSP2531"] [4 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest substituted-map-lookup-keeps-the-fallback
  (let [result (checked "(.length ^String (.getOrDefault (GenericReturns/platformGenericMap) \"missing\" nil))
(.length ^String (java.util.Map/.getOrDefault (GenericReturns/platformGenericMap) \"missing\" nil))
(if-some [text (.getOrDefault (GenericReturns/platformGenericMap) \"missing\" nil)] (subs text 0) \"\")
(subs (.getOrDefault (GenericReturns/platformGenericMap) \"missing\" \"fallback\") 0)")]
    (is (= [[2 "TSP2531"] [3 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest clojure-map-operations-use-inherited-java-arguments
  (let [result (checked "(subs (get (GenericReturns/genericMap) \"missing\" \"fallback\") 0)
(inc (get (GenericReturns/genericMap) \"missing\" \"fallback\"))
(.length ^String (get (GenericReturns/genericMap) \"missing\"))
(mapv inc (vals (GenericReturns/genericMap)))
(reduce-kv (fn [acc key value] (+ acc key)) 0 (GenericReturns/genericMap))
(subs (get-in (GenericReturns/genericMap) [\"missing\"] \"fallback\") 0)
(mapv #(subs % 0) (keys (GenericReturns/genericMap)))")]
    (is (= [[3 "TSP2345"] [4 "TSP2531"] [5 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest clojure-sequence-operations-use-inherited-java-elements
  (let [result (checked "(defn labels {:t/sig '[(t/class java.util.ArrayList String) :-> (s/coll-of string? :kind vector?)]}
  [items] (mapv #(subs % 0) items))
(mapv #(subs % 0) (GenericReturns/nullableTaggedList))
(mapv #(if-some [text %] (subs text 0) \"\") (GenericReturns/nullableTaggedList))
(.forEach (GenericReturns/nullableTaggedList) (fn [text] (.length ^String text)))
(mapv #(subs % 0) (iterator-seq (java.util.Scanner. \"value\")))
(mapv inc (iterator-seq (java.util.Scanner. \"value\")))")]
    (is (= [[4 "TSP2531"] [6 "TSP2531"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest generic-receiver-arguments-survive-compatible-return-hints
  (let [api (parse/parse-string "api.clj"
              "(ns api (:import [typespec.fixture GenericReturns GenericReturns$Port]))
(defn port ^GenericReturns$Port [] (GenericReturns/textPort))
(defn entries ^java.util.Map [] (GenericReturns/genericMap))
(defn items ^Iterable [] (GenericReturns/nullableTaggedList))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(inc (.read (a/port)))
(inc (get (a/entries) \"missing\" \"default\"))
(.length ^String (get (a/entries) \"missing\"))
(mapv #(subs % 0) (a/items))
(mapv #(if-some [text %] (subs text 0) \"\") (a/items))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[2 "TSP2345"] [3 "TSP2345"] [4 "TSP2531"] [5 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-contracts-check-the-parameterized-supertype
  (let [api (parse/parse-string "api.clj"
              "(ns api (:import [typespec.fixture GenericReturns]))
(defn strings {:t/sig '[(t/class java.util.Map String String) :-> int?]} [values] (count values))
(defn numbers {:t/sig '[(t/class java.util.Map String Integer) :-> int?]} [values] (count values))
(defn text-items {:t/sig '[(t/class Iterable String) :-> int?]} [items] (if (seq items) 1 0))
(defn numeric-items {:t/sig '[(t/class Iterable Integer) :-> int?]} [items] (if (seq items) 1 0))
(defn widened ^java.util.Map [] (GenericReturns/genericMap))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]) (:import [typespec.fixture GenericReturns]))
(a/strings (GenericReturns/genericMap))
(a/numbers (GenericReturns/genericMap))
(a/strings (java.util.HashMap.))
(a/strings (GenericReturns/products))
(a/strings (a/widened))
(a/text-items (GenericReturns/nullableTaggedList))
(a/numeric-items (GenericReturns/nullableTaggedList))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP210-01"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= #{:java-type-arguments} (:reasons (second issues))))))

(deftest x509-factories-narrow-certificate-results
  (let [api (parse/parse-string "api.clj"
              "(ns api (:import java.io.InputStream java.security.cert.CertificateFactory
                               java.security.cert.X509Certificate))
(defn factory ^CertificateFactory [] (CertificateFactory/getInstance \"X.509\"))
(defn certificates [^InputStream input] (.generateCertificates (factory) input))
(defn unknown-certificates [^String algorithm ^InputStream input]
  (.generateCertificates (CertificateFactory/getInstance algorithm) input))
(defn subject [^X509Certificate cert] (.getSubjectX500Principal cert))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]) (:import java.io.InputStream))
(defn first-subject [^InputStream input]
  (when-some [cert (first (a/certificates input))] (a/subject cert)))
(defn subjects [^InputStream input] (mapv a/subject (a/certificates input)))
(defn one [^InputStream input] (a/subject (.generateCertificate (a/factory) input)))
(defn unknown [^String algorithm ^InputStream input]
  (doseq [cert (a/unknown-certificates algorithm input)] (a/subject cert)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest covariant-java-elements-allow-only-nil-writes
  (let [result (checked "(mapv #(.length ^CharSequence %) (GenericReturns/wildcardLabels))
(.add (GenericReturns/wildcardLabels) \"not a captured element\")
(.add (GenericReturns/wildcardLabels) nil)
(.add (.listIterator (GenericReturns/wildcardLabels)) \"not a captured element\")")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[3 "TSP2345"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest java-wildcard-upper-bounds-preserve-nullability
  (let [result (checked "(subs (.get (GenericReturns/nullableWildcardLabels) 0) 0)
(subs (.get (GenericReturns/nonNullWildcardLabels) 0) 0)
(when-some [label (.get (GenericReturns/nullableWildcardLabels) 0)] (subs label 0))
(.add (GenericReturns/nonNullWildcardLabels) nil)
(.add (.listIterator (GenericReturns/nonNullWildcardLabels)) nil)
(.put (GenericReturns/nonNullWildcardEntries) \"key\" nil)
(doseq [entry (.entrySet (GenericReturns/nonNullWildcardEntries))]
  (.setValue ^java.util.Map$Entry entry nil))
(mapv #(subs % 0) (.values (GenericReturns/nonNullWildcardEntries)))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[2 "TSP2531"] [5 "TSP2531"] [6 "TSP2531"] [7 "TSP2531"] [9 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest java-wildcard-lower-bounds-constrain-writes-and-preserve-raw-reads
  (let [result (checked "(defn sink ^java.util.List [] (GenericReturns/textSink))
(.add (sink) \"valid\")
(.add (sink) 42)
(.set (sink) 0 nil)
(.add (.listIterator (sink)) 42)
(.add (GenericReturns/nullableTextSink) nil)
(.get (sink) 0)
(.put (GenericReturns/entrySink) \"key\" (StringBuilder. \"value\"))
(.put (GenericReturns/entrySink) 42 \"value\")
(.put (GenericReturns/entrySink) \"key\" 42)
(when-some [entry (first (.entrySet (GenericReturns/entrySink)))]
  (.setValue ^java.util.Map$Entry entry 42))
(.add (GenericReturns/nestedSink) [\"valid\"])
(.add (GenericReturns/nestedSink) [42])
(.add GenericReturns/TEXT_SINK 42)
(.add GenericReturns/TEXT_SINK nil)")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= "any?" (main/type-at result "interop.clj" 8 1)))
    (is (= [[4 "TSP2345"] [5 "TSP2531"] [6 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"]
            [13 "TSP2345"] [15 "TSP2345"] [16 "TSP2345"] [17 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest covariant-java-map-arguments-restrict-mutations-and-views
  (let [result (checked "(.put (GenericReturns/wildcardEntries) \"key\" \"bad\")
(.put (GenericReturns/wildcardEntries) \"key\" nil)
(.put (GenericReturns/wildcardEntries) 42 nil)
(when-some [v (.get (GenericReturns/wildcardEntries) \"key\")] (.length ^CharSequence v))
(when-some [entry (first (.entrySet (GenericReturns/wildcardEntries)))]
  (.setValue ^java.util.Map$Entry entry \"bad\"))
(.add (.values (GenericReturns/wildcardEntries)) \"bad\")")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[2 "TSP2345"] [4 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest arrays-as-list-retains-the-array-component-and-size
  (let [result (checked "(defn words [] (java.util.Arrays/asList (into-array String [\"one\"])))
(defn size {:t/sig '[:-> #{1}]} [] (count (words)))
(mapv #(if-some [text %] (subs text 0) \"\") (words))
(mapv inc (words))
(.set (words) 0 42)
(defn unsafe-store [^CharSequence/1 input] (.set (java.util.Arrays/asList input) 0 \"text\"))
(defn safe-store [^String/1 input] (.set (java.util.Arrays/asList input) 0 \"text\"))")
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics result))]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest generic-public-fields-use-the-receivers-type-arguments
  (let [result (checked "(subs (.-value (GenericReturns/textBox)) 0)
(inc (.value (GenericReturns/textBox)))
(.length ^String (. (GenericReturns/nullableBox) -value))
(when-some [text (.-value (GenericReturns/nullableBox))] (subs text 0))
(set! (.-value (GenericReturns/textBox)) \"new\")
(set! (.-value (GenericReturns/textBox)) 42)
(set! (.value (GenericReturns/textBox)) nil)
(set! (. (GenericReturns/nullableBox) -value) nil)
(mapv inc GenericReturns/LABELS)
(set! (.-history (GenericReturns/textBox)) (GenericReturns/integerValues))")]
    (is (= [[3 "TSP2345"] [4 "TSP2531"] [7 "TSP2345"] [8 "TSP2531"] [10 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest reflected-class-names-and-assignability-use-known-class-objects
  (let [result (checked "(Class/.getCanonicalName java.util.Map$Entry)
(.getSimpleName (Class/.arrayType java.util.Map$Entry))
(.getTypeName (.arrayType Integer/TYPE))
(.getCanonicalName (Class/forName \"typespec.fixture.GenericReturns$1\"))
(.getSimpleName (Class/forName \"typespec.fixture.GenericReturns$1\"))
(Class/.isAssignableFrom CharSequence String)
(Class/.isAssignableFrom String CharSequence)
(.isAssignableFrom Integer/TYPE Long/TYPE)
(Class/.isAssignableFrom Object (Class/forName \"[I\"))
(defn canonical [^Class token] (when token (subs (.getCanonicalName token) 0)))
(Class/.isAssignableFrom String nil)")
        issues (:diagnostics result)]
    (is (= ["\"java.util.Map.Entry\"" "\"Entry[]\"" "\"int[]\"" "nil?" "\"\""
            "true" "false" "false" "true"]
           (mapv #(main/type-at result "interop.clj" % 1) (range 2 11))))
    (is (= [[11 "TSP2531"] [12 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest wildcard-public-fields-check-replacement-and-element-writes
  (let [result (checked "(.length ^CharSequence (.get GenericReturns/boundedLabels 0))
(inc (.get GenericReturns/boundedLabels 0))
(.add GenericReturns/boundedLabels \"unsafe\")
(.add GenericReturns/boundedLabels nil)
(set! GenericReturns/boundedLabels (GenericReturns/nonNullWildcardLabels))
(set! GenericReturns/boundedLabels (GenericReturns/integerValues))
(set! GenericReturns/boundedLabels (GenericReturns/nullableWildcardLabels))
(set! GenericReturns/boundedLabels \"wrong receiver\")
(set! GenericReturns/boundedLabels nil)")
        issues (:diagnostics result)]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [5 "TSP2531"] [7 "TSP2345"] [8 "TSP2345"]
            [9 "TSP2345"] [10 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest java-sequence-adapters-read-generic-element-classes
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util.jar JarFile JarEntry] [java.util.zip ZipFile ZipEntry]
           [java.net URL] [java.nio.file Path]))
(defn jar-entries [^JarFile jar] (.entries jar))
(defn zip-entries [^ZipFile zip] (.entries zip))
(defn resources [^ClassLoader loader] (.getResources loader \"clojure/core.clj\"))
(defn path-parts [^Path path] (.iterator path))
(s/fdef jar-name :args (s/cat :entry (partial instance? JarEntry)) :ret string?)
(defn jar-name [^JarEntry entry] (.getName entry))
(s/fdef zip-name :args (s/cat :entry (partial instance? ZipEntry)) :ret string?)
(defn zip-name [^ZipEntry entry] (.getName entry))
(s/fdef resource-name :args (s/cat :url (partial instance? URL)) :ret string?)
(defn resource-name [^URL url] (.getPath url))
(s/fdef path-name :args (s/cat :path (partial instance? Path)) :ret string?)
(defn path-name [path] (str path))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a])
  (:import [java.util.jar JarFile] [java.util.zip ZipFile] [java.util Enumeration] [java.nio.file Path]))
(defn jar-names [^JarFile jar] (mapv a/jar-name (enumeration-seq (a/jar-entries jar))))
(defn zip-names [^ZipFile zip] (mapv a/zip-name (enumeration-seq (a/zip-entries zip))))
(defn resource-names [^ClassLoader loader] (mapv a/resource-name (enumeration-seq (a/resources loader))))
(defn path-names [^Path path] (mapv a/path-name (iterator-seq (a/path-parts path))))
(defn bad-jar [^JarFile jar] (mapv inc (enumeration-seq (a/jar-entries jar))))
(defn bad-zip [^ZipFile zip] (mapv a/jar-name (enumeration-seq (a/zip-entries zip))))
(defn opaque [^Enumeration values] (mapv a/resource-name (enumeration-seq values)))
(defn choices [choose? ^JarFile jar ^ClassLoader loader]
  (mapv a/jar-name (enumeration-seq (if choose? (a/jar-entries jar) (a/resources loader)))))
(defn changing [^JarFile jar ^ClassLoader loader]
  (let [values (atom (a/jar-entries jar))]
    (reset! values (a/resources loader))
    (mapv a/jar-name (enumeration-seq @values))))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP210-01"] [11 "TSP210-01"] [15 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))
    (is (re-find #"java\.util\.zip\.ZipEntry" (:message (second issues)))))
  (is (= builder (:element-class (first (java/methods-named builder "values" false)))))
  (is (= "java.util.List"
         (:element-class (first (java/methods-named (str owner "$NamedList") "values" false)))))
  (is (nil? (:element-class (first (java/methods-named (str owner "$RawList") "values" false))))))

(deftest direct-java-iteration-keeps-the-reflected-element-class
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s])
  (:import [java.util.jar JarFile JarEntry] [java.util.zip ZipFile] [java.nio.file Path]))
(defn entries [^JarFile jar] (.entries jar))
(defn zip-entries [^ZipFile zip] (.entries zip))
(defn parts [^Path path] (.iterator path))
(s/fdef jar-name :args (s/cat :entry (partial instance? JarEntry)) :ret string?)
(defn jar-name [^JarEntry entry] (.getName entry))
(s/fdef path-name :args (s/cat :entry (partial instance? Path)) :ret string?)
(defn path-name [path] (str path))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a])
  (:import [java.util.jar JarFile] [java.util.zip ZipFile]
           [java.util Enumeration Iterator] [java.nio.file Path]))
(defn jar-good [^JarFile jar] (a/jar-name (.nextElement (a/entries jar))))
(defn zip-bad [^ZipFile zip] (a/jar-name (.nextElement (a/zip-entries zip))))
(defn path-good [^Path path] (a/path-name (Iterator/.next (a/parts path))))
(defn path-bad [^Path path] (inc (.next (a/parts path))))
(defn raw [^Enumeration entries] (.nextElement entries))
(defn arity [^JarFile jar] (.nextElement (a/entries jar) 12))
(defn qualified-bad [^Path path] (inc (Iterator/.next (a/parts path))))")
        result (check/check-files [client api] {})
        issues (:diagnostics result)
        errors (filter #(= :error (:severity %)) issues)]
    (is (= [[5 "TSP2345"] [7 "TSP2345"] [9 "TSP2554"] [10 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))
    (is (re-find #"java\.util\.zip\.ZipEntry" (:message (first errors))))
    (is (= "any?" (main/type-at result "client.clj" 8 34)))))

(deftest documented-jdbc-methods-return-non-null-resources
  (let [file (parse/parse-string "queries.clj" "(ns queries)
(defn parameter-query [^javax.sql.DataSource source]
  (when source
    (with-open [conn (.getConnection source)
                stmt (.prepareStatement conn \"SELECT 1\")
                rows (.executeQuery stmt)]
      (.getInt rows (int 1)))))
(defn direct-query [^java.sql.Connection conn]
  (when conn
    (with-open [stmt (.createStatement conn) rows (.executeQuery stmt \"SELECT 1\")]
      (.next rows))))
(defn nullable-resources [^java.sql.Statement stmt ^java.sql.Driver driver]
  (when stmt (.next (.getResultSet stmt)))
  (when driver (.close (.connect driver \"jdbc:unknown\" (java.util.Properties.)))))")
        errors (filter #(= :error (:severity %)) (:diagnostics (check/check-files [file] {:strict-nil true})))]
    (is (= [[13 "TSP2531"] [14 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str errors))))

(deftest successful-java-dereferences-cross-branch-and-loop-entry
  (let [file (parse/parse-string "flow.clj" "(ns flow)
(defn comparison [^String text]
  (if (= 1 (.length text)) (.trim text) (.strip text)))
(defn short-circuit [flag ^String text]
  (if (and flag (= 1 (.length text)))
    (.trim text)
    (.strip text)))
(defn either [flag ^String text]
  (if (or flag (= 1 (.length text)))
    (.trim text)
    (.strip text)))
(defn same-argument [^String text]
  (and (= 1 (.length text)) (= 0 (.indexOf text \"x\"))))
(defn case-result [^String text]
  (case (int (.length text)) 0 (.trim text) (.strip text)))
(defn loop-entry [^String text]
  (loop [n (.length text)] (if (pos? n) (recur (dec n)) (.trim text))))
(defn loop-shadow [^String text]
  (loop [n (.length text) text (if (zero? n) nil text)] (.trim text)))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [3 5 7 9 10 13 15 17 19 19]
           (mapv (comp :row :pos) (filter #(= "TSP2531" (:code %)) issues)))
        (pr-str issues))))

(definterface SourcePriorityContract
  (^int version [])
  (^int loadedOnly []))

(deftest source-interface-overrides-a-classfile-with-the-same-jvm-name
  (let [provider (parse/parse-string "provider.clj" "(ns typespec.java-generic-return-test)
(definterface SourcePriorityContract (^String version []))")
        consumer (parse/parse-string "consumer.clj" "(ns consumer
  (:import [typespec.java_generic_return_test SourcePriorityContract]))
(defn as-text [^SourcePriorityContract input] (subs (.version input) 0))
(defn as-number [^SourcePriorityContract input] (inc (.version input)))
(defn old-method [^SourcePriorityContract input] (.loadedOnly input))
(defn implementation [] (reify SourcePriorityContract (version [_] \"current\")))")
        diagnostics (:diagnostics (check/check-files [provider consumer] {}))
        errors (filter #(= :error (:severity %)) diagnostics)]
    (is (= Integer/TYPE (.getReturnType (.getMethod SourcePriorityContract "version" (make-array Class 0)))))
    (is (= [[4 "TSP2345"] [5 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str diagnostics))))

(deftest unescaped-reflection-arrays-retain-initial-element-presence
  (let [file (parse/parse-string "reflect-array.clj" "(ns reflect-array)
(defn readers [^Class cls]
  (when cls
    (let [ctors (.getConstructors cls)
          size (count ctors)]
      (loop [i 0]
        (when (< i size)
          (.getParameterTypes ^java.lang.reflect.Constructor (aget ctors i))
          (recur (inc i)))))))
(defn observes-mutation [^Class cls]
  (when cls
    (let [ctors (.getConstructors cls)]
      (when ctors
        (aset ctors 0 nil)
        (.getParameterTypes ^java.lang.reflect.Constructor (aget ctors 0))))))
(defn observes-shadowing [^Class cls]
  (when cls
    (let [ctors (.getConstructors cls) aget (constantly nil)]
      (.getParameterTypes ^java.lang.reflect.Constructor (aget ctors 0)))))
(defn rejects-index [^Class cls]
  (when cls
    (let [ctors (.getConstructors cls)]
      (.getParameterTypes ^java.lang.reflect.Constructor (aget ctors -1)))))
(defn observes-mutation-through-shadowed-reader [^Class cls]
  (when cls
    (let [ctors (.getConstructors cls)]
      (when ctors
        (let [aget (fn [^objects a i] (aset a i nil))]
          (aget ctors 0))
        (.getParameterTypes ^java.lang.reflect.Constructor (aget ctors 0))))))
(defn observes-escape [^Class cls f]
  (when cls
    (let [ctors (.getConstructors cls)]
      (when ctors
        (f ctors)
        (.getParameterTypes ^java.lang.reflect.Constructor (aget ctors 0))))))
(defmacro clear-through [read]
  (let [[_ array i] read] (list 'clojure.core/aset array i nil)))
(defn observes-mutation-through-macro [^Class cls]
  (when cls
    (let [ctors (.getConstructors cls)]
      (when ctors
        (clear-through (aget ctors 0))
        (.getParameterTypes ^java.lang.reflect.Constructor (aget ctors 0))))))")
        errors (filter #(= :error (:severity %)) (:diagnostics (check/check-files [file] {:strict-nil true})))]
    (is (= [[15 "TSP2531"] [19 "TSP2531"] [23 "TSP330-02"] [30 "TSP2531"] [36 "TSP2531"] [44 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str errors))))

(deftest class-and-method-reflection-retain-documented-nonnull-results
  (let [file (parse/parse-string "reflection.clj" "(ns reflection)
(defn inspect [^Class cls ^java.lang.reflect.Method method]
  (when (and cls method)
    [(.length (.getName (.getMethod cls \"toString\" (make-array Class 0))))
     (.length (.getName (.getReturnType method)))
     (.length (.getName (.getDeclaringClass method)))
     (.length (.getName method))]))
(defn optional [^Class cls]
  (when cls
    (.getName (.getSuperclass cls))
    (alength (.getEnumConstants cls))))")
        errors (filter #(= :error (:severity %)) (:diagnostics (check/check-files [file] {:strict-nil true})))]
    (is (= [[10 "TSP2531"] [11 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str errors))))

(deftest jdbc-metadata-and-generated-keys-have-resource-results
  (let [file (parse/parse-string "metadata.clj" "(ns metadata)
(defn count-table-columns [^java.sql.DatabaseMetaData meta]
  (when meta
    (with-open [rows (.getTables meta nil nil \"ACCOUNTS\" nil)]
      (.getColumnCount (.getMetaData rows)))))
(defn generated [^java.sql.Statement stmt]
  (when stmt (with-open [rs (.getGeneratedKeys stmt)] (.next rs))))
(defn optional-current [^java.sql.Statement stmt]
  (when stmt (.next (.getResultSet stmt))))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[9 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest jdbc-labels-and-owning-connections-are-nonnull
  (let [file (parse/parse-string "labels.clj" "(ns labels)
(defn label [^java.sql.ResultSetMetaData metadata]
  (when metadata
    (keyword (.getTableName metadata (int 1)) (.getColumnLabel metadata (int 1)))))
(defn owning-connection [^java.sql.Statement stmt ^java.sql.DatabaseMetaData db]
  (when (and stmt db)
    [(.isClosed (.getConnection stmt)) (.isClosed (.getConnection db))]))
(defn optional [^java.sql.ResultSet result]
  (when result (.getConnection (.getStatement result))))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[9 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest a-narrower-jvm-tag-preserves-proven-presence
  (let [file (parse/parse-string "narrow-hints.clj" "(ns narrow-hints)
(defn present [^CharSequence x]
  (when x (.length ^String x)))
(defn unchecked [^CharSequence x]
  (.length ^String x))
(defn numeric [^java.sql.ResultSet rows value]
  (when (and rows (number? value))
    (let [^Integer i (inc value)] (.getObject rows i))))
(defn incompatible [^CharSequence x]
  (when x (.intValue ^Integer x)))")
        errors (filter #(= :error (:severity %)) (:diagnostics (check/check-files [file] {:strict-nil true})))]
    (is (= [[5 "TSP2531"] [10 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) errors))
        (pr-str errors))))

(deftest stable-hinted-literal-vars-retain-non-nullness
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(def ^String title \"Sample Database\")
(def ^String absent nil)
(def ^String replaced \"original\")
(defn replace-root [] (alter-var-root #'replaced (constantly nil)))")
        consumer (parse/parse-string "consumer.clj" "(ns consumer (:require [provider :as p]))
(.length p/title)
(.length p/absent)
(.length p/replaced)")
        issues (:diagnostics (check/check-files [provider consumer] {:strict-nil true}))]
    (is (= [[3 "TSP2531"] [4 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest immutable-entries-preserve-keys-and-values-across-clojure-and-java
  (let [r (checked "(key (clojure.lang.MapEntry/create :x 1))
(val (clojure.lang.MapEntry. :x 1))
(map-entry? (clojure.lang.MapEntry/create nil nil))
(key (java.util.AbstractMap$SimpleImmutableEntry. nil :v))
(val (java.util.AbstractMap$SimpleImmutableEntry. :k nil))
(.getKey (clojure.lang.MapEntry/create :x 1))
(.getValue (clojure.lang.MapEntry. :x 1))
(.getValue (java.util.AbstractMap$SimpleImmutableEntry. :x 1))
(.getValue (find {:x 42} :x))
(nth (clojure.lang.MapEntry/create :k 7) 1)
(inc (val (clojure.lang.MapEntry/create :x :bad)))
(.setValue (java.util.AbstractMap$SimpleImmutableEntry. :x 1) 2)
(.setValue (clojure.lang.MapEntry/create :x 1) 2)
(.setValue (java.util.AbstractMap$SimpleEntry. :x 1) 2)
(let [e (java.util.AbstractMap$SimpleEntry. :a 1)] (.setValue e :x) (val e))"
                   {:strict-nil true})
        issues (remove #(= "TSP7023" (:code %)) (:diagnostics r))]
    (is (= [":x" "1" "true" "nil?" "nil?" ":x" "1" "1" "42" "7"]
           (mapv #(main/type-at r "interop.clj" % 1) (range 2 12))))
    (is (= [[12 "TSP2345"] [13 "TSP2345"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (thrown? UnsupportedOperationException (.setValue (clojure.lang.MapEntry/create :x 1) 2)))
  (is (= :x (let [e (java.util.AbstractMap$SimpleEntry. :a 1)] (.setValue e :x) (val e)))))

(deftest map-of-entries-requires-non-null-fields-even-when-entry-construction-allows-nil
  (let [r (checked "(get (java.util.Map/ofEntries (into-array java.util.Map$Entry [(clojure.lang.MapEntry/create :a 3)])) :a)
(java.util.Map/ofEntries (into-array java.util.Map$Entry [(clojure.lang.MapEntry/create :a nil)]))
(java.util.Map/ofEntries (into-array java.util.Map$Entry [(java.util.AbstractMap$SimpleImmutableEntry. nil :v)]))
(get (java.util.Map/ofEntries (into-array java.util.Map$Entry [(find {:a 1} :a)])) :a)
(key (java.util.AbstractMap$SimpleImmutableEntry. (java.util.Map/entry :x 1)))
(val (java.util.AbstractMap$SimpleImmutableEntry. (clojure.lang.MapEntry/create nil 12)))"
                   {:strict-nil true})]
    (is (= ["3" "t/never" "t/never" "1" ":x" "12"]
           (mapv #(main/type-at r "interop.clj" % 1) (range 2 8))))
    (is (= [[3 "TSP2531"] [4 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))
