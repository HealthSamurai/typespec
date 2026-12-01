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
          typed (assoc raw :java-map-classes ["java.lang.String" "java.lang.String"])]
      (is (= raw (t/union typed raw))))))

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
            ["client.clj" 7 "TSP210-01"] ["client.clj" 9 "TSP210-01"]]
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
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 4 "TSP210-01"]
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
