(ns typespec.java-fields-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is use-fixtures]]
            [typespec.check :as check]
            [typespec.java :as java]
            [typespec.main :as main]
            [typespec.parse :as parse])
  (:import [java.net URL URLClassLoader]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [javax.tools ToolProvider]))

(deftest static-field-types-are-used-at-call-sites
  (let [source "(ns fields (:require [clojure.string :as str]) (:import [java.nio.charset StandardCharsets] [java.util Locale]))
Integer/MAX_VALUE
Math/PI
(Math/PI)
(StandardCharsets/UTF_8)
(.getDisplayName Locale/ROOT)
(.missingMember Locale/ROOT)
(inc StandardCharsets/UTF_8)
(String. (byte-array [65]) StandardCharsets/UTF_8)
(into-array Integer [Integer/MAX_VALUE])
(into-array Long [Integer/MAX_VALUE])
(java.awt.Point/x)
(defn method-value [] Math/abs)
Integer/TYPE
(str/replace \"dir/file\" \\/ java.io.File/separatorChar)"
        result (check/check-files [(parse/parse-string "fields.clj" source)] {})]
    (is (= [[7 2 "TSP2339"] [8 6 "TSP2345"] [11 19 "TSP2345"] [12 2 "TSP2339"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["int" "double" "double" "java.nio.charset.Charset" "String" "string?"
            "[Ljava.lang.Integer;" "Class" "string?"]
           (mapv #(main/type-at result "fields.clj" % 1) [2 3 4 5 6 9 10 14 15])))))

(deftest conditional-bindings-retain-proven-compiler-classes
  (let [source "(ns bindings (:import [java.io File] [java.net URL MalformedURLException]))
(defn ^String label [x] (str x))
(when-let [v (label 1)] (.length v))
(if-some [v ^File (identity (File. \"x\"))] (.getName v))
(try (URL. \"bad\")
     (catch MalformedURLException e
       (if-let [m (.getMessage e)] (.length m))))
(when-some [v (identity (File. \"x\"))] (.getName v))
(when-let [v (label 1)] (.nonexistent v))"
        result (check/check-files [(parse/parse-string "bindings.clj" source)] {})
        issues (:diagnostics result)]
    (is (= [[8 "TSP7023"] [9 "TSP2339"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest standard-io-contracts-preserve-result-classes
  (let [source "(ns files (:require [clojure.java.io :as io :refer [file]]))
(file nil)
(file \"folder\")
(file \"folder\" \"child\" \"leaf\")
(let [parent (file nil \"relative\")] (.getName parent))
(let [child (file \"root\" \"child\")]
  (loop [dir (.getParentFile child)]
    (when dir (.getName dir) (recur (.getParentFile dir)))))
(when-let [url (io/resource \"value\")] (.getPath url))
(.getPath (io/resource \"absent\"))
(file)
(io/resource 5)"
        result (check/check-files [(parse/parse-string "io.clj" source)] {:strict-nil true})
        issues (:diagnostics result)]
    (is (= ["nil?" "java.io.File" "java.io.File"]
           (mapv #(main/type-at result "io.clj" % 1) [2 3 4])))
    (is (= [[10 "TSP2531"] [11 "TSP2554"] [12 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest instance-fields-check-the-receiver-and-return-the-declared-type
  (let [source "(ns fields (:import [java.awt Point] [java.io File]))
(.-x (Point. 1 2))
(.x (Point. 1 2))
(inc (.-x (Point. 1 2)))
(alength (.-x (Point. 1 2)))
(.-missing (Point.))
(.-separator (File. \"x\"))
(.-separator File)
(.-x Point)
(.-x nil)
(.-x (Point.) 0)
(.-x)
(.-x (java.awt.Rectangle. 1 2 3 4))
(let [Point (Point.)] (.-x Point))
(defn dynamic-field [target] (.-x target))"
        result (check/check-files [(parse/parse-string "fields.clj" source)] {})]
    (is (= [[5 10 "TSP2345"] [6 2 "TSP2339"] [7 2 "TSP2339"] [8 2 "TSP2339"]
            [9 2 "TSP2339"] [10 6 "TSP2531"] [11 1 "TSP2554"] [12 1 "TSP2554"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["int" "int" "int" "int"]
           (mapv #(main/type-at result "fields.clj" % 1) [2 3 13 14])))))

(deftest instance-field-receivers-respect-strict-nil-and-guards
  (let [source "(ns fields (:import java.awt.Point))
(defn unchecked [^Point p] (.-x p))
(defn guarded [^Point p] (when (some? p) (.-x p)))"
        result (check/check-files [(parse/parse-string "fields.clj" source)] {:strict-nil true})]
    (is (= [[2 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest instance-field-types-cross-namespace-contracts
  (let [files [(parse/parse-string
                "provider.clj"
                "(ns provider (:require [clojure.spec.alpha :as s]) (:import java.awt.Point))
(s/fdef point :args (s/cat) :ret #(instance? Point %))
(defn point [] (Point. 1 2))")
               (parse/parse-string
                "consumer.clj"
                "(ns consumer (:require [provider :as p]))
(inc (.-x (p/point)))
(alength (.-x (p/point)))")]
        result (check/check-files files {})]
    (is (= [["consumer.clj" 3 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest reference-fields-are-platform-types
  (let [source "(ns fields (:import java.nio.charset.StandardCharsets))
(.name StandardCharsets/UTF_8)"
        result (check/check-files [(parse/parse-string "fields.clj" source)] {:strict-nil true})]
    (is (= ["TSP2531"] (mapv :code (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest static-field-types-cross-namespace-contracts
  (let [files [(parse/parse-string
                "provider.clj"
                "(ns provider (:require [clojure.spec.alpha :as s])
                  (:import [java.nio.charset Charset StandardCharsets]))
(s/fdef charset :args (s/cat) :ret #(instance? Charset %))
(defn charset [] StandardCharsets/UTF_8)")
               (parse/parse-string
                "consumer.clj"
                "(ns consumer (:require [provider :as p]))
(String. (byte-array [65]) (p/charset))
(inc (p/charset))")]
        result (check/check-files files {})]
    (is (= [["consumer.clj" 3 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(use-fixtures :once
  (fn [tests]
    (let [root (.toFile (Files/createTempDirectory "typespec-fields-" (make-array FileAttribute 0)))
          compiler (ToolProvider/getSystemJavaCompiler)
          source "test/fixtures/java/typespec/fixture/StaticFields.java"
          thread (Thread/currentThread)
          original (.getContextClassLoader thread)]
      (try
        (when-not (zero? (.run compiler nil nil nil (into-array String ["-d" (str root) source])))
          (throw (ex-info "Could not compile Java field fixture" {:source source})))
        (with-open [loader (URLClassLoader. (into-array URL [(.toURL (.toURI root))]) original)]
          (.setContextClassLoader thread loader)
          (try (tests)
               (finally (.setContextClassLoader thread original))))
        (finally
          (doseq [file (reverse (file-seq root))]
            (io/delete-file file true)))))))

(defn- with-class-fixture [relative-path source prepare test]
  (let [root (.toFile (Files/createTempDirectory "typespec-class-contract-" (make-array FileAttribute 0)))
        file (io/file root relative-path)
        thread (Thread/currentThread)
        parent (.getContextClassLoader thread)]
    (try
      (io/make-parents file)
      (spit file source)
      (when-not (zero? (.run (ToolProvider/getSystemJavaCompiler)
                            nil nil nil (into-array String ["-d" (str root) (str file)])))
        (throw (ex-info "Could not compile JVM contract fixture" {:source relative-path})))
      (prepare root)
      (with-open [loader (URLClassLoader. (into-array URL [(.toURL (.toURI root))]) parent)]
        (.setContextClassLoader thread loader)
        (try (test)
             (finally (.setContextClassLoader thread parent))))
      (finally
        (doseq [item (reverse (file-seq root))]
          (io/delete-file item true))))))

(deftest jvm-contracts-follow-the-current-loader-and-keep-erased-descriptors
  (let [name "typespec.loaderfixture.Marker"
        file (parse/parse-string "loader.clj"
                                "(ns loader (:import typespec.loaderfixture.Marker))\n(Marker/token)")
        run (fn [java-type initializer]
              (with-class-fixture
                "typespec/loaderfixture/Marker.java"
                (str "package typespec.loaderfixture; public class Marker { public " java-type " value;"
                     " public static " java-type " token() { return " initializer "; }}")
                identity
                (fn []
                  (let [method (first (java/methods-named name "token" true))
                        field (java/field-info name "value" false)
                        result (check/check-files [file] {})]
                    {:method (:descriptor method)
                     :field (:descriptor field)
                     :owner (get-in method [:origin :class])
                     :source (get-in method [:origin :code-source])
                     :type (main/type-at result "loader.clj" 2 1)}))))]
    (is (= :class-not-found (:reason (java/class-contract-info name))))
    (let [first (run "String" "\"ok\"")
          second (run "int" "42")]
      (is (= ["()Ljava/lang/String;" "Ljava/lang/String;" name "String"]
             ((juxt :method :field :owner :type) first)))
      (is (= ["()I" "I" name "int"]
             ((juxt :method :field :owner :type) second)))
      (is (every? string? [(:source first) (:source second)]))
      (is (not= (:source first) (:source second))))))

(deftest missing-and-unreadable-jvm-contracts-have-distinct-reasons
  (with-class-fixture
    "typespec/unlinked/Host.java"
    "package typespec.unlinked; public class Host {
       public static Dependency field;
       public Host(Dependency dependency) {}
       public static Dependency method() { return null; }
     } class Dependency {}"
    (fn [root]
      (io/delete-file (io/file root "typespec/unlinked/Dependency.class"))
      (spit (io/file root "typespec/unlinked/Broken.class") "invalid class bytes"))
    (fn []
      (let [file (parse/parse-string "unlinked.clj" "(ns unlinked (:import [typespec.unlinked Host Missing Broken]))
(Host/method)
(Host. nil)
(. Host -field)
(Missing/method)
(Broken/method)")
            opts {:levels {'TSP510-01 :warning 'TSP510-02 :warning} ::check/coverage true}
            result (check/check-files [file] opts)
            issues (:diagnostics result)]
        (is (= ["TSP510-01" "TSP510-01" "TSP510-01" "TSP510-01" "TSP510-02"] (mapv :code issues))
            (pr-str issues))
        (is (= [#{:class-dependency-not-found} #{:class-dependency-not-found} #{:class-dependency-not-found}
                #{:class-not-found} #{:class-format}]
               (mapv :reasons issues)))
        (is (= (repeat 5 "t/unknown") (map #(main/type-at result "unlinked.clj" % 1) (range 2 7))))))))

(deftest direct-reference-overloads-use-compiler-types
  (with-class-fixture
    "typespec/overloadfixture/Probe.java"
    "package typespec.overloadfixture;
     import java.io.Serializable;
     public class Probe {
       public static Number choose(Object x) { return 0; }
       public static Integer choose(CharSequence x) { return 1; }
       public static Long choose(String x) { return 2L; }
       public static Integer ambiguous(CharSequence x) { return 1; }
       public static Long ambiguous(Serializable x) { return 2L; }
       public static Integer unrelated(String x) { return 1; }
       public static Long unrelated(StringBuilder x) { return 2L; }
       public static Integer tied(CharSequence x) { return 1; }
       public static Long tied(Serializable x) { return 2L; }
       public static String tied(Object x) { return \"fallback\"; }
       public static Long number(long x) { return 1L; }
       public static Integer number(int x) { return 2; }
       public static String number(Object x) { return \"boxed\"; }
       public Long inst(String x) { return 2L; }
       public Number inst(Object x) { return 0; }
     }"
    identity
    (fn []
      (let [file (parse/parse-string "overloads.clj" "(ns overloads (:import typespec.overloadfixture.Probe))
(Probe/choose \"text\")
(Probe/choose nil)
(let [x (identity \"text\")] (Probe/choose ^Object x))
(Probe/ambiguous \"text\")
(Probe/unrelated nil)
(^[CharSequence] Probe/ambiguous \"text\")
(.inst (Probe.) \"text\")
(defn reflective [p] (when (instance? Probe p) (.inst p \"text\")))
(Probe/tied \"text\")
(Probe/number 1)
(Probe/number Integer/MAX_VALUE)")
            result (check/check-files [file] {})
            issues (:diagnostics result)]
        (is (= ["Long" "Long" "Number" "t/unknown" "t/unknown" "Integer" "Long" "t/unknown" "Long" "Integer"]
               (mapv #(main/type-at result "overloads.clj" % 1) [2 3 4 5 6 7 8 10 11 12])))
        (is (= [[5 "TSP7022"] [6 "TSP7022"] [9 "TSP7023"] [10 "TSP7022"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= ["review"] (mapv :risk (:fixes (first (filter #(= "TSP7023" (:code %)) issues))))))
        (is (= ["(Ljava/io/Serializable;)Ljava/lang/Long;" "(Ljava/lang/CharSequence;)Ljava/lang/Integer;"]
               (mapv :descriptor (:jvm-candidates (main/diag->json (first issues))))))))))

(deftest field-metadata-keeps-method-lookup-and-does-not-initialize-the-class
  (let [file (parse/parse-string
              "fixture.clj"
              "(ns example (:import [typespec.fixture StaticFields StaticFields$Members]))
StaticFields/number
(StaticFields/number)
StaticFields/text
(StaticFields/text)
(StaticFields/text 1)
StaticFields/labels
(aset StaticFields/labels 0 42)
(.-size (StaticFields$Members.))
(.size (StaticFields$Members.))
(.alt (StaticFields$Members.))
(.alt (StaticFields$Members.) 1)
(.-labels (StaticFields$Members.))
(aset (.-labels (StaticFields$Members.)) 0 42)")
        result (check/check-files [file] {})]
    (is (= ["int" "String" "String" "int" "[Ljava.lang.String;"
            "int" "String" "int" "String" "[Ljava.lang.String;"]
           (mapv #(main/type-at result "fixture.clj" % 1) [2 3 4 6 7 9 10 11 12 13])))
    (is (= [[5 "TSP2554"] [8 "TSP2345"] [14 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest set!-validates-public-jvm-fields-and-preserves-the-value
  (let [file (parse/parse-string
              "writes.clj"
              "(ns writes (:import java.awt.Point [typespec.fixture StaticFields StaticFields$Members]))
(let [p (Point.)] (set! (.-x p) 1.5))
(let [p (Point.)] (set! (.x p) 42))
(let [p (Point.)] (set! (. p -x) 43))
(let [p (Point.)] (set! (.-x p) \"bad\"))
(let [p (Point.)] (set! (.-x p) nil))
(let [p (Point.)] (set! (.-x p) \\a))
(set! StaticFields$Members/total 1.5)
(set! (. StaticFields$Members -total) 2)
(set! (. StaticFields$Members total) 3)
(set! StaticFields/number 4)
(let [f (StaticFields$Members.)] (set! (.-fixed f) nil))
(let [f (StaticFields$Members.)] (set! (.-text f) nil))
(let [f (StaticFields$Members.)] (set! (.-text f) 42))
(let [f (StaticFields$Members.)] (set! (.-initial f) \\a))
(let [f (StaticFields$Members.)] (set! (.-initial f) 65))
(let [f (StaticFields$Members.)] (set! (.-enabled f) true))
(let [f (StaticFields$Members.)] (set! (.-enabled f) :truthy))
(let [f (StaticFields$Members.)] (set! (.-boxed f) 42))
(let [f (StaticFields$Members.)] (set! (.-boxed f) (int 42)))
(let [f (StaticFields$Members.)] (set! (.size f) 1))
(let [f (StaticFields$Members.)] (set! (.-size f) 1))
(set! (.-missing (Point.)) 1)
(set! (.-x nil) 1)
(binding [*warn-on-reflection* false] (set! *warn-on-reflection* true))
(set! StaticFields$Members/total)")
        result (check/check-files [file] {})]
    (is (= (into (mapv #(vector % "TSP2345") [5 6 7 11 12 14 16 18 20 21])
                 [[23 "TSP2339"] [24 "TSP2531"] [26 "TSP2554"]])
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["1.5" "42" "43" "1.5" "2" "3" "nil?" "true" "42" "1"]
           (mapv #(main/type-at result "writes.clj" % 1) [2 3 4 8 9 10 13 17 19 22])))))

(deftest field-assignment-checks-a-receiver-from-another-namespace
  (let [files [(parse/parse-string
                "provider.clj"
                "(ns provider (:require [clojure.spec.alpha :as s]) (:import java.awt.Point))
(s/fdef point :args (s/cat) :ret #(instance? Point %))
(defn point [] (Point. 1 2))")
               (parse/parse-string
                "consumer.clj"
                "(ns consumer (:require [provider :as p]))
(set! (.-x (p/point)) 2.5)
(set! (.-x (p/point)) \"bad\")")]
        result (check/check-files files {})]
    (is (= [["consumer.clj" 3 23 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "2.5" (main/type-at result "consumer.clj" 2 1)))))

(deftest full-dot-resolves-fields-and-methods-by-syntax
  (let [file (parse/parse-string
              "dot.clj"
              "(ns dot-test (:import java.awt.Point [typespec.fixture StaticFields StaticFields$Members]))
(. Integer parseInt \"42\")
(. Integer (parseInt \"42\"))
(. Math PI)
(. Math -PI)
(. Math (PI))
(. Math (-PI))
(. Math -PI 2)
(. Integer parseInt :bad)
(. Integer (parseInt :bad))
(. (Point. 3 4) x)
(. (Point. 3 4) (x))
(. (Point. 3 4) -x)
(. (Point. 3 4) (translate \"bad\" 2))
(. (StaticFields$Members.) size)
(. (StaticFields$Members.) -size)
(. (StaticFields$Members.) (size))
(. (StaticFields$Members.) alt)
(. (StaticFields$Members.) (alt))
(. StaticFields$Members total)
(. StaticFields$Members (total))
(. StaticFields number)
(. StaticFields -number)
(let [Integer (Point.)] (. Integer parseInt \"5\"))
(let [Math (Point.)] (set! (. Math -x) 1))
(. Integer (parseInt \"42\") (inc \"ignored\"))
(. (Point.) \"x\")
(. (Point.))
(. (Point.) ())")
        result (check/check-files [file] {})]
    (is (= [[6 "TSP2339"] [7 "TSP2339"] [8 "TSP2339"] [9 "TSP2345"] [10 "TSP2345"]
            [12 "TSP2339"] [14 "TSP2345"] [19 "TSP2554"] [21 "TSP2554"] [25 "TSP2339"]
            [27 "TSP2345"] [28 "TSP2554"] [29 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["int" "int" "double" "double" "int" "int" "String" "int"
            "String" "int" "int" "String" "int" "int" "int"]
           (mapv #(main/type-at result "dot.clj" % 1) [2 3 4 5 11 13 15 16 17 18 20 22 23 24 26])))))

(deftest full-dot-consumes-spec-and-hints-across-namespaces
  (let [files [(parse/parse-string
                "provider.clj"
                "(ns provider (:require [clojure.spec.alpha :as s]) (:import java.awt.Point))
(s/fdef point :args (s/cat) :ret #(instance? Point %))
(defn point ^Point [] (Point. 1 2))")
               (parse/parse-string
                "consumer.clj"
                "(ns consumer (:require [provider :as p]))
(. (p/point) (translate 1 2))
(. (p/point) -x)
(. (p/point) (translate \"bad\" 2))
(alength (. (p/point) -x))")]
        result (check/check-files files {})]
    (is (= [["consumer.clj" 4 25 "TSP2345"] ["consumer.clj" 5 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "int" (main/type-at result "consumer.clj" 3 1)))))
