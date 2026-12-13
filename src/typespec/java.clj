(ns typespec.java
  "Java members, read by reflection from classes that are loaded but never initialized."
  (:require [typespec.java-generics :as generics]
            [typespec.types :as t])
  (:import [clojure.lang Reflector]
           [clojure.asm Type]
           [java.lang ClassValue]
           [java.lang.annotation AnnotationFormatError]
           [java.lang.reflect AnnotatedParameterizedType AnnotatedType AnnotatedWildcardType Constructor
            Executable Field MalformedParameterizedTypeException Method Modifier]
           [java.util.concurrent ConcurrentHashMap]))

(def ^:private ^ClassValue class-origins
  (proxy [ClassValue] []
    (computeValue [^Class cls]
      (let [module (some-> cls .getModule .getName)
            source (try (some-> cls .getProtectionDomain .getCodeSource .getLocation str)
                        (catch SecurityException _ nil))]
        (cond-> {:class (.getName cls)}
          module (assoc :module module)
          source (assoc :code-source source))))))

(defn class-contract-info [cname]
  (let [{:keys [^Class class] :as resolved} (t/load-class-info cname)]
    (cond-> resolved class (assoc :origin (.get class-origins class)))))

(def ^:private ^ClassValue public-method-tables
  (proxy [ClassValue] []
    (computeValue [^Class cls] (vec (.getMethods cls)))))

(defn- public-methods [cname]
  (let [{:keys [^Class class] :as available} (t/load-class-info cname)]
    (if class
      (try (assoc available :methods (.get public-method-tables class))
           (catch LinkageError error {:reason (t/linkage-reason error)})
           (catch SecurityException error {:reason (t/linkage-reason error)}))
      available)))

(defn method-resolution-failure [cname]
  (:reason (public-methods cname)))

(defn generic-class? [class-name]
  (some-> (t/load-class class-name) t/java-type-parameter-count))

(defn- most-specific [class-of methods]
  (let [classes (distinct (map class-of methods))]
    (if (next classes)
      (remove (fn [method]
                (let [^Class cls (class-of method)]
                  (some #(and (not= cls %) (.isAssignableFrom cls ^Class %)) classes)))
              methods)
      methods)))

(defn- select-method [methods]
  (if (next methods)
    (let [rank (fn [^Method m] [(if (.isBridge m) 1 0) (if (.isSynthetic m) 1 0)])
          best-rank (rank (first (sort-by rank methods)))]
      (->> methods
           (filter #(= best-rank (rank %)))
           (most-specific #(.getReturnType ^Method %))
           (most-specific #(.getDeclaringClass ^Method %))
           (sort-by (fn [^Method m] [(.getName (.getDeclaringClass m)) (.getName (.getReturnType m))]))
           first))
    (first methods)))

(defn super-type-arguments [class-name receiver-type super-name]
  (generics/projected-arguments t/load-class class-name receiver-type super-name))

(defn super-type-argument [class-name receiver-type super-name index]
  (get (super-type-arguments class-name receiver-type super-name) index))

(defn argument-nullness-conflict [class-name receiver-type expected]
  (when (generics/argument-nullness-known? expected)
    (let [owner (:class expected)]
      (when-let [actual (seq (generics/projected-arguments t/load-class class-name receiver-type owner))]
        (generics/argument-nullness-conflict
         expected {:class owner :args (mapv :argument actual) :nullness (mapv :nullness actual)})))))

(defn- record-equals? [^Method method params]
  (and method (= "equals" (.getName method)) (= ["java.lang.Object"] params)
       (.isRecord (.getDeclaringClass method))))

(defn- type-arguments-nullness [annotated marked?]
  (when (instance? AnnotatedParameterizedType annotated)
    (mapv (fn [^AnnotatedType argument]
            (if (instance? AnnotatedWildcardType argument)
              (let [^AnnotatedWildcardType wildcard argument
                    [^AnnotatedType upper & more] (.getAnnotatedUpperBounds wildcard)]
                (when (and upper (empty? more) (empty? (.getAnnotatedLowerBounds wildcard)))
                  ;; Reflection also reports Object for a bare wildcard.
                  (generics/type-use-nullness upper (if (= Object (.getType upper)) (delay false) marked?))))
              (generics/type-use-nullness argument marked?)))
          (.getAnnotatedActualTypeArguments ^AnnotatedParameterizedType annotated))))

(defn- merge-argument-nullness [declared inherited arity]
  (mapv #(or (get declared %) (get inherited %)) (range arity)))

(defn- annotated-type-arguments [arguments annotated marked?]
  (if (and (some map? arguments) (instance? AnnotatedParameterizedType annotated))
    (mapv (fn [argument usage]
            (if (and (map? argument) (instance? AnnotatedParameterizedType usage))
              (let [nullness (merge-argument-nullness (type-arguments-nullness usage marked?)
                                                      (:nullness argument)
                                                      (count (:args argument)))]
                (cond-> (update argument :args annotated-type-arguments usage marked?)
                  (some some? nullness) (assoc :nullness nullness)))
              argument))
          arguments (.getAnnotatedActualTypeArguments ^AnnotatedParameterizedType annotated))
    arguments))

(def ^:private temporal-factories
  ;; Each listed overload requires non-null reference inputs and returns a
  ;; non-null value on success. Keep these separate from return-only contracts.
  (let [parsers #{["java.lang.CharSequence"] ["java.lang.CharSequence" "java.time.format.DateTimeFormatter"]}
        clocks #{[] ["java.time.Clock"] ["java.time.ZoneId"]}
        instant #{["java.time.Instant" "java.time.ZoneId"]}]
    {java.time.LocalDate
     {"now" clocks "parse" parsers "ofInstant" instant
      "of" #{["int" "int" "int"] ["int" "java.time.Month" "int"]}
      "ofYearDay" #{["int" "int"]} "ofEpochDay" #{["long"]}}
     java.time.LocalTime
     {"now" clocks "parse" parsers "ofInstant" instant
      "of" #{["int" "int"] ["int" "int" "int"] ["int" "int" "int" "int"]}
      "ofSecondOfDay" #{["long"]} "ofNanoOfDay" #{["long"]}}
     java.time.LocalDateTime
     {"now" clocks "parse" parsers "ofInstant" instant
      "of" (into #{["java.time.LocalDate" "java.time.LocalTime"]}
                 (for [month ["int" "java.time.Month"] extra (range 3)]
                   (into ["int" month "int" "int" "int"] (repeat extra "int"))))
      "ofEpochSecond" #{["long" "int" "java.time.ZoneOffset"]}}
     java.time.Instant
     {"now" #{[] ["java.time.Clock"]} "parse" #{["java.lang.CharSequence"]}
      "ofEpochSecond" #{["long"] ["long" "long"]} "ofEpochMilli" #{["long"]}}
     java.time.ZoneOffset
     {"of" #{["java.lang.String"]} "ofHours" #{["int"]} "ofHoursMinutes" #{["int" "int"]}
      "ofHoursMinutesSeconds" #{["int" "int" "int"]} "ofTotalSeconds" #{["int"]}}
     java.time.Period
     {"parse" #{["java.lang.CharSequence"]} "of" #{["int" "int" "int"]}
      "ofYears" #{["int"]} "ofMonths" #{["int"]} "ofWeeks" #{["int"]} "ofDays" #{["int"]}}
     java.time.Duration
     {"parse" #{["java.lang.CharSequence"]} "of" #{["long" "java.time.temporal.TemporalUnit"]}
      "ofNanos" #{["long"]}}}))

(def ^:private non-null-library-methods
  {clojure.lang.BigInt
   {"fromBigInteger" #{["java.math.BigInteger"]} "fromLong" #{["long"]}}
   clojure.lang.Numbers
   {"reduceBigInt" #{["clojure.lang.BigInt"]}}
   clojure.lang.RT
   {"iter" #{["java.lang.Object"]}}
   Runtime
   {"getRuntime" #{[]}}
   Iterable
   {"iterator" #{[]}}
   java.util.AbstractSequentialList
   {"iterator" #{[]}}
   java.util.concurrent.Executors
   {"newFixedThreadPool" #{["int"] ["int" "java.util.concurrent.ThreadFactory"]}
    "newCachedThreadPool" #{[] ["java.util.concurrent.ThreadFactory"]}
    "newSingleThreadScheduledExecutor" #{[] ["java.util.concurrent.ThreadFactory"]}}
   java.util.concurrent.ExecutorService
   {"submit" #{["java.lang.Runnable"] ["java.lang.Runnable" "java.lang.Object"] ["java.util.concurrent.Callable"]}}
   java.util.concurrent.locks.ReentrantReadWriteLock
   {"readLock" #{[]} "writeLock" #{[]}}
   java.util.concurrent.ThreadLocalRandom
   {"current" #{[]}}
   javax.crypto.Cipher
   {"getInstance" #{["java.lang.String"] ["java.lang.String" "java.lang.String"]
                    ["java.lang.String" "java.security.Provider"]}}
   javax.crypto.Mac
   {"getInstance" #{["java.lang.String"] ["java.lang.String" "java.lang.String"]
                    ["java.lang.String" "java.security.Provider"]}}
   javax.net.ssl.TrustManagerFactory
   {"getInstance" #{["java.lang.String"] ["java.lang.String" "java.lang.String"]
                    ["java.lang.String" "java.security.Provider"]}}
   java.security.MessageDigest
   {"getInstance" #{["java.lang.String"] ["java.lang.String" "java.lang.String"]
                    ["java.lang.String" "java.security.Provider"]}}
   java.text.DateFormat
   {"parse" #{["java.lang.String"]}}
   java.text.Normalizer
   {"normalize" #{["java.lang.CharSequence" "java.text.Normalizer$Form"]}}
   java.util.Calendar
   {"getInstance" #{[] ["java.util.Locale"] ["java.util.TimeZone"] ["java.util.TimeZone" "java.util.Locale"]}}
   Integer
   {"valueOf" #{["int"] ["java.lang.String"] ["java.lang.String" "int"]}}
   Thread
   {"currentThread" #{[]} "getStackTrace" #{[]}}
   StackTraceElement
   {"getClassName" #{[]} "getMethodName" #{[]}}
   java.time.Clock
   {"systemUTC" #{[]}
    "systemDefaultZone" #{[]}
    "system" #{["java.time.ZoneId"]}
    "fixed" #{["java.time.Instant" "java.time.ZoneId"]}
    "instant" #{[]}}
   java.time.Instant
   {"from" #{["java.time.temporal.TemporalAccessor"]}
    "atZone" #{["java.time.ZoneId"]}
    "atOffset" #{["java.time.ZoneOffset"]}
    "plus" #{["java.time.temporal.TemporalAmount"] ["long" "java.time.temporal.TemporalUnit"]}
    "plusSeconds" #{["long"]}}
   java.util.Date
   {"from" #{["java.time.Instant"]} "toInstant" #{[]}}
   java.sql.Date
   {"toLocalDate" #{[]}}
   java.sql.Timestamp
   {"toInstant" #{[]}}
   java.time.LocalDateTime
   {"atZone" #{["java.time.ZoneId"]}}
   java.time.LocalDate
   {"plusYears" #{["long"]} "plusMonths" #{["long"]} "plusWeeks" #{["long"]} "plusDays" #{["long"]}
    "minusYears" #{["long"]} "minusMonths" #{["long"]} "minusWeeks" #{["long"]} "minusDays" #{["long"]}
    "atStartOfDay" #{[] ["java.time.ZoneId"]}
    "getDayOfWeek" #{[]}
    "getMonth" #{[]}}
   java.time.ZoneId
   {"systemDefault" #{[]}}
   java.time.chrono.ChronoZonedDateTime
   {"toInstant" #{[]}}
   java.time.Duration
   {"between" #{["java.time.temporal.Temporal" "java.time.temporal.Temporal"]}
    "ofMillis" #{["long"]}
    "ofSeconds" #{["long"] ["long" "long"]}
    "ofMinutes" #{["long"]}
    "ofHours" #{["long"]}
    "ofDays" #{["long"]}}
   java.io.File
   {"toPath" #{[]} "getPath" #{[]} "getName" #{[]}
    "createTempFile" #{["java.lang.String" "java.lang.String"]
                     ["java.lang.String" "java.lang.String" "java.io.File"]}}
   java.util.zip.ZipEntry
   {"getName" #{[]}}
   java.nio.ByteBuffer
   {"wrap" #{["[B"] ["[B" "int" "int"]}
    "allocate" #{["int"]}
    "allocateDirect" #{["int"]}
    "asFloatBuffer" #{[]}}
   java.nio.file.FileSystem
   {"getPathMatcher" #{["java.lang.String"]}}
   java.nio.file.Path
   {"of" #{["java.lang.String" "[Ljava.lang.String;"] ["java.net.URI"]}
    "toAbsolutePath" #{[]}
    "normalize" #{[]}
    "resolve" #{["java.nio.file.Path"] ["java.lang.String"]}
    "toFile" #{[]}}
   java.nio.file.Paths
   {"get" #{["java.lang.String" "[Ljava.lang.String;"] ["java.net.URI"]}}
   java.nio.file.DirectoryStream
   {"iterator" #{[]}}
   java.util.stream.BaseStream
   {"iterator" #{[]}}
   java.nio.file.Files
   {"readAllBytes" #{["java.nio.file.Path"]}
    "readString" #{["java.nio.file.Path"] ["java.nio.file.Path" "java.nio.charset.Charset"]}
    "createDirectories" #{["java.nio.file.Path" "[Ljava.nio.file.attribute.FileAttribute;"]}
    "newInputStream" #{["java.nio.file.Path" "[Ljava.nio.file.OpenOption;"]}
    "newDirectoryStream" #{["java.nio.file.Path"] ["java.nio.file.Path" "java.lang.String"]
                           ["java.nio.file.Path" "java.nio.file.DirectoryStream$Filter"]}
    "list" #{["java.nio.file.Path"]}
    "walk" #{["java.nio.file.Path" "[Ljava.nio.file.FileVisitOption;"]
             ["java.nio.file.Path" "int" "[Ljava.nio.file.FileVisitOption;"]}
    "createTempDirectory" #{["java.lang.String" "[Ljava.nio.file.attribute.FileAttribute;"]
                            ["java.nio.file.Path" "java.lang.String" "[Ljava.nio.file.attribute.FileAttribute;"]}
    "createTempFile" #{["java.lang.String" "java.lang.String" "[Ljava.nio.file.attribute.FileAttribute;"]
                       ["java.nio.file.Path" "java.lang.String" "java.lang.String" "[Ljava.nio.file.attribute.FileAttribute;"]}}
   java.util.Locale
   {"getDefault" #{[] ["java.util.Locale$Category"]}}
   java.time.format.DateTimeFormatter
   {"ofPattern" #{["java.lang.String"] ["java.lang.String" "java.util.Locale"]}
    "ofLocalizedTime" #{["java.time.format.FormatStyle"]}
    "withLocale" #{["java.util.Locale"]}
    "withZone" #{["java.time.ZoneId"]}}
   java.time.format.DateTimeFormatterBuilder
   {"toFormatter" #{[] ["java.util.Locale"]}}
   String
   {"subSequence" #{["int" "int"]}
    "toLowerCase" #{[] ["java.util.Locale"]}
    "toUpperCase" #{[] ["java.util.Locale"]}}
   javax.xml.parsers.SAXParserFactory
   {"newInstance" #{[] ["java.lang.String" "java.lang.ClassLoader"]}
    "newDefaultInstance" #{[]}
    "newNSInstance" #{[] ["java.lang.String" "java.lang.ClassLoader"]}
    "newDefaultNSInstance" #{[]}
    "newSAXParser" #{[]}}
   javax.xml.stream.XMLInputFactory
   {"newDefaultFactory" #{[]}
    "newFactory" #{[] ["java.lang.String" "java.lang.ClassLoader"]}
    "newInstance" #{[] ["java.lang.String" "java.lang.ClassLoader"]}
    "createXMLStreamReader" #{["java.io.Reader"] ["java.io.InputStream"]
                              ["java.io.InputStream" "java.lang.String"] ["javax.xml.transform.Source"]
                              ["java.lang.String" "java.io.InputStream"] ["java.lang.String" "java.io.Reader"]}}
   javax.xml.stream.XMLOutputFactory
   {"newDefaultFactory" #{[]}
    "newFactory" #{[] ["java.lang.String" "java.lang.ClassLoader"]}
    "newInstance" #{[] ["java.lang.String" "java.lang.ClassLoader"]}
    "createXMLStreamWriter" #{["java.io.Writer"] ["java.io.OutputStream"]
                              ["java.io.OutputStream" "java.lang.String"] ["javax.xml.transform.Result"]}}
   Class
   {"forName" #{["java.lang.String"] ["java.lang.String" "boolean" "java.lang.ClassLoader"]}
    "getDeclaredField" #{["java.lang.String"]}
    "getMethod" #{["java.lang.String" "[Ljava.lang.Class;"]}
    "getDeclaredMethod" #{["java.lang.String" "[Ljava.lang.Class;"]}}
   Method
   {"getName" #{[]} "getReturnType" #{[]} "getDeclaringClass" #{[]}}
   java.sql.DriverManager
   {"getConnection" #{["java.lang.String"] ["java.lang.String" "java.util.Properties"]
                      ["java.lang.String" "java.lang.String" "java.lang.String"]}}
   javax.sql.DataSource
   {"getConnection" #{[] ["java.lang.String" "java.lang.String"]}}
   java.sql.Connection
   {"createStatement" #{[] ["int" "int"] ["int" "int" "int"]}
    "prepareStatement" #{["java.lang.String"] ["java.lang.String" "int"]
                         ["java.lang.String" "[I"] ["java.lang.String" "[Ljava.lang.String;"]
                         ["java.lang.String" "int" "int"] ["java.lang.String" "int" "int" "int"]}
    "prepareCall" #{["java.lang.String"] ["java.lang.String" "int" "int"]
                    ["java.lang.String" "int" "int" "int"]}
    "getMetaData" #{[]}}
   java.sql.Statement
   {"executeQuery" #{["java.lang.String"]}
    "getGeneratedKeys" #{[]}
    "getConnection" #{[]}}
   java.sql.PreparedStatement
   {"executeQuery" #{[]}}
   java.sql.DatabaseMetaData
   {"getTables" #{["java.lang.String" "java.lang.String" "java.lang.String" "[Ljava.lang.String;"]}
    "getPrimaryKeys" #{["java.lang.String" "java.lang.String" "java.lang.String"]}
    "getIndexInfo" #{["java.lang.String" "java.lang.String" "java.lang.String" "boolean" "boolean"]}
    "getCatalogs" #{[]}
    "getConnection" #{[]}}
   java.sql.ResultSet
   {"getMetaData" #{[]}}
   java.sql.ResultSetMetaData
   {"getColumnLabel" #{["int"]} "getColumnName" #{["int"]}
    "getTableName" #{["int"]} "getSchemaName" #{["int"]} "getCatalogName" #{["int"]}}
   java.sql.Clob
   {"getCharacterStream" #{[] ["long" "long"]}}})

(defn- with-signature-nullness [signature ^Executable executable]
  (try
    (let [^Method method (when (instance? Method executable) executable)
          marked? (delay (generics/null-marked? executable))
          parameter-marked? (if (record-equals? method (:params signature)) (delay false) marked?)
          annotated-return (when (and method (not (.isPrimitive (.getReturnType method))))
                             (.getAnnotatedReturnType method))
          temporal? (and method
                         (when-let [factories (get temporal-factories (.getDeclaringClass method))]
                           (contains? (get factories (.getName method)) (:params signature))))
          return-nullness (when annotated-return
                            (or (generics/type-use-nullness annotated-return marked?)
                                (when temporal? :non-null)
                                (when-let [methods (get non-null-library-methods (.getDeclaringClass method))]
                                  (when (contains? (get methods (.getName method)) (:params signature))
                                    :non-null))))
          argument-count (count (or (:argument-nullness signature) (:type-arguments signature)))
          declared-arguments (when (pos? argument-count)
                               (type-arguments-nullness annotated-return marked?))
          arguments-nullness (merge-argument-nullness declared-arguments (:argument-nullness signature) argument-count)
          element-nullness (when (or (:element-class signature) (:element-upper-bound signature))
                             (first arguments-nullness))
          map-nullness (when (:map-classes signature)
                         (mapv (fn [class-name nullness] (when class-name nullness))
                               (:map-classes signature) arguments-nullness))
          annotated-params (.getAnnotatedParameterTypes executable)
          parameter-nullness (when (= (count annotated-params) (count (:params signature)))
                               (mapv #(or (generics/type-use-nullness % parameter-marked?)
                                          (when temporal? :non-null))
                                     annotated-params))]
      (cond-> (dissoc signature :argument-nullness)
        (and method (= String (.getDeclaringClass method)) (= "subSequence" (.getName method))
             (= ["int" "int"] (:params signature)))
        (assoc :ret "java.lang.String")
        (some map? (:type-arguments signature))
        (update :type-arguments annotated-type-arguments annotated-return marked?)
        (and (or (:type-arguments signature) (:callback-result-template signature)) (some some? arguments-nullness))
        (assoc :type-argument-nullness arguments-nullness)
        return-nullness (assoc :return-nullness return-nullness)
        element-nullness (assoc :element-nullness element-nullness)
        (some some? map-nullness) (assoc :map-nullness map-nullness)
        (some some? parameter-nullness) (assoc :parameter-nullness parameter-nullness)))
    (catch TypeNotPresentException _ signature)
    (catch MalformedParameterizedTypeException _ signature)
    (catch AnnotationFormatError _ signature)
    (catch LinkageError _ signature)))

(defn- method-description [^Class receiver ^Method method params receiver-type]
  (let [erased (.getReturnType method)
        owner (.getDeclaringClass method)
        {:keys [return classes exact argument-nullness element-upper-bound covariant-slots lower-bounds argument-bounds
                type-variable-nullness generic-inputs callback-result-template]}
        (when (or (t/java-type-parameter-count erased)
                  (and (t/java-type-parameter-count owner)
                       (or receiver-type (not= receiver owner)))
                  (some t/java-type-parameter-count (.getParameterTypes method)))
          (generics/method-signature t/load-class receiver method receiver-type))
        return (or return (.getName erased))
        collection-arity (t/java-generic-parameter-count return)
        element (when (= 1 collection-arity) (first classes))]
    (with-signature-nullness
      (cond-> {:params params
               :varargs (.isVarArgs method)
               :ret return
               :declaring (.getName owner)
               :descriptor (Type/getMethodDescriptor method)
               :origin (.get class-origins owner)
               :modifiers (.getModifiers method)
               :bridge? (.isBridge method)
               :synthetic? (.isSynthetic method)}
        element (assoc :element-class element)
        (and (= 1 collection-arity) element-upper-bound)
        (assoc :element-upper-bound element-upper-bound)
        (and (= 2 collection-arity (count classes)) (some some? classes))
        (assoc :map-classes classes)
        (and (= 2 collection-arity) (seq covariant-slots))
        (assoc :map-covariant-slots covariant-slots)
        (and collection-arity lower-bounds) (assoc :lower-bounds lower-bounds)
        argument-bounds (assoc :argument-bounds argument-bounds)
        (seq exact) (assoc :type-arguments exact)
        (seq argument-nullness) (assoc :argument-nullness argument-nullness)
        type-variable-nullness (assoc :type-variable-nullness type-variable-nullness)
        callback-result-template (assoc :callback-result-template callback-result-template)
        generic-inputs (assoc :generic-inputs generic-inputs))
      method)))

(def ^:private ^ClassValue erased-overload-tables
  (proxy [ClassValue] []
    (computeValue [^Class _] (ConcurrentHashMap.))))

(defn- erased-overloads [^Class owner all name static?]
  (let [^ConcurrentHashMap table (.get erased-overload-tables owner)
        key [name static?]]
    (or (.get table key)
        (let [methods (cond-> all
                        (and (.isInterface owner) (not static?)) (concat (.get public-method-tables Object)))
              ordered (->> methods
                           (filter (fn [^Method method]
                                     (and (= name (.getName method))
                                          (= static? (Modifier/isStatic (.getModifiers method))))))
                           (sort-by (fn [^Method method]
                                      [(.getParameterCount method) (if (= Object (.getReturnType method)) 1 0)])))
              params (fn [^Method method] (mapv #(.getName ^Class %) (.getParameterTypes method)))
              by-params (group-by params ordered)
              overloads (mapv (fn [parameters] [(select-method (get by-params parameters)) parameters])
                              (distinct (map params ordered)))]
          ;; Dynamic member names can miss repeatedly. Retain only reflected overloads.
          (if (seq overloads) (or (.putIfAbsent table key overloads) overloads) overloads)))))

(defn methods-named
  "Public overloads with erased parameters and the most specific known nominal return."
  ([cname mname static?] (methods-named cname mname static? nil))
  ([cname mname static? receiver-type]
   (let [{^Class c :class all :methods :as result} (public-methods cname)]
     (when-not (:reason result)
       (let [observed (generics/compatible-receiver-class t/load-class c cname receiver-type)
             receiver (or observed c)
             receiver-type (when observed receiver-type)]
         (mapv (fn [[method parameters]] (method-description receiver method parameters receiver-type))
               (erased-overloads c all mname (boolean static?))))))))

(defn- static-return-problem [target params contract]
  (let [label (str target " " (pr-str params))
        class (:class contract)
        nullability (:nullability contract)]
    (if-not (and (qualified-symbol? target) (vector? params) (every? string? params)
                 (map? contract) (every? #{:class :nullability} (keys contract))
                 (string? class) (or (nil? nullability) (#{:nullable :non-null} nullability)))
      (str "invalid Java static return contract for " label)
      (let [owner (namespace target)
            signature (some #(when (and (= owner (:declaring %)) (= params (:params %))) %)
                            (methods-named owner (name target) true))
            ^Class declared (some-> signature :ret t/load-class)
            ^Class replacement (when declared (t/load-class class))]
        (cond
          (nil? signature) (str "no declared public static JVM signature for " label)
          (not (and declared replacement (not (.isPrimitive declared))
                    (.isAssignableFrom declared replacement)))
          (str "return class " class " cannot refine " (:ret signature) " for " label))))))

(defn compile-static-return-contracts [data]
  (let [initial {:contracts {} :issues []}]
    (if-not (map? data)
      (assoc initial :issues [":java-static-returns must be a map of methods to return contracts"])
      (reduce (fn [result [target params contract]]
                (if-let [issue (static-return-problem target params contract)]
                  (update result :issues conj issue)
                  (assoc-in result [:contracts [(namespace target) (name target) params]] contract)))
              initial
              (for [[target signatures] data
                    [params contract] (if (map? signatures) signatures [[nil signatures]])]
                [target params contract])))))

(defn method-names [cname]
  (when-let [methods (:methods (public-methods cname))]
    (distinct (map #(.getName ^Method %) methods))))

(def ^:private native-function-methods
  {"java.lang.Runnable" {:name "run" :params [] :ret "void"}
   "java.util.concurrent.Callable" {:name "call" :params [] :ret "java.lang.Object"}
   "java.util.Comparator" {:name "compare" :params ["java.lang.Object" "java.lang.Object"]
                           :ret "int" :clojure-comparator? true}})

(def ^:private ^ClassValue functional-methods
  (proxy [ClassValue] []
    (computeValue [^Class cls]
      (when (and (.isInterface cls)
                 (not (.isAssignableFrom cls clojure.lang.IFn))
                 (Reflector/paramArgTypeMatch cls clojure.lang.IFn))
        (some (fn [^Method m]
                (when (and (Modifier/isAbstract (.getModifiers m))
                           (<= (.getParameterCount m) 10)
                           (not (#{"equals" "hashCode" "toString"} (.getName m))))
                  {:name (.getName m)
                   :params (mapv #(.getName ^Class %) (.getParameterTypes m))
                   :ret (.getName (.getReturnType m))}))
              (.get public-method-tables cls))))))

(defn functional-method
  "The erased Java callback contract implemented or adapted by a Clojure function."
  [cname]
  (or (get native-function-methods cname)
      (when-let [^Class cls (t/load-class cname)]
        (try (.get functional-methods cls)
             (catch LinkageError _ nil)
             (catch SecurityException _ nil)))))

(defn functional-receiver [class-name argument]
  (generics/functional-receiver t/load-class class-name argument))

(defn ambiguous-functional-targets [parameter-classes]
  (let [targets (->> parameter-classes
                     distinct
                     (keep t/load-class)
                     (filter #(Reflector/paramArgTypeMatch % clojure.lang.AFunction)))]
    (when (and (next targets)
               (every? (fn [^Class target]
                         (and (not (.isAssignableFrom target clojure.lang.AFunction))
                              (functional-method (.getName target))))
                       targets))
      (let [specific (most-specific identity targets)]
        (when (next specific)
          (sort (map #(.getName ^Class %) specific)))))))

(defn constructor-contracts
  "Constructor signatures with their declaration metadata or a reason for missing contracts."
  ([cls] (constructor-contracts cls false))
  ([^Class cls proxy?]
   (try
     (let [constructors (if proxy?
                          (remove (fn [^Constructor ctor] (Modifier/isPrivate (.getModifiers ctor)))
                                  (.getDeclaredConstructors cls))
                          (.getConstructors cls))]
       {:constructors
        (->> constructors
             (map (fn [^Constructor ctor]
                    (let [parameter-classes (.getParameterTypes ctor)
                          inputs (when (some t/java-type-parameter-count parameter-classes)
                                   (generics/executable-inputs (constantly nil) ctor))]
                      (with-signature-nullness
                        (cond-> {:params (mapv #(.getName ^Class %) parameter-classes)
                                 :varargs (and (not proxy?) (.isVarArgs ctor))
                                 :descriptor (Type/getConstructorDescriptor ctor)
                                 :modifiers (.getModifiers ctor)
                                 :origin (.get class-origins cls)}
                          (seq inputs) (assoc :generic-inputs inputs))
                        ctor))))
             (sort-by (juxt (comp count :params) :params))
             vec)})
     (catch LinkageError error {:reason (t/linkage-reason error)})
     (catch SecurityException error {:reason (t/linkage-reason error)}))))

(defn constructors
  "Public constructor signatures, or generated signatures for a proxy superclass."
  ([cls] (constructors cls false))
  ([cls proxy?] (:constructors (constructor-contracts cls proxy?))))

(def ^:private jdk-non-null-fields
  {java.math.BigInteger #{"ZERO" "ONE" "TWO" "TEN"}
   java.math.BigDecimal #{"ZERO" "ONE" "TWO" "TEN"}
   java.time.LocalDate #{"MIN" "MAX" "EPOCH"}
   java.time.LocalTime #{"MIN" "MAX" "MIDNIGHT" "NOON"}
   java.time.LocalDateTime #{"MIN" "MAX"}
   java.time.Instant #{"MIN" "MAX" "EPOCH"}
   java.time.ZoneOffset #{"MIN" "MAX" "UTC"}
   java.time.Duration #{"ZERO" "MIN" "MAX"}
   java.time.Period #{"ZERO"}
   java.time.format.DateTimeFormatter
   #{"BASIC_ISO_DATE" "ISO_DATE" "ISO_DATE_TIME" "ISO_INSTANT" "ISO_LOCAL_DATE"
     "ISO_LOCAL_DATE_TIME" "ISO_LOCAL_TIME" "ISO_OFFSET_DATE" "ISO_OFFSET_DATE_TIME" "ISO_OFFSET_TIME"
     "ISO_ORDINAL_DATE" "ISO_TIME" "ISO_WEEK_DATE" "ISO_ZONED_DATE_TIME" "RFC_1123_DATE_TIME"}})

(defn field-contract
  "The declared public field or the cause of unavailable class metadata."
  ([cname fname static?] (field-contract cname fname static? nil))
  ([cname fname static? receiver-type]
   (let [{^Class cls :class :as available} (t/load-class-info cname)]
     (if cls
       (try
         (when-let [^Field field (Reflector/getField cls fname static?)]
           (let [type (.getType field)
                 {:keys [nullness generic lower-bounds argument-bounds]} (when-not (.isPrimitive type)
                                              (try
                                                (generics/field-signature t/load-class cname field receiver-type)
                                                (catch TypeNotPresentException _ nil)
                                                (catch MalformedParameterizedTypeException _ nil)
                                                (catch AnnotationFormatError _ nil)
                                                (catch LinkageError _ nil)))
                 final? (Modifier/isFinal (.getModifiers field))
                 nullness (or nullness
                              (when (and static? final?
                                         (or (.isEnumConstant field)
                                             (contains? (get jdk-non-null-fields (.getDeclaringClass field))
                                                        (.getName field))))
                                :non-null))]
             {:field (cond-> {:type type :final? final?
                              :descriptor (Type/getDescriptor type)
                              :origin (.get class-origins (.getDeclaringClass field))
                              :declaring (.getName (.getDeclaringClass field))
                              :name (.getName field)}
                       nullness (assoc :nullness nullness)
                       (and lower-bounds (t/java-generic-parameter-count (.getName type)))
                       (assoc :lower-bounds lower-bounds)
                       argument-bounds (assoc :argument-bounds argument-bounds)
                       generic (assoc :generic generic))}))
         (catch LinkageError error {:reason (t/linkage-reason error)})
         (catch SecurityException error {:reason (t/linkage-reason error)}))
       available))))

(defn field-info
  ([cname fname static?] (field-info cname fname static? nil))
  ([cname fname static? receiver-type]
   (:field (field-contract cname fname static? receiver-type))))

(defn field-class [cname fname static?]
  (some-> ^Class (:type (field-info cname fname static?)) .getName))

(defn has-field? [cname fname]
  (boolean (or (field-class cname fname true) (field-class cname fname false))))

(defn has-class? [cname] (some? (t/load-class cname)))

;; An omitted parameter vector applies to every overload.
(def ^:private nullable-returns-by-name
  {"get" [["java.util.Map"]]
   "remove" [["java.util.Map" ["java.lang.Object"]]]
   "put" [["java.util.Map" ["java.lang.Object" "java.lang.Object"]]]
   "putIfAbsent" [["java.util.Map" ["java.lang.Object" "java.lang.Object"]]]
   "replace" [["java.util.Map" ["java.lang.Object" "java.lang.Object"]]]
   "poll" [["java.util.Queue"]]
   "peek" [["java.util.Queue"]]
   "pollFirst" [["java.util.Deque"]]
   "pollLast" [["java.util.Deque"]]
   "peekFirst" [["java.util.Deque"]]
   "peekLast" [["java.util.Deque"]]
   "getenv" [["java.lang.System" ["java.lang.String"]]]
   "getProperty" [["java.lang.System" ["java.lang.String"]]
                  ["java.util.Properties" ["java.lang.String"]]]
   "getResource" [["java.lang.Class"]]
   "forName" [["java.lang.Class" ["java.lang.Module" "java.lang.String"]]]
   "getContextClassLoader" [["java.lang.Thread"]]
   "getThreadGroup" [["java.lang.Thread"]]
   "getCause" [["java.lang.Throwable" []]]
   "parse" [["java.text.DateFormat" ["java.lang.String" "java.text.ParsePosition"]]]
   "group" [["java.util.regex.Matcher"]]})

(defn nullable-return? [cname mname params]
  (boolean
   (when-let [contracts (get nullable-returns-by-name mname)]
     (some (fn [[owner-name overload]]
             (when (or (nil? overload) (= overload params))
               (when-let [^Class owner (t/load-class owner-name)]
                 (when-let [^Class receiver (t/load-class cname)]
                   (.isAssignableFrom owner receiver)))))
           contracts))))

(defn short-name [cname]
  (if (re-matches #"java\.lang\.[A-Z]\w*" cname) (subs cname 10) cname))
