(ns typespec.java
  "Java members, read by reflection from classes that are loaded but never initialized."
  (:require [typespec.types :as t])
  (:import [clojure.lang Reflector]
           [clojure.asm Type]
           [java.lang ClassValue]
           [java.lang.annotation Annotation AnnotationFormatError]
           [java.lang.reflect AnnotatedElement AnnotatedParameterizedType AnnotatedType Constructor Executable Field Member MalformedParameterizedTypeException Method Modifier
            ParameterizedType TypeVariable WildcardType]))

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

(def ^:private jspecify-kinds
  {"org.jspecify.annotations.Nullable" :nullable
   "org.jspecify.annotations.NonNull" :non-null
   "org.jspecify.annotations.NullMarked" :marked
   "org.jspecify.annotations.NullUnmarked" :unmarked
   "kotlin.Metadata" :kotlin})

(defn- jspecify-annotations [^AnnotatedElement element]
  (into #{} (keep #(get jspecify-kinds (.getName (.annotationType ^Annotation %))))
        (.getDeclaredAnnotations element)))

(defn- enclosing-declaration [declaration]
  (cond
    (instance? Class declaration)
    (let [^Class owner declaration]
      (or (.getEnclosingMethod owner) (.getEnclosingConstructor owner) (.getEnclosingClass owner)))

    (instance? Executable declaration)
    (.getDeclaringClass ^Executable declaration)))

(defn- declaration-nullness [declaration]
  (let [kinds (jspecify-annotations declaration)
        marked? (contains? kinds :marked)
        unmarked? (contains? kinds :unmarked)]
    (cond
      (not= marked? unmarked?) (if marked? :marked :unmarked)
      (and (contains? kinds :kotlin) (instance? Class declaration)
           (nil? (.getEnclosingClass ^Class declaration))) :unmarked)))

(defn- declaration-null-marked? [^Class owner start]
  (let [scopes (concat (take-while some? (iterate enclosing-declaration start))
                       [(.getPackage owner) (.getModule owner)])]
    (= :marked (some declaration-nullness (remove nil? scopes)))))

(defn- null-marked? [^Member member]
  (let [owner (.getDeclaringClass member)]
    (declaration-null-marked? owner (if (instance? Executable member) member owner))))

(defn- type-use-nullness [^AnnotatedType annotated marked?]
  (let [type (.getType annotated)]
    (when-not (and (instance? Class type) (.isPrimitive ^Class type))
      (let [kinds (filter #{:nullable :non-null} (jspecify-annotations annotated))]
        (if (= 1 (count kinds))
          (first kinds)
          (when (and (not (instance? TypeVariable type)) @marked?)
            :non-null))))))

(defn- model-class [model]
  (if (map? model) (:raw model) model))

(defn- generic-model [lookup ty depth]
  (when (pos? depth)
    (cond
      (instance? Class ty) ty
      (instance? TypeVariable ty) (lookup ty)
      (instance? ParameterizedType ty)
      {:raw (.getRawType ^ParameterizedType ty)
       :args (mapv #(generic-model lookup % (dec depth))
                   (.getActualTypeArguments ^ParameterizedType ty))})))

(defn- nominal-class [ty]
  (cond
    (instance? Class ty) ty
    (instance? ParameterizedType ty) (.getRawType ^ParameterizedType ty)))

(defn- annotate-model [model ^AnnotatedType usage marked?]
  (when model
    (let [nullness (type-use-nullness usage marked?)
          model (if (and (seq (:args model)) (instance? AnnotatedParameterizedType usage))
                  (update model :args #(mapv (fn [argument use] (annotate-model argument use marked?))
                                              % (.getAnnotatedActualTypeArguments ^AnnotatedParameterizedType usage)))
                  model)]
      (if nullness
        (assoc (if (map? model) model {:raw model}) :use-nullness nullness)
        model))))

(defn- parent-binding [bindings ^Class parent ^AnnotatedType usage marked?]
  [parent
   (if (instance? AnnotatedParameterizedType usage)
     (zipmap (.getTypeParameters parent)
             (map (fn [^AnnotatedType argument]
                    (annotate-model (generic-model bindings (.getType argument) 16) argument marked?))
                  (.getAnnotatedActualTypeArguments ^AnnotatedParameterizedType usage)))
     {})])

(defn- inherited-argument [^Class receiver ^Class owner variable receiver-bindings]
  ;; A class-level variable is identified by its declaration, not its name.
  ;; Treat an unresolved path as evidence against choosing a concrete return.
  (loop [remaining (list [receiver receiver-bindings]), seen #{}, results #{}, budget 128]
    (cond
      (empty? remaining) (when (= 1 (count results)) (first results))
      (zero? budget) nil
      :else
      (let [[[^Class c bindings :as entry] & more] remaining]
        (cond
          (seen entry) (recur more seen results (dec budget))
          (or (= c owner) (and (empty? bindings) (seq (.getTypeParameters c))))
          (recur more (conj seen entry) (conj results (get bindings variable)) (dec budget))
          :else
          (let [marked? (delay (declaration-null-marked? c c))
                parents (keep (fn [^AnnotatedType usage]
                                (when-let [^Class raw (nominal-class (.getType usage))]
                                  (when (.isAssignableFrom owner raw)
                                    (parent-binding bindings raw usage marked?))))
                              (filter some? (cons (.getAnnotatedSuperclass c) (.getAnnotatedInterfaces c))))]
            (recur (concat parents more) (conj seen entry) results (dec budget))))))))

(defn- exact-type-argument [model]
  (if (map? model)
    (let [name (.getName ^Class (:raw model))
          args (mapv exact-type-argument (:args model))
          nullness (mapv :use-nullness (:args model))]
      (if (empty? args)
        name
        (when (every? some? args)
          (cond-> {:class name :args args}
            (some some? nullness) (assoc :nullness nullness)))))
    (some-> ^Class model .getName)))

(defn- argument-model [argument nullness]
  (when-let [raw (t/load-class (t/java-argument-class argument))]
    {:raw raw :use-nullness nullness
     :args (mapv (fn [i child] (argument-model child (get (:nullness argument) i)))
                 (range) (:args argument))}))

(defn- receiver-bindings [^Class receiver {:keys [args nullness]}]
  (let [variables (.getTypeParameters receiver)]
    (when (= (count variables) (count args))
      (zipmap variables (map-indexed #(argument-model %2 (get nullness %1)) args)))))

(defn- method-generic-signature [^Class receiver ^Method method receiver-type]
  (try
    (let [erased (.getReturnType method)
          owner (.getDeclaringClass method)
          bindings (when receiver-type (receiver-bindings receiver receiver-type))
          lookup (fn [^TypeVariable variable]
                   (when (= owner (.getGenericDeclaration variable))
                     (if (= receiver owner)
                       (get bindings variable)
                       (inherited-argument receiver owner variable bindings))))
          generic (.getGenericReturnType method)
          model (generic-model lookup generic 16)
          ^Class nominal (model-class model)
          return (if (and nominal (.isAssignableFrom erased nominal)) nominal erased)
          inputs (when (seq bindings)
                   (into {}
                         (keep-indexed (fn [i variable]
                                         (when-let [value (when (instance? TypeVariable variable) (lookup variable))]
                                           (let [argument (exact-type-argument value)]
                                             (when argument
                                               [i [(t/java-argument-class argument) (:use-nullness value) nil
                                                   (when (map? argument) argument)]])))))
                         (.getGenericParameterTypes method)))]
      (cond-> {:return (.getName ^Class return)}
        (seq inputs) (assoc :generic-inputs inputs)
        (and (= return nominal) (:use-nullness model)) (assoc :type-variable-nullness (:use-nullness model))
        (and (= return nominal) (seq (:args model)))
        (merge
         (let [models (:args model)
               ;; A wildcard's upper bound can describe reads without identifying an invariant argument.
               observed (if (instance? ParameterizedType generic)
                          (mapv (fn [argument value]
                                  (if (instance? WildcardType argument)
                                    (let [[upper & more] (.getUpperBounds ^WildcardType argument)]
                                      (when (empty? more) (generic-model lookup upper 16)))
                                    value))
                                (.getActualTypeArguments ^ParameterizedType generic) models)
                          models)
               exact (mapv exact-type-argument models)]
           {:classes (mapv #(let [^Class cls (model-class %)]
                             (when (and cls (not= Object cls)) (.getName cls)))
                           observed)
            :argument-nullness (mapv :use-nullness observed)
            :exact (when (every? some? exact) exact)}))))
    (catch TypeNotPresentException _ nil)
    (catch MalformedParameterizedTypeException _ nil)
    (catch AnnotationFormatError _ nil)
    (catch LinkageError _ nil)))

(defn- record-equals? [^Method method params]
  (and method (= "equals" (.getName method)) (= ["java.lang.Object"] params)
       (.isRecord (.getDeclaringClass method))))

(defn- type-arguments-nullness [annotated marked?]
  (when (instance? AnnotatedParameterizedType annotated)
    (mapv (fn [^AnnotatedType argument]
            (when-not (instance? WildcardType (.getType argument))
              (type-use-nullness argument marked?)))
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

(defn- with-signature-nullness [signature ^Executable executable]
  (try
    (let [^Method method (when (instance? Method executable) executable)
          marked? (delay (null-marked? executable))
          parameter-marked? (if (record-equals? method (:params signature)) (delay false) marked?)
          annotated-return (when (and method (not (.isPrimitive (.getReturnType method))))
                             (.getAnnotatedReturnType method))
          return-nullness (when annotated-return (type-use-nullness annotated-return marked?))
          argument-count (count (or (:argument-nullness signature) (:type-arguments signature)))
          declared-arguments (when (pos? argument-count)
                               (type-arguments-nullness annotated-return marked?))
          arguments-nullness (merge-argument-nullness declared-arguments (:argument-nullness signature) argument-count)
          element-nullness (when (:element-class signature) (first arguments-nullness))
          map-nullness (when (:map-classes signature)
                         (mapv (fn [class-name nullness] (when class-name nullness))
                               (:map-classes signature) arguments-nullness))
          annotated-params (.getAnnotatedParameterTypes executable)
          parameter-nullness (when (= (count annotated-params) (count (:params signature)))
                               (mapv #(type-use-nullness % parameter-marked?) annotated-params))]
      (cond-> (dissoc signature :argument-nullness)
        (some map? (:type-arguments signature))
        (update :type-arguments annotated-type-arguments annotated-return marked?)
        (and (:type-arguments signature) (some some? arguments-nullness))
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
        {:keys [return classes exact argument-nullness type-variable-nullness generic-inputs]}
        (when (or (t/java-type-parameter-count erased)
                  (and (t/java-type-parameter-count owner)
                       (or receiver-type (and (not (.isPrimitive erased)) (not= receiver owner)))))
          (method-generic-signature receiver method receiver-type))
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
        (and (= 2 collection-arity (count classes)) (some some? classes))
        (assoc :map-classes classes)
        (seq exact) (assoc :type-arguments exact)
        (seq argument-nullness) (assoc :argument-nullness argument-nullness)
        type-variable-nullness (assoc :type-variable-nullness type-variable-nullness)
        generic-inputs (assoc :generic-inputs generic-inputs))
      method)))

(defn methods-named
  "Public overloads with erased parameters and the most specific known nominal return."
  ([cname mname static?] (methods-named cname mname static? nil))
  ([cname mname static? receiver-type]
   (let [{^Class c :class all :methods :as result} (public-methods cname)]
     (when-not (:reason result)
       (let [^Class observed (when-let [owner (:owner receiver-type)]
                               (if (= owner cname) c (t/load-class owner)))
             specialised? (and observed (.isAssignableFrom c observed))
             receiver (if specialised? observed c)
             receiver-type (when specialised? receiver-type)
             params (fn [^Method m] (mapv #(.getName ^Class %) (.getParameterTypes m)))
             public-methods (cond-> all
                              (and (.isInterface c) (not static?)) (concat (.get public-method-tables Object)))
             methods (->> public-methods
                          (filter (fn [^Method m] (and (= mname (.getName m))
                                                       (= (boolean static?) (Modifier/isStatic (.getModifiers m))))))
                          (sort-by (fn [^Method m] [(.getParameterCount m) (if (= Object (.getReturnType m)) 1 0)])))
             by-params (group-by params methods)]
         (mapv (fn [ps] (method-description receiver (select-method (get by-params ps)) ps receiver-type))
               (distinct (map params methods))))))))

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
                    (with-signature-nullness
                      {:params (mapv #(.getName ^Class %) (.getParameterTypes ctor))
                       :varargs (and (not proxy?) (.isVarArgs ctor))
                       :descriptor (Type/getConstructorDescriptor ctor)
                       :modifiers (.getModifiers ctor)
                       :origin (.get class-origins cls)}
                      ctor)))
             (sort-by (juxt (comp count :params) :params))
             vec)})
     (catch LinkageError error {:reason (t/linkage-reason error)})
     (catch SecurityException error {:reason (t/linkage-reason error)}))))

(defn constructors
  "Public constructor signatures, or generated signatures for a proxy superclass."
  ([cls] (constructors cls false))
  ([cls proxy?] (:constructors (constructor-contracts cls proxy?))))

(defn field-contract
  "The declared public field or the cause of unavailable class metadata."
  [cname fname static?]
  (let [{^Class cls :class :as available} (t/load-class-info cname)]
    (if cls
      (try
        (when-let [^Field field (Reflector/getField cls fname static?)]
          (let [type (.getType field)
                nullness (when-not (.isPrimitive type)
                           (try
                             (type-use-nullness (.getAnnotatedType field) (delay (null-marked? field)))
                             (catch TypeNotPresentException _ nil)
                             (catch MalformedParameterizedTypeException _ nil)
                             (catch AnnotationFormatError _ nil)
                             (catch LinkageError _ nil)))]
            {:field (cond-> {:type type :final? (Modifier/isFinal (.getModifiers field))
                             :descriptor (Type/getDescriptor type)
                             :origin (.get class-origins (.getDeclaringClass field))
                             :declaring (.getName (.getDeclaringClass field))
                             :name (.getName field)}
                      nullness (assoc :nullness nullness))}))
        (catch LinkageError error {:reason (t/linkage-reason error)})
        (catch SecurityException error {:reason (t/linkage-reason error)}))
      available)))

(defn field-info [cname fname static?]
  (:field (field-contract cname fname static?)))

(defn field-class [cname fname static?]
  (some-> ^Class (:type (field-info cname fname static?)) .getName))

(defn has-field? [cname fname]
  (boolean (or (field-class cname fname true) (field-class cname fname false))))

(defn has-class? [cname] (some? (t/load-class cname)))

;; An omitted parameter vector applies to every overload.
(def ^:private nullable-returns
  #{["java.util.Map" "get"] ["java.util.Map" "remove" ["java.lang.Object"]]
    ["java.util.Map" "put" ["java.lang.Object" "java.lang.Object"]]
    ["java.util.Map" "putIfAbsent" ["java.lang.Object" "java.lang.Object"]]
    ["java.util.Map" "replace" ["java.lang.Object" "java.lang.Object"]]
    ["java.util.Queue" "poll"] ["java.util.Queue" "peek"]
    ["java.lang.System" "getenv" ["java.lang.String"]]
    ["java.lang.System" "getProperty" ["java.lang.String"]]
    ["java.util.Properties" "getProperty" ["java.lang.String"]]
    ["java.lang.Class" "getResource"]
    ["java.util.regex.Matcher" "group"]})

(defn nullable-return? [cname mname params]
  (boolean (some (fn [[c m ps]]
                   (and (= m mname)
                        (or (nil? ps) (= ps params))
                        (when-let [^Class owner (t/load-class c)]
                          (when-let [^Class k (t/load-class cname)] (.isAssignableFrom owner k)))))
                 nullable-returns)))

(defn short-name [cname]
  (if (re-matches #"java\.lang\.[A-Z]\w*" cname) (subs cname 10) cname))
