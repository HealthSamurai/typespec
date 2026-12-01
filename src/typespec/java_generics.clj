(ns typespec.java-generics
  "Reflective substitutions for Java class parameters and their use-site annotations."
  (:import [java.lang.annotation Annotation AnnotationFormatError]
           [java.lang.reflect AnnotatedElement AnnotatedParameterizedType AnnotatedType AnnotatedWildcardType Executable Field
            GenericArrayType MalformedParameterizedTypeException Member Method ParameterizedType TypeVariable WildcardType]))

(defn argument-class [argument]
  (if (map? argument) (:class argument) argument))

(defn argument-nullness-known? [argument]
  (and (map? argument)
       (or (some some? (:nullness argument))
           (some argument-nullness-known? (:args argument)))))

(defn argument-nullness-conflict [expected actual]
  (letfn [(walk [path expected actual]
            (when (and (map? expected) (map? actual) (= (:class expected) (:class actual)))
              (some (fn [[i target source]]
                      (when (= (argument-class target) (argument-class source))
                        (let [next-path (conj path (inc i))
                              required (get (:nullness expected) i)
                              observed (get (:nullness actual) i)]
                          (if (and required observed (not= required observed))
                            {:path next-path :required required}
                            (walk next-path target source)))))
                    (map vector (range) (:args expected) (:args actual)))))]
    (walk [] expected actual)))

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

(defn null-marked? [^Member member]
  (let [owner (.getDeclaringClass member)]
    (declaration-null-marked? owner (if (instance? Executable member) member owner))))

(defn type-use-nullness [^AnnotatedType annotated marked?]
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
      (instance? GenericArrayType ty)
      (let [component (generic-model lookup (.getGenericComponentType ^GenericArrayType ty) (dec depth))]
        ;; The array class alone would erase a parameterized component.
        (when (and component (empty? (:args component)))
          (.arrayType ^Class (model-class component))))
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
  (when-not (:variance model)
    (if (map? model)
      (let [name (.getName ^Class (:raw model))
            args (mapv exact-type-argument (:args model))
            nullness (mapv :use-nullness (:args model))]
        (if (empty? args)
          name
          (when (every? some? args)
            (cond-> {:class name :args args}
              (some some? nullness) (assoc :nullness nullness)))))
      (some-> ^Class model .getName))))

(defn- described-bound [lookup ^AnnotatedType bound marked?]
  (let [model (annotate-model (generic-model lookup (.getType bound) 16) bound marked?)]
    (when-let [argument (exact-type-argument model)]
      {:argument argument :nullness (:use-nullness model)})))

(defn- lower-bounds [lookup signature marked?]
  (when (instance? AnnotatedParameterizedType signature)
    (not-empty
     (into {}
           (keep-indexed (fn [i usage]
                           (when (instance? AnnotatedWildcardType usage)
                             (let [[^AnnotatedType bound & more] (.getAnnotatedLowerBounds ^AnnotatedWildcardType usage)]
                               (when (and bound (empty? more))
                                 (when-let [description (described-bound lookup bound marked?)]
                                   [i description]))))))
           (.getAnnotatedActualTypeArguments ^AnnotatedParameterizedType signature)))))

(defn- wildcard-argument [lookup ^AnnotatedWildcardType wildcard marked?]
  (let [[lower & other-lower] (.getAnnotatedLowerBounds wildcard)
        [^AnnotatedType upper & other-upper] (.getAnnotatedUpperBounds wildcard)]
    (cond
      (and lower (empty? other-lower))
      (some-> (described-bound lookup lower marked?) (assoc :variance :super))

      (and upper (empty? other-upper))
      (if (and (= Object (.getType upper)) (nil? (type-use-nullness upper (delay false))))
        {:argument "java.lang.Object" :variance :unbounded}
        (some-> (described-bound lookup upper marked?) (assoc :variance :extends))))))

(defn- parameterized-description [lookup model signature marked?]
  (let [^Class raw (model-class model)]
    (when (and raw (instance? AnnotatedParameterizedType signature))
      (let [slots (mapv (fn [child usage]
                          (if (instance? AnnotatedWildcardType usage)
                            (wildcard-argument lookup usage marked?)
                            (when-let [argument (exact-type-argument child)]
                              {:argument argument :nullness (:use-nullness child)})))
                        (:args model) (.getAnnotatedActualTypeArguments ^AnnotatedParameterizedType signature))]
        (when (some #(and % (not= :unbounded (:variance %))) slots)
          {:class (.getName raw) :args (mapv :argument slots)
           :variance (mapv :variance slots) :nullness (mapv :nullness slots)})))))

(defn- bounded-type-argument [lookup model signature marked?]
  (let [description (parameterized-description lookup model signature marked?)]
    (when (every? some? (:args description)) description)))

(defn- argument-model [load-class argument nullness]
  (when-let [raw (load-class (argument-class argument))]
    {:raw raw :use-nullness nullness
     :args (mapv (fn [i child] (argument-model load-class child (get (:nullness argument) i)))
                 (range) (:args argument))}))

(defn- receiver-bindings [load-class ^Class receiver {:keys [args nullness variance]}]
  (let [variables (.getTypeParameters receiver)]
    (when (= (count variables) (count args))
      (zipmap variables
              (map-indexed (fn [i argument]
                             (when-let [model (argument-model load-class argument (get nullness i))]
                               (if-let [bound (get variance i)] (assoc model :variance bound) model)))
                           args)))))

(defn compatible-receiver-class [load-class ^Class lookup class-name receiver-type]
  (when-let [owner (:owner receiver-type)]
    (when-let [^Class observed (if (= owner class-name) lookup (load-class owner))]
      (when (.isAssignableFrom lookup observed) observed))))

(defn projected-arguments
  "Argument descriptions in the order declared by the generic ancestor.
  When the receiver describes captures, keep their variance through direct substitution.
  Unresolved argument positions are nil."
  [load-class class-name receiver-type super-name]
  (when (or (not= class-name super-name) receiver-type)
    (try
      (let [^Class declared (load-class class-name)
            ^Class owner (load-class super-name)]
        (when (and declared owner (.isAssignableFrom owner declared))
          (let [observed (compatible-receiver-class load-class declared class-name receiver-type)
                receiver (or observed declared)
                bindings (when observed (receiver-bindings load-class observed receiver-type))]
            (mapv (fn [variable]
                    (let [model (if (= owner receiver)
                                  (get bindings variable)
                                  (inherited-argument receiver owner variable bindings))]
                      (let [variance (:variance model)
                            argument (exact-type-argument (if variance (dissoc model :variance) model))]
                        (when argument
                          (cond-> {:argument argument :nullness (:use-nullness model)}
                            variance (assoc :variance variance))))))
                  (.getTypeParameters owner)))))
      (catch TypeNotPresentException _ nil)
      (catch MalformedParameterizedTypeException _ nil)
      (catch AnnotationFormatError _ nil)
      (catch LinkageError _ nil))))

(defn field-signature [load-class class-name ^Field field receiver-type]
  (let [owner (.getDeclaringClass field)
        marked? (delay (null-marked? field))
        usage (.getAnnotatedType field)
        generic (.getGenericType field)
        actual (delay (projected-arguments load-class class-name receiver-type (.getName owner)))
        variables (delay (vec (.getTypeParameters owner)))
        lookup (fn [variable]
                 (when-let [i (first (keep-indexed #(when (= variable %2) %1) @variables))]
                   (when-let [{:keys [argument nullness]} (get @actual i)]
                     (argument-model load-class argument nullness))))
        model (when (or (instance? TypeVariable generic) (instance? ParameterizedType generic)
                        (instance? GenericArrayType generic))
                (annotate-model (generic-model lookup generic 16) usage marked?))
        argument (exact-type-argument model)
        lower (lower-bounds lookup usage marked?)
        bounds (when-not argument (bounded-type-argument lookup model usage marked?))]
    (cond-> {:nullness (type-use-nullness usage marked?)}
      lower (assoc :lower-bounds lower)
      (some some? (:variance bounds)) (assoc :argument-bounds bounds)
      argument (assoc :generic {:argument argument :nullness (:use-nullness model)}))))

(defn executable-inputs [lookup ^Executable executable]
  (try
    (let [parameters (.getGenericParameterTypes executable)
          usages (delay (.getAnnotatedParameterTypes executable))
          marked? (delay (null-marked? executable))]
      ;; Constructors of inner classes may omit implicit parameters in the generic signature.
      (when (= (.getParameterCount executable) (count parameters))
        (into {}
              (keep-indexed (fn [i parameter]
                              (when (or (instance? TypeVariable parameter) (instance? GenericArrayType parameter)
                                        (instance? ParameterizedType parameter))
                                (when-let [raw (generic-model lookup parameter 16)]
                                  (when-let [usage (get @usages i)]
                                    (let [model (annotate-model raw usage marked?)
                                          exact (exact-type-argument model)
                                          described (when-not exact (parameterized-description lookup model usage marked?))
                                          partial? (some nil? (:args described))]
                                      (cond
                                        (or exact (and described (not partial?)))
                                        (let [argument (or exact described)]
                                          [i {:class (argument-class argument) :nullness (:use-nullness model)
                                              :argument (when (map? argument) argument)}])

                                        (and partial? (.isInterface ^Class (model-class model)))
                                        [i {:callback-argument described}])))))))
              parameters)))
    (catch TypeNotPresentException _ nil)
    (catch MalformedParameterizedTypeException _ nil)
    (catch AnnotationFormatError _ nil)
    (catch LinkageError _ nil)))

(def ^:private functional-result-slots
  {"java.util.function.Function" [1 1]
   "java.util.function.BiFunction" [2 2]
   "java.util.function.Supplier" [0 0]
   "java.util.concurrent.Callable" [0 0]})

(defn- mentions-variable? [variable type depth]
  (cond
    (= variable type) true
    (nil? type) false
    (zero? depth) true
    (instance? ParameterizedType type)
    (let [^ParameterizedType usage type]
      (or (mentions-variable? variable (.getOwnerType usage) (dec depth))
          (some #(mentions-variable? variable % (dec depth)) (.getActualTypeArguments usage))))
    (instance? WildcardType type)
    (let [^WildcardType usage type]
      (some #(mentions-variable? variable % (dec depth)) (concat (.getUpperBounds usage) (.getLowerBounds usage))))
    (instance? GenericArrayType type)
    (mentions-variable? variable (.getGenericComponentType ^GenericArrayType type) (dec depth))))

(defn- callback-result-template [^Method method result]
  (let [[^TypeVariable variable & other-variables] (.getTypeParameters method)]
    (when (and variable (empty? other-variables))
      (let [direct? (= variable result)
            wrapped? (and (instance? ParameterizedType result)
                          (= [variable] (vec (.getActualTypeArguments ^ParameterizedType result))))
            [^Class bound & other-bounds] (.getBounds variable)]
        (when (and (or direct? wrapped?) (instance? Class bound) (empty? other-bounds))
          (let [[[index usage] & other-usages]
                (keep-indexed #(when (mentions-variable? variable %2 16) [%1 %2]) (.getGenericParameterTypes method))]
            (when (and (instance? ParameterizedType usage) (empty? other-usages))
              (let [^ParameterizedType callback usage
                    ^Class raw (.getRawType callback)
                    [slot arity] (get functional-result-slots (.getName raw))
                    arguments (vec (.getActualTypeArguments callback))
                    output (get arguments slot)]
                (when (and (some? slot)
                           (or (= variable output)
                               (and (instance? WildcardType output)
                                    (empty? (.getLowerBounds ^WildcardType output))
                                    (= [variable] (vec (.getUpperBounds ^WildcardType output)))))
                           (not-any? #(mentions-variable? variable % 16) (keep-indexed #(when (not= %1 slot) %2) arguments)))
                  {:index index :arity arity :bound (.getName bound) :direct? direct?})))))))))

(defn method-signature [load-class ^Class receiver ^Method method receiver-type]
  (try
    (let [erased (.getReturnType method)
          owner (.getDeclaringClass method)
          bindings (when receiver-type (receiver-bindings load-class receiver receiver-type))
          lookup (fn [^TypeVariable variable]
                   (when (= owner (.getGenericDeclaration variable))
                     (if (= receiver owner)
                       (get bindings variable)
                       (inherited-argument receiver owner variable bindings))))
          generic (.getGenericReturnType method)
          model (generic-model lookup generic 16)
          ^Class nominal (model-class model)
          return (if (and nominal (.isAssignableFrom erased nominal)) nominal erased)
          inputs (executable-inputs lookup method)
          callback-result (callback-result-template method generic)]
      (cond-> {:return (.getName ^Class return)}
        (seq inputs) (assoc :generic-inputs inputs)
        callback-result (assoc :callback-result-template callback-result)
        (and (= return nominal) (:use-nullness model)) (assoc :type-variable-nullness (:use-nullness model))
        (and (= return nominal) (seq (:args model)))
        (merge
         (let [models (:args model)
               reflected-arguments (when (instance? ParameterizedType generic)
                                     (.getActualTypeArguments ^ParameterizedType generic))
               ;; A wildcard's upper bound can describe reads without identifying an invariant argument.
               observed (if reflected-arguments
                          (mapv (fn [argument value]
                                  (if (instance? WildcardType argument)
                                    (let [[upper & more] (.getUpperBounds ^WildcardType argument)]
                                      (when (empty? more) (generic-model lookup upper 16)))
                                    value))
                                reflected-arguments models)
                          models)
               covariant-slots (into #{}
                                     (keep-indexed (fn [i argument]
                                                     (when (and (instance? WildcardType argument)
                                                                (empty? (.getLowerBounds ^WildcardType argument)))
                                                       i)))
                                     reflected-arguments)
               element-upper-bound (when (and (= 1 (count models)) (contains? covariant-slots 0))
                                     (or (some-> ^Class (model-class (first observed)) .getName)
                                         "java.lang.Object"))
               wildcard? (some #(instance? WildcardType %) reflected-arguments)
               usage (when wildcard? (.getAnnotatedReturnType method))
               marked? (delay (null-marked? method))
               lower (when (some #(and (instance? WildcardType %)
                                       (seq (.getLowerBounds ^WildcardType %))) reflected-arguments)
                       (lower-bounds lookup usage marked?))
               bounds (when wildcard?
                        (bounded-type-argument lookup (annotate-model model usage marked?) usage marked?))
               exact (mapv exact-type-argument models)]
           {:classes (mapv #(let [^Class cls (model-class %)]
                             (when (and cls (not= Object cls)) (.getName cls)))
                           observed)
            :argument-nullness (mapv :use-nullness observed)
            :element-upper-bound element-upper-bound
            :covariant-slots covariant-slots
            :lower-bounds lower
            :argument-bounds (when (some some? (:variance bounds)) bounds)
            :exact (when (every? some? exact) exact)}))))
    (catch TypeNotPresentException _ nil)
    (catch MalformedParameterizedTypeException _ nil)
    (catch AnnotationFormatError _ nil)
    (catch LinkageError _ nil)))

(defn functional-receiver [load-class class-name {:keys [args variance nullness]}]
  (if-not (some some? variance)
    {:owner class-name :args args :nullness nullness}
    (try
      (when-let [^Class owner (load-class class-name)]
        (let [variables (.getTypeParameters owner)]
          (when (= (count variables) (count args))
            (let [ground (mapv (fn [^TypeVariable variable argument kind]
                                 (if-not kind
                                   argument
                                   ;; A dependent or intersection bound needs a separate proof.
                                   (let [[bound & other] (.getBounds variable)]
                                     (when (and (instance? Class bound) (empty? other))
                                       (if (= :unbounded kind)
                                         (.getName ^Class bound)
                                         (when-let [^Class actual (load-class (argument-class argument))]
                                           (when (.isAssignableFrom ^Class bound actual)
                                             argument)))))))
                               variables args variance)]
              (when (every? true? (map #(or (nil? %1) (some? %2)) args ground))
                {:owner class-name :args ground :nullness nullness})))))
      (catch TypeNotPresentException _ nil)
      (catch MalformedParameterizedTypeException _ nil)
      (catch LinkageError _ nil))))
