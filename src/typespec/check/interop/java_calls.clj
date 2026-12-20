(in-ns 'typespec.check)

(defn- java-stream-method-result [ctx node receiver cname {:keys [name params]}]
  (when-let [operation (case [name params]
                         (["stream" []] ["parallelStream" []]) :source
                         ["count" []] :count
                         ["toList" []] :list
                         (["findFirst" []] ["findAny" []]) :find
                         nil)]
    (let [env (:env ctx)
          members (remove #(= :nil (:t %)) (t/read-members env receiver))
          owner (t/class-type cname)
          optional? (= "java.util.Optional" cname)
          collection? (and (= :source operation) (t/sub? env owner (t/class-type "java.util.Collection")))
          stream? (and (not= :source operation) (t/sub? env owner (t/class-type "java.util.stream.Stream")))]
      (when (and (seq members) (or (and (= :source operation) optional?) collection? stream?))
        (let [results (for [member members
                            :let [[lower upper] (length/bounds member)
                                  element (or (:java-element-value member) (:java-list-elements member))]]
                        (case operation
                          :source (if optional?
                                    (some-> (java-optional-facts ctx member) java-optional-stream)
                                    (when element (java-stream-result element lower upper)))
                          :count (when element (java-count-result "long" lower upper))
                          :list (when element
                                  (if (and (= t/never element) (pos? lower))
                                    t/never
                                    (length/with-bounds
                                     (assoc (annotated-java-type "java.util.List" :non-null nil)
                                            :java-list-elements element :java-factory-list? true)
                                     lower (if (= t/never element) 0 upper))))
                          :find (when element
                                  (if (= 0 upper)
                                    (java-optional-result ctx :empty t/never)
                                    (let [present (java-required-value ctx element)]
                                      (when (t/nilable? (assoc env :strict-nil true) element)
                                        (report! ctx node "TSP2531" (str "Stream." name " may select nil")))
                                      (cond
                                        (not= t/never present) (java-optional-result ctx (if (pos? lower) :present :maybe) present)
                                        (zero? lower) (java-optional-result ctx :empty t/never)
                                        :else t/never))))))]
          (when (every? some? results)
            (t/with-assumption (apply t/union results) (t/assumption receiver))))))))

(defn- java-stream-filtered [element lower upper returned split]
  (cond
    (= (t/lit true) returned) (java-stream-result element lower upper)
    (= (t/lit false) returned) (java-stream-result t/never 0 0)
    :else
    (let [[kept rejected] (if split (split element) [element element])]
      (if (= t/never kept)
        (java-stream-result t/never 0 0)
        (java-stream-result kept (if (= t/never rejected) lower 0) upper)))))

(defn- java-stream-intermediate-result [ctx node receiver cname {:keys [name params]} arg-nodes arg-types]
  (when-let [operation (case [name params]
                         ["map" ["java.util.function.Function"]] :map
                         ["filter" ["java.util.function.Predicate"]] :filter
                         ["limit" ["long"]] :limit
                         ["skip" ["long"]] :skip
                         nil)]
    (let [env (:env ctx)]
      (when (t/sub? env (t/class-type cname) (t/class-type "java.util.stream.Stream"))
        (let [members (remove #(= :nil (:t %)) (t/read-members env receiver))
              input (first arg-types)
              slicing? (#{:limit :skip} operation)
              literal (when slicing? (:val (t/resolve-t env input)))
              index (when (and (integer? literal) (<= Long/MIN_VALUE literal Long/MAX_VALUE)) (long literal))]
          (cond
            (and index (neg? index))
            (do (report! ctx (or (first arg-nodes) node) "TSP2345" (str "Stream." name " requires a non-negative size"))
                t/never)
            (and (not slicing?) (= t/nil-t input)) t/never
            (and (= :limit operation) (= 0 index)) (java-stream-result t/never 0 0)
            (and (seq members) (every? :java-element-value members))
            (let [returned (when-not slicing? (java-callback-return ctx input 1))
                  split (when (and (= :filter operation) (not (:guards-disabled? ctx)))
                          (filter-splitter ctx (first arg-nodes)))]
              (t/with-assumption
               (apply t/union
                      (for [member members
                            :let [[lower upper] (length/bounds member)
                                  element (:java-element-value member)]]
                        (case operation
                          :map (java-stream-result (or returned t/unknown) lower upper)
                          :filter (java-stream-filtered element lower upper returned split)
                          :limit (if index (java-stream-result element (min lower index) (min (or upper index) index))
                                     (java-stream-result element 0 upper))
                          :skip (if index (java-stream-result element (max 0 (- lower index))
                                                              (when upper (max 0 (- upper index))))
                                    (java-stream-result element 0 upper)))))
               (or (t/assumption receiver) (t/assumption input))))))))))

(defn- callback-result-class [member]
  (case (:t member)
    :class (:name member)
    :lit (if (number? (:val member))
           (or (some-> ^Class (t/literal-number-class member) .getName) "java.lang.Number")
           (.getName ^Class (class (:val member))))
    :prim (or (:java-boxed-class member)
              (if (#{:int :double :number} (:name member))
                "java.lang.Number"
                (t/prim->class (:name member))))
    nil))

(defn- apply-java-callback-result [ctx candidates arg-nodes arg-types]
  (let [{:keys [index arity bound direct?] :as template} (:callback-result-template (first candidates))]
    (if (and template (every? #(= template (:callback-result-template %)) (rest candidates)))
      (if-let [returns (java-callback-return ctx (get arg-types index) arity)]
        (let [env (:env ctx)
              classes (distinct (map callback-result-class (remove #(= :nil (:t %)) (t/read-members env returns))))
              [class-name & other-classes] classes
              expected (t/union t/nil-t (t/class-type bound))]
          (when (not= "java.lang.Object" bound)
            (assignable! ctx (get arg-nodes index) returns expected))
          (if (and class-name (empty? other-classes) (t/sub? env returns expected))
            (mapv (fn [method]
                    (if direct?
                      (assoc method :ret class-name)
                      (assoc method :type-arguments [class-name])))
                  candidates)
            candidates))
        candidates)
      candidates)))

(defn- configured-static-result [ctx method label result {:keys [class nullability]}]
  (coverage/trusted! ctx :java-return-contract)
  (let [nullness (or nullability
                     (:return-nullness method)
                     (when (t/nilable? (dissoc (:env ctx) :strict-nil) result) :nullable)
                     (when (::java-non-null (meta result)) :non-null))]
    (t/with-assumption
     (if nullness
       (annotated-java-type class nullness (str label " may return null"))
       (t/platform (jvm-value-type class) (java/short-name class)))
     :java-return-contract)))

(defn- java-receiver-return [ctx member {:keys [declaring descriptor modifiers name ret return-nullness]}]
  (when (and (get-in ctx [:env :strict-nil]) member (not return-nullness)
             (string? descriptor) (= declaring ret))
    (when-let [^Class owner (t/load-class declaring)]
      (let [exact? (and (= declaring (:name member)) (::t/exact-jvm-class (meta member)))]
        ;; An exact receiver or final implementation establishes which method runs.
        (when (and (or exact? (Modifier/isFinal (or modifiers 0)) (Modifier/isFinal (.getModifiers owner)))
                   (java-bytecode/returns-receiver? owner name descriptor))
          (cond-> (annotated-java-type ret :non-null nil)
            exact? (vary-meta assoc ::t/exact-jvm-class true)))))))

(defn- matched-regex-group [ctx node receiver method arg-types]
  (when (and (= "java.util.regex.Matcher" (:declaring method)) (= "group" (:name method)))
    (let [params (:params method)
          group (cond (empty? params) 0
                      (= ["int"] params) (let [{:keys [t val]} (first arg-types)]
                                            (when (and (= :lit t) (integer? val)) val)))
          members (remove #(= :nil (:t %)) (t/read-members (:env ctx) receiver))]
      (when (or (and node (identical? node (::guarded-group-read ctx)))
                (and (some? group) (seq members)
                     (every? #(contains? (:matched-regex-groups %) group) members)))
        (t/prim :string)))))

(declare ^:private check-string-format-array!)

(defn- substring-index [ctx type]
  (if (and (= :lit (:t type)) (number? (:val type)))
    (if-some [n (checked-int-index (:val type))] [n n] :overflow)
    (when-let [[lo hi :as bounds] (fixed-integer-bounds ctx type)]
      (cond
        (or (> lo Integer/MAX_VALUE) (< hi Integer/MIN_VALUE)) :overflow
        (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE) bounds))))

(defn- exact-slice [source start end]
  (when-let [size (literal-string-size source)]
    (let [^String text (:val source)
          split? (fn [i] (and (< 0 i size)
                              (Character/isHighSurrogate (.charAt text (dec i)))
                              (Character/isLowSurrogate (.charAt text i))))]
      (when (and (<= 0 start end size) (<= (- end start) 4096)
                 (not (split? start)) (not (split? end)))
        (vary-meta (t/lit (subs text start end)) assoc ::bounded-str true)))))

(defn- substring-result [ctx node label nodes [source start end :as inputs] result]
  (let [a (substring-index ctx start)
        b (when end (substring-index ctx end))
        [start-min start-max] (when (vector? a) a)
        [end-min end-max] (when (vector? b) b)
        [shortest longest] (string-argument-bounds ctx source)
        fail (fn [index kind message]
               (when-not (identical? node (get ctx kind))
                 (report! ctx (nth nodes (dec index)) "TSP330-02" (str label " " message)))
               t/never)]
    ;; A computed argument may throw before the index check is reached.
    (when (and (identical? node (::expected-string-index-throw ctx))
               (every? literal-node? (rest (:children node)))
               (every? #(integer? (:val %)) nodes)
               (literal-string-size source)
               start-min (<= 0 start-min)
               (if (= "String.charAt" label)
                 (< start-max shortest)
                 (if end
                   (and end-min (<= start-max end-min end-max shortest))
                   (<= start-max shortest))))
      (report! ctx node "TSP420-05"
               (str label " returns normally for these indices, so the expected exception is never thrown")))
    (cond
      (and (not= label "subs") (or (= :overflow a) (= :overflow b))) result
      (= :overflow a) (fail 1 ::expected-subs-overflow "start cannot be represented as a JVM int")
      (= :overflow b) (fail 2 ::expected-subs-overflow "end cannot be represented as a JVM int")
      (and start-max (neg? start-max)) (fail 1 ::expected-subs-bounds "start is negative")
      (and (= "String.charAt" label) longest start-min (>= start-min longest))
      (fail 1 ::expected-subs-bounds (str "index must be less than the string length (at most " longest ")"))
      (= "String.charAt" label) result
      (and end-max (neg? end-max)) (fail 2 ::expected-subs-bounds "end is negative")
      (and start-min end-max (> start-min end-max))
      (fail 2 ::expected-subs-bounds "end is before the start")
      (and longest start-min (> start-min longest))
      (fail 1 ::expected-subs-bounds (str "start exceeds the maximum string length " longest))
      (and longest end-min (> end-min longest))
      (fail 2 ::expected-subs-bounds (str "end exceeds the maximum string length " longest))
      :else
      (let [[lo hi] (if end [end-min end-max] [shortest longest])]
        (if (and start-min lo hi (<= 0 start-min) (<= 0 lo) (<= start-min hi))
          (t/with-assumption
           (or (when (and (= start-min start-max) (= lo hi))
                 (exact-slice source start-min lo))
               (length/with-bounds result (max 0 (- lo start-max)) (- hi start-min)))
           (or (t/assumption result) (some t/assumption inputs)))
          result)))))

(defn- java-call [ctx node member-node cname mname static? arg-nodes field-fallback
                  & [{:keys [tags receiver overloads source-class argument-types unresolved-instance]}]]
  (let [member (when receiver (t/remove-nil (:env ctx) receiver))
        source-interface (when-not static? (get-in ctx [:env :source-class-imports :java-interfaces cname]))
        static-returns (when static? (get-in ctx [:env :java-static-returns]))
        return-contract-for (when (seq static-returns)
                              (fn [method]
                                (get static-returns [(:declaring method) mname (:params method)])))
        receiver-type (when (and (not static?) (= :class (:t member)))
                        (t/java-receiver-arguments member))
        ms (map (fn [method]
                  (let [method (assoc method :name mname)
                        owner (:lookup-class method cname)
                        inputs (java-callback-inputs ctx receiver owner mname (:params method))
                        generic-inputs (when receiver
                                         (or (java-collection-write-inputs ctx receiver owner mname (:params method))
                                             (java-map-write-inputs ctx receiver owner mname (:params method))
                                             (java-bulk-write-inputs ctx receiver owner mname (:params method))))]
                    (cond-> method
                      (and (= "java.lang.Class" (:declaring method)) (:java-class-target member))
                      (assoc :class-target (:java-class-target member))
                      (and (= "java.lang.Class" (:declaring method)) (some? (:java-class-array? member)))
                      (assoc :class-array? (:java-class-array? member))
                      (and (= "java.lang.Class" (:declaring method)) (= "isAssignableFrom" mname)
                           (= ["java.lang.Class"] (:params method)))
                      (assoc :parameter-nullness [:non-null])
                      (reflective-array-constructor? method)
                      (assoc :parameter-nullness [:non-null :non-null])
                      (or (java-pattern-compile? method) (java-pattern-matcher? method))
                      (assoc :parameter-nullness [:non-null])
                      (or (java-list-of? method) (java-map-of? method) (java-map-entry? method))
                      (assoc :parameter-nullness (vec (repeat (count (:params method)) :non-null)))
                      (or (java-list-copy? method) (java-array-as-list? method)
                          (java-map-copy? method) (java-map-of-entries? method)
                          (and (java-stream-factory? method) (= ["[Ljava.lang.Object;"] (:params method))))
                      (assoc :parameter-nullness [:non-null])
                      (and (java-optional-factory? method) (= "of" mname))
                      (assoc :parameter-nullness [:non-null])
                      (and (= "java.util.Optional" (:declaring method)) (#{"map" "flatMap" "filter" "or"} mname))
                      (assoc :parameter-nullness [:non-null])
                      (and (= "java.util.stream.Stream" (:declaring method)) (java-stream-callback? mname (:params method)))
                      (assoc :parameter-nullness [:non-null])
                      (java-map-default-method? ctx cname method)
                      (update :generic-inputs dissoc 1)
                      inputs (assoc :callback-input-types {0 inputs})
                      generic-inputs (assoc :generic-inputs generic-inputs))))
                (or overloads
                    (if source-interface
                      (or (get-in source-interface [:methods mname])
                          (java/methods-named "java.lang.Object" mname false))
                      (java/methods-named cname mname static? receiver-type))))
        field (when (and (empty? arg-nodes)
                               (case field-fallback
                                 :no-methods (empty? ms)
                                 :no-zero-arg-method (not-any? #(empty? (:params %)) ms)
                                 false))
                (java/field-info cname mname static? receiver-type))
        shown (java/short-name (or source-class cname))
        label (str shown "." mname)
        methods (when (and (not field) (seq ms)) (if tags (tagged-java-overload ctx tags label ms) ms))
        arg-types (or argument-types (infer-java-arguments ctx arg-nodes methods))
        contract-class (or unresolved-instance cname)
        failure (when (and (not (or source-class source-interface)) (not field) (empty? ms))
                  (java/method-resolution-failure contract-class))
        result
        (cond
          failure (do (unavailable-java-contract! ctx member-node contract-class failure)
                      (unknown-at ctx member-node (t/unknown-from :unresolved-java) :unresolved-java contract-class))
          (not (if source-interface
                 (or (:complete? source-interface) (seq ms))
                 (or (java/has-class? cname) (and source-class (seq ms))))) t/unknown
          field (java-field-type field)
          (empty? ms) (do (report! ctx member-node "TSP2339"
                                   (str shown " has no " (when static? "static ") "method " mname
                                        (suggestions/hint-suffix (symbol mname) (map symbol (java/method-names cname)))))
                          t/unknown)
          :else
          (let [candidates (when (seq methods)
                             (checked-java-overloads (cond-> ctx static? (assoc :java-direct? true))
                                                     node label arg-nodes arg-types methods))
                candidates (apply-java-callback-result ctx candidates arg-nodes arg-types)
                index-check? (and (seq candidates) (every? java-objects-index-check? candidates))
                rets (distinct
                      (for [method candidates
                            :let [owner (:lookup-class method cname)
                                  return-contract (when return-contract-for (return-contract-for method))
                                  x509? (and (= "java.security.cert.CertificateFactory" (:declaring method))
                                             (= ["java.io.InputStream"] (:params method))
                                             (#{"generateCertificate" "generateCertificates"} mname)
                                             (:java-x509-factory? (t/remove-nil (:env ctx) receiver)))
                                  [element element-nullness fields argument]
                                  (when (= "java.lang.Object" (:ret method))
                                    (java-read-element ctx receiver owner mname (:params method)))
                                  future-value (when (and (= "java.lang.Object" (:ret method))
                                                          (= "get" mname)
                                                          (#{[] ["long" "java.util.concurrent.TimeUnit"]} (:params method)))
                                                 (java-receiver-fact ctx receiver owner "java.util.concurrent.Future" :future-result))
                                  entry-value (when (and (= "java.lang.Object" (:ret method))
                                                         (nil? (:return-nullness method))
                                                         (#{["getKey" []] ["getValue" []] ["setValue" ["java.lang.Object"]]}
                                                          [mname (:params method)]))
                                                (if (and (= "setValue" mname)
                                                         (java-receiver-fact ctx receiver owner "java.util.Map$Entry" immutable-entry-items))
                                                  (do (report! ctx member-node "TSP2345" "Map.Entry.setValue cannot modify an unmodifiable entry")
                                                      t/never)
                                                  (let [index (if (= "getKey" mname) 0 1)]
                                                    (java-receiver-fact ctx receiver owner "java.util.Map$Entry"
                                                                        #(java-entry-field-type % index)))))
                                  list-value (java-list-method-result ctx member-node receiver owner method arg-nodes arg-types)
                                  optional-value (java-optional-method-result ctx member-node receiver method arg-nodes arg-types)
                                  map-value (when receiver (java-map-method-result ctx member-node receiver method arg-types))
                                  element-value (when receiver (java-element-method-result ctx receiver owner method))
                                  exception-value (when receiver
                                                    (java-exception-method-result ctx member-node receiver owner method arg-types))
                                  stream-value (when receiver
                                                 (or (java-stream-method-result ctx member-node receiver owner method)
                                                     (java-stream-intermediate-result ctx member-node receiver owner method arg-nodes arg-types)))
                                  result (or future-value entry-value list-value optional-value map-value element-value exception-value stream-value
                                             (when receiver (matched-regex-group ctx node receiver method arg-types))
                                             (when-not static? (java-receiver-return ctx member method))
                                             (java-ret ctx member-node owner
                                                       (cond-> method
                                                         element (assoc :ret element)
                                                         (and x509? (= "generateCertificate" mname))
                                                         (assoc :ret "java.security.cert.X509Certificate")
                                                         (and element-nullness (nil? (:return-nullness method)))
                                                         (assoc :return-nullness element-nullness))
                                                       arg-nodes arg-types))
                                  result (if (and return-contract (not= t/never result))
                                           (configured-static-result ctx method label result return-contract)
                                           result)
                                  result (cond-> result
                                           fields (with-java-class-facts {:java-entry-fields fields})
                                           argument (with-java-class-facts (nested-java-argument-facts argument))
                                           (and x509? (= "generateCertificates" mname))
                                           (with-java-class-facts {:java-element-upper-bound "java.security.cert.X509Certificate"}))]]
                        result))]
            (when (and static? (= "format" mname) (= "java.lang.String" cname)
                       (= 1 (count candidates)) (#{2 3} (count arg-types)))
              (check-string-format-array! ctx node arg-types))
            (when (and index-check? (every? #{t/never} rets) (not-any? #{t/never} arg-types))
              (report! ctx (first arg-nodes) "TSP330-02"
                       (str "Objects." mname " cannot use [" (str/join " " (map t/show arg-types)) "] as an index or range")))
            (if (= 1 (count rets))
              (let [result (first rets)
                    [returned-element & others] (distinct (map #(java-method-element ctx receiver (:lookup-class % cname) mname %)
                                                                candidates))
                    [generic-facts & other-facts]
                    (distinct
                     (map (fn [method]
                            (assoc (select-keys method [:ret :map-classes :map-nullness :type-arguments :type-argument-nullness
                                                       :map-covariant-slots])
                                   :element-upper-bound (java-view-upper-bound ctx receiver (:lookup-class method cname) method)
                                   :argument-bounds (java-view-argument-bounds ctx receiver (:lookup-class method cname) method)
                                   :write-facts (with-java-lower-bounds
                                                  (java-view-write-facts ctx receiver (:lookup-class method cname) method)
                                                  (:lower-bounds method))))
                          candidates))
                    [element-class element-nullness fields argument] returned-element
                    {returned-class :ret args :type-arguments nullness :type-argument-nullness} generic-facts
                    standard? (t/java-generic-parameter-count returned-class)
                    known-args (or (when standard? args) (when argument [argument]))
                    facts (cond-> {}
                            (and element-class (empty? others)) (assoc :java-element-class element-class)
                            (and element-nullness (empty? others)) (assoc :java-element-nullness element-nullness)
                            (and (:element-upper-bound generic-facts) (empty? other-facts)
                                 (not (:java-element-upper-bound (t/remove-nil (:env ctx) result))))
                            (assoc :java-element-upper-bound (:element-upper-bound generic-facts))
                            (and fields (empty? others)) (assoc :java-element-entry-fields fields)
                            (and (:map-classes generic-facts) (empty? other-facts))
                            (assoc :java-map-classes (:map-classes generic-facts))
                            (and (:map-nullness generic-facts) (empty? other-facts))
                            (assoc :java-map-nullness (:map-nullness generic-facts))
                            (and (:map-covariant-slots generic-facts) (empty? other-facts))
                            (assoc :java-map-covariant-slots (:map-covariant-slots generic-facts))
                            (and (:argument-bounds generic-facts) (empty? other-facts))
                            (assoc :java-argument-bounds (:argument-bounds generic-facts))
                            (and (seq (:write-facts generic-facts)) (empty? other-facts))
                            (merge (:write-facts generic-facts))
                            (and known-args (empty? other-facts) (empty? others))
                            (assoc :java-known-args known-args)
                            (and (seq args) (not standard?) (empty? other-facts))
                            (assoc :java-generic-receiver (java-generic-receiver returned-class args nullness)))]
                ;; Annotate the stored value before combining it with the caller's fallback.
                (cond-> result
                  (and (seq facts) (not (java-class-cast? (first candidates)))) (with-java-class-facts facts)
                  (and (not static?)
                       (some #(java-map-default-method? ctx cname %) candidates)
                       (not (java-map-content-members ctx receiver)))
                  (t/union (second arg-types))))
              ;; A configured subtype can differ from the erased return of an alternative.
              (cond
                (and return-contract-for (some return-contract-for candidates)) (apply t/union rets)
                (and (seq candidates) (every? java-list-of? candidates)) (annotated-java-type "java.util.List" :non-null nil)
                (and (seq candidates) (every? java-stream-factory? candidates)) (annotated-java-type "java.util.stream.Stream" :non-null nil)
                index-check? (apply t/union rets)
                (next rets) (unknown-at ctx member-node t/unknown :ambiguous-java-return (str cname "." mname))
                :else t/unknown))))]
    (cond
      (some #(= :never (:t %)) (cons receiver arg-types)) t/never
      (and (not static?) (= "java.lang.String" cname)
           (case mname
             "charAt" (= 1 (count arg-types))
             "substring" (#{1 2} (count arg-types))
             "subSequence" (= 2 (count arg-types))
             false)
           (not (#{:unknown :never} (:t result)))
           (not-any? #(t/nilable? (:env ctx) %) (cons receiver arg-types)))
      (substring-result ctx node label arg-nodes (cons receiver arg-types) result)
      :else result)))

(defn- immediate-map-content [candidates args]
  (let [source (first args)]
    (cond
      (every? #(not= ["java.util.Map"] (:params %)) candidates)
      [(java-map-pair-content []) [0 0]]
      (and (= 1 (count args))
           (or (:java-map-content source) (:java-empty-collection? source)
               (and (= :map (:t source)) (:complete-keys? source) (not (:map-index source)))))
      (java-map-copy-source source))))

(defn- constructor-call [ctx node cname arg-nodes]
  (let [source (get-in ctx [:env :source-class-imports :constructors cname])
        source-match (some #(when (= (count arg-nodes) (count (:params %))) %) source)
        {^Class cls :class reason :reason} (when (and cname (not source)) (java/class-contract-info cname))
        jvm-contract (when cls (java/constructor-contracts cls))
        failure (or (:reason jvm-contract) reason)
        constructors (or source (:constructors jvm-contract))
        abstract? (and cls (Modifier/isAbstract (.getModifiers cls)))
        arg-types (infer-java-arguments ctx arg-nodes (when-not abstract? constructors))
        candidates (when (some? constructors)
                     (let [shown (java/short-name cname)]
                       (cond
                         (empty? constructors)
                         (report! ctx node "TSP2339" (str shown " has no public constructor"))

                         abstract?
                         (report! ctx node "TSP2345" (str shown " is abstract and cannot be constructed"))

                         :else
                         (checked-java-overloads (assoc ctx :java-direct? true)
                                                 node (str "the " shown " constructor") arg-nodes arg-types constructors))))]
    (when failure (unavailable-java-contract! ctx node cname failure))
    (cond
      (some #(= :never (:t %)) arg-types) t/never
      failure (unknown-at ctx (first (:children node)) (t/unknown-from :unresolved-java) :unresolved-java cname)
      (:record source-match)
      (let [record (specialize-record-return ctx node source-match arg-types)]
        (if-let [extension-index (:record-extension-index source-match)]
          (record-with-extension ctx record (nth arg-types extension-index))
          record))
      (and (= "clojure.lang.ExceptionInfo" cname) (#{2 3} (count arg-types)))
      (exception-info-value ctx arg-types)
      (and (seq candidates) (= 2 (count arg-types))
           (#{"clojure.lang.MapEntry" "java.util.AbstractMap$SimpleImmutableEntry"} cname))
      (constructed-entry cname arg-types)
      (and (seq candidates) (= "java.util.AbstractMap$SimpleImmutableEntry" cname)
           (= 1 (count arg-types)) (immutable-entry-items (first arg-types)))
      (constructed-entry cname (immutable-entry-items (first arg-types)))
      ;; Direct instantiation of Object produces a concrete value.
      (= cname "java.lang.Object") (with-meta {:t :class :name cname} {::t/exact-jvm-class true})
      (= cname "java.lang.Boolean") (assoc (t/class-type cname) ::guards/new-boolean true)
      cname (or (standard-exception-constructor-result ctx cname candidates arg-types)
                (let [[content bounds] (when (and (identical? node (::lookup-target ctx)) (seq candidates)
                                                  (#{"java.util.HashMap" "java.util.LinkedHashMap"} cname))
                                         (immediate-map-content candidates arg-types))]
                  (cond-> (vary-meta (jvm-value-type cname) assoc ::t/exact-jvm-class true)
                    content (assoc :java-map-content (dissoc content :unmodifiable?))
                    bounds (length/with-bounds (first bounds) (second bounds)))))
      :else t/unknown)))

(defn- java-receiver-type [ctx target]
  (let [actual (java-expression-type target (infer ctx target))
        hinted (when (and (env/tag-node target) (not (constructor-form-class ctx target)))
                 (env/hint-type (:file ctx) target))
        env (:env ctx)]
    ;; Compatible hints must not erase known nullability or its provenance.
    (eff ctx (if (and hinted
                      (or (#{:unknown :any} (:t actual))
                          (not (t/sub? env (t/remove-nil env actual) hinted))))
               (hinted-value-type env actual hinted) actual))))

(defn- class-name-fix [ctx call target ty]
  (when (and (= :nullable-class (::t/nil-reason (meta ty)))
             (#{'.getName '.getCanonicalName '.getSimpleName '.getTypeName}
              (:val (first (:children call))))
             (= 'clojure.core/class (proofs/stable-proof-head ctx target)))
    (nil-threading-fix call target)))

(defn- check-nil-receiver!
  ([ctx target ty] (check-nil-receiver! ctx target ty nil))
  ([ctx target ty call]
   (when (and (or (not (::parse/memfn-method target))
                  (get-in ctx [:contextual-params (:val target)]))
              (t/nilable? (:env ctx) ty))
     (report! ctx target "TSP2531"
       (str (if (= :nil (:op target)) "Receiver" (parse/unparse target))
            (if (= :nil (:t ty)) " is nil" " may be nil")
            (when-let [w (or (:null-return (meta ty))
                             (when (= :sym (:op target)) (get-in ctx [:why (:val target)]))
                             (when (and (= :list (:op target)) (not= :nil (:t ty)))
                               (unary-nil-reason ctx target (proofs/stable-proof-head ctx target))))]
              (str ": " w)))
       (let [details (nullable-details ctx target ty)]
         (if-let [fixes (class-name-fix ctx call target ty)]
           (assoc details :fixes fixes)
           details))))))

(defn- method-receiver-type [ctx target mname]
  ;; Map views and mutators can expose the receiver after it changes.
  (java-receiver-type (if (and (= :list (:op target))
                               (#{"get" "getOrDefault" "containsKey" "size" "isEmpty"} mname))
                        (assoc ctx ::lookup-target target)
                        ctx) target))

(defn- qualified-instance-call [ctx node member cname args]
  (let [[target & arg-nodes] args
        mname (munge (subs (name (:val member)) 1))]
    (if-not target
      (do (report! ctx node "TSP2554" (str (:val member) " expects a receiver"))
          t/unknown)
      (let [actual (method-receiver-type ctx target mname)
            non-nil (t/remove-nil (:env ctx) actual)
            boxed (t/literal-number-class non-nil)]
        (check-nil-receiver! ctx target actual)
        (cond
          boxed (assignable! ctx target {:t :class :name (.getName ^Class boxed)} {:t :class :name cname})
          (class-symbol-name ctx target) (assignable! ctx target (t/class-type "java.lang.Class") (t/class-type cname))
          :else (assignable! ctx target non-nil (t/class-type cname)))
        (java-call (assoc ctx :java-direct? true) node member cname mname false arg-nodes nil
                   {:tags (java-parameter-tags member) :receiver actual})))))

(defn- instance-field-owner [ctx target ty]
  (check-nil-receiver! ctx target ty)
  (if (class-symbol-name ctx target) "java.lang.Class" (class-of ctx ty)))

(defn- lookup-java-field [ctx node cname fname static? & [receiver]]
  (when cname
    (let [source-fields (when-not static? (get-in ctx [:env :source-class-imports :instance-fields cname]))
          receiver-type (when receiver (t/java-receiver-arguments (t/remove-nil (:env ctx) receiver)))
          jvm-contract (when-not source-fields (java/field-contract cname fname static? receiver-type))
          field (if source-fields
                  (when-let [{:keys [class-name public?] :as entry} (get source-fields (munge fname))]
                    (when (or public? (= cname (:enclosing-source-class ctx)))
                      (assoc entry :type (t/load-class class-name))))
                  (:field jvm-contract))]
      (or field
          (if-let [reason (:reason jvm-contract)]
            (unavailable-java-contract! ctx node cname reason)
            (when (or source-fields (java/has-class? cname))
              (report! ctx node "TSP2339"
                       (str (java/short-name cname) " has no public "
                            (if static? "static" "instance") " field " fname))))))))

(defn- java-field-read [ctx member-node cname fname static? & [receiver]]
  (if-let [{:keys [class-name record-key] :as field} (lookup-java-field ctx member-node cname fname static? receiver)]
    (let [env (:env ctx)
          values (when (and receiver record-key)
                   (map #(get-in % [:req record-key]) (t/members env (t/remove-nil env receiver))))]
      (cond
        (and (seq values) (every? some? values)) (apply t/union values)
        (= "java.lang.Object" class-name) t/unknown
        :else (java-field-type field)))
    t/unknown))

(defn- unknown-java-receiver-result [ctx member-node receiver]
  (if (#{:unknown :any} (:t receiver))
    (or (when (t/unknown-source receiver) (located-unknown-result receiver))
        (unknown-at ctx member-node t/unknown :unknown-java-receiver (:val member-node)))
    t/unknown))

(defn- instance-field-read [ctx target member-node fname]
  (let [ty (java-receiver-type ctx target)]
    (if (= :never (:t ty))
      t/never
      (if-let [owner (instance-field-owner ctx target ty)]
        (java-field-read ctx member-node owner fname false ty)
        (unknown-java-receiver-result ctx member-node (t/resolve-t (:env ctx) ty))))))

(defn- instance-field-call [ctx node fname]
  (let [[head target & more] (:children node)]
    (if (or (nil? target) (seq more))
      (do (run! #(infer ctx %) (args-of node))
          (report! ctx node "TSP2554" (str ".-" fname " expects one receiver"))
          t/unknown)
      (instance-field-read ctx target head fname))))

(defn- dot-field-place [node]
  (when (= :list (:op node))
    (let [[head receiver member :as children] (:children node)
          sym (:val head)
          long-dot? (= '. sym)
          raw-name (cond
                     (and long-dot? (= 3 (count children)) (= :sym (:op member)))
                     (name (:val member))

                     (and (= 2 (count children)) (= :sym (:op head)) (simple-symbol? sym)
                          (str/starts-with? (name sym) ".") (not (#{'. '..} sym)))
                     (subs (name sym) 1))]
      (when raw-name
        (let [forced? (str/starts-with? raw-name "-")]
          {:receiver receiver :long-dot? long-dot? :forced? forced?
           :field-name (if forced? (subs raw-name 1) raw-name)})))))

(defn- field-assignment-target [ctx target]
  (if-let [cname (when (= :sym (:op target)) (java-static? ctx (:val target)))]
    (lookup-java-field ctx target cname (name (:val target)) true)
    (when-let [{:keys [receiver long-dot? forced? field-name]} (dot-field-place target)]
      (let [static-class (when long-dot? (dot-static-class ctx receiver))
            receiver-type (when-not static-class (java-receiver-type ctx receiver))
            cname (or static-class (instance-field-owner ctx receiver receiver-type))
            static? (some? static-class)]
        (when static? (infer ctx receiver))
        (if (and cname (not forced?)
                 (some #(empty? (:params %)) (java/methods-named cname field-name static?)))
          (report! ctx target "TSP2345" "Cannot assign to the result of a Java method")
          (lookup-java-field ctx target cname field-name static? receiver-type))))))

(defn- java-instance-methods [env owner mname]
  (if-let [source (get-in env [:source-class-imports :java-interfaces owner])]
    (get-in source [:methods mname])
    (java/methods-named owner mname false)))

(defn- interface-overloads [env interfaces mname]
  (->> (for [owner interfaces
             method (java-instance-methods env owner mname)]
         (assoc method :lookup-class owner))
       (group-by :params)
       vals
       (map first)
       (sort-by (juxt (comp count :params) :params))
       seq))

(defn- receiver-hint-risk [ctx receiver class-name methods arg-nodes]
  (let [zero-arity (filter #(empty? (:params %)) methods)
        env (assoc (:env ctx) :strict-nil true)
        public? (fn [name] (when-let [^Class cls (t/load-class name)] (Modifier/isPublic (.getModifiers cls))))]
    (if (and (empty? arg-nodes) (= 1 (count zero-arity))
             (:descriptor (first zero-arity))
             (public? class-name) (public? (:declaring (first zero-arity)))
             (not-any? t/may-be-nil-leaf? (t/members env receiver)))
      "safe"
      "review")))

(defn- check-scoped-method-receiver! [ctx target receiver class-name]
  (when-let [^Class owner (t/load-class class-name)]
    (when (Modifier/isPublic (.getModifiers owner))
      (let [present (t/remove-nil (:env ctx) receiver)
            members (t/read-members (:env ctx) present)]
        (when (and (seq members) (not= t/never present)
                   (not-any? #(first (class-instance-parts ctx owner nil %)) members))
          (report! ctx target "TSP2322"
                   (str (t/show present) " cannot be used as a receiver of " (java/short-name class-name))))))))

(defn- method-call [ctx node target member-node mname arg-nodes field-fallback]
  (let [tty (method-receiver-type ctx target mname)
        env (:env ctx)
        inferred (class-of ctx tty)
        local-class (when (= :sym (:op target))
                      (get-in ctx [:compiler-local-classes (:val target)]))
        logical-class (logical-compiler-class ctx target)
        hinted (if-let [tag (env/tag-node target)]
                 (or (constructor-form-class ctx target) (env/hint-class (:file ctx) tag))
                 (case (:op target)
                   :sym (or local-class (compiler-var-class ctx (:val target)))
                   :vector (compiler-vector-class ctx target)
                   logical-class))
        member (single-member ctx (t/remove-nil env tty))
        multiple-parents? (anonymous-java-parents? env member)
        scoped-hint? (or logical-class
                         (and local-class (= local-class hinted)
                              (contains? (::compiler-receiver-hints ctx) (:val target))))
        hinted-methods (when (and hinted (or multiple-parents? scoped-hint?))
                         (filter #(= (count arg-nodes) (count (:params %)))
                                 (java/methods-named hinted mname false)))
        hinted-arity? (boolean (seq hinted-methods))
        direct? (cond
                  (or scoped-hint? (and multiple-parents? hinted)) hinted-arity?
                  (and hinted (or (= "clojure.lang.PersistentVector" inferred)
                                  (= hinted (::catch-class (meta tty)))))
                  (boolean (seq (java/methods-named hinted mname false)))
                  :else (compiler-knows? ctx target))
        cname (cond
                hinted-arity? hinted
                (and hinted (not= hinted inferred) (not (t/primitives hinted))
                     (empty? (java/methods-named inferred mname false))
                     (seq (java/methods-named hinted mname false))) hinted
                :else inferred)
        interfaces (or (:interfaces member)
                       (get-in member [:record :interfaces])
                       (get-in env [:source-class-imports :interfaces inferred]))
        source-class (when (and (contains? (:source-class-names env) cname)
                                (not (java/has-class? cname)))
                       cname)
        generated-parents (when (and multiple-parents? (not hinted-arity?))
                            (cons inferred interfaces))
        overloads (cond
                    source-class (interface-overloads env interfaces mname)
                    generated-parents (interface-overloads env generated-parents mname))
        multiple-owners? (and generated-parents (< 1 (count (distinct (map :lookup-class overloads)))))
        source-field? (and (empty? arg-nodes) field-fallback
                           (contains? (get-in env [:source-class-imports :instance-fields inferred]) (munge mname)))
        zero-arg-owner (when source-field?
                         (some (fn [owner]
                                 (when (some #(empty? (:params %)) (java/methods-named owner mname false)) owner))
                               (concat [cname] interfaces ["java.lang.Object"])))
        source-method? (and source-field? (contains? (get-in env [:source-class-imports :zero-arg-methods inferred])
                                                    (munge mname)))
        read-source-field? (and source-field? (nil? zero-arg-owner) (not source-method?))
        cname (or zero-arg-owner
                  (when source-method? inferred)
                  (when (and (seq interfaces) (empty? (java/methods-named cname mname false)))
                    (some #(when (seq (java/methods-named % mname false)) %) interfaces))
                  cname)
        unclassified (when-not cname (t/resolve-t env tty))]
    (cond
      (nil? target) t/unknown
      (#{:nil :never} (:t unclassified))
      (do (run! #(infer ctx %) arg-nodes)
          (check-nil-receiver! ctx target unclassified)
          t/never)
      read-source-field?
      (do (check-nil-receiver! ctx target tty)
          (java-field-read ctx member-node inferred mname false tty))
      (nil? cname)
      (let [arg-types (mapv #(infer ctx %) arg-nodes)]
        (when (and (#{:unknown :any} (:t unclassified))
                   (or scoped-hint? (not (compiler-knows? ctx target))))
          (report! ctx node "TSP7020" (str "reflective call: the type of " (parse/unparse target) " is unknown")
                   :severity :warning))
        (if (some #(= :never (:t %)) arg-types)
          t/never
          (unknown-java-receiver-result ctx member-node unclassified)))
      :else
      (do
        (check-nil-receiver! ctx target tty node)
        (when (and scoped-hint? hinted-arity? (not (next hinted-methods)) (= hinted cname)
                   (some-> ^Class (t/load-class cname) .getModifiers Modifier/isPublic))
          (check-scoped-method-receiver! ctx target tty (:declaring (first hinted-methods))))
        (when (and (java/has-class? cname) (not direct?))
          (when-let [methods (or overloads (seq (java/methods-named cname mname false)))]
            (if (or multiple-owners? (and generated-parents hinted))
              (report! ctx node "TSP7023"
                       (str "reflective call: " mname " on " (parse/unparse target)
                            (if multiple-owners? " has JVM overloads across its parents"
                                " has no matching overload on the hinted type"))
                       :severity :warning)
              (let [hint (if generated-parents cname (java/short-name (or source-class cname)))]
                (report! ctx node "TSP7023"
                         (str "reflective call, but " (parse/unparse target) " is known to be " hint)
                         :severity :warning
                         ;; An edit on one branch of a cond-> expansion cannot
                         ;; establish the compiler class of the joined receiver.
                         (if (::conditional-result (::parse/display-form target))
                           {}
                           {:fixes [{:title (str "Add hint ^" hint)
                                     ;; A memfn can be reused for unrelated receiver classes.
                                     :risk (if (::parse/memfn-method target) "review"
                                               (receiver-hint-risk ctx tty (or source-class cname) methods arg-nodes))
                                     :edits [{:range {:start [(:row (:pos target)) (:col (:pos target))]
                                                      :end [(:row (:pos target)) (:col (:pos target))]}
                                              :text (str "^" hint " ")}]}]}))))))
        (java-call (assoc ctx :java-direct? direct?)
                   node member-node cname mname false arg-nodes field-fallback
                   {:receiver tty :overloads overloads :source-class source-class
                    :unresolved-instance (::unresolved-instance member)})))))
