(in-ns 'typespec.check)

;; ---- maps and keys ----

(defn- map-members [ctx ty]
  (filter #(= :map (:t %)) (t/read-members (:env ctx) ty)))

(defn- indexed-map-entry [env index k]
  (if-let [value (t/map-of-entry env index k)] [:opt value] [:absent nil]))

(defn- nested-java-argument [member i]
  (let [argument (get (or (:java-type-args member) (:java-known-args member)) i)]
    (when (map? argument) argument)))

(defn- java-super-argument-info [member owner i]
  (when (= :class (:t member))
    (when-let [{:keys [argument nullness]}
               (java/super-type-argument (:name member) (t/java-receiver-arguments member) owner i)]
      (let [class-name (t/java-argument-class argument)]
        (when-not (= "java.lang.Object" class-name)
          (cond-> [class-name nullness]
            (map? argument) (conj nil argument)))))))

(defn- java-map-entry-info [member i]
  (if-let [class-name (get (:java-map-classes member) i)]
    (if-let [argument (nested-java-argument member i)]
      [class-name (get (:java-map-nullness member) i) nil argument]
      [class-name (get (:java-map-nullness member) i)])
    (java-super-argument-info member "java.util.Map" i)))

(defn- java-map-entry-type [member i]
  (or (get (:java-map-content member) (if (zero? i) :keys :values))
      (when-let [info (java-map-entry-info member i)]
        (java-element-type info (java/short-name (first info))))))

(defn- java-map-value-type [member]
  (java-map-entry-type member 1))

(defn- java-map-upper-bound [member i]
  (when (contains? (:java-map-covariant-slots member) i)
    (or (first (java-map-entry-info member i)) "java.lang.Object")))

(defn- java-map-entry-fields [member]
  (when (or (:java-map-classes member) (= :class (:t member)))
    (let [write-facts? (and (or (:java-write-non-null-args member) (:java-write-argument-types member))
                            (t/sub? {} member (t/class-type "java.util.Map")))
          fields (mapv (fn [i]
                         (let [[class-name nullness entry-fields argument :as info] (java-map-entry-info member i)
                               upper-bound (java-map-upper-bound member i)
                               non-null-write? (and write-facts? (contains? (:java-write-non-null-args member) i))
                               write-types (when write-facts? (get (:java-write-argument-types member) i))]
                           (if (or upper-bound non-null-write? write-types)
                             [class-name nullness entry-fields argument upper-bound non-null-write? write-types]
                             info)))
                       [0 1])]
      (when (some some? fields) fields))))

(defn- immutable-entry-items [member]
  (or (:java-entry-items member)
      (when (and (:map-entry? member)
                 (#{"clojure.lang.AMapEntry" "clojure.lang.MapEntry"} (:jvm-class member)))
        (:items member))))

(defn- java-entry-field-type [member i]
  (or (get (immutable-entry-items member) i)
      (when-let [fields (:java-entry-fields member)]
        (let [[class-name :as info] (get fields i)]
          (java-element-type info (some-> class-name java/short-name))))))

(defn- source-record-member? [env member]
  (and (= :class (:t member)) (contains? (:record-classes env) (:name member))))

(defn- source-record-field [env member k]
  (when (and (simple-keyword? k) (source-record-member? env member))
    (let [field (get-in env [:source-class-imports :instance-fields (:name member) (munge (name k))])]
      (when (= k (:record-key field)) field))))

(defn- source-record-field-type [{:keys [class-name]}]
  (case class-name
    "long" {:t :class :name "java.lang.Long"}
    "double" {:t :class :name "java.lang.Double"}
    t/unknown))

(defn- source-record-layout [env class]
  (get-in env [:source-class-imports :constructors class 0]))

(defn- source-record-shape [env type]
  (if (source-record-member? env type)
    (let [{:keys [record-fields record]} (source-record-layout env (:name type))]
      (assoc unchecked-map-shape :record record
             :req (into {} (map (fn [[key boxed]] [key (or boxed t/unknown)])) record-fields)))
    type))

(defn- boxed-record-field [env shape key]
  (when-let [class (get-in shape [:record :class])]
    (let [field (source-record-field env {:t :class :name class} key)
          boxed (source-record-field-type field)]
      (when-not (= t/unknown boxed) boxed))))

(declare ^:private java-map-content-lookup ^:private fixed-set-values
         ^:private set-call-result ^:private typed-set-call-result)

(defn- set-key-entry [ctx member key]
  (let [key-type (t/lit key)
        values (fixed-set-values (:env ctx) member)
        value (if values
                (set-call-result ctx values key-type t/never member)
                (typed-set-call-result ctx member key-type t/never))]
    (cond
      (= t/never value) [:absent nil]
      values [:req value]
      :else [:opt value])))

(defn- unknown-at [ctx node type reason symbol]
  (if (and (:pos node) (not (:synthetic node)))
    (t/with-unknown-source type
                           (cond-> {:reason reason :file (get-in ctx [:file :file]) :pos (:pos node)}
                             symbol (assoc :symbol (str symbol))))
    type))

(defn- unknown-map-key-value [ctx site k]
  (if (:pos site)
    (unknown-at ctx site t/unknown :unknown-map-key (pr-str k))
    t/unknown))

(defn- unknown-map-key [ctx site k loose]
  (if (and (:pos site) (identical? t/unknown (second loose)))
    [:unknown (unknown-map-key-value ctx site k)]
    loose))

(defn- key-lookup-entry [ctx m k path? site spec loose]
  (let [env (:env ctx)]
    (case (:t m)
      :map (cond (contains? (:req m) k) [:req (get (:req m) k)]
                 (contains? (:opt m) k) [:opt (get (:opt m) k) (contains? (:unchecked-keys m) k)]
                 (:map-index m) (indexed-map-entry env (:map-index m) k)
                 (:complete-keys? m) [:absent nil]
                 spec [:opt spec]
                 ;; An inferred map can hold more keys than the ones already known.
                 (:inferred m) (unknown-map-key ctx site k loose)
                 :else [:missing nil])
      :map-of (indexed-map-entry env m k)
      :coll (cond
              (= :set (:kind m)) (set-key-entry ctx m k)
              (and (= :vector (:kind m)) (keyword? k)) [:scalar-miss nil]
              (and path? (nil? (:kind m))) loose
              :else [:not-map nil])
      :class (if-let [field (source-record-field env m k)]
               [:req (source-record-field-type field)]
               (if-let [{:keys [type optional?]}
                        (java-map-content-lookup ctx m (if (nil? k) t/nil-t (t/lit k)))]
                 (cond (= t/never type) [:absent nil]
                       optional? [:opt type]
                       :else [:req type])
                 (if-let [value (java-map-value-type m)] [:opt value] loose)))
      :unknown (if spec loose [:unknown (t/unknown-result m)])
      (:any :var :rigid :ivar) loose
      :prim (cond
              (= :set (:name m)) (set-key-entry ctx m k)
              (= :map (:name m)) (unknown-map-key ctx site k loose)
              (and path? (= :coll (:name m))) loose
              (or (and (= :vector (:name m)) (keyword? k))
                  (guards/scalar-without-keys? m)) [:scalar-miss nil]
              :else [:not-map nil])
      :lit (if (guards/scalar-without-keys? m) [:scalar-miss nil] [:not-map nil])
      [:not-map nil])))

(defn- lookup-without-member [path?]
  (if path? {:status :absent} {:status :nil :type t/nil-t}))

(defn- single-key-lookup [ty path? [status value unchecked?]]
  (case status
    (:not-map :scalar-miss) (if path? {:status :absent} {:status :not-map})
    :absent {:status :absent}
    :missing {:status :missing}
    (:req :opt :unknown)
    (let [type (t/with-assumption (if (nil? value) t/never (t/union value)) (t/assumption ty))]
      (if (= :opt status)
        {:status :opt :type type :unchecked-presence? (boolean unchecked?)}
        {:status status :type type}))))

(defn- combine-key-lookups [ty path? members lookup]
  ;; Consume resolved alternatives once. Keep values in source order so
  ;; union normalization sees the same evidence and unknown origins.
  (loop [remaining (seq members) statuses #{} values [] unchecked? true]
    (if-let [member (first remaining)]
      (if (= :nil (:t member))
        (recur (next remaining) statuses values unchecked?)
        (let [[status value unchecked] (lookup member)]
          (if (and (not path?) (= :not-map status))
            {:status :not-map}
            (recur (next remaining) (conj statuses status)
                   (if value (conj values value) values)
                   (and unchecked? (or (#{:req :unknown} status) unchecked))))))
      (cond
        (empty? statuses) (lookup-without-member path?)
        (or (= statuses #{:absent})
            (and path? (every? #{:absent :not-map :scalar-miss} statuses))) {:status :absent}
        (= statuses #{:scalar-miss}) {:status :not-map}
        (statuses :missing)
        (if (and (every? #{:req :opt :absent :missing} statuses) (some statuses [:req :opt]))
          ;; An open alternative can still store an undeclared value at this key.
          {:status :opt :type (t/with-assumption t/unknown (t/assumption ty)) :unchecked-presence? true}
          {:status :missing})
        :else
        (let [type (t/with-assumption (apply t/union values) (t/assumption ty))]
          (cond
            (= statuses #{:req}) {:status :req :type type}
            (= statuses #{:unknown}) {:status :unknown :type type}
            :else {:status :opt :type type :unchecked-presence? (boolean unchecked?)}))))))

(defn- lookup-key
  ([ctx ty k] (lookup-key ctx ty k nil nil))
  ([ctx ty k path?] (lookup-key ctx ty k path? nil))
  ([ctx ty k path? site]
   (if (= :never (:t ty))
     {:status :req :type t/never}
     (let [env (:env ctx)
           members (t/read-members env ty)
           spec (when (and (qualified-keyword? k) (get-in env [:specs k])) (t/ref-t k))
           loose [:unknown (or spec t/unknown)]]
       (if (and (vector? members) (= 1 (count members)))
         (let [member (nth members 0)]
           (if (= :nil (:t member))
             (lookup-without-member path?)
             (single-key-lookup ty path? (key-lookup-entry ctx member k path? site spec loose))))
         (combine-key-lookups ty path? members #(key-lookup-entry ctx % k path? site spec loose)))))))

(declare ^:private selected-editor-node?)

(defn- capture-key-source! [ctx ty node]
  (when (and *key-sources*
             (or (#{:kw :str} (:op node))
                 (and (= :map (:op node))
                      (= (:pos node) (get-in ctx [:opts ::type-query ::key-completion]))))
             (selected-editor-node? ctx node))
    (let [env (:env ctx)]
      (vswap! *key-sources* into (map #(source-record-shape env %) (t/read-members env ty))))))

(defn- key-info
  "{:type :optional? :declared?} for reading key k from a value of type ty; reports unknown keys at node."
  [ctx ty k node & [path? unknown-default?]]
  (capture-key-source! ctx ty node)
  (let [env (:env ctx)
        {:keys [status type unchecked-presence?]} (lookup-key ctx ty k path? (when-not unknown-default? node))
        spec-keys (keys (:specs env))]
    (case status
      :req {:type type :optional? (t/nilable? env ty) :declared? true :status :req}
      :opt {:type type :optional? true :declared? true
            :unchecked-presence? (and unchecked-presence? (not (t/nilable? env ty)))}
      :nil {:type t/never :optional? true :declared? true}
      :absent {:type t/never :optional? true :declared? true}
      :unknown (do (when (and (qualified-keyword? k) (not (get-in env [:specs k]))
                              (contains? (:key-nss env) (namespace k))
                              (or (:strict (:opts ctx)) (suggestions/similar k spec-keys)))
                     (report! ctx node "TSP2304" (str "no spec for " k (suggestions/hint-suffix k spec-keys))))
                   {:type (cond
                            (#{:unknown :any} (:t type)) type
                            (and (:strict (:opts ctx)) (not= :any (:t (t/resolve-t env ty)))) t/unknown
                            :else (assoc type :platform true))
                    :optional? (boolean path?) :declared? false :unchecked-presence? true})
      :missing (do (report! ctx node "TSP2339"
                            (str k " is not a key of " (t/show (t/remove-nil env ty))
                                 (suggestions/hint-suffix k (concat (mapcat #(concat (keys (:req %)) (keys (:opt %))) (map-members ctx ty))
                                                        (when (qualified-keyword? k) spec-keys)))))
                   {:type t/unknown :optional? false :declared? false :invalid? true})
      :not-map (do (report! ctx node "TSP2339" (str "cannot read " k " from " (t/show ty)))
                   {:type t/unknown :optional? false :declared? false :invalid? true}))))

(defn- optional-field-value [shape k value fallback]
  (let [result (t/union value fallback)
        site (when (and (= :nil (:t fallback)) (= :map (:t shape))
                        (contains? (:opt shape) k))
               (t/map-key-presence-source shape k))]
    (if (and (::macros/optional-key site) (= :union (:t result)))
      (vary-meta result assoc ::t/nil-reason :optional-key ::nil-note
                 (assoc (select-keys site [:file :pos])
                        :message (str "Malli schema marks " (::macros/optional-key site) " as optional")))
      result)))

(defn- read-key
  ([ctx ty k node] (read-key ctx ty k node t/unknown))
  ([ctx ty k node invalid-result]
   (read-key ctx ty k node t/nil-t invalid-result))
  ([ctx ty k node default-type invalid-result]
   (let [{:keys [type optional? invalid?]} (key-info ctx ty k node nil (#{:unknown :any} (:t default-type)))]
     ;; A default replaces absence, never a nil value stored at the key.
     (cond invalid? invalid-result
           optional? (optional-field-value ty k type default-type)
           :else type))))
