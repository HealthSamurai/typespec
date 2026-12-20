(in-ns 'typespec.check)

(defmacro ^:private with-return-fork [& body]
  `(let [parent# *return-events*
         events# (when parent# (java.util.ArrayList.))
         result# (binding [*rets* (atom (some-> *rets* deref))
                           *return-events* events#]
                   ~@body)]
     (when (and parent# (pos? (.size ^java.util.ArrayList events#)))
       (.add ^java.util.ArrayList parent# [:fork events#]))
     result#))

(defn- probe [ctx f]
  (binding [*types* nil *diags* (atom []) *trust* (atom {:cast 0 :any 0 :ignore 0})
            *ignores* (atom [])]
    (with-return-fork (f (assoc ctx :quiet true)))))

(defn- quietly [ctx node]
  (probe ctx #(infer % node)))

(defn- map-or-keyword-result? [result]
  (when (= :union (:t result))
    (let [variants (:types result)
          map-result? #(case (:t %) (:map :map-of) true :prim (= :map (:name %)) false)
          keyword-literal? #(and (= :lit (:t %)) (keyword? (:val %)))]
      (and (<= (count variants) 16)
           (some map-result? variants) (some keyword-literal? variants)
           (every? #(or (map-result? %) (keyword-literal? %) (= :nil (:t %))) variants)))))

(defn- widen
  ([ty] (widen ty false))
  ([ty preserve-qualification?]
   (cond-> (case (:t ty)
             ;; Spec results carry validated alternatives through inferred returns.
             :lit (if (or (= conform/invalid-key (:val ty)) (::conform/literal-result (meta ty)))
                    ty
                    (let [value (:val ty)
                          widened (cond-> (t/lit-prim value)
                                    (::bounded-str (meta ty))
                                    (length/with-bounds (count value) (count value))
                                    (and preserve-qualification? (ident? value))
                                    (assoc :qualified? (t/name-qualification ty)))]
                      (t/with-assumption widened (t/assumption ty))))
             :union (if (map-or-keyword-result? ty)
                      ty
                      (apply t/union (map #(widen % preserve-qualification?) (:types ty))))
             ty)
     (:platform ty) (assoc :platform true))))

(defn- finite-literal-type? [type predicate]
  (let [alternatives (if (= :union (:t type)) (:types type) [type])]
    (and (<= (count alternatives) 16)
         (every? #(and (#{:lit :nil} (:t %)) (predicate (:val %))) alternatives))))

(defn- integer-or-keyword-result? [result]
  (when (= :union (:t result))
    (let [variants (:types result)
          integral? #(case (:t %) :prim (= :int (:name %)) :lit (integer? (:val %)) false)
          keyword-literal? #(and (= :lit (:t %)) (keyword? (:val %)))]
      (and (<= (count variants) 16)
           (some keyword-literal? variants) (some integral? variants)
           (every? #(or (keyword-literal? %) (integral? %) (= :nil (:t %))) variants)))))

(defn- inferred-return-type [ctx form result]
  (let [result (dissoc result :fresh)]
    (if (or (integer-or-keyword-result? result)
            (and (#{'case 'if 'if-not} (proofs/builtin-head ctx form))
                 (finite-literal-type? result #(or (nil? %) (keyword? %)))))
      result
      (widen result true))))

(defn- direct-callback-context
  ([types] (direct-callback-context types true))
  ([types widen?]
   (let [params (if widen?
                  (mapv (fn [type]
                          (let [type (dissoc type :fresh)]
                            (if (finite-literal-type? type ident?) type (widen type))))
                        types)
                  types)]
     (with-meta {:t :fn :arities [{:params params :ret t/unknown}]}
       {::actual-call true}))))

(defn- vector-member? [member]
  (or (= :vector (:kind member))
      (and (= :prim (:t member)) (= :vector (:name member)))))

(defn- widen-collection-growth [env ty]
  (when (= :union (:t ty))
    (let [members (t/members env ty)
          kind (fn [m] (cond (vector-member? m) :vector
                             (= :nil (:t m)) :nil
                             (and (= :coll (:t m)) (= :seq (:kind m))) :seq))]
      ;; A reducer can alternate between appending to a vector and prepending
      ;; to a list. Widen the growing positions separately for each kind.
      (when (every? kind members)
        (let [groups (group-by kind members)]
          (when (some next (vals groups))
            (t/with-assumption
             (apply t/union
                    (for [[k group] groups]
                      (if (next group)
                        (length/with-bounds
                         {:t :coll :kind k :of (widen (apply t/union (map #(or (:of %) t/unknown) group)))}
                         ;; A guarded recur on (seq more) never binds an empty tail.
                         (if (every? #(pos? (first (length/bounds %))) group) 1 0) nil)
                        (first group))))
             (t/assumption ty))))))))

(defn- map-edit-key [node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (map-literal-key node)))

(defn- map-edits [ctx head args]
  (case head
    assoc (when (and (seq args) (even? (count args)))
            (let [pairs (partition 2 args)
                  keys (mapv (comp map-edit-key first) pairs)]
              (when (every? some? keys)
                (let [edits (mapv (fn [key [_ value]] [key (quietly ctx value)]) keys pairs)]
                  (when (every? (fn [[k ty]]
                                  (and (not (t/assumption ty))
                                       (or (nil? (get-in (:env ctx) [:specs k]))
                                           (t/sub? (:env ctx) (eff ctx ty) (t/ref-t k)))))
                                edits)
                    edits)))))
    dissoc (let [keys (mapv map-edit-key args)]
             (when (every? some? keys)
               (mapv (fn [key] [key nil]) keys)))
    nil))

(defn- infer-map-edits [ctx param node]
  (cond
    (= param (plain-local ctx node)) []
    (#{'assoc 'dissoc '->} (proofs/builtin-head ctx node))
    (let [[base & args] (args-of node)
          head (proofs/builtin-head ctx node)]
      (when-let [before (infer-map-edits ctx param base)]
        (if (= '-> head)
          (reduce (fn [edits step]
                    (when-let [next-edits (and edits (map-edits ctx (proofs/builtin-head ctx step) (args-of step)))]
                      (into edits next-edits)))
                  before args)
          (when-let [after (map-edits ctx head args)] (into before after)))))))

(defn- specialize-map-return [ctx node {:keys [map-edits ret]} arg]
  (if (or (not map-edits) (:guards-disabled? ctx))
    ret
    (let [env (:env ctx)
          ;; An unknown record can coerce writes to one of its declared fields.
          open-map-edits? (every? (fn [[key value]]
                                    (or (nil? value) (not (keyword? key)) (qualified-keyword? key)))
                                  map-edits)
          members (map #(cond
                          (= :map-of (:t %)) (indexed-map-shape %)
                          (and open-map-edits? (= (t/prim :map) (t/strip %))) unchecked-map-shape
                          :else (source-record-shape env %))
                       (t/members env (eff ctx arg)))]
      (if (every? #(#{:map :nil} (:t %)) members)
        (let [result (apply t/union
                            (for [m members]
                              (reduce (fn [shape [k v]]
                                        (let [nil-source? (= :nil (:t shape))]
                                          (cond
                                            v (let [target (if nil-source? empty-map-shape shape)
                                                    value (record-write-value ctx target k (widen (dissoc v :fresh)) node v)]
                                                (t/assoc-map-field target k value))
                                            nil-source? shape
                                            :else (t/dissoc-map-field shape k true))))
                                      (dissoc m :fresh) map-edits)))]
          (if (t/sub? env result ret) (t/with-assumption result (t/assumption arg)) ret))
        ret))))

(defn- record-map-value [ctx node shape fields]
  (let [env (:env ctx)
        field (assoc (select-keys node [:pos]) :display "Record field")]
    (reduce (fn [result [key boxed]]
              (let [type (or (get-in shape [:req key])
                             (when-let [optional (optional-map-value env shape key)] (t/union optional t/nil-t))
                             t/unknown)]
                (when (and boxed (not (#{:unknown :any} (:t type))))
                  (doseq [[code message details] (boxed-class-problems ctx "record factory" field type boxed false)]
                    (apply report! ctx node code (str message " at " key)
                           (mapcat identity (assoc details :type-path [key])))))
                (t/assoc-map-field result key (or boxed type))))
            (dissoc shape :fresh :record) fields)))

(defn- specialize-record-return [ctx node {:keys [record-fields record-map? record]} inputs]
  (let [env (:env ctx)
        shape (if record-map?
                (apply t/union
                       (for [source (t/members env (eff ctx (first inputs)))
                             member (if (= :coll (:t source))
                                      (t/members env (map-into-member ctx node empty-map-shape source))
                                      [source])]
                         (case (:t member)
                           :nil (record-map-value ctx node empty-map-shape record-fields)
                           :map (record-map-value ctx node member record-fields)
                           :map-of (record-map-value ctx node (indexed-map-shape member) record-fields)
                           :never t/never
                           t/unknown)))
                (let [fields (into {} (map (fn [[key coerced] value] [key (or coerced (dissoc value :fresh))])
                                           record-fields inputs))]
                  (assoc empty-map-shape :req fields)))
        result (if record
                 (apply t/union (map #(cond-> % (= :map (:t %)) (assoc :record record)) (t/members env shape)))
                 shape)]
    (t/with-assumption result (some t/assumption inputs))))

(defn- record-with-extension [ctx record extension]
  (let [fields (:req record)
        members (t/members (:env ctx) (eff ctx extension))
        disjoint? (fn [member]
                    (case (:t member)
                      :nil true
                      :map (and (:complete-keys? member)
                                (not (:map-index member))
                                (not-any? #(or (contains? (:req member) %) (contains? (:opt member) %))
                                          (keys fields)))
                      false))
        result (if (every? disjoint? members)
                 (apply t/union
                        (for [member members]
                          (if (= :nil (:t member))
                            record
                            (assoc (reduce-kv t/assoc-map-field (dissoc member :fresh :record) fields)
                                   :record (:record record)))))
                 (t/class-type (get-in record [:record :class])))]
    (t/with-assumption result (or (t/assumption record) (t/assumption extension)))))
