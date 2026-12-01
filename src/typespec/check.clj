(ns typespec.check
  "The checker: walks forms, infers types, reports diagnostics."
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [clojure.walk :as walk]
            [typespec.baseline :as baseline]
            [typespec.parse :as parse]
            [typespec.types :as t]
            [typespec.length :as length]
            [typespec.regex :as regex]
            [typespec.literals :as literals]
            [typespec.type-operators :as operators]
            [typespec.refinements :as refinements]
            [typespec.effects :as effects]
            [typespec.spec-conform :as conform]
            [typespec.solver :as solver]
            [typespec.env :as env]
            [typespec.destructuring :as destructuring]
            [typespec.contract-sources :as contracts]
            [typespec.externs :as externs]
            [typespec.java :as java]
            [typespec.core-types :as core]
            [typespec.guards :as guards]
            [typespec.strict-namespaces :as strict-namespaces]
            [typespec.coverage :as coverage]
            [typespec.recursive-types :as recursive]
            [typespec.macro-contracts :as macros])
  (:import [clojure.lang Reflector]
           [java.lang.reflect Modifier]
           [java.util.regex Pattern]))

(def ^:dynamic *diags* nil)
(def ^:dynamic *types* nil)
(def ^:dynamic *var-uses* nil)
(def ^:dynamic *spec-uses* nil)
(def ^:dynamic *ignores* nil)
(def ^:dynamic *trust* nil)
(def ^:dynamic *rets* nil)

(def ^:private map-path-budget 256)
(def ^:private empty-map-shape {:t :map :req {} :opt {} :inferred true :complete-keys? true})
(def ^:private unchecked-map-shape
  (assoc empty-map-shape :complete-keys? false :unchecked-extra-keys? true))

(declare infer infer-body bind-pattern apply-fn-node why-of var-type infer-fn narrow record! force-callback fn-bodies
         specialize-map-return dynamic-definition? read-map-of literal-element-type
         finite-map-keys array-component array-read-type fixed-array-component? append-to-vectors checked-vector-into
         unsupported-sequence-member specialize-call-return run-composition run-deferred-call map-entry-sequence
         apply-body-preconditions check-body-preconditions regex-literal-type class-symbol-name callable-data-result map-into-member
         boxed-class-problems boxed-java-value-type report-store-problem! bind-pairs spread-map-target? apply-map-lookup check-return! conj-input-types
         assoc-call dissoc-call apply-arity! assoc-vector-value record-write-value
         checked-concat concatenated-spread apply-map-sequences checked-call-target juxt-type spread-juxt-type
         reduction-result known-transducer-form? transducer-construction callback-signature referenced-var-value
         java-element-type quietly filter-splitter membership-values literal-path-step get-source-kind diag-id
         project-map-keys dissoc-map-keys merge-map-shapes fixed-integer-bounds subvec-result)

(defn- static-map-key [node]
  (case (:op node)
    (:kw :str) (:val node)
    (:quote :list) (parse/quoted-symbol node)
    nil))

(defn- integer-map-key [node]
  (when (and (= :num (:op node)) (integer? (:val node)))
    (:val node)))

(defn- map-literal-key [node]
  (if (= :bool (:op node))
    (:val node)
    (or (static-map-key node) (integer-map-key node))))

(defn- literal-node? [node]
  (and (#{:str :kw :num :bool :nil} (:op node)) (empty? (:directives node))
       (not (env/tag-node node))))

(defn- stable-map-key [node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (static-map-key node)))

(defn- selector-literal-key [member]
  (when (= :lit (:t member))
    (let [value (:val member)]
      (when (or (keyword? value) (string? value) (symbol? value)) value))))

(defn- map-lookup-key [member]
  (or (selector-literal-key member)
      (when (and (= :lit (:t member))
                 (or (integer? (:val member)) (boolean? (:val member))))
        (:val member))))

(defn- lookup-key-choice [member]
  (let [value (map-lookup-key member)]
    (when (or (some? value) (= :nil (:t member)))
      [value])))

(defn- quoted-map-key-type [node ty]
  (let [key (when (= (t/prim :symbol) ty) (static-map-key node))]
    (if (symbol? key) (t/with-assumption (t/lit key) (t/assumption ty)) ty)))

(defn- at-type-path [node path]
  (reduce (fn [current step]
            (if-let [child (case (:op current)
                             :map (some (fn [[k v]] (when (= step (map-literal-key k)) v))
                                        (partition 2 (:children current)))
                             :vector (when (integer? step) (get (:children current) step))
                             nil)]
              child
              (reduced current)))
          node path))

(defn- report! [ctx node code msg & {:as extra}]
  (when-not (:quiet ctx)
    (let [at (at-type-path node (:type-path extra))
          diagnostic (merge {:code code :severity :error :file (:file (:file ctx)) :pos (:pos at) :message msg} extra)]
      (swap! *diags* conj diagnostic)
      (when coverage/*state* (coverage/diagnostic! ctx node (assoc diagnostic :id (diag-id diagnostic))))))
  nil)

(defn- eff
  "With :strict-nil, a platform type (from a hint or from Java) may be nil."
  [ctx ty]
  (if (:strict-nil (:opts ctx)) (t/allow-platform-nil ty) ty))

(defn- show-ref [ctx ty]
  (let [s (t/show ty)]
    (if (= :ref (:t ty))
      (let [r (t/resolve-t (:env ctx) ty)]
        (if (#{:map :merge :unknown} (:t r)) s (str s " (" (t/show r) ")")))
      s)))

;; ---- did you mean ----

(defn- edit-distance [^String a ^String b]
  (let [prev (int-array (range (inc (count b))))]
    (dotimes [i (count a)]
      (let [cur (int-array (inc (count b)))]
        (aset cur 0 (inc i))
        (dotimes [j (count b)]
          (aset cur (inc j) (int (min (inc (aget cur j)) (inc (aget prev (inc j)))
                                      (+ (aget prev j) (if (= (.charAt a i) (.charAt b j)) 0 1))))))
        (System/arraycopy cur 0 prev 0 (alength cur))))
    (aget prev (count b))))

(defn- similar [x candidates]
  (let [named? #(or (string? %) (instance? clojure.lang.Named %))]
    (when (named? x)
      (let [norm #(str/replace (str/lower-case (str %)) #"[-_]" "")
            sx (str x)
            nx (norm sx)]
        (->> candidates
             (filter named?)
             (remove #(= (str %) sx))
             (map (fn [c] [(if (= (norm c) nx) 0 (edit-distance sx (str c))) c]))
             (filter (fn [[d c]]
                       (<= d (max 1 (min 2 (quot (count (if (string? c) c (name c))) 2))))))
             (sort-by first) first second)))))

(defn- hint-suffix [x candidates]
  (if-let [c (similar x candidates)] (str ". Did you mean " c "?") ""))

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

(defn- java-entry-field-type [member i]
  (or (get (:java-entry-items member) i)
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

(declare ^:private java-map-content-lookup)

(defn- lookup-key [ctx ty k & [path?]]
  (let [env (:env ctx)
        ms (remove #(= :nil (:t %)) (t/read-members env ty))
        spec (when (and (qualified-keyword? k) (get-in env [:specs k])) (t/ref-t k))
        loose [:unknown (or spec t/unknown)]
        one (fn [m]
              (case (:t m)
                :map (cond (contains? (:req m) k) [:req (get (:req m) k)]
                           (contains? (:opt m) k) [:opt (get (:opt m) k) (contains? (:unchecked-keys m) k)]
                           (:map-index m) (indexed-map-entry env (:map-index m) k)
                           (:complete-keys? m) [:absent nil]
                           spec [:opt spec]
                           ;; a map whose type was inferred (a literal, a pattern) may hold more keys than we saw
                           (:inferred m) loose
                           :else [:missing nil])
                :map-of (indexed-map-entry env m k)
                :coll (if (and path? (nil? (:kind m))) loose [:not-map nil])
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
                        (or (= :map (:name m)) (and path? (= :coll (:name m)))) loose
                        (guards/scalar-without-keys? m) [:scalar-miss nil]
                        :else [:not-map nil])
                :lit (if (guards/scalar-without-keys? m) [:scalar-miss nil] [:not-map nil])
                [:not-map nil]))
        rs (map one ms)
        ty-of #(t/with-assumption (apply t/union (keep second rs)) (t/assumption ty))]
    (cond (= :never (:t ty)) {:status :req :type t/never}
          (empty? ms) (if path? {:status :absent} {:status :nil :type t/nil-t})
          (or (every? #(= :absent (first %)) rs)
              (and path? (every? #(#{:absent :not-map :scalar-miss} (first %)) rs))) {:status :absent}
          (and (not path?) (or (some #(= :not-map (first %)) rs)
                               (every? #(= :scalar-miss (first %)) rs))) {:status :not-map}
          (some #(= :missing (first %)) rs) {:status :missing}
          (every? #(= :req (first %)) rs) {:status :req :type (ty-of)}
          (every? #(= :unknown (first %)) rs) {:status :unknown :type (ty-of)}
          :else {:status :opt :type (ty-of)
                 :unchecked-presence? (every? (fn [[status _ unchecked?]]
                                                (or (#{:req :unknown} status) unchecked?)) rs)})))

(defn- key-info
  "{:type :optional? :declared?} for reading key k from a value of type ty; reports unknown keys at node."
  [ctx ty k node & [path?]]
  (let [env (:env ctx)
        {:keys [status type unchecked-presence?]} (lookup-key ctx ty k path?)
        spec-keys (keys (:specs env))]
    (case status
      :req {:type type :optional? (t/nilable? env ty) :declared? true :status :req}
      :opt {:type type :optional? true :declared? true
            :unchecked-presence? (and unchecked-presence? (not (t/nilable? env ty)))}
      :nil {:type t/never :optional? true :declared? true}
      :absent {:type t/never :optional? true :declared? true}
      :unknown (do (when (and (qualified-keyword? k) (not (get-in env [:specs k]))
                              (contains? (:key-nss env) (namespace k))
                              (or (:strict (:opts ctx)) (similar k spec-keys)))
                     (report! ctx node "TSP2304" (str "no spec for " k (hint-suffix k spec-keys))))
                   {:type (cond
                            (#{:unknown :any} (:t type)) type
                            (and (:strict (:opts ctx)) (not= :any (:t (t/resolve-t env ty)))) t/unknown
                            :else (assoc type :platform true))
                    :optional? (boolean path?) :declared? false :unchecked-presence? true})
      :missing (do (report! ctx node "TSP2339"
                            (str k " is not a key of " (t/show (t/remove-nil env ty))
                                 (hint-suffix k (concat (mapcat #(concat (keys (:req %)) (keys (:opt %))) (map-members ctx ty))
                                                        (when (qualified-keyword? k) spec-keys)))))
                   {:type t/unknown :optional? false :declared? false :invalid? true})
      :not-map (do (report! ctx node "TSP2339" (str "cannot read " k " from " (t/show ty)))
                   {:type t/unknown :optional? false :declared? false :invalid? true}))))

(defn- read-key
  ([ctx ty k node] (read-key ctx ty k node t/unknown))
  ([ctx ty k node invalid-result]
   (read-key ctx ty k node t/nil-t invalid-result))
  ([ctx ty k node default-type invalid-result]
   (let [{:keys [type optional? invalid?]} (key-info ctx ty k node)]
     ;; A default replaces absence, never a nil value stored at the key.
     (cond invalid? invalid-result
           optional? (t/union type default-type)
           :else type))))

;; ---- assignability ----

(defn- incomplete-problem [ctx actual expected result]
  ["TSP210-01"
   (str "compatibility not checked: " (show-ref ctx actual) " to " (show-ref ctx expected)
        " (" (str/join ", " (sort (map name (:reasons result)))) ")")
   {:severity (if (:strict (:opts ctx)) :error :warning)
    :reasons (:reasons result)}])

(defn- length-message [actual expected]
  (str "expected collection length " (length/describe expected) ", got " (length/describe actual)))

(defn- show-map-key [key]
  (if (nil? key) "nil" (str key)))

(defn- nested-type-problem [ctx code {:keys [path missing-key unexpected-key actual expected length?] :as problem}]
  (when (seq path)
    (let [missing? (contains? problem :missing-key)
          extra? (contains? problem :unexpected-key)]
      [(cond missing? "TSP2741" extra? "TSP2353" length? "TSP330-01" :else code)
       (str "at " (pr-str path) ": "
            (cond missing? (str "required key " (show-map-key missing-key) " is missing")
                  extra? (str "key " (show-map-key unexpected-key) " is not allowed in this closed map")
                  length? (length-message actual expected)
                  :else (str (show-ref ctx actual) " is not assignable to " (show-ref ctx expected))))
       {:type-path path}])))

(defn- nested-platform-problem [ctx code actual expected result]
  (when-let [{:keys [path platform-origin expected]}
             (t/nested-platform-mismatch (:env ctx) actual expected result)]
    [code (str "at " (pr-str path) ": " (show-ref ctx platform-origin)
               " may be nil, expected " (show-ref ctx expected))
     {:type-path path}]))

(defn- exact-map-mismatch [env actual expected result]
  (let [maps (remove #(= :nil (:t %)) (t/members env expected))]
    (when (and (seq maps) (every? :exact-keys? maps))
      (let [mismatch (t/structural-mismatch-path env actual expected result)]
        (when (contains? mismatch :unexpected-key) mismatch)))))

(defn- fresh-field-problems [ctx actual fields]
  (for [[k v] (:req actual)
        :let [expected (get fields k)
              result (when expected (t/sub-result (:env ctx) v expected))]
        :when (and expected (not= :proved (:status result)))]
    (if (= :inconclusive (:status result))
      (conj (incomplete-problem ctx v expected result) [:value k])
      (if-let [nested (when (= :map (:t v))
                        (t/structural-mismatch-path (:env ctx) v expected result))]
        (conj (nested-type-problem ctx "TSP2322" (update nested :path #(into [k] %))) [:value k])
        ["TSP2322" (str "value of " (show-map-key k) ": " (t/show (eff ctx v))
                        " is not assignable to " (show-ref ctx expected)) nil [:value k]]))))

(defn- fresh-problems [ctx actual expected]
  (let [env (:env ctx)
        ms (remove #(= :nil (:t %)) (t/members env expected))]
    (when (and (or (:fresh actual) (::known-map-fields (meta actual)))
               (seq ms) (every? #(= :map (:t %)) ms))
      (let [fields #(merge (:opt %) (:req %))
            m (first ms)
            known (concat (keys (:req m)) (keys (:opt m)))
            rest-type (when (:string-keys? m) (get-in m [:map-index :v]))]
        (if (next ms)
          ;; A value that fails the same field contract in every alternative
          ;; can be reported at that field even when the required keys vary.
          (let [others (map fields (rest ms))
                shared (into {} (filter (fn [[k v]] (every? #(= v (get % k)) others))) (fields m))]
            (filter #(= "TSP2322" (first %)) (fresh-field-problems ctx actual shared)))
          (concat
           (for [k (keys (:req m)) :when (not (contains? (:req actual) k))]
             (cond-> ["TSP2741" (str "required key " (show-map-key k) " of " (t/show expected) " is missing")]
               (:string-keys? m) (conj {:type-path [k]})))
           (fresh-field-problems ctx actual (if rest-type
                                              (merge (zipmap (filter string? (keys (:req actual))) (repeat rest-type)) (fields m))
                                              (fields m)))
           ;; An open inferred shape only describes the keys we have seen.
           (when (and (:fresh actual) (not rest-type) (or (not (:inferred m)) (:complete-keys? m)))
             (for [k (keys (:req actual))
                   :when (and (not (some #{k} known))
                              (not (and (qualified-keyword? k) (get-in env [:specs k])))
                              ;; a qualified key with no spec is already reported as TSP2304
                              (not (and (qualified-keyword? k) (contains? (:key-nss env) (namespace k))))
                              (or (:exact-keys? m) (qualified-keyword? k) (similar k known)))]
               (if (:exact-keys? m)
                 ["TSP2353" (str "key " (show-map-key k) " is not allowed in this closed map") nil [:key k]]
                 ["TSP2353" (str "unknown key " k " in a literal of " (t/show expected) (hint-suffix k known)) nil [:key k]])))))))))

(defn- missing-req
  "[key optional-there?] when `actual` is a map type that lacks a required key of `expected`."
  [ctx actual expected]
  (let [env (:env ctx)
        am (remove #(= :nil (:t %)) (t/members env actual))
        em (remove #(= :nil (:t %)) (t/members env expected))]
    (when (and (= 1 (count am) (count em)) (= :map (:t (first am)) (:t (first em))) (not (t/nilable? env actual)))
      (let [source (first am)]
        (when-let [[k] (seq (remove #(or (contains? (:req source) %)
                                        (recursive/presence-unchecked? source %))
                                    (keys (:req (first em)))))]
          [k (and (contains? (:opt source) k) (not= t/never (get-in source [:opt k])))])))))

(defn- collection-problem [ctx actual expected]
  (let [env (:env ctx)
        am (t/members env actual)
        em (t/members env expected)
        source (first am)
        target (t/collection-target source (first em))
        map-source (when (and (or (#{:map :map-of} (:t target))
                                  (and (some? (:counted-max (first em))) (not (:kind target))))
                              (length/constrained? target))
                     (t/map-length source))
        a (:items source)
        e (:items target)
        packed? (and (= :sequential (:kind target)) (#{:seq :vector :sequential} (:kind source)))]
    (when (= 1 (count am) (count em))
      (cond
        (and a e (or packed? (= :vector (:kind source) (:kind target))))
        (let [label (if packed? "sequence" "vector")]
          (if (not= (count a) (count e))
            ["TSP330-01" (str "expected " label " length " (count e) ", got " (count a))]
            (first (keep-indexed (fn [i item]
                                  (let [target (nth e i)]
                                    (when (= :mismatch (:status (t/sub-result env item target)))
                                      ["TSP2345" (str label " element " i ": " (show-ref ctx (eff ctx item))
                                                       " is not assignable to " (show-ref ctx target))])))
                                a))))

        (and (= :coll (:t source) (:t target))
             (or packed? (nil? (:kind target)) (= (:kind source) (:kind target)))
             (or (length/constrained? target) (and e (length/constrained? source)))
             (not (length/subset? source target)))
        ["TSP330-01" (length-message source target)]

        (length/repeated-item? source target)
        ["TSP2345" "collection must contain distinct elements"]

        (and map-source (not (length/subset? map-source target)))
        ["TSP330-01" (length-message map-source target)]))))

(defn- possible-java-downcast? [ctx actual expected]
  (let [env (dissoc (:env ctx) :strict-nil)
        actual (t/resolve-t env actual)
        expected (t/resolve-t env expected)]
    (and (or (:platform actual) (::java-non-null (meta actual)))
         (= :class (:t actual) (:t expected))
         (not= (:name actual) (:name expected))
         (t/sub? env expected actual)
         (not (t/sub? env actual expected)))))

(defn- raw-problems
  "Why a value of type `actual` (written as `node`) cannot be used as `expected`. Empty when it can."
  [ctx node actual expected]
  (let [env (:env ctx) actual (eff ctx actual)
        actual (if (and (= :class (:t actual)) (= "clojure.lang.Var" (:name actual))
                        (callback-signature ctx expected))
                 (or (referenced-var-value (assoc ctx :quiet true) node actual) t/unknown)
                 actual)
        bypasses (::compatibility-bypasses ctx)
        result (t/sub-result (cond-> env (or bypasses coverage/*state*) (assoc ::t/track-bypasses? true))
                             actual expected)
        nested-error (when (= :mismatch (:status result))
                       (or (nested-platform-problem ctx "TSP2531" actual expected result)
                           (nested-type-problem ctx (if (:fresh actual) "TSP2322" "TSP2345")
                                                (or (exact-map-mismatch env actual expected result) result))))
        collection-error (when (= :mismatch (:status result)) (collection-problem ctx actual expected))]
    (when (and bypasses (seq (:assumptions result)))
      (vswap! bypasses into (:assumptions result)))
    (doseq [assumption (:assumptions result)]
      (coverage/trusted! ctx assumption))
    (cond
      (:generic-failure actual) []
      (= :proved (:status result)) (if (:fresh actual) (filter #(= "TSP2353" (first %)) (fresh-problems ctx actual expected)) [])
      nested-error [nested-error]
      (seq (fresh-problems ctx actual expected)) (fresh-problems ctx actual expected)
      (= :inconclusive (:status result)) [(incomplete-problem ctx actual expected result)]
      collection-error [collection-error]
      (and (not (#{:nil :map} (:op node))) (t/nilable? env actual) (not (t/nilable? env expected))
           (t/sub? env (t/remove-nil env actual) expected))
      (let [local (when (= :sym (:op node)) (:val node))
            path (get-in ctx [:projections local :path])
            why (if local (get-in ctx [:why local]) (why-of ctx node actual))]
        [(cond-> ["TSP2531" (str (or (:display node) (parse/unparse node)) " may be nil" (when why (str ": " why)))]
           (and (seq path) (every? #(or (ident? %) (string? %) (number? %) (boolean? %) (nil? %)) path))
           (conj {:binding-path path}))])
      (and (or (env/tag-node node) (::explicit-hint (meta actual)))
           (possible-java-downcast? ctx actual expected))
      [(incomplete-problem ctx actual expected {:reasons #{:java-downcast}})]
      :else
      (if-let [[k opt?] (missing-req ctx actual expected)]
        [["TSP2741" (str "required key " (show-map-key k) " is missing in " (t/show actual)
                         (when opt? " (it is optional there)"))]]
        [["TSP2345" (str (show-ref ctx actual) " is not assignable to " (show-ref ctx expected))]]))))

(defn- origins-at [origins path]
  (seq (keep (fn [[prefix origin]] (when (= prefix path) origin)) origins)))

(defn- provider-origins [env expected path seen]
  (case (:t expected)
    :ref (let [name (:name expected)
               entry (get-in env [:specs name])]
           (when-not (contains? seen name)
             (if-let [origins (seq (:schema-origins entry))]
               (loop [fields (mapv #(if (integer? %) :items %) path)]
                 (or (origins-at origins fields)
                     (when (seq fields)
                       (or (origins-at origins (conj (pop fields) :additional-properties))
                           (recur (pop fields))))))
               (provider-origins env (:type entry) path (conj seen name)))))
    :union (mapcat #(provider-origins env % path seen) (:types expected))
    :map (when-let [[field & tail] (seq path)]
           (provider-origins env (or (get (:req expected) field) (get (:opt expected) field)
                                     (get-in expected [:map-index :v])) tail seen))
    :coll (when-let [[index & tail] (seq path)]
            (provider-origins env (or (get (:items expected) index) (:of expected)) tail seen))
    nil))

(defn- annotate-schema-problem [ctx expected [code message details location :as problem]]
  (let [env (:env ctx)]
    (if (:schema-types? env)
      (let [path (or (:type-path details) (when location [(second location)]))
            origins (provider-origins env expected path #{})]
        (if (seq origins)
          [code message (cond-> (update details :related
                                        (fn [prior]
                                          (into (vec prior)
                                                (map (fn [{:keys [file pointer]}]
                                                       {:file file :pos externs/position :schema-pointer pointer
                                                        :message "JSON Schema declaration"}))
                                                (distinct origins))))
                          (and (= :value (first location)) (seq path)) (assoc :type-path path))
           location]
          problem))
      problem)))

(defn- problems [ctx node actual expected]
  (let [issues (raw-problems ctx node actual expected)]
    (if (:schema-types? (:env ctx))
      (map #(annotate-schema-problem ctx expected %) issues)
      issues)))

(defn- assignable! [ctx node actual expected]
  (let [issues (problems ctx node actual expected)]
    (when (and coverage/*state* (not (:generic-failure actual)) (empty? issues))
      (coverage/checked! ctx nil :assignment))
    (doseq [[code msg extra] issues]
      (apply report! ctx node code msg (mapcat identity extra)))))

;; ---- locals and narrowing ----

(defn- bind [ctx sym ty & {:keys [why hinted param compiler-class]}]
  (-> ctx
      (assoc-in [:locals sym] ty)
      (update :why #(if why (assoc % sym why) (dissoc % sym)))
      (update :hinted #(if hinted (conj (or % #{}) sym) (disj (or % #{}) sym)))
      (update :compiler-local-classes #(if compiler-class (assoc % sym compiler-class) (dissoc % sym)))
      (update :params #(if param (conj (or % #{}) sym) (disj (or % #{}) sym)))
      (assoc-in [:binding-ids sym] (Object.))
      (update :projections dissoc sym)
      (update :local-transducers dissoc sym)
      (update :conditions dissoc sym)
      (update :contextual-params dissoc sym)
      (update :missing-of dissoc sym)))

(defn- plain-local [ctx node]
  (when (and (= :sym (:op node)) (empty? (:directives node))
             (contains? (:locals ctx) (:val node)))
    (:val node)))

(defn- local-index-pair [ctx source index]
  (when-not (or (env/tag-node source) (env/tag-node index))
    (let [bindings (:binding-ids ctx)
          source-id (get bindings (plain-local ctx source))
          index-id (get bindings (plain-local ctx index))]
      (when (and source-id index-id) [source-id index-id]))))

(defn- binding-snapshot [ctx sym]
  (when-let [id (get-in ctx [:binding-ids sym])]
    (let [{:keys [origin path type binding-id]} (get-in ctx [:projections sym])]
      (if (and origin (= id binding-id) (= type (get-in ctx [:locals sym])))
        [origin path]
        [id []]))))

(defn- active-condition [ctx local]
  (when-let [{:keys [bindings targets] :as condition} (get-in ctx [:conditions local])]
    (let [stale (remove (fn [[sym id]] (= id (get-in ctx [:binding-ids sym]))) bindings)]
      (if (empty? stale)
        condition
        (when (every? #(contains? targets (key %)) stale)
          (let [available (into {} (map (fn [sym] [(binding-snapshot ctx sym) sym]))
                                (sort (keys (:binding-ids ctx))))
                aliases (into {} (keep (fn [[sym]]
                                         (when-let [alias (get available (get targets sym))]
                                           [sym alias])))
                              stale)]
            (when (= (count stale) (count aliases))
              (update-in condition [:test :children]
                         (fn [[head & args]]
                           (into [head] (map (fn [arg]
                                               (if-let [alias (get aliases (:val arg))]
                                                 (assoc arg :val alias)
                                                 arg))) args))))))))))

(defn- builtin-head [ctx node]
  (let [file (:file ctx)
        source-head (env/head file node)
        raw (:val (first (:children node)))
        head (if (and (simple-symbol? raw) (= raw source-head))
               (or (t/core-name file raw) source-head)
               source-head)
        ns-sym (:ns file)
        core-sym (when head (if (namespace head) head (symbol "clojure.core" (name head))))]
    (when (and head (empty? (:directives node)) (not (env/tag-node node))
               (not (contains? (:locals ctx) raw))
               (not (contains? (get-in ctx [:env :ns-defs ns-sym]) source-head))
               (not= :extern (get-in ctx [:env :vars core-sym :source])))
      head)))

(defn- guard-symbol [ctx node]
  (when (and (= :sym (:op node)) (not (contains? (:locals ctx) (:val node))))
    (let [file (:file ctx)
          resolved (env/resolve-sym file (:val node))
          local (symbol (str (:ns file)) (name resolved))
          sym (cond (namespace resolved) resolved
                    (or (get-in ctx [:env :vars local])
                        (contains? (get-in ctx [:env :ns-defs (:ns file)]) resolved)) local
                    :else (env/referred-core-var file resolved))]
      (when (and sym
                 (not (and (or (= "clojure.core" (namespace sym)) (= 'clojure.spec.alpha/valid? sym))
                           (= :extern (get-in ctx [:env :vars sym :source])))))
        sym))))

(defn- stable-proof-var? [env sym]
  (let [{:keys [dynamic? root-may-change? root-rebound?]} (get-in env [:var-declarations sym])]
    (not (or dynamic? root-may-change? root-rebound?))))

(defn- guard-call [ctx node]
  (when (and (not (:guards-disabled? ctx))
             (= :list (:op node))
             (empty? (:directives node)) (not (env/tag-node node)))
    (when-let [summary (get-in ctx [:env :guards (guard-symbol ctx (first (:children node)))])]
      (when (= (inc (:arity summary 1)) (count (:children node)))
        summary))))

(defn- blank-guard? [ctx head]
  (and (= 'clojure.string/blank? head) (not (:guards-disabled? ctx))
       (not (get-in ctx [:env :var-declarations head :root-may-change?]))))

(defn- guard-compiler [ctx]
  {:resolve-head (fn [node]
                   (when (= :list (:op node))
                     (let [head (guard-symbol ctx (first (:children node)))]
                       (when (or (not= 'clojure.string/blank? head) (blank-guard? ctx head)) head))))
   :class-name #(when-let [name (t/resolve-class (:imports (:file ctx)) %)]
                  (when-let [class (t/load-class name)]
                    (when-not (.isPrimitive ^Class class) name)))
   :membership-values #(membership-values ctx %)
   :java-list-empty-call? #(and (= '.isEmpty (builtin-head ctx %))
                               (not-any? (fn [operator] (get-in ctx [:env :var-declarations operator :root-may-change?]))
                                         ['clojure.core/count 'clojure.core/instance?]))
   :macro? #(and % (or (contains? (get-in ctx [:env :macros]) %)
                       (contains? (get-in ctx [:env :macro-contracts]) %)
                       (core/stdlib-macro? %)))
   :callable? #(contains? (get-in ctx [:env :vars]) %)})

(defn- remember-projection [ctx sym origin path]
  (assoc-in ctx [:projections sym]
            {:origin origin :path path :type (get-in ctx [:locals sym])
             :binding-id (get-in ctx [:binding-ids sym])}))

(declare projected-type)

(defn- map-entry-type? [ctx ty]
  (every? :map-entry? (t/members (:env ctx) ty)))

(defn- single-member [ctx ty]
  (let [[member & more] (t/members (:env ctx) (eff ctx ty))]
    (when-not (seq more) member)))

(defn- stable-local-member [ctx node]
  (when-let [local (when-not (env/tag-node node) (plain-local ctx node))]
    (single-member ctx (get-in ctx [:locals local]))))

(defn- stable-selector-value [ctx node]
  (if (literal-node? node)
    (:val node)
    (let [member (stable-local-member ctx node)]
      (when (= :lit (:t member)) (:val member)))))

(defn- stable-lookup-key [ctx node]
  (or (some-> (stable-map-key node) vector)
      (lookup-key-choice (if (literal-node? node)
                           (t/lit (:val node))
                           (stable-local-member ctx node)))))

(defn- nil-lookup-default? [ctx node]
  (or (nil? node)
      (and (= :nil (:op node)) (literal-node? node))
      (= :nil (:t (stable-local-member ctx node)))))

(defn- lookup-index [^Number key]
  ;; Clojure vector and string lookup uses Number.intValue, including wraparound.
  (.intValue key))

(defn- checked-int-index [value]
  (try (int value)
       (catch IllegalArgumentException _ nil)
       (catch ArithmeticException _ nil)))

(defn- nth-lookup-step [ctx node default]
  (let [value (stable-selector-value ctx node)
        index (when (number? value) (checked-int-index value))]
    (when (and index (not (neg? index)) (nil-lookup-default? ctx default))
      (if default {:vector-index index} index))))

(defn- scalar-lookup-step [value]
  (cond
    (nil? value) t/nil-t
    (boolean? value) value
    (integer? value) {:map-key value :vector-index (lookup-index value)}))

(defn- selector-path-step [member]
  (case (:t member)
    :nil t/nil-t
    :lit (or (selector-literal-key member) (scalar-lookup-step (:val member)))
    nil))

(defn- stable-lookup-step [ctx node]
  (or (stable-map-key node)
      (if (literal-node? node)
        (scalar-lookup-step (:val node))
        (selector-path-step (stable-local-member ctx node)))))

(defn- stable-lookup-path [ctx node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (case (:op node)
      :vector (mapv #(stable-lookup-step ctx %) (:children node))
      :nil []
      (when-let [member (stable-local-member ctx node)]
        (if (= :nil (:t member))
          []
          (when-let [items (:items member)]
            (mapv #(selector-path-step (single-member ctx %)) items)))))))

(defn- optional-position-index [step]
  (or (:vector-index step) (:seq-index step)))

(defn- position-step? [step]
  (or (integer? step) (some? (optional-position-index step))))

(defn- position-step-for? [step member]
  (and (position-step? step)
       (not (and (some? (:map-key step)) (#{:map :map-of} (:t member))))))

(defn- map-projection-key [step]
  (when-not (= t/nil-t step) (or (:map-key step) step)))

(defn- optional-step-presence [member step]
  (when-let [index (optional-position-index step)]
    (when (or (= :vector (:kind member))
              (and (:seq-index step) (= :seq (:kind member))))
      (length/position member index))))

(defn- projected-position [member step]
  (if-let [index (optional-position-index step)]
    (when (#{:present :possible} (optional-step-presence member step))
      (if-let [items (:items member)] (get items index) (:of member)))
    (get (:items member) step)))

(defn- missing-optional-position? [member step]
  (and (optional-position-index step)
       (or (= :nil (:t member)) (= :absent (optional-step-presence member step)))))

(defn- collection-with-position [member index]
  (let [[lo hi] (length/bounds member)]
    (length/with-bounds member (max lo (inc index)) hi)))

(defn- collection-without-position [member index]
  (let [[lo hi] (length/bounds member)]
    (length/with-bounds member lo (if hi (min hi index) index))))

(defn- stable-path [ctx node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (if-let [sym (plain-local ctx node)]
      (let [ty (get-in ctx [:locals sym])
            {:keys [origin path type binding-id]} (get-in ctx [:projections sym])]
        (if (and origin (= type ty) (= binding-id (get-in ctx [:binding-ids sym])))
          {:origin origin :path path :type (get-in ctx [:origins origin])}
          {:local sym :path [] :type ty}))
      (when (= :list (:op node))
        (let [[head a b default & extra] (:children node)
              h (builtin-head ctx node)
              lookup-step (when (and (= 'get h) (empty? extra) (nil-lookup-default? ctx default))
                            (stable-lookup-step ctx b))
              map-path (when (and (= 'get-in h) (empty? extra)) (stable-lookup-path ctx b))
              nth-step (when (and (= 'nth h) (empty? extra)) (nth-lookup-step ctx b default))
              [base path] (cond
                            (and (= :kw (:op head)) a (nil? default) (nil-lookup-default? ctx b)) [a [(:val head)]]
                            (some? lookup-step) [a [lookup-step]]
                            (and (some? map-path)
                                 (or (empty? map-path)
                                     (and (nil-lookup-default? ctx default) (every? some? map-path)))) [a map-path]
                            (and (#{'first 'second} h) a (nil? b))
                            [a [{:seq-index (if (= 'first h) 0 1)}]]
                            (and (#{'key 'val} h) a (nil? b))
                            [a [(if (= 'key h) 0 1)]]
                            nth-step [a [nth-step]])]
          (when-let [p (and base (stable-path ctx base))]
            (when (or (not (integer? (first path)))
                      (let [base-type (projected-type ctx (:type p) (:path p))]
                        (and (or (not (#{'key 'val} h)) (map-entry-type? ctx base-type))
                             (projected-type ctx base-type path))))
              (update p :path into path))))))))

(defn- track-path [ctx {:keys [local origin path type]}]
  (if origin
    [ctx origin path]
    (let [origin (or (get-in ctx [:binding-ids local]) (Object.))
          ctx (assoc-in ctx [:origins origin] type)]
      [(cond-> ctx local (remember-projection local origin [])) origin path])))

(defn- projected-map-value [ctx member step]
  (let [{:keys [type status]} (lookup-key ctx member (map-projection-key step))]
    (case status
      :req (if (t/nilable? (:env ctx) member) (t/union type t/nil-t) type)
      :opt (t/union type t/nil-t)
      (:nil :absent) t/nil-t
      nil)))

(defn- projected-position-value [member step]
  (if-let [field (projected-position member step)]
    (if (= :possible (optional-step-presence member step)) (t/union field t/nil-t) field)
    (when (missing-optional-position? member step) t/nil-t)))

(defn- projected-type [ctx ty path]
  (reduce (fn [current step]
            (or (if (position-step? step)
                  (let [values (for [member (t/members (:env ctx) current)]
                                 (if (position-step-for? step member)
                                   (projected-position-value member step)
                                   (projected-map-value ctx member step)))]
                    (when (every? some? values) (apply t/union values)))
                  (projected-map-value ctx current step))
                (reduced nil)))
          ty path))

(defn- required-map-projection? [ctx ty path]
  (when (and (seq path) (or (:map-key (peek path)) (not (position-step? (peek path)))))
    (when-let [parent (projected-type ctx ty (pop path))]
      (and (= :req (:status (lookup-key ctx parent (map-projection-key (peek path)))))
           (not (t/nilable? (:env ctx) parent))))))

(defn- refine-origin [ctx {:keys [local origin]} ty]
  (when-not (= :never (:t ty))
    (if origin
      (reduce-kv (fn [c sym {:keys [path type binding-id] :as p}]
                   (if (and (= origin (:origin p))
                            (= binding-id (get-in ctx [:binding-ids sym]))
                            (= type (get-in ctx [:locals sym])))
                     (if-let [narrowed (projected-type c ty path)]
                       (cond-> (-> c (assoc-in [:locals sym] narrowed) (remember-projection sym origin path))
                         (and (get-in c [:why sym]) (t/nilable? (:env c) narrowed)
                              (required-map-projection? c ty path))
                         (update :why dissoc sym))
                       c)
                     c))
                 (assoc-in ctx [:origins origin] ty) (:projections ctx))
      (assoc-in ctx [:locals local] ty))))

(defn- evidence-subject [ctx {:keys [local origin]}]
  (or origin (get-in ctx [:binding-ids local])))

(defn- remember-refinement [before after {:keys [path type local] :as subject} polarity]
  (if-let [site (::test-evidence before)]
    (let [old (or (when type (projected-type before type path)) (get-in before [:locals local]))
          updated (or (when-let [id (:origin subject)] (projected-type after (get-in after [:origins id]) path))
                      (get-in after [:locals local]))]
      (if (and updated (not= old updated))
        (refinements/remember after (evidence-subject before subject) (vec path)
                              (assoc site :branch polarity :type updated))
        after))
    after))

(defn- optional-map-value [env shape key]
  (or (get-in shape [:opt key])
      (when-let [index (:map-index shape)] (or (t/map-of-entry env index key) t/never))
      (when (:complete-keys? shape) t/never)))

(defn- indexed-map-shape [index]
  (t/with-assumption
   (if (= 0 (:max-count index))
     empty-map-shape
     (assoc empty-map-shape :complete-keys? false :map-index (dissoc index :min-count :max-count)))
   (t/assumption index)))

(defn- map-index-domain [shape]
  (when-let [index (:map-index shape)]
    (let [entries (remove #(= t/never (val %)) (concat (:req shape) (:opt shape)))]
      (t/with-assumption
       {:t :map-of
        :k (apply t/union (:k index) (map (comp t/lit key) entries))
        :v (apply t/union (:v index) (map val entries))}
       (t/assumption shape)))))

(defn- position-alternatives [member step descend]
  (if-let [field (projected-position member step)]
    (when-let [children (descend field)]
      (let [index (or (optional-position-index step) step)
            present (for [[leaf rebuild] children]
                      [leaf (if-let [items (:items member)]
                              (fn [part]
                                (let [items (assoc items index (rebuild part))]
                                  (assoc member :items items :of (apply t/union items))))
                              ;; The test only describes this element of a homogeneous collection.
                              (constantly (collection-with-position member index)))])]
        (if (= :possible (optional-step-presence member step))
          (cons [t/nil-t (constantly (collection-without-position member index))] present)
          present)))
    (when (missing-optional-position? member step)
      [[t/nil-t (constantly member)]])))

(defn- path-alternatives
  "Pairs of [leaf type, rebuild]. Each rebuild retains its enclosing map or tuple."
  ([ctx ty path] (path-alternatives ctx ty path false))
  ([ctx ty path presence?]
   (let [budget (volatile! 256)
         env (:env ctx)]
     (letfn [(walk [ty path]
               (let [members (vec (take (inc @budget) (t/members env (eff ctx ty))))]
                 (when (and (seq members) (not (neg? (vswap! budget - (count members)))))
                   (if-let [[step & more] (seq path)]
                     (let [key (map-projection-key step)
                           required (fn [m field]
                                      (when-let [children (walk field more)]
                                        (for [[leaf rebuild] children]
                                          [leaf #(assoc-in m [:req key] (rebuild %))])))
                           optional (fn [m]
                                      (when-let [field (optional-map-value env m key)]
                                        (if (= t/never field)
                                          [[t/nil-t (constantly m)]]
                                          (when-let [present (required (update m :opt dissoc key) field)]
                                            (cons [t/nil-t (constantly (assoc-in m [:opt key] t/never))]
                                                  present)))))
                           paths (for [m members]
                                   (when-not (or (:java-map-classes m) (:array-length m))
                                     (cond
                                       (position-step-for? step m)
                                       (position-alternatives m step #(walk % more))

                                       (get-in m [:req key]) (required m (get-in m [:req key]))
                                       (and presence? (= :map (:t m))) (optional m)
                                       (and presence? (= :map-of (:t m))) (optional (indexed-map-shape m))
                                       (and presence? (= :nil (:t m))) [[t/nil-t (constantly m)]])))]
                       (when (every? some? paths)
                         (mapcat identity paths)))
                     (map (fn [member] [member identity]) members)))))]
       (walk ty path)))))

(def ^:private primitive-predicates
  {'string? [:string string?] 'int? [:int int?] 'number? [:number number?]
   'pos-int? [:int pos-int?] 'nat-int? [:int nat-int?] 'neg-int? [:int neg-int?]
   'keyword? [:keyword keyword?] 'map? [:map map?] 'vector? [:vector vector?]
   'set? [:set set?] 'boolean? [:boolean boolean?] 'symbol? [:symbol symbol?]})

(defn- truth-part [env ty truthy?]
  (let [members (t/members env ty)
        opaque? #(#{:unknown :any :var :rigid :ivar} (:t %))
        boolean? #(and (= :prim (:t %)) (= :boolean (:name %)))
        false-literal? #(and (= :lit (:t %)) (false? (:val %)))]
    (if (and truthy?
             (not-any? #(or (false-literal? %) (boolean? %) (opaque? %) (#{:some :brand} (:t %))) members))
      (t/remove-nil env ty)
      (apply t/union
             (for [m members
                   :let [falsy? (or (= :nil (:t m)) (false-literal? m))]
                   :when (if (= :brand (:t m))
                           (not= t/never (truth-part env (t/brand-base env m) truthy?))
                           (or (opaque? m) (boolean? m) (= :some (:t m))
                               (= truthy? (not falsy?))))]
               (cond
                 (boolean? m) (t/lit truthy?)
                 (and truthy? (opaque? m)) (t/non-nil-leaf m)
                 (and (= :some (:t m)) (not truthy?)) (t/lit false)
                 :else m))))))

(defn- nil-part [env ty]
  (if (some t/may-be-nil-leaf? (t/members env ty)) t/nil-t t/never))

(defn- refine-alternatives [ctx path alternatives select]
  (refine-origin ctx path
                 (apply t/union (keep (fn [[leaf rebuild]]
                                        (when-let [narrowed (select leaf)]
                                          (rebuild narrowed)))
                                      alternatives))))

(defn- literal-type [v]
  (if (nil? v) t/nil-t (t/lit v)))

(defn- reader-parameter-token? [value]
  ;; The reader can replace these tokens inside an anonymous function.
  (boolean (re-matches #"%(?:&|[0-9]+)?" (name value))))

(defn- equality-literal-type [node]
  (if (literal-node? node)
    (literal-type (:val node))
    (let [value (stable-map-key node)]
      (when (and (symbol? value) (not (reader-parameter-token? value)))
        (t/lit value)))))

(defn- finite-value? [ty]
  (#{:lit :nil} (:t ty)))

(defn- boolean-type? [ty]
  (= (t/prim :boolean) (t/strip ty)))

(defn- expand-boolean [ty]
  (if (boolean-type? ty) [(t/lit false) (t/lit true)] [ty]))

(defn- found-value-path [ctx node]
  (when (and (= 'val (builtin-head ctx node)) (= 2 (count (:children node))))
    (let [entry (second (:children node))
          local (when-not (env/tag-node entry) (plain-local ctx entry))
          {:keys [head test]} (active-condition ctx local)]
      (when (= 'find head)
        (let [[_ source key-node] (:children test)]
          (when-let [[key] (stable-lookup-key ctx key-node)]
            (when-let [{:keys [type path] :as subject} (stable-path ctx source)]
              (let [field (conj path (cond
                                       (nil? key) t/nil-t
                                       (integer? key) {:map-key key}
                                       :else key))]
                (when (required-map-projection? ctx type field)
                  (assoc subject :path field))))))))))

(defn- refine-path [ctx node split]
  (let [subject (stable-path ctx node)
        projected-local (when (some optional-position-index (:path subject)) (plain-local ctx node))
        alternatives (when subject (path-alternatives ctx (:type subject) (:path subject) true))
        local (when-not alternatives (plain-local ctx node))
        subject (if local {:local local :path [] :type (get-in ctx [:locals local])} subject)
        alternatives (or alternatives (when local (path-alternatives ctx (get-in ctx [:locals local]) [])))]
    (when alternatives
      (let [split-leaves (fn [leaves] (map (fn [[leaf rebuild]] [(split leaf) rebuild]) leaves))
            parts (split-leaves alternatives)
            field (found-value-path ctx node)
            field-parts (when field
                          (when-let [leaves (path-alternatives ctx (:type field) (:path field) true)]
                            (split-leaves leaves)))
            branch (fn [i]
                     (when-let [branch (refine-alternatives ctx subject parts #(nth % i))]
                       (let [polarity (if (zero? i) :truthy :falsey)
                             branch (remember-refinement ctx branch subject polarity)]
                         (if field-parts
                           (when-let [refined (refine-alternatives branch field field-parts #(nth % i))]
                             (remember-refinement branch refined field polarity))
                           (cond-> branch
                             projected-local
                             (assoc-in [:locals projected-local]
                                       (apply t/union (keep #(nth (first %) i) parts))))))))]
        [(branch 0) (branch 1)]))))

(defn- guard-call-contexts [ctx args summary]
  (let [env (:env ctx)
        refine (fn [branch arg projection]
                 (refine-path branch arg #(mapv (fn [ty] (when-not (= t/never ty) ty))
                                                (guards/apply-summary env projection %))))]
    (if-let [projections (:projections summary)]
      (reduce-kv (fn [branches index projection]
                   (mapv (fn [branch sign]
                           (when branch
                             (if-let [refined (refine branch (nth args index) projection)]
                               (nth refined sign)
                               branch)))
                         branches [0 1]))
                 [ctx ctx] projections)
      (refine ctx (first args) summary))))

(defn- equality-parts [ctx value leaf]
  (let [literal (literal-type value)
        integer-match (t/fixed-integer-match value leaf)]
    (cond
      (finite-value? leaf) (if (= value (:val leaf)) [leaf nil] [nil leaf])
      (= :never (:t leaf)) [nil nil]
      (boolean-type? leaf)
      (if (boolean? value) [literal (t/lit (not value))] [nil leaf])
      integer-match [(when-not (= t/never integer-match) integer-match) leaf]
      (and (= :prim (:t leaf)) (not (t/sub? (:env ctx) literal leaf))) [nil leaf]
      :else [literal leaf])))

(defn- equality-contexts [ctx expr value]
  (refine-path ctx expr #(equality-parts ctx value %)))

(defn- keyword-tag-lookup [node value]
  (let [[key receiver & extra] (:children node)]
    (when (and (keyword? value) (= :list (:op node)) (= :kw (:op key)) receiver (empty? extra)
               (literal-node? key) (empty? (:directives node)) (not (env/tag-node node)))
      [key receiver])))

(defn- keyword-tag-contexts [ctx expr value]
  (when (and (not (:guards-disabled? ctx)) (keyword? value))
    (let [[_ source selector & extra] (:children expr)
          [key receiver] (or (keyword-tag-lookup expr value)
                             (when (and (= 'get (builtin-head ctx expr)) (empty? extra)
                                        (= :kw (:op selector)) (literal-node? selector)
                                        (empty? (:directives expr)) (not (env/tag-node expr))
                                        (not (get-in ctx [:env :var-declarations 'clojure.core/get :root-may-change?])))
                               [selector source]))]
      (when key
        (let [plan [:key-equal {:key (:val key) :value value}]]
          (refine-path ctx receiver #(mapv (fn [part] (when-not (= t/never part) part))
                                          (guards/split (:env ctx) plan %))))))))

(defn- count-source [ctx expr]
  (let [[source & extra] (rest (:children expr))]
    (when (and source (empty? extra) (not (:guards-disabled? ctx))
               (stable-proof-var? (:env ctx) 'clojure.core/count)
               (= 'count (builtin-head ctx expr)))
      source)))

(defn- count-equality-contexts [ctx expr size]
  (when-let [source (and (integer? size) (count-source ctx expr))]
    (refine-path ctx source #(guards/count-parts size %))))

(defn- count-order-contexts [ctx op a b]
  (let [[op measured bound] (if (= :list (:op b))
                              [({'< '> '> '< '<= '>= '>= '<=} op) b a]
                              [op a b])]
    (when-let [source (count-source ctx measured)]
      (let [bounds (cond
                     (and (literal-node? bound) (integer? (:val bound)))
                     [(:val bound) (:val bound)]

                     (not (env/tag-node bound))
                     (when-let [local (plain-local ctx bound)]
                       (fixed-integer-bounds ctx (get-in ctx [:locals local]))))
            branches (when-let [[lo hi] bounds]
                       (let [offset (if (#{'<= '>} op) 1 0)
                             lower (+' lo offset)
                             upper (+' hi offset)
                             branches (refine-path ctx source
                                                   (if (= lower upper)
                                                     #(guards/count-order-parts lower %)
                                                     (fn [member]
                                                       [(first (guards/count-order-parts upper member))
                                                        (second (guards/count-order-parts lower member))])))]
                         (if (#{'< '<=} op) branches (some-> branches rseq vec))))
            guard-branch ({'> 0 '<= 1} op)]
        (if-let [pair (when guard-branch (local-index-pair ctx source bound))]
          (update (or branches [ctx ctx]) guard-branch
                  (fn [branch] (when branch (update branch ::index-below-count (fnil conj #{}) pair))))
          branches)))))

(defn- invalid-parts [ctx leaf]
  (if (#{:coll :map :map-of :fn} (:t leaf))
    [nil leaf]
    (equality-parts ctx conform/invalid-key leaf)))

(defn- presence-parts [env key leaf]
  (case (:t leaf)
    :nil [nil leaf]
    :never [nil nil]
    (:map :map-of)
    (let [shape (if (= :map-of (:t leaf)) (indexed-map-shape leaf) leaf)]
      (if (contains? (:req shape) key)
        [shape nil]
        (if-let [field (optional-map-value env shape key)]
          (if (= t/never field)
            [nil leaf]
            [(t/assoc-map-field shape key field) (assoc-in shape [:opt key] t/never)])
          [leaf leaf])))
    [leaf leaf]))

(def ^:private scalar-primitives #{:int :double :number :string :keyword :boolean :symbol})

(def ^:private jvm-type-predicates
  '{future? "java.util.concurrent.Future"
    reversible? "clojure.lang.Reversible"
    record? "clojure.lang.IRecord"
    sequential? "clojure.lang.Sequential"
    delay? "clojure.lang.Delay"
    class? "java.lang.Class"
    ifn? "clojure.lang.IFn"
    var? "clojure.lang.Var"
    volatile? "clojure.lang.Volatile"})

(defn- predicate-parts [ctx head target leaf]
  (let [tag (:t leaf)
        env (:env ctx)
        pred (second (primitive-predicates head))
        range (t/fixed-integer-predicate-range head)]
    (cond
      (= :brand tag)
      (mapv #(when % (assoc leaf :base %)) (predicate-parts ctx head target (t/brand-base env leaf)))
      (= 'int? head) (mapv #(when-not (= t/never %) %) (guards/fixed-integer-parts leaf))
      range (mapv #(when-not (= t/never %) %) (guards/fixed-integer-range-parts leaf range))
      (= :never tag) [nil nil]
      (#{:unknown :any} tag) [target leaf]
      (and (finite-value? leaf) pred)
      (if (pred (:val leaf)) [leaf nil] [nil leaf])
      (= :nil tag) [nil leaf]
      (t/sub? env leaf target) [leaf nil]
      (t/sub? env target leaf) [target leaf]
      (and (= :prim tag) (= :prim (:t target))
           (or (scalar-primitives (:name leaf)) (scalar-primitives (:name target))))
      [nil leaf]
      :else [target leaf])))

(defn- integer-predicate-parts [ctx leaf]
  (let [tag (:t leaf)
        env (:env ctx)]
    (cond
      (= :never tag) [nil nil]
      (finite-value? leaf) (if (integer? (:val leaf)) [leaf nil] [nil leaf])
      (#{:unknown :any} tag) [t/integer-type leaf]
      (and (#{:prim :class} tag)
           (or (not= :class tag) (t/load-class (:name leaf)))
           (t/sub? env leaf t/integer-type)) [leaf nil]
      (and (= :prim tag) (= :number (:name leaf))) [t/integer-type leaf]
      (or (= :atom tag)
          (and (= :prim tag) (#{:string :keyword :symbol :boolean :double :uuid} (:name leaf))))
      [nil leaf]
      ;; A BigInteger subclass can implement collection and callable interfaces.
      :else [leaf leaf])))

(defn- final-value-class [leaf]
  (let [^Class candidate (case (:t leaf)
                           :class (t/load-class (:name leaf))
                           :prim (or (some-> (:java-boxed-class leaf) t/load-class)
                                     (when-not (#{:int :double :number} (:name leaf))
                                       (some-> (t/prim->class (:name leaf)) t/load-class)))
                           :lit (let [value (:val leaf)]
                                  (if (number? value) (t/literal-number-class leaf) (class value)))
                           nil)]
    (when (and candidate (not (.isArray candidate)) (not (.isPrimitive candidate))
               (Modifier/isFinal (.getModifiers candidate)))
      candidate)))

(defn- instance-parts [ctx class-name leaf]
  (cond
    (= "java.lang.Object" class-name)
    [(when-not (#{:nil :never} (:t leaf)) leaf)
     (when (#{:nil :unknown :any} (:t leaf)) t/nil-t)]

    (and (:plain-map? leaf) (contains? (get-in ctx [:env :record-classes]) class-name))
    [nil leaf]

    (and (= "clojure.lang.IRecord" class-name)
         (= :map (:t leaf)) (not (:record leaf))
         (or (:plain-map? leaf) (:fresh leaf)))
    [nil leaf]

    (and (= "clojure.lang.Sequential" class-name)
         (= :prim (:t leaf)) (#{:keyword :symbol} (:name leaf)))
    [nil leaf]

    (and (= "clojure.lang.Sequential" class-name) (#{:unknown :any} (:t leaf)))
    ;; Sequential is a marker interface. Its methods do not guarantee seq or count.
    [(assoc (t/non-nil-leaf t/unknown) :upper-bound (t/class-type class-name)) leaf]

    (when-let [^Class actual (final-value-class leaf)]
      (when-let [^Class expected (t/load-class class-name)]
        (not (.isAssignableFrom expected actual))))
    [nil leaf]

    :else
    (let [target (t/class-type class-name)
          [positive negative] (predicate-parts ctx 'instance? target leaf)]
      (if (#{:int :double} (:name target))
        [positive (when-not (= :never (:t leaf)) leaf)]
        [positive negative]))))

(defn- class-equality-contexts [ctx call class-node]
  (let [[subject & more] (rest (:children call))]
    (when (and (not (:guards-disabled? ctx)) (= 'class (builtin-head ctx call)) subject (empty? more))
      (when-let [^Class clazz (some-> (class-symbol-name ctx class-node) t/load-class)]
        (let [class-name (.getName clazz)
              array? (.isArray clazz)
              modifiers (.getModifiers clazz)
              final? (and (not array?) (Modifier/isFinal modifiers))]
          (if (and (not array?) (Modifier/isAbstract modifiers))
            [nil ctx]
            (refine-path ctx subject
                         (fn [leaf]
                           (let [[matching other] (instance-parts ctx class-name leaf)]
                             [matching (if final? other (when-not (= t/never leaf) leaf))])))))))))

(def ^:private jvm-array-classes
  ["[Ljava.lang.Object;" "[Z" "[B" "[C" "[S" "[I" "[J" "[F" "[D"])

(defn- array-class-branch-type [leaf]
  (cond
    (array-component leaf) (dissoc leaf :platform)

    (:upper-bound leaf) (array-class-branch-type (:upper-bound leaf))

    (= :union (:t leaf)) (apply t/union (map array-class-branch-type (:types leaf)))

    (#{:unknown :any :some} (:t leaf))
    (apply t/union (map t/class-type jvm-array-classes))

    (= :class (:t leaf))
    (if-let [^Class declared (t/load-class (:name leaf))]
      (apply t/union
             (for [name jvm-array-classes
                   :when (.isAssignableFrom declared (t/load-class name))]
               (t/class-type name)))
      leaf)

    (#{:nil :lit :prim :coll :map :map-of} (:t leaf)) t/never
    :else leaf))

(defn- array-class-contexts [ctx test head]
  (when (and (#{'.isArray '. 'some->} head) (not (:guards-disabled? ctx)))
    (let [[first-arg second-arg third-arg & extra :as args] (rest (:children test))
          class-call (case head
                       .isArray (when (= 1 (count args)) first-arg)
                       . (when (and (= 2 (count args)) (= 'isArray (:val second-arg))) first-arg)
                       some-> (when (and third-arg (empty? extra) (= '.isArray (:val third-arg)))
                                {:op :list :children [second-arg first-arg]})
                       nil)
          [source & more] (rest (:children class-call))]
      (when (and source (empty? more) (= 'class (builtin-head ctx class-call)))
        (refine-path ctx source (fn [leaf]
                                  (let [array (array-class-branch-type leaf)]
                                    [(when-not (= t/never array) array) leaf])))))))

(defn- join-contexts [base paths]
  (let [paths (vec (remove nil? paths))]
    (case (count paths)
      0 nil
      1 (first paths)
      (let [locals (apply merge-with t/union (map :locals paths))]
        (reduce-kv (fn [c sym {:keys [origin path binding-id]}]
                     (if (every? (fn [branch]
                                   (let [entry (get-in branch [:projections sym])]
                                     (and (= [origin path binding-id] ((juxt :origin :path :binding-id) entry))
                                          (= (get-in branch [:locals sym]) (:type entry)))))
                                 paths)
                       (remember-projection c sym origin path)
                       (update c :projections dissoc sym)))
                   (refinements/join (assoc base :locals locals :origins (apply merge-with t/union (map :origins paths))) paths)
                   (:projections base))))))

(defn- computed-presence-contexts [ctx source key-node]
  (when-let [local (when-not (env/tag-node key-node) (plain-local ctx key-node))]
    (let [env (:env ctx)
          keys (finite-map-keys env (eff ctx (get-in ctx [:locals local])))
          subject (when keys (stable-path ctx source))
          source-type (when subject (projected-type ctx (:type subject) (:path subject)))
          maps (when source-type (vec (take (inc map-path-budget) (t/members env source-type))))]
      (when (and (seq maps) (every? #(#{:map :map-of :nil} (:t %)) maps)
                 (<= (* (count keys) (+ (count keys) (count maps))) map-path-budget))
        (let [branches (mapv (fn [key]
                               (when-let [candidate (first (equality-contexts ctx key-node key))]
                                 (or (refine-path candidate source #(presence-parts env key %))
                                     [candidate candidate])))
                             keys)]
          [(join-contexts ctx (map first branches)) (join-contexts ctx (map second branches))])))))

(defn- vector-presence-parts [index member]
  (case (length/position member index)
    :absent [nil member]
    :present [member nil]
    :possible [(collection-with-position member index) (collection-without-position member index)]))

(defn- presence-contexts [ctx source key-node]
  (when-not (:guards-disabled? ctx)
    (if-let [[key] (stable-lookup-key ctx key-node)]
      (let [env (:env ctx)
            index (when (integer? key) (lookup-index key))]
        (refine-path ctx source (fn [member]
                                  (if (and (some? index) (= :vector (:kind member)))
                                    (vector-presence-parts index member)
                                    (presence-parts env key member)))))
      (computed-presence-contexts ctx source key-node))))

(defn- short-circuit-contexts [ctx args branch-contexts and?]
  (let [proceed (if and? first second)
        stop (if and? second first)
        [last-path stopped] (reduce (fn [[active stopped] arg]
                                      (if active
                                        (let [branches (branch-contexts active arg)]
                                          [(proceed branches) (conj stopped (stop branches))])
                                        (reduced [nil stopped])))
                                    [ctx []] args)
        stopped (join-contexts ctx stopped)]
    (if and? [last-path stopped] [stopped last-path])))

(defn- closed-map-keys [ctx source]
  (when (and (#{:sym :map} (:op source)) (empty? (:directives source)) (not (env/tag-node source)))
    (let [{:keys [t req opt complete-keys? map-index record jvm-class] :as source-type}
          (t/resolve-t (:env ctx) (quietly ctx source))
          keys (keys req)]
      (when (and (= :map t) complete-keys? (empty? opt) (not (or map-index record jvm-class))
                 (nil? (t/assumption source-type))
                 (<= (count keys) map-path-budget)
                 (every? #(or (keyword? %) (string? %) (symbol? %)) keys))
        (vec keys)))))

(defn- membership-values [ctx source]
  (when (and (not (:guards-disabled? ctx))
             (not (get-in ctx [:env :var-declarations 'clojure.core/contains? :root-may-change?])))
    (if-let [members (env/finite-set-member-types (:env ctx) (assoc (:file ctx) :locals (:locals ctx)) source)]
      (mapv :val members)
      (closed-map-keys ctx source))))

(defn- membership-contexts [ctx source selector]
  (when (stable-path ctx selector)
    (when-let [values (membership-values ctx source)]
      (short-circuit-contexts ctx values
                              (fn [branch value]
                                (or (equality-contexts branch selector value) [branch branch]))
                              false))))

(defn- logical-contexts [ctx args and?]
  (short-circuit-contexts ctx args narrow and?))

(defn- every-uniform-parts [member [accepted rejected] replace-element]
  (let [[lower upper] (length/bounds member)]
    [(cond
       (= 0 upper) member
       (not= t/never accepted) (replace-element accepted)
       (zero? lower) (length/with-bounds (replace-element t/never) 0 0))
     (when (and (not= 0 upper) (not= t/never rejected)) member)]))

(defn- every-vector-parts [split member]
  (if (:items member)
    (let [parts (mapv split (:items member))
          items (mapv first parts)]
      [(when-not (some #{t/never} items)
         (assoc member :items items :of (apply t/union items)))
       (when-not (every? #(= t/never (second %)) parts) member)])
    (every-uniform-parts member (split (:of member)) #(assoc member :of %))))

(defn- narrowed-map-entry-types [env original entries]
  (if (= t/never entries)
    [t/never t/never]
    (let [pairs (map :items (t/members env entries))
          assumption (t/assumption entries)]
      (if (and (seq pairs) (every? #(= 2 (count %)) pairs))
        [(t/with-assumption (apply t/union (map first pairs)) assumption)
         (t/with-assumption (apply t/union (map second pairs)) assumption)]
        original))))

(defn- every-map-of-parts [env split member]
  (let [key (:k member)
        value (:v member)]
    (every-uniform-parts member (split (t/map-entry-type key value))
                         (fn [entries]
                           (let [[k v] (narrowed-map-entry-types env [key value] entries)]
                             (assoc member :k k :v v))))))

(defn- every-map-shape-parts [env split member]
  (let [check-fields (fn [fields]
                       (into (or (empty fields) {})
                             (map (fn [[k v]]
                                    [k (if (= t/never v)
                                         [t/never t/never]
                                         (let [key (literal-type k)
                                               [accepted rejected] (split (t/map-entry-type key v))]
                                           [(second (narrowed-map-entry-types env [key v] accepted)) rejected]))]))
                             fields))
        required (check-fields (:req member))
        optional (check-fields (:opt member))]
    [(when-not (some #(= t/never (first %)) (vals required))
       (assoc member :req (update-vals required first) :opt (update-vals optional first)))
     (when (or (not (:complete-keys? member)) (:map-index member)
               (some #(not= t/never (second %)) (concat (vals required) (vals optional))))
       member)]))

(defn- every-map-parts [env split member]
  (cond
    (= :nil (:t member)) [member nil]
    (and (= :map-of (:t member)) (not (:java-map-classes member)))
    (every-map-of-parts env split member)
    (and (= :map (:t member)) (not (:record member)) (not (:java-map-classes member))
         (<= (+ (count (:req member)) (count (:opt member))) map-path-budget))
    (every-map-shape-parts env split member)
    :else [member member]))

(defn- every-collection-parts [env split member]
  (if (and (= :coll (:t member)) (= :vector (:kind member)))
    (every-vector-parts split member)
    (every-map-parts env split member)))

(defn- split-map-entry-position [split index entry]
  (let [items (:items entry)]
    (mapv #(if (= t/never %) t/never (apply t/map-entry-type (assoc items index %)))
          (split (nth items index)))))

(defn- every-collection-contexts [ctx head predicate source]
  (when-not (:guards-disabled? ctx)
    (when-let [split (filter-splitter ctx predicate)]
      (let [[_ map-source & extra] (:children source)
            view (builtin-head ctx source)
            var-name (when (#{'keys 'vals} view) (guard-symbol ctx (first (:children source))))
            {:keys [root-may-change? root-rebound?]} (get-in ctx [:env :var-declarations var-name])
            index (when (and map-source (empty? extra) (not (or root-may-change? root-rebound?)))
                    (case var-name clojure.core/keys 0 clojure.core/vals 1 nil))
            parts (if (some? index)
                    (partial every-map-parts (:env ctx) (partial split-map-entry-position split index))
                    (partial every-collection-parts (:env ctx) split))]
        (when-let [branches (refine-path ctx (if (some? index) map-source source) parts)]
          (if (= 'every? head) branches (vec (rseq branches))))))))

(defn- literal-set-guard [node]
  (let [[operator subject & more] (:children node)
        members (:children operator)]
    (when (and (= :list (:op node)) (= :set (:op operator)) subject (empty? more)
               (empty? (:directives node)) (empty? (:directives operator))
               (not (env/tag-node node)) (not (env/tag-node operator))
               (<= (count members) map-path-budget))
      (let [literals (mapv equality-literal-type members)]
        (when (and (every? some? literals) (not-any? (comp number? :val) literals))
          [subject (filter identity (map :val literals))])))))

(defn- literal-set-contexts [ctx node]
  (when-let [[subject values] (literal-set-guard node)]
    ;; A set returns the found value, so nil and false both fall through.
    (short-circuit-contexts ctx values
                            (fn [active value]
                              (or (equality-contexts active subject value) [active active]))
                            false)))

(def ^:private regex-test-heads '#{re-find re-matches re-seq})

(defn- regex-guard-source [ctx node head]
  (when (and (regex-test-heads head) (= 3 (count (:children node)))
             (not (:guards-disabled? ctx)))
    (nth (:children node) 2)))

(declare ^:private class-instance-operands ^:private optional-test-operand ^:private objects-null-test)

(defn- condition-capture [ctx node]
  (or (when-let [local (when-not (env/tag-node node) (plain-local ctx node))]
        (get-in ctx [:conditions local]))
      (let [head (builtin-head ctx node)]
        (when (or (primitive-predicates head)
                  (jvm-type-predicates head)
                  (guards/exact-number-predicates head)
                  (t/qualification-target head)
                  (blank-guard? ctx head)
                  (guard-call ctx node)
                  (class-instance-operands ctx head (rest (:children node)))
                  (optional-test-operand ctx head (rest (:children node)))
                  (objects-null-test ctx node)
                  (regex-guard-source ctx node head)
                  (literal-set-guard node)
                  (env/predicate-combination-test (partial builtin-head ctx) node)
                  (#{'some? 'nil? 'true? 'false? 'seq 'empty? 'not 'and 'or '= 'not= '< '<= '> '>= 'contains? 'find 'instance? 'integer?
                     'every? 'not-every?
                     'clojure.spec.alpha/valid? 'clojure.spec.alpha/invalid?} head))
          (let [args (rest (:children node))]
            {:test node
             :head head
             :bindings (into {} (for [n (tree-seq (comp seq :children) :children node) :when (= :sym (:op n))]
                                  [(:val n) (get-in ctx [:binding-ids (:val n)])]))
             ;; Only direct operands can be replayed through a surviving alias.
             :targets (when (every? #(or (literal-node? %) (= :sym (:op %))) args)
                        (into {} (keep (fn [arg]
                                         (when-let [sym (when-not (env/tag-node arg) (plain-local ctx arg))]
                                           [sym (binding-snapshot ctx sym)])))
                              args))})))))

(defn- find-call-contexts [ctx node]
  (when (and (= :list (:op node)) (= 'find (builtin-head ctx node)))
    (let [[_ source key & extra] (:children node)]
      (when (and key (empty? extra))
        (presence-contexts ctx source key)))))

(defn- captured-nilable-contexts [ctx node head? call-contexts]
  (when-let [local (when-not (env/tag-node node) (plain-local ctx node))]
    (let [{:keys [head test]} (active-condition ctx local)]
      (when (head? head)
        (when-let [branches (call-contexts ctx test)]
          (let [env (:env ctx)
                ty (eff ctx (get-in ctx [:locals local]))]
            (mapv (fn [branch type]
                    (when (and branch (not= t/never type))
                      (assoc-in branch [:locals local] type)))
                  branches [(t/remove-nil env ty) (nil-part env ty)])))))))

(defn- find-contexts [ctx node]
  (or (find-call-contexts ctx node)
      (captured-nilable-contexts ctx node #{'find} find-call-contexts)))

(defn- regex-call-contexts [ctx node]
  (when-let [source (regex-guard-source ctx node (builtin-head ctx node))]
    (let [class-name "java.lang.CharSequence"
          bound (t/class-type class-name)]
      (refine-path ctx source
                   (fn [leaf]
                     [(if (= :unknown (:t leaf))
                        (assoc (t/non-nil-leaf leaf) :upper-bound (or (:upper-bound leaf) bound))
                        (some-> (first (instance-parts ctx class-name leaf)) t/non-nil-leaf))
                      leaf])))))

(defn- regex-contexts [ctx node]
  (or (regex-call-contexts ctx node)
      (captured-nilable-contexts ctx node regex-test-heads regex-call-contexts)))

(defn- namespace-contexts [ctx node]
  (when (and (= 'namespace (builtin-head ctx node)) (not (:guards-disabled? ctx)))
    (let [[_ arg & more] (:children node)]
      (when (and arg (empty? more))
        (refine-path ctx arg
                     #(mapv (fn [ty] (when-not (= t/never ty) ty))
                            (guards/namespace-parts (:env ctx) %)))))))

(defn- truth-contexts [ctx node]
  (or (find-contexts ctx node)
      (regex-contexts ctx node)
      (namespace-contexts ctx node)
      (refine-path ctx node (fn [leaf]
                             (for [truthy? [true false]
                                   :let [ty (truth-part (:env ctx) leaf truthy?)]]
                               (when-not (= :never (:t ty)) ty))))))

(defn- clear-absent-bindings [ctx local]
  (when ctx
    (reduce-kv (fn [ctx sym binding-id]
                 (if (= binding-id (get-in ctx [:binding-ids sym]))
                   (update-in ctx [:locals sym] #(t/remove-nil (:env ctx) %))
                   ctx))
               ctx (get-in ctx [:missing-of local]))))

(defn- some-contexts [ctx node]
  (when-let [branches
             (or (find-contexts ctx node)
                 (regex-contexts ctx node)
                 (namespace-contexts ctx node)
                 (refine-path ctx node (fn [leaf]
                                         (let [present (t/non-nil-leaf leaf)]
                                           [(when-not (= t/never present) present)
                                            (when (t/may-be-nil-leaf? leaf) t/nil-t)]))))]
    (if-let [local (plain-local ctx node)]
      (update branches 1 clear-absent-bindings local)
      branches)))

(defn- emptiness-contexts [ctx node some?]
  (let [[source & extra] (rest (:children node))]
    (when (and source (empty? extra))
      (case (builtin-head ctx node)
        (seq not-empty) (some-> (refine-path ctx source #(guards/count-parts 0 %)) rseq vec)
        empty? (when (and (not some?) (not (:guards-disabled? ctx)))
                 (refine-path ctx source #(guards/count-parts 0 %)))
        nil))))

(defn- local-nil-equality-contexts [ctx a b]
  (cond
    (= t/nil-t (stable-local-member ctx a))
    (some-> (some-contexts ctx b) rseq vec)

    (= t/nil-t (stable-local-member ctx b))
    (when-let [[present absent] (some-contexts ctx a)]
      ;; With nil on the right, Clojure can call the left operand's equals.
      (let [members (t/members (:env ctx) (eff ctx (get-in ctx [:locals (plain-local ctx a)])))
            exact? (every? #(or (finite-value? %) (:fixed-int? %) (:int-range %)
                                (#{:string :boolean :double} (:name %)))
                           members)]
        [(if exact? absent ctx) present]))))

(declare ^:private stable-protocol-name ^:private directly-implements-protocol?)
(declare ^:private exact-class-object ^:private known-object-class ^:private java-static? ^:private dot-static-class
         ^:private java-optional-facts)

(defn- class-instance-parts [ctx ^Class target node leaf]
  (cond
    (= :never (:t leaf)) [nil nil]
    (or (= :nil (:t leaf)) (.isPrimitive target)) [nil leaf]
    (= Object target) [(t/non-nil-leaf leaf) (when (t/may-be-nil-leaf? leaf) t/nil-t)]
    :else
    (if-let [^Class actual (known-object-class ctx node leaf)]
      (if (.isAssignableFrom target actual) [leaf nil] [nil leaf])
      (let [class-name (.getName target)
            [positive negative] (instance-parts ctx class-name leaf)]
        (if (and positive (#{:int :double} (:name (t/class-type class-name))))
          [{:t :class :name class-name} negative]
          [positive negative])))))

(defn- class-instance-result [ctx target node input]
  (let [members (t/read-members (:env ctx) (eff ctx input))
        parts (when target (map #(class-instance-parts ctx target node %) members))]
    (t/with-assumption
     (cond
       (= t/never input) t/never
       (or (every? #(= :nil (:t %)) members) (and target (not-any? first parts))) (t/lit false)
       (and target (not-any? second parts)) (t/lit true)
       :else (t/prim :boolean))
     (t/assumption input))))

(defn- class-instance-operands [ctx head args]
  (when (and head (not (:guards-disabled? ctx)))
    (cond
      (and (or (= '.isInstance head)
               (and (= ".isInstance" (name head)) (= "java.lang.Class" (java-static? ctx head))))
           (= 2 (count args)))
      args

      (= '. head)
      (let [[receiver member & trailing] args
            [method & operands] (if (= :list (:op member)) (:children member) (cons member trailing))]
        (when (and (= 'isInstance (:val method)) (= 1 (count operands))
                   (not (dot-static-class ctx receiver)))
          [receiver (first operands)])))))

(defn- class-instance-contexts [ctx receiver subject]
  (when-not (:guards-disabled? ctx)
    (let [env (:env ctx)
          receiver-type (quietly ctx receiver)
          class-name (:java-class-target (t/remove-nil env receiver-type))]
      (if-let [target (some-> class-name t/load-class)]
        (refine-path ctx subject #(class-instance-parts ctx target subject %))
        (when (contains? (:source-class-names env) class-name)
          (refine-path ctx subject #(instance-parts ctx class-name %)))))))

(defn- optional-test-operand [ctx head args]
  (when (and head (not (:guards-disabled? ctx)))
    (let [[receiver member & extra] args
          operation (case (name head)
                      ".isPresent" :present
                      ".isEmpty" :empty
                      nil)]
      (cond
        (and operation receiver (nil? member)
             (or (simple-symbol? head) (= "java.util.Optional" (java-static? ctx head))))
        [receiver operation]

        (and (= '. head) member (empty? extra) (not (dot-static-class ctx receiver)))
        (let [[method & operands] (if (= :list (:op member)) (:children member) [member])]
          (when (empty? operands)
            (case (:val method)
              isPresent [receiver :present]
              isEmpty [receiver :empty]
              nil)))))))

(defn- optional-test-contexts [ctx [receiver operation]]
  (when-let [branches
             (refine-path ctx receiver
                          (fn [leaf]
                            (if-let [{:keys [presence value]} (java-optional-facts ctx leaf)]
                              (let [present (assoc (dissoc leaf :platform) :java-optional {:presence :present :value value})
                                    empty (assoc (dissoc leaf :platform) :java-optional {:presence :empty :value t/never})]
                                [(when-not (= :empty presence) present) (when-not (= :present presence) empty)])
                              (if (= :nil (:t leaf)) [nil nil] [leaf leaf]))))]
    (if (= :empty operation) (vec (rseq branches)) branches)))

(defn- objects-static-call [ctx node]
  (when (= :list (:op node))
    (let [head (:val (first (:children node)))
          head-name (when (symbol? head) (name head))]
      (when (and (#{"." "isNull" "nonNull" "requireNonNull" ".isNull" ".nonNull" ".requireNonNull"} head-name)
                 (= head (builtin-head ctx node)))
        (let [operands (rest (:children node))
              [receiver member & trailing] operands
              [method target args] (cond
                                     (qualified-symbol? head) [head-name nil operands]
                                     (= '. head) (if (= :list (:op member))
                                                  (when (empty? trailing)
                                                    [(some-> member :children first :val str) receiver (rest (:children member))])
                                                  [(str (:val member)) receiver trailing])
                                     (str/starts-with? head-name ".") [(subs head-name 1) receiver (rest operands)])]
          (when (and (#{"isNull" "nonNull" "requireNonNull"} method)
                     (= "java.util.Objects" (if target (dot-static-class ctx target) (java-static? ctx head))))
            [method args]))))))

(defn- objects-null-test [ctx node]
  (let [[method [value & extra]] (objects-static-call ctx node)]
    (when (and (#{"isNull" "nonNull"} method) value (empty? extra))
      [method value])))

(defn- objects-success-context [ctx node]
  (let [[method args] (objects-static-call ctx node)]
    (if (and (= "requireNonNull" method) (#{1 2} (count args)))
      (or (first (some-contexts ctx (first args))) ctx)
      ctx)))

(defn- narrow-test [ctx test h]
  (let [env (:env ctx)
        [a b :as args] (vec (rest (:children test)))
        local (plain-local ctx test)
        {captured-test :test captured-head :head} (active-condition ctx local)
        nilable-test? (or (= 'find captured-head) (regex-test-heads captured-head))]
    (cond
      (and captured-test (not nilable-test?))
      (narrow ctx captured-test)

      (literal-node? test)
      (if (:val test) [ctx nil] [nil ctx])

      local
      (let [ty (eff ctx (get-in ctx [:locals local]))
            positive (truth-part env ty true)
            negative (truth-part env ty false)
            subject {:local local :type ty :path []}
            update-type (fn [ty polarity]
                          (when-not (= :never (:t ty))
                            (remember-refinement ctx (assoc-in ctx [:locals local] ty) subject polarity)))
            fc (update-type negative :falsey)]
        (or (when (or nilable-test? (get-in ctx [:projections local]))
              (truth-contexts ctx test))
            [(update-type positive :truthy)
             (if (= t/nil-t negative) (clear-absent-bindings fc local) fc)]))

      (#{'some? 'nil?} h)
      (if-let [branches (when (= 1 (count args)) (some-contexts ctx a))]
        (if (= 'some? h) branches (vec (rseq branches)))
        [ctx ctx])

      (and (#{'true? 'false?} h) (= 1 (count args)) (not (:guards-disabled? ctx)))
      (or (refine-path ctx a #(mapv (fn [part] (when-not (= t/never part) part))
                                   (guards/boolean-identity-parts env (= 'true? h) %)))
          [ctx ctx])

      (and (= 1 (count args)) (blank-guard? ctx h))
      (or (refine-path ctx a #(mapv (fn [ty] (when-not (= t/never ty) ty)) (guards/blank-parts %)))
          [ctx ctx])

      (and (= 'not h) (= 1 (count args))) (vec (reverse (narrow ctx a)))
      (#{'empty? 'seq 'not-empty} h) (or (emptiness-contexts ctx test false) [ctx ctx])
      (and (#{'zero? 'pos? 'neg?} h) (= 1 (count args))
           (not (:guards-disabled? ctx))
           (stable-proof-var? env (guard-symbol ctx (first (:children test)))))
      (if-let [branches (when (#{'zero? 'pos?} h) (count-equality-contexts ctx a 0))]
        (if (= 'zero? h) branches (vec (rseq branches)))
        (let [split #(mapv (fn [part] (when-not (= t/never part) part))
                           (guards/numeric-sign-parts h %))]
          (or (when (and (literal-node? a) (number? (:val a)))
                (mapv #(when % ctx) (split (t/lit (:val a)))))
              (refine-path ctx a split)
              [ctx ctx])))
      (= 'and h) (logical-contexts ctx args true)
      (= 'or h) (logical-contexts ctx args false)

      (and (#{'= 'not=} h) (= 2 (count args)))
      (let [literal-a (equality-literal-type a)
            literal-b (equality-literal-type b)
            value-a (:val literal-a)
            value-b (:val literal-b)
            branches (or (local-nil-equality-contexts ctx a b)
                         (class-equality-contexts ctx a b)
                         (class-equality-contexts ctx b a)
                         (cond (and literal-a literal-b)
                               (if (= value-a value-b) [ctx nil] [nil ctx])
                               literal-b (or (count-equality-contexts ctx a value-b)
                                             (equality-contexts ctx a value-b)
                                             (keyword-tag-contexts ctx a value-b))
                               literal-a (or (count-equality-contexts ctx b value-a)
                                             (equality-contexts ctx b value-a)
                                             (keyword-tag-contexts ctx b value-a)))
                         [ctx ctx])]
        (if (= '= h) branches (vec (reverse branches))))

      (and (#{'< '<= '> '>=} h) (= 2 (count args))
           (stable-proof-var? env (guard-symbol ctx (first (:children test)))))
      (or (count-order-contexts ctx h a b) [ctx ctx])

      (and (= 'contains? h) (= 2 (count args)))
      (or (presence-contexts ctx a b) (membership-contexts ctx a b) [ctx ctx])

      (and (#{'every? 'not-every?} h) (= 2 (count args)))
      (or (every-collection-contexts ctx h a b) [ctx ctx])

      (and (= 'instance? h) (= 2 (count args)))
      (or (class-instance-contexts ctx a b) [ctx ctx])

      (and (= 'satisfies? h) (= 2 (count args)))
      (or (when-let [protocol (stable-protocol-name ctx a)]
            (when-let [[_ negative]
                       (refine-path (assoc ctx :env (assoc env :strict-nil true)) b
                                    (fn [member]
                                      [member (when-not (directly-implements-protocol? env protocol member) member)]))]
              [ctx (some-> negative (assoc :env env))]))
          [ctx ctx])

      (and (= 'record? h) (= 1 (count args)))
      (let [strict (assoc ctx :env (assoc env :strict-nil true))]
        (if-let [branches (refine-path strict a #(instance-parts strict "clojure.lang.IRecord" %))]
          (mapv #(some-> % (assoc :env env)) branches)
          [ctx ctx]))

      (and (jvm-type-predicates h) (= 1 (count args)))
      (or (refine-path ctx a #(instance-parts ctx (jvm-type-predicates h) %)) [ctx ctx])

      (and (= 'clojure.spec.alpha/valid? h) (= 2 (count args)) (= :kw (:op a)))
      (let [spec (:val a)
            changed (or (env/runtime-spec-mutation env spec)
                        (when (or (get-in env [:var-declarations h :root-may-change?])
                                  (get-in env [:var-declarations h :root-rebound?]))
                          {:reason :redefined-validation-predicate}))
            expected (when-not changed (t/runtime-spec-type env spec))
            validation (get-in env [:validation-specs spec])
            valid-evidence? (and validation (not (:reason validation)) (stable-path ctx b)
                                 (not changed) (not (:guards-disabled? ctx)))
            accepted (fn [current]
                       (if (and (not (#{:unknown :any} (:t (t/resolve-t env current))))
                                (t/sub? env current expected))
                         current
                         expected))
            possibly-valid? (fn [leaf]
                              (or (not (finite-value? leaf))
                                  (not= :mismatch (:status (t/contract-sub-result env leaf expected)))))]
        (when-let [reason (:reason (or changed validation))]
          (coverage/uncovered! ctx a reason)
          (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP260-02]))
            (report! ctx a "TSP260-02" (str "cannot use Spec " spec " as validation evidence (" (name reason) ")")
                     :severity :warning :reasons #{reason}
                     :related (when-let [site (:pos (or changed validation))]
                                [{:file (:file (or changed validation)) :pos site
                                  :message (if changed "runtime Spec registration" "Spec declaration")}]))))
        (cond
          changed [ctx ctx]
          valid-evidence?
          (do (when coverage/*state* (coverage/trusted! ctx :spec-registry))
              (let [trusted (cond-> ctx (::test-evidence ctx)
                              (update ::test-evidence assoc :proof :trusted :dependency (str spec)))]
                (or (refine-path trusted b
                                 (fn [leaf] [(when (possibly-valid? leaf) (t/validated-type spec)) leaf]))
                    [ctx ctx])))
          :else (or (when-not (#{:unknown :any} (:t (t/resolve-t env expected)))
                      (refine-path ctx b (fn [leaf] [(when (possibly-valid? leaf) (accepted leaf)) leaf])))
                    [ctx ctx])))

      (and (= 'clojure.spec.alpha/invalid? h) (= 1 (count args)))
      (or (refine-path ctx a #(invalid-parts ctx %)) [ctx ctx])

      (and (= 'integer? h) (= 1 (count args)))
      (or (refine-path ctx a #(integer-predicate-parts ctx %)) [ctx ctx])

      (and (guards/exact-number-predicates h) (= 1 (count args)) (not (:guards-disabled? ctx)))
      (or (refine-path ctx a #(mapv (fn [type] (when-not (= t/never type) type))
                                    (guards/exact-number-parts env h %)))
          [ctx ctx])

      (and (primitive-predicates h) (= 1 (count args)))
      (let [[kind predicate] (primitive-predicates h)]
        (if (and (literal-node? a) (t/fixed-integer-predicate-range h))
          (if (predicate (:val a)) [ctx nil] [nil ctx])
          (or (refine-path ctx a #(predicate-parts ctx h (t/prim kind) %)) [ctx ctx])))

      (and (= 1 (count args)) (t/qualification-target h))
      (let [target (t/qualification-target h)]
        (or (refine-path ctx a #(mapv (fn [ty] (when-not (= t/never ty) ty))
                                    (guards/qualification-parts env target %)))
            [ctx ctx]))

      :else (or (array-class-contexts ctx test h)
                (when-let [[receiver subject] (class-instance-operands ctx h args)]
                  (class-instance-contexts ctx receiver subject))
                (when-let [operand (optional-test-operand ctx h args)]
                  (optional-test-contexts ctx operand))
                (when-let [[method value] (objects-null-test ctx test)]
                  (when-let [parts (some-contexts ctx value)]
                    (if (= "isNull" method) (vec (rseq parts)) parts)))
                (literal-set-contexts ctx test)
                (when-let [expanded (env/predicate-combination-test (partial builtin-head ctx) test)]
                  (narrow ctx expanded))
                (when-let [summary (guard-call ctx test)]
                  (guard-call-contexts ctx args summary))
                (truth-contexts ctx test) [ctx ctx]))))

(def ^:private nil-pair-states [[false false] [false true] [true false] [true true]])

(defn- nullable-local-pair [ctx test head]
  (when (#{'= 'not=} head)
    (let [[_ a b & extra] (:children test)
          nodes [a b]
          names (mapv #(when-not (env/tag-node %) (plain-local ctx %)) nodes)
          bindings (select-keys (:binding-ids ctx) names)]
      (when (and (empty? extra) (= 2 (count bindings))
                 (every? #(let [ty (eff ctx (get-in ctx [:locals %]))]
                            (and (t/nilable? (:env ctx) ty)
                                 (not= t/never (t/remove-nil (:env ctx) ty))))
                         names))
        {:nodes nodes :bindings bindings :states nil-pair-states}))))

(defn- active-nil-pair [ctx]
  (when-let [{:keys [bindings] :as pair} (::nil-pair ctx)]
    (when (= bindings (select-keys (:binding-ids ctx) (keys bindings)))
      pair)))

(defn- partition-nil-pair [ctx {:keys [nodes]} state]
  (reduce (fn [branch [node nil?]]
            (when branch
              (let [[present absent] (or (some-contexts branch node) [branch branch])]
                (if nil? absent present))))
          (assoc ctx ::partitioning-nil-pair? true)
          (map vector nodes state)))

(defn- correlated-nil-states? [states]
  (< (count states) (* (count (distinct (map first states)))
                       (count (distinct (map second states))))))

(defn- test-evidence [ctx test]
  (when (and (get-in ctx [:opts ::capture-refinements]) (:pos test))
    (let [head (when (= :list (:op test)) (guard-symbol ctx (first (:children test))))
          summary (when head (guard-call ctx test))]
      (cond-> {:file (:file (:file ctx)) :pos (:pos test)
               :predicate (str (or head 'truthiness))
               :proof (if (= :trusted (:mode summary)) :trusted :checked)}
        summary (assoc :dependency (str head))))))

(defn- narrow
  "Truth and falsity contexts. A nil context denotes an unreachable path."
  [ctx test]
  (let [prior (::test-evidence ctx)
        site (test-evidence ctx test)
        ctx (cond-> ctx site (assoc ::test-evidence site))
        head (builtin-head ctx test)
        pair (when-not (or (::partitioning-nil-pair? ctx) (:guards-disabled? ctx))
               (or (active-nil-pair ctx) (nullable-local-pair ctx test head)))
        branches (if pair
                   (let [paths (keep (fn [state]
                                       (when-let [branch (partition-nil-pair (dissoc ctx ::test-evidence) pair state)]
                                         [state (narrow-test (cond-> branch site (assoc ::test-evidence site)) test head)]))
                                     (:states pair))
                         base (dissoc ctx ::nil-pair)]
                     (mapv (fn [outcome]
                             (let [surviving (keep (fn [[state branches]]
                                                     (when-let [branch (nth branches outcome)]
                                                       [state (dissoc branch ::partitioning-nil-pair? ::nil-pair)]))
                                                   paths)
                                   states (mapv first surviving)]
                               (when-let [joined (join-contexts base (map second surviving))]
                                 (cond-> joined
                                   (correlated-nil-states? states) (assoc ::nil-pair (assoc pair :states states))))))
                           [0 1]))
                   (narrow-test ctx test head))]
    (if (or prior (::test-evidence ctx))
      (mapv #(when % (if prior (assoc % ::test-evidence prior) (dissoc % ::test-evidence))) branches)
      branches)))

(defn- condition-contexts [ctx test]
  (let [ty (eff ctx (infer ctx test))
        [tc fc] (narrow ctx test)]
    [(when-not (= :never (:t (truth-part (:env ctx) ty true))) tc)
     (when-not (= :never (:t (truth-part (:env ctx) ty false))) fc)]))

;; ---- destructuring ----

(defn- bounded-combinations [paths]
  (let [variants (fn [steps]
                   (reduce (fn [prefixes choices]
                             (for [prefix prefixes, choice choices] (conj prefix choice)))
                           [[]] steps))
        result (vec (take (inc map-path-budget) (mapcat variants paths)))]
    (when (<= (count result) map-path-budget) result)))

(defn- keys-directive [node]
  (when (= :kw (:op node))
    (let [key (:val node)
          nsp (namespace key)]
      (case (name key)
        ("keys" "keys!") {:key-of #(keyword (or nsp (namespace %)) (name %))
                          :bang? (= "keys!" (name key))}
        "strs" (when-not nsp {:key-of #(when (simple-symbol? %) (name %))})
        "syms" {:key-of #(when (symbol? %) (symbol (or nsp (namespace %)) (name %)))}
        nil))))

(defn- has-bang? [pattern]
  (and (= :map (:op pattern))
       (nil? (env/attr-get pattern :missing))
       (some (fn [[k _]] (or (= :req! (:val k)) (:bang? (keys-directive k)) (has-bang? k)))
             (partition 2 (:children pattern)))))

(defn- map-binding-key [node]
  (case (:op node)
    :sym (:val node)
    :kw (when-not (or (:bang? (keys-directive node))
                      (#{:missing :select :excess :all :strs! :syms!} (:val node)))
          (:val node))
    (:map :vector)
    (when (every? #(#{:sym :kw :str :num :bool :char :nil :list :vector :map :set :quote :var} (:op %))
                  (tree-seq :children :children node))
      (parse/node->data node))
    nil))

(defn- map-binding-order [pairs]
  (let [binding-keys (mapv (comp map-binding-key first) pairs)]
    (if (every? some? binding-keys)
      ;; Clojure expands the directives into a map before binding any fields.
      ;; Assoc can overwrite an explicit binding or promote the array map.
      (let [entries (into {} (map vector binding-keys pairs))
            directives (into {}
                             (keep (fn [[name [node selectors]]]
                                     (when (= :vector (:op selectors))
                                       (when-let [directive (keys-directive node)]
                                         [name [directive selectors]]))))
                             entries)]
        (vals (reduce (fn [bindings [name [{:keys [key-of]} selectors]]]
                        (reduce (fn [bindings node]
                                  (let [local (:val node)]
                                    (if-let [key (and (#{:sym :kw} (:op node)) (key-of local))]
                                      (let [binding (or (first (get bindings local)) node)]
                                        (assoc bindings local [binding node key]))
                                      bindings)))
                                (dissoc bindings name) (:children selectors)))
                      (dissoc entries :as :or) directives)))
      (sort-by (fn [[k _]] (if (keys-directive k) 1 0)) pairs))))

(defn- note-binding-stop [ctx ty]
  (if (and (= :never (:t ty)) (nil? (::binding-stop ctx)))
    (assoc ctx ::binding-stop ty)
    ctx))

(defn- destructuring-key-info [ctx ty key node]
  (let [env (:env ctx)]
    (if (some #(or (= :seq (:kind %))
                   (and (not= :nil (:t %)) (guards/scalar-without-keys? %))
                   (#{:indexed :set :fallback} (get-source-kind env %)))
              (t/members env ty))
      (literal-path-step ctx ty node key)
      (key-info ctx ty key node))))

(defn- bind-map-entry [ctx pattern node key ty outer-why projection defaults & [selected]]
  (let [env (:env ctx)
        {:keys [type optional? declared? status]} (or selected (destructuring-key-info ctx ty key node))
        local (when (= :sym (:op pattern)) (:val pattern))
        default (or (get defaults local) (when (= :alpha11 (destructuring/dialect (get-in ctx [:opts :clojure])))
                                          (get defaults key)))
        default-type (when default (or (::default-type default) (infer ctx default)))
        bang? (and (not (::inherited-missing? ctx)) (has-bang? pattern))
        tname (when (and declared? (or optional? bang?)) (t/show (t/remove-nil env ty)))
        why (cond
              default (when (t/nilable? env type)
                        (str key " is " (t/show (t/resolve-t env type))
                             ", and :or applies only when the key is absent"))
              optional? (cond
                          (= :req status) (or outer-why "the destructured value may be nil")
                          declared? (str key " is optional in " tname)
                          :else (str key " may be absent")))]
    (when (and bang? declared? (or optional? (t/nilable? env type)))
      (report! ctx node "TSP2741" (str ":keys! below requires " key ", but it is optional in " tname)))
    (bind-pattern (note-binding-stop ctx default-type)
                  pattern (cond bang? (t/remove-nil env type)
                                optional? (t/union type (or default-type t/nil-t))
                                :else type)
                  why
                  (when-not (or default bang?) projection))))

(defn- finite-map-keys
  ([env ty] (finite-map-keys env ty selector-literal-key))
  ([env ty select-key]
   (let [members (mapcat expand-boolean (t/members env ty))
         keys (mapv select-key (take (inc map-path-budget) members))]
     (when (and (<= 1 (count keys) map-path-budget) (every? some? keys)) keys))))

(defn- finite-lookup-keys [env type]
  (some->> (finite-map-keys env type lookup-key-choice) (mapv first)))

(defn- select-map-entries [ctx source selector selector-type keys]
  (let [entries (mapv #(destructuring-key-info ctx source % selector) (distinct keys))
        declared? (every? :declared? entries)]
    {:type (t/with-assumption (apply t/union (map :type entries))
                              (or (t/assumption source) (t/assumption selector-type)))
     :declared? declared?
     :optional? (or (not declared?) (some :optional? entries))
     :status (when (every? #(= :req (:status %)) entries) :req)}))

(defn- bind-map-selector [ctx pattern selector source why project defaults]
  (if-let [key (static-map-key selector)]
    (bind-map-entry ctx pattern selector key source why (project key) defaults)
    (let [selector-type (eff ctx (infer ctx selector))
          ctx (note-binding-stop ctx selector-type)
          keys (mapv map-lookup-key (mapcat expand-boolean (t/members (:env ctx) selector-type)))
          key (first keys)]
      (if (and (some? key) (= 1 (count keys)))
        (bind-map-entry ctx pattern selector key source why (when-not (integer? key) (project key)) defaults)
        (let [selected (if (and (seq keys) (every? some? keys))
                         (select-map-entries ctx source selector selector-type keys)
                         {:type (or (java-map-value-type (t/remove-nil (:env ctx) source))
                                    (read-map-of ctx source selector-type t/never))
                          :optional? true})]
          (bind-map-entry ctx pattern selector (str "value selected by " (parse/unparse selector))
                          source why nil defaults selected))))))

(defn- append-destructuring-map [ctx shape tail]
  ;; Only an unmodified entry sequence in the tail acts like its source map.
  (let [tail (or (:entry-map tail) tail)]
    (case (:t tail)
      :nil shape
      :lit (if (= "" (:val tail)) shape (t/prim :map))
      :coll (let [[key value] (:items tail)]
              (if-let [k (when (and (= :vector (:kind tail)) (= 2 (count (:items tail))))
                           (selector-literal-key (t/resolve-t (:env ctx) key)))]
                (t/assoc-map-field shape k value)
                (t/prim :map)))
      :map (let [index (:map-index tail)
                 unspecified (fn [k]
                               (cond index (or (t/map-of-entry (:env ctx) index k) t/never)
                                     (:complete-keys? tail) t/never
                                     :else t/unknown))
                 required (reduce-kv (fn [required k value]
                                       (if (contains? required k)
                                         required
                                         (let [override (or (get (:opt tail) k) (unspecified k))]
                                           (assoc required k (t/union value override)))))
                                     (:req tail) (:req shape))]
             (cond-> (assoc shape :req required
                                  :opt (apply dissoc (:opt tail) (keys required))
                                  :complete-keys? (boolean (:complete-keys? tail)))
               index (assoc :map-index index)))
      :map-of (let [env (:env ctx)
                    keys (mapv selector-literal-key (t/members env (:k tail)))]
                (if (and (<= (count keys) map-path-budget) (every? some? keys))
                  (recur ctx shape (assoc empty-map-shape :opt (zipmap keys (repeat (:v tail)))))
                  (recur ctx shape (indexed-map-shape tail))))
      (t/prim :map))))

(defn- invalid-destructuring-tail? [member]
  (case (:t member)
    :lit (let [value (:val member)]
           (or (number? value) (boolean? value) (keyword? value) (symbol? value)
               (and (string? value) (seq value))))
    :prim (#{:int :double :boolean :keyword :symbol} (:name member))
    :coll (when (= :vector (:kind member))
            (let [[lower upper] (length/bounds member)]
              (or (> lower 2) (and upper (< upper 2)))))
    false))

(defn- invalid-destructuring-entry? [member]
  (and (not (:map-entry? member))
       (case (:t member)
         :nil true
         :lit true
         :prim (#{:int :double :boolean :keyword :symbol :string} (:name member))
         false)))

(defn- destructuring-entry-sequence-members [ctx pattern items]
  (let [members (mapv #(t/members (:env ctx) %) items)
        choices (mapv #(remove invalid-destructuring-entry? %) members)]
    (when-let [[index bad] (first (for [[index types] (map-indexed vector members)
                                       type types
                                       :when (invalid-destructuring-entry? type)]
                                   [index type]))]
      (let [entry (str "map destructuring tail entry at index " index)]
        (if (= :nil (:t bad))
          (report! ctx pattern "TSP2531" (str entry " may be nil"))
          (report! ctx pattern "TSP2345" (str entry " must be a Map.Entry, got " (t/show bad))))))
    (cond
      (some empty? choices) []
      (every? :map-entry? (mapcat identity choices))
      (if-let [variants (bounded-combinations [choices])]
        (mapv (fn [entries]
                (reduce (fn [shape entry]
                          (let [next-shape (append-destructuring-map ctx shape entry)]
                            (if (= :map (:t next-shape)) next-shape (reduced next-shape))))
                        empty-map-shape entries))
              variants)
        [(t/prim :map)])
      :else [(t/prim :map)])))

(defn- destructuring-tail-members [ctx pattern type]
  (let [members (t/members (:env ctx) type)]
    (when-let [bad (some #(when (invalid-destructuring-tail? %) %) members)]
      (report! ctx pattern "TSP2345"
               (if (= :vector (:kind bad))
                 (str "map destructuring tail expects a two-element vector, got length " (length/describe bad))
                 (str "map destructuring cannot append " (t/show bad) " as map entries"))))
    (mapcat (fn [{:keys [kind items] :as member}]
              (cond
                (and (= :seq kind) (= 0 (second (length/bounds member)))) [empty-map-shape]
                (and (= :seq kind) items) (destructuring-entry-sequence-members ctx pattern items)
                :else [member]))
            (remove invalid-destructuring-tail? members))))

(defn- destructuring-map-from-elements [ctx pattern member]
  (let [env (:env ctx)
        element (:of member)
        members (when element (t/members env element))
        [lower upper] (length/bounds member)]
    (if (and (seq members)
             (or (and (= lower upper) (even? lower))
                 (and (not (t/nilable? (assoc env :strict-nil true) element))
                      (every? invalid-destructuring-tail? members))))
      (if (and (= lower upper) (odd? lower))
        (do (report! ctx pattern "TSP2345"
                     (str "map destructuring cannot append " (t/show element)
                          " after an odd number of sequence items"))
            t/never)
        (length/with-bounds {:t :map-of :k element :v element}
                            (if (<= 2 lower) 1 0) (some-> upper (quot 2))))
      (t/prim :map))))

(defn- destructuring-sequence-map [ctx pattern member]
  (let [env (:env ctx)
        items (:items member)
        [lower upper] (length/bounds member)
        count-items (count items)]
    (cond
      (= 0 upper) empty-map-shape

      (= 1 count-items) (first items)

      (nil? items)
      (if (> lower 1)
        (destructuring-map-from-elements ctx pattern member)
        (cond-> (or (:of member) t/unknown)
          (zero? lower) (t/union empty-map-shape)
          (not= 1 upper) (t/union (destructuring-map-from-elements ctx pattern (assoc member :min-count 2)))))

      :else
      (let [pairs (partition 2 items)
            key-choices (mapv (fn [[key-type]] (mapv selector-literal-key (t/members env key-type))) pairs)
            values (mapv second pairs)
            tail? (odd? count-items)
            tails (when tail? (destructuring-tail-members ctx pattern (peek items)))
            steps (cond-> key-choices tail? (conj tails))]
        (if (and tail? (empty? tails))
          t/never
          (if-let [variants (when (every? #(and (seq %) (every? some? %)) key-choices)
                              (bounded-combinations [steps]))]
            (apply t/union
                   (for [variant variants
                         :let [keys (if tail? (pop variant) variant)
                               shape (assoc empty-map-shape :req (into (array-map) (map vector keys values)))]]
                     (if tail? (append-destructuring-map ctx shape (peek variant)) shape)))
            (t/prim :map)))))))

(defn- destructuring-map-input [ctx pattern ty]
  (let [members (t/members (:env ctx) ty)
        seq-type? #(or (= :seq (:kind %)) (and (= :prim (:t %)) (= :seq (:name %))))]
    (if (some seq-type? members)
      (t/with-assumption
       (apply t/union (map #(if (seq-type? %) (destructuring-sequence-map ctx pattern %) %) members))
       (t/assumption ty))
      ty)))

(defn- bind-required-key [ctx binding node key type missing]
  (let [{value-type :type :keys [optional? declared?]} (key-info ctx type key node)
        nonnil? (not-any? t/may-be-nil-leaf? (t/members (assoc (:env ctx) :strict-nil true) value-type))
        ctx (if binding
              (bind-pattern ctx binding (if missing (t/union value-type t/nil-t) value-type)
                            (when missing
                              (if (and nonnil? (symbol? missing)) (str key " is missing when " missing " is not nil")
                                  (str key " can be present with nil or absent"))))
              ctx)
        local (when (= :sym (:op binding)) (:val binding))]
    (when (and (nil? missing) optional? declared?)
      (report! ctx node "TSP2741" (str ":keys! requires " key ", but it is optional in "
                                        (t/show (t/remove-nil (:env ctx) type)))))
    (if (and (symbol? missing) local nonnil?)
      (assoc-in ctx [:missing-of missing local] (get-in ctx [:binding-ids local]))
      ctx)))

(defn- legacy-destructure-map [ctx pattern ty outer-why projection]
  (let [source (destructuring-map-input ctx pattern ty)
        ;; A sequence and the map constructed from it have different identities.
        projection (when (= source ty) projection)
        ty source
        pairs (partition 2 (:children pattern))
        special (into {} (for [[k v] pairs :when (and (= :kw (:op k)) (nil? (namespace (:val k))))] [(:val k) v]))
        defaults (into {} (for [[k v] (partition 2 (:children (:or special)))] [(:val k) v]))
        missing-sym (some-> (:missing special) :val)
        ;; Destructuring evaluates its input once. Its whole value and plain
        ;; field bindings share this identity, even without :as.
        [ctx origin path] (track-path ctx (or projection {:path [] :type ty}))
        ctx (cond-> ctx missing-sym (bind missing-sym (t/union (t/prim :map) t/nil-t)))
        ctx (if-let [alias (:as special)]
              (bind-pattern ctx alias ty nil {:origin origin :path path})
              ctx)
        project (fn [key] {:origin origin :path (conj path key)})
        ctx (reduce
             (fn [ctx [k v key]]
               (let [kd (keys-directive k)
                     binding (if (#{:sym :kw} (:op k)) (assoc k :op :sym :val (symbol (name (:val k)))) k)]
                 (cond
                   key
                   (bind-map-entry ctx binding v key ty outer-why (project key) defaults)

                   (and kd (= :vector (:op v)))
                   (reduce
                    (fn [ctx s]
                      (if-let [key (when (#{:sym :kw} (:op s)) ((:key-of kd) (:val s)))]
                        (let [sym (symbol (name (:val s)))
                              binding (assoc s :op :sym :val sym)]
                          (if (:bang? kd)
                              (bind-required-key ctx binding s key ty missing-sym)
                            (bind-map-entry ctx binding s key ty outer-why (project key) defaults)))
                        ctx))
                    ctx (:children v))

                   (and (= :kw (:op k)) (#{:as :or :missing} (:val k))) ctx
                   (and (= :kw (:op k)) (#{:select :excess :all} (:val k))) (bind ctx (:val v) t/unknown)
                   (and (= :kw (:op k)) (#{:strs! :syms!} (:val k)))
                   (reduce #(bind %1 (:val %2) t/unknown) ctx (filter #(= :sym (:op %)) (:children v)))

                   :else
                   (bind-map-selector ctx binding v ty outer-why project defaults))))
             ctx (map-binding-order pairs))]
    ctx))

(defn- absent-keys-type [ctx source keys]
  (apply t/union
         (for [member (t/members (:env ctx) source)
               :when (not= :never (:t member))
               :let [shape (reduce (fn [shape k]
                                     (case (:status (lookup-key ctx member k))
                                       :req shape
                                       (:nil :absent) (assoc-in shape [:req k] t/nil-t)
                                       (assoc-in shape [:opt k] t/nil-t)))
                                   empty-map-shape keys)]]
           (cond (seq (:req shape)) shape
                 (seq (:opt shape)) (t/union shape t/nil-t)
                 :else t/nil-t))))

(defn- alpha-alias-types [ctx pattern source fields defaults]
  (let [selected (mapv (fn [{[key] :literal}] [pattern (t/lit key)]) fields)
        defaults-shape (assoc empty-map-shape :req defaults)
        map-with-defaults (fn [member]
                            (cond
                              (empty? defaults) member
                              (= t/nil-t member) defaults-shape
                              (= :map (:t member)) (merge-map-shapes (:env ctx) defaults-shape member)
                              :else t/unknown))
        members (t/members (:env ctx) source)]
    {:all (apply t/union (map map-with-defaults members))
     :select (apply t/union
                    (for [source (map map-with-defaults members)]
                      (if (#{:nil :never :unknown} (:t source)) source
                          (project-map-keys (assoc ctx :quiet true) source selected))))
     :excess (apply t/union
                    (for [member members
                          :let [remaining (dissoc-map-keys member (map (comp first :literal) fields) true)]]
                      (if (#{:nil :never} (:t remaining))
                        remaining
                        (let [[lower upper] (length/bounds (t/map-length remaining))]
                          (cond (= 0 upper) t/nil-t
                                (pos? lower) remaining
                                :else (t/union remaining t/nil-t))))))}))

(defn- alpha-destructure-map [ctx pattern input outer-why projection]
  (let [source (destructuring-map-input ctx pattern input)
        fields (destructuring/alpha-bindings pattern)
        missing (some-> (env/attr-get pattern :missing) :val)
        handles-missing (or missing (::inherited-missing? ctx))
        ctx (dissoc ctx ::inherited-missing?)
        summaries (into {} (keep (fn [key] (when-let [node (env/attr-get pattern key)] [key node]))) [:select :excess :all])
        flat? (every? #(and (:literal %) (not= :map (get-in % [:binding :op]))) fields)
        defaults (into {}
                       (map (fn [[k v]] [(parse/node->data k) (assoc v ::default-type (infer ctx v))]))
                       (partition 2 (:children (env/attr-get pattern :or))))
        ctx (reduce note-binding-stop ctx (map ::default-type (vals defaults)))
        [ctx origin path] (track-path ctx (or (when (= input source) projection) {:path [] :type source}))
        projected (fn [key] {:origin origin :path (conj path key)})
        ctx (if-let [alias (env/attr-get pattern :as)]
              (bind-pattern ctx alias source nil {:origin origin :path path}) ctx)
        ctx (cond-> ctx missing
              (bind missing (if flat?
                              (absent-keys-type ctx source (map (comp first :literal) (filter :required? fields)))
                              (t/union (t/prim :map) t/nil-t))))
        default-key (fn [{:keys [binding literal]}] (or (get defaults (:val binding)) (when literal (get defaults (first literal)))))
        ctx (reduce (fn [ctx {:keys [binding at selector literal required?] :as field}]
                      (let [key (first literal)
                            local (:val binding)
                            child (cond-> ctx (and handles-missing (= :map (:op binding))) (assoc ::inherited-missing? true))]
                        (cond
                          (and required? (default-key field))
                          (report! ctx at "TSP113-01" "a required binding cannot have a default")
                          (and literal (not= local key) (get defaults local) (get defaults key))
                          (report! ctx at "TSP113-01" "a binding has defaults under both its name and its key"))
                        (cond
                          (and literal required?) (bind-required-key child binding at key source handles-missing)
                          (and literal binding) (bind-map-entry child binding at key source outer-why (projected key) defaults)
                          literal ctx
                          binding (bind-map-selector child binding selector source outer-why projected defaults)
                          :else (do (infer ctx selector) ctx))))
                    ctx fields)]
    (when (and (not flat?) (or missing (seq summaries)))
      (coverage/uncovered! ctx pattern :alpha-binding-summary)
      (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP113-02]))
        (report! ctx pattern "TSP113-02" "nested or computed destructuring summary is not checked" :severity :warning)))
    (let [result (when (and flat? (seq summaries))
                   (alpha-alias-types ctx pattern source fields
                                     (into {} (keep (fn [{:keys [literal] :as field}]
                                                      (when-let [default (default-key field)]
                                                        [(first literal) (::default-type default)]))) fields)))]
      (reduce-kv (fn [ctx key node] (bind-pattern ctx node (get result key t/unknown))) ctx summaries))))

(defn- binding-syntax! [ctx pattern params?]
  (when-let [version (destructuring/dialect (get-in ctx [:opts :clojure]))]
    (when (and (:pos pattern) (not (:synthetic pattern)))
      (when-let [[at message] (if params? (destructuring/vector-syntax-problem pattern true)
                                 (destructuring/syntax-problem version pattern))]
        (report! ctx (or at pattern) "TSP113-01" message))
      (when (= :opaque (:op pattern))
        (coverage/uncovered! ctx pattern :unsupported-binding-form)))))

(defn- array-sequence-element [member]
  (let [element (array-read-type member)]
    (if (and (:platform member) (t/nilable? {} element))
      (assoc (t/remove-nil {} element) :platform true)
      element)))

(def ^:private primitive-boxes
  {'boolean Boolean 'byte Byte 'char Character 'short Short
   'int Integer 'long Long 'float Float 'double Double})

(defn- jvm-value-type [class-name]
  (let [type (t/class-type class-name)]
    (if (#{:int :double} (:name type))
      (assoc type :java-boxed-class (or (some-> ^Class (primitive-boxes (symbol class-name)) .getName) class-name))
      type)))

(defn- known-number-box ^Class [type]
  (or (t/literal-number-class type)
      (some-> (:java-boxed-class type) t/load-class)
      (when (and (= :class (:t type)) (#{:int :double} (t/class->prim (:name type))))
        (or (primitive-boxes (symbol (:name type))) (t/load-class (:name type))))))

(defn- annotated-java-type [class-name nullness nil-explanation]
  (let [base (if (= "java.lang.Object" class-name)
               {:t :class :name class-name}
               (jvm-value-type class-name))]
    (case nullness
      :nullable (with-meta (t/union base t/nil-t) {:null-return nil-explanation})
      :non-null (vary-meta base assoc ::java-non-null true))))

(defn- with-java-list-items [type items]
  (let [size (count items)]
    (length/with-bounds (assoc type :java-list-items items :java-list-elements (apply t/union items)) size size)))

(defn- ordered-list-items [member]
  (or (:java-list-items member)
      (when (#{:vector :seq :sequential} (:kind member)) (:items member))))

(defn- immutable-empty-java-collection [declaring name class-name]
  (when (and (= "java.util.Collections" declaring)
             (#{"EMPTY_LIST" "EMPTY_MAP" "EMPTY_SET" "emptyList" "emptyMap" "emptySet"
                "emptySortedMap" "emptySortedSet" "emptyNavigableMap" "emptyNavigableSet"} name))
    (cond-> (length/with-bounds (assoc (annotated-java-type class-name :non-null nil) :java-empty-collection? true) 0 0)
      (= "java.util.List" class-name) (with-java-list-items []))))

(defn- with-java-lower-bounds [facts bounds]
  (reduce-kv (fn [facts i {:keys [argument nullness]}]
               (cond-> (update-in facts [:java-write-argument-types i] (fnil conj #{}) argument)
                 (= :non-null nullness) (update :java-write-non-null-args (fnil conj #{}) i)))
             facts bounds))

(defn- captured-collection-facts [{:keys [class args nullness variance]}]
  (let [arity (t/java-generic-parameter-count class)]
    (when arity
      (let [arguments (mapv #(when (#{nil :extends} %2) %1) args variance)
            nullness (mapv #(when %1 %2) arguments nullness)
            upper-slots (into #{} (keep-indexed #(when (#{:extends :unbounded} %2) %1)) variance)
            facts (t/java-parameter-facts arguments nullness)]
        (cond-> facts
          (and (= 1 arity) (contains? upper-slots 0))
          (assoc :java-element-upper-bound (or (t/java-argument-class (first arguments)) "java.lang.Object"))

          (and (= 2 arity) (seq upper-slots))
          (assoc :java-map-covariant-slots upper-slots))))))

(defn- java-element-class [member]
  (let [bound (:java-element-upper-bound member)]
    (or (when (not= "java.lang.Object" bound) bound)
        (:java-element-class member))))

(defn- java-element-info [member owner]
  (if-let [class-name (java-element-class member)]
    (let [entry-fields (:java-element-entry-fields member)]
      (if-let [argument (nested-java-argument member 0)]
        [class-name (:java-element-nullness member) entry-fields argument]
        (cond-> [class-name (:java-element-nullness member)]
          entry-fields (conj entry-fields))))
    (java-super-argument-info member owner 0)))

(defn- with-java-class-facts [type facts]
  (case (:t type)
    :class (merge type facts)
    :union (update type :types #(mapv (fn [member] (with-java-class-facts member facts)) %))
    type))

(defn- java-generic-receiver [class-name args nullness]
  {:owner class-name :args args :nullness nullness})

(defn- nested-java-argument-facts [{:keys [class args nullness]}]
  (if (t/java-generic-parameter-count class)
    (assoc (t/java-parameter-facts args nullness) :java-known-args args)
    {:java-generic-receiver (java-generic-receiver class args nullness)}))

(defn- java-element-type [[class-name nullness entry-fields argument] shown]
  (cond-> (cond
            nullness (annotated-java-type class-name nullness "the Java collection can contain null")
            class-name (t/platform (jvm-value-type class-name) shown)
            :else t/unknown)
    entry-fields (with-java-class-facts {:java-entry-fields entry-fields})
    argument (with-java-class-facts (nested-java-argument-facts argument))))

(defn- character-sequence-class? [member]
  (when-let [^Class cls (final-value-class member)]
    (and (.isAssignableFrom CharSequence cls)
         (not-any? #(.isAssignableFrom ^Class % cls)
                   [clojure.lang.Indexed clojure.lang.Seqable java.lang.Iterable]))))

(defn- member-element [member]
  (case (:t member)
    :coll (:of member)
    (:nil :never) t/never
    :map-of (t/prim :vector)
    :map (if (:map-index member) (t/prim :vector) t/unknown)
    :class (cond
             (and (:java-element-value member) (t/sub? {} member (t/class-type "java.lang.Iterable")))
             (:java-element-value member)
             (:java-list-elements member) (:java-list-elements member)
             (str/starts-with? (:name member) "[") (array-sequence-element member)
             (character-sequence-class? member) (t/class-type "java.lang.Character")
             :else
             (if-let [[class-name :as info]
                      (if (java-element-class member)
                        (when (t/sub? {} member (t/class-type "java.lang.Iterable"))
                          (java-element-info member "java.lang.Iterable"))
                        (java-super-argument-info member "java.lang.Iterable" 0))]
               (java-element-type info (java/short-name class-name))
               t/unknown))
    (:prim :lit) (if (or (= :string (:name member)) (string? (:val member)))
                   (t/class-type "java.lang.Character") t/unknown)
    t/unknown))

(defn- elem-type [ctx ty]
  (t/with-assumption (apply t/union (map member-element (t/read-members (:env ctx) ty)))
                     (t/assumption ty)))

(defn- literal-string-size [member]
  (when (and (= :lit (:t member)) (string? (:val member)))
    (count (:val member))))

(defn- sequence-member-bounds [member]
  (if-some [size (or (:array-length member)
                     (if (= :nil (:t member)) 0 (literal-string-size member)))]
    [size size]
    (length/bounds member)))

(defn- string-argument-bounds [ctx type]
  (let [parts (for [member (t/members (:env ctx) (eff ctx type))
                    :let [[lower upper] (cond
                                         (= :nil (:t member)) [0 0]
                                         (or (= :string (:name member)) (string? (:val member)))
                                         (sequence-member-bounds member)
                                         (#{:char "char" "java.lang.Character"} (:name member)) [1 1])]]
                [(if (:platform member) 0 lower) upper])]
    (when (and (seq parts) (every? second parts))
      [(apply min (map first parts)) (apply max (map second parts))])))

(defn- sequence-summary
  ([ctx source] (sequence-summary ctx source elem-type))
  ([ctx source element-type]
   (let [parts (for [member (t/members (:env ctx) source)
                     :let [element (element-type ctx member)
                           [lo hi] (if (= t/never element) [0 0] (sequence-member-bounds member))]]
                 {:lower lo :upper hi
                  :element (if (= 0 hi) t/never element)})]
     {:lower (apply min (map :lower parts))
      :upper (when (every? :upper parts) (apply max (map :upper parts)))
      :element (t/with-assumption (apply t/union (map :element parts)) (t/assumption source))})))

(defn- positional-bounds? [member]
  (or (:items member) (length/constrained? member) (= :nil (:t member))
      (some? (:array-length member)) (some? (literal-string-size member))))

(defn- indexed
  "Element access is not checked for emptiness (as in TypeScript by default); :strict-nil makes it T | nil."
  [el]
  (if (#{:unknown :any :never :nil} (:t el)) el (assoc el :platform true)))

(defn- iterate-seed [member]
  (when (= "clojure.lang.Iterate" (:jvm-class member)) (:iterate-seed member)))

(defn- positional-type
  ([ctx ty i] (positional-type ctx ty i (t/read-members (:env ctx) ty)))
  ([ctx ty i members]
   (t/with-assumption
    (if (some positional-bounds? members)
      (apply t/union (for [m members]
                       (cond
                         (:items m) (get (:items m) i t/nil-t)
                         (and (zero? i) (iterate-seed m)) (iterate-seed m)
                         (= :nil (:t m)) t/nil-t
                         (positional-bounds? m)
                         (let [[lo hi] (sequence-member-bounds m)]
                           (cond
                             (or (neg? i) (and hi (>= i hi))) t/nil-t
                             (< i lo) (member-element m)
                             :else (t/union (member-element m) t/nil-t)))
                         :else (eff ctx (indexed (member-element m))))))
      (indexed (apply t/union (map member-element members))))
    (t/assumption ty))))

(defn- sequence-position-type [ctx ty i]
  (positional-type ctx ty i
                   (map (fn [member]
                          (if-some [items (:java-list-items member)]
                            (t/tuple items)
                            (or (map-entry-sequence member) member)))
                        (t/read-members (:env ctx) ty))))

(defn- entry-positions [member]
  (if (or (:java-entry-fields member) (:java-entry-items member))
    (t/tuple (mapv #(java-entry-field-type member %) [0 1]))
    member))

(defn- sequence-tail [ctx ty skip nullable?]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) (eff ctx ty))]
            (if (= :never (:t member))
              t/never
              (let [items (or (:items member) (:java-list-items member))
                    map-source? (= :map (:t member))
                    entry-map (if (or map-source? (= :map-of (:t member)))
                                (dissoc member :fresh)
                                (:entry-map member))
                    [min-count max-count] (if map-source?
                                            (let [required (count (:req member))]
                                              [required (when (:complete-keys? member)
                                                          (+ required (count (:opt member))))])
                                            (sequence-member-bounds member))
                    lo (max 0 (- min-count skip))
                    hi (when max-count (max 0 (- max-count skip)))
                    tail (cond
                           (and nullable? (= 0 hi)) t/nil-t
                           items (assoc (t/tuple (subvec items (min skip (count items)))) :kind :seq)
                           :else (cond-> (length/with-bounds {:t :coll :kind :seq
                                                            :of (if (= 0 hi)
                                                                  t/never
                                                                  (or (:of (map-entry-sequence member))
                                                                      (member-element member)))}
                                                           (if nullable? (max lo 1) lo) hi)
                                   (and entry-map (zero? skip)) (assoc :entry-map entry-map)))]
                (if (and nullable? (zero? lo)) (t/union tail t/nil-t) tail)))))
   (t/assumption ty)))

(defn- positional-rest [ctx ty i]
  (sequence-tail ctx ty i true))

(defn- java-hint-overlap? [left right]
  (when (and (= :class (:t left) (:t right))
             (not (::exact-jvm-class (meta left))))
    (and (some-> ^Class (t/load-class (:name left)) .isInterface)
         (some-> ^Class (t/load-class (:name right)) .isInterface))))

(defn- hint-conflicts? [env actual hint]
  (not-any? (fn [member]
              (or (t/sub? env member hint)
                  (and (not (::exact-jvm-class (meta member))) (t/sub? env hint member))
                  (java-hint-overlap? member hint)))
            (t/members env actual)))

(defn- check-resolved-hint! [ctx tag h actual what role]
  (let [env (:env ctx)
        a (t/remove-nil env (eff ctx actual))
        declared? (and (::declared-hint? ctx) (#{:binding :return} role))
        status (cond
                 (= :never (:t a)) (if declared? :declared :proved)
                 (#{:unknown :any} (:t a)) (cond declared? :declared (= :any (:t h)) :proved :else :assumed)
                 (t/sub? env a h) (if declared? :declared :proved)
                 (hint-conflicts? env a h) :conflict
                 :else :assumed)]
    (coverage/hint! ctx tag status role actual h)
    (case status
      :conflict
      (let [details (when-let [sites (seq (::expected-origins ctx))] {:related (vec sites)})]
        (apply report! ctx tag "TSP2322"
               (str "hint " (t/show h) " contradicts the " what ": " (t/show (dissoc actual :platform)))
               (mapcat identity details)))
      :assumed
      (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP111-02]))
        (report! ctx tag "TSP111-02" (str "the hint " (t/show h) " is not proved by " (t/show actual))
                 :severity :warning :reasons #{:type-hint}))
      nil)))

(defn- check-tag-resolution! [ctx node role]
  (when-let [raw (env/raw-tag-node node)]
    (when (and (not= :nil (:op raw)) (not (env/hint-type (:file ctx) node)))
      (coverage/hint! ctx raw :unresolved role nil nil)
      (coverage/uncovered! ctx raw :unresolved-type-hint)
      (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP111-01]))
        (report! ctx raw "TSP111-01" (str "cannot resolve type hint " (parse/unparse raw))
                 :severity :warning :reasons #{:unresolved-type-hint})))))

(defn- check-hint!
  "A hint that cannot be true for the value it is put on."
  [ctx node actual what role]
  (if-let [h (env/hint-type (:file ctx) node)]
    (do (check-resolved-hint! ctx (env/tag-node node) h actual what role)
        h)
    (check-tag-resolution! ctx node role)))

(defn- check-primitive-arity! [ctx params fixed rest]
  (let [tags (filter env/primitive-tag? (keep env/tag-node (conj fixed rest params)))]
    (doseq [tag tags :when (not (#{"long" "double"} (str (:val tag))))]
      (report! ctx tag "TSP111-03" "Clojure fn supports only long and double primitive hints"))
    (when (seq tags)
      (cond
        rest (report! ctx params "TSP111-03" "functions taking or returning primitives cannot be variadic")
        (> (count fixed) 4) (report! ctx params "TSP7025" "functions taking primitives support only 4 or fewer parameters")))))

(defn- anonymous-java-parents? [env member]
  (and (= :class (:t member))
       (< 1 (count (:interfaces member)))
       (not (contains? (:source-class-names env) (:name member)))))

(defn- known-value-shape? [member]
  (case (:t member)
    (:coll :map :map-of) true
    :prim (and (= :string (:name member)) (length/constrained? member))
    :lit true
    false))

(defn- hinted-value-type [env original hint]
  (let [members (t/members env original)
        present (remove #(= :nil (:t %)) members)
        [facts & others] (distinct (map #(select-keys % (cond-> [:java-element-class :java-element-nullness
                                                                :java-element-upper-bound :java-element-value :java-x509-factory? :java-list-elements :java-class-target
                                                                :java-empty-collection? :java-list-items :java-random-access-list? :java-factory-list?
                                                                :regex-groups :regex-required-groups
                                                                :java-map-classes :java-map-nullness :java-known-args :java-generic-receiver :java-map-content
                                                                :java-argument-bounds
                                                                :java-map-covariant-slots :java-write-non-null-args :java-write-argument-types
                                                                :java-entry-fields :java-entry-items :java-element-entry-fields :future-result :java-optional
                                                                :java-exception]
                                                         (or (:java-random-access-list? %) (:java-map-content %) (:java-element-value %))
                                                         (conj :min-count :max-count)))
                                        present))
        hint (cond-> hint
               (and (= :class (:t hint)) (seq facts) (empty? others)
                    (every? #(t/sub? env % hint) present))
               (merge (cond-> facts
                        (:java-empty-collection? facts) (length/with-bounds 0 0)
                        (:java-list-items facts) (length/with-bounds (count (:java-list-items facts)) (count (:java-list-items facts))))))
        nil-member (or (first (filter #(= :nil (:t %)) members))
                       ;; An opaque Java return type can absorb nil in a union.
                       (when (:null-return (meta original)) t/nil-t))]
    (cond
      (= :never (:t original)) original
      (and (some #(or (= :brand (:t %)) (t/cell-classes (:t %)) (anonymous-java-parents? env %)) present)
           (every? #(t/sub? env % hint) present)) original
      (and nil-member (= :any (:t hint))) original
      (and (nil? nil-member) (not (:platform original)) (::java-non-null (meta original)))
      (with-meta (dissoc hint :platform)
        (cond-> (meta original) (not= (:name original) (:name hint)) (dissoc ::exact-jvm-class)))
      (nil? nil-member) hint
      (every? #(= :nil (:t %)) members) nil-member
      :else (with-meta (t/union (dissoc hint :platform) nil-member)
              (select-keys (meta original) [:null-return ::t/assumption])))))

(defn- hinted-expression-type [env original hint]
  (let [members (t/members (assoc env :strict-nil true) original)
        present (remove #(= :nil (:t %)) members)
        hinted (hinted-value-type env original hint)]
    (if (and (not= :any (:t hint)) (some known-value-shape? present)
             (every? #(t/sub? env % hint) present))
      ;; Java overload selection still uses the explicit class at the tagged expression.
      (vary-meta original assoc ::java-expression-type
                 (cond-> hinted
                   (not-any? t/may-be-nil-leaf? members) (dissoc :platform)))
      hinted)))

(defn- java-expression-type [node ty]
  (let [hinted (::java-expression-type (meta ty))]
    (if (and hinted (env/tag-node node)) hinted ty)))

(defn- invalid-position-input? [seq-input? member]
  (case (:t member)
    (:map :map-of) (not seq-input?)
    :coll (and (= :set (:kind member)) (not seq-input?))
    :lit (not (string? (:val member)))
    :prim (or (#{:int :double :boolean :keyword :symbol :uuid} (:name member))
              (and (not seq-input?) (#{:map :set} (:name member))))
    :class (when-let [^Class cls (final-value-class member)]
             (if seq-input?
               (not (t/sub? {} member t/seqable-type))
               (not (or (and (.isAssignableFrom java.util.RandomAccess cls)
                             (.isAssignableFrom java.util.List cls))
                        (some #(.isAssignableFrom ^Class % cls)
                              [clojure.lang.Indexed CharSequence java.util.regex.Matcher
                               java.util.Map$Entry clojure.lang.Sequential])))))
    false))

(defn- vector-pattern-operation [pattern]
  (let [positional (take-while #(not (and (= :kw (:op %)) (= :as (:val %)))) (:children pattern))]
    (when (seq positional)
      (if (some #(and (= :sym (:op %)) (= '& (:val %))) positional) :seq :nth))))

(defn- check-vector-pattern-input! [ctx pattern members operation]
  (when operation
    (when-let [bad (first (filter #(invalid-position-input? (= :seq operation) %) members))]
      (report! ctx pattern "TSP2345"
               (str "vector destructuring uses " (name operation)
                    ", which does not accept " (t/show bad))))))

(defn bind-pattern
  ([ctx pattern ty] (bind-pattern ctx pattern ty nil))
  ([ctx pattern ty why] (bind-pattern ctx pattern ty why nil))
  ([ctx pattern ty why projection]
   (binding-syntax! ctx pattern false)
   (case (:op pattern)
     :sym (let [h (check-hint! ctx pattern ty "type" :binding)
                compiler-class (when h (env/hint-class (:file ctx) (env/tag-node pattern)))
                env (:env ctx)
                ;; the compiler believes the hint; keep the inferred type only when it agrees and says more
                use-hint? (and h (or (#{:unknown :any} (:t (t/resolve-t env ty)))
                                     (not (t/sub? env (t/remove-nil env (eff ctx ty)) h))))
                value-type (if use-hint? (hinted-value-type env ty h) ty)
                value-type (cond-> value-type h (vary-meta assoc ::explicit-hint true))
                [c origin path] (if (and projection (not use-hint?)) (track-path ctx projection) [ctx])]
            (cond-> (bind c (:val pattern) value-type
                          :why (when (or (not use-hint?)
                                         (and why (t/nilable? (dissoc env :strict-nil) ty)))
                                 why)
                          :hinted (boolean h) :compiler-class compiler-class)
              origin (remember-projection (:val pattern) origin path)))
     :map (if (= :alpha11 (destructuring/dialect (get-in ctx [:opts :clojure])))
            (alpha-destructure-map ctx pattern ty why projection)
            (legacy-destructure-map ctx pattern ty why projection))
     :vector (let [members (t/members (:env ctx) ty)
                   operation (vector-pattern-operation pattern)
                   _ (check-vector-pattern-input! ctx pattern members operation)
                   position-members (case operation
                                      :seq (mapv #(or (when (or (#{:map :map-of :class} (:t %)) (:java-map-classes %))
                                                        (map-entry-sequence %))
                                                      %)
                                                 members)
                                      :nth (mapv entry-positions members)
                                      members)
                   sequence-positions? (every? #(or (#{:vector :seq} (:kind %)) (= :nil (:t %))) members)
                   [ctx origin path] (if (or sequence-positions? (every? :items members))
                                       (track-path ctx (or projection {:path [] :type ty}))
                                       [ctx])
                   project (fn [path] (when origin {:origin origin :path path}))]
               (loop [ctx ctx, i 0, [p & more] (:children pattern)]
                 (cond (nil? p) ctx
                       (and (= :sym (:op p)) (= '& (:val p)))
                       (recur (bind-pattern ctx (first more) (positional-rest ctx ty i)) i (next more))
                       (and (= :kw (:op p)) (= :as (:val p)))
                       (bind-pattern ctx (first more) ty why (project path))
                       :else
                       (let [step (cond (every? #(contains? (:items %) i) members) i
                                        sequence-positions? {:seq-index i})]
                         (recur (bind-pattern ctx p (positional-type ctx ty i position-members) nil
                                              (when step (project (conj path step))))
                                (inc i) more)))))
     ctx)))

;; ---- function calls ----

(defn- call-shape [ftype]
  (or (::recursive-callback-shape (meta ftype)) ftype))

(defn- matching-arities [ftype n]
  (let [arities (:arities ftype)
        fits (if (::t/dispatch (meta ftype))
               (when-let [arity (t/dispatch-arity arities n)] [arity])
               (filter #(t/arity-fits? % n) arities))]
    (if-let [shape (::recursive-callback-shape (meta ftype))]
      (when-let [implemented (seq (matching-arities shape n))]
        (or (seq fits) implemented))
      fits)))

(defn- callback-accepts-nil? [ctx callback arity position]
  (let [env (:env ctx)
        members (when callback (t/read-members env (eff ctx callback)))]
    (and (seq members)
         (every? (fn [member]
                   (when (= :fn (:t member))
                     (when-let [signatures (seq (matching-arities member arity))]
                       (every? (fn [{:keys [params rest kwargs]}]
                                 (let [expected (get params position (when-not kwargs rest))]
                                   (and expected
                                        (not (#{:unknown :var :ivar} (:t (t/resolve-t env expected))))
                                        (t/sub? env t/nil-t expected))))
                               signatures))))
                 members))))

(defn- call-with-nullable-map-parameters [ctx target arg-types]
  (if (and (not (:guards-disabled? ctx))
           (some ::env/map-callback-requirements (:arities target))
           (some #(t/nilable? (:env ctx) (eff ctx %)) arg-types))
    (update target :arities
            (fn [arities]
              (mapv (fn [arity]
                      (reduce-kv
                       (fn [arity position requirements]
                         (if (and (get arg-types position)
                                  (t/nilable? (:env ctx) (eff ctx (get arg-types position)))
                                  (every? (fn [[callback arity argument]]
                                            (callback-accepts-nil? ctx (get arg-types callback) arity argument))
                                          requirements))
                           (update-in arity [:params position] t/union t/nil-t)
                           arity))
                       arity (::env/map-callback-requirements arity)))
                    arities)))
    target))

(defn- contextual-call-target [ctx ftype arg-types]
  (let [target (or (when-let [target (::contextual-self-call (meta ftype))]
                     (target ctx arg-types))
                   (when-let [shape (when (::actual-call (meta ftype))
                                     (::recursive-callback-shape (meta ftype)))]
                     (let [covers? (fn [{:keys [params rest kwargs]}]
                                     (or kwargs
                                         (every? true?
                                                 (map #(t/sub? (:env ctx) (eff ctx %1) %2)
                                                      arg-types (concat params (repeat rest))))))]
                       ;; Entry arguments describe one caller, not an invariant of recursion.
                       ;; A different call still has to satisfy the implementation's hints.
                       (when-not (some covers? (matching-arities ftype (count arg-types)))
                         shape)))
                   ftype)]
    (call-with-nullable-map-parameters ctx target arg-types)))

(defn- keyword-parameter [m k]
  (some (fn [[declared ty]] (when (= (name declared) (name k)) ty))
        (concat (:req m) (:opt m))))

(defn- keyword-pair-problems [ctx expected pairs keys call-node]
  (let [given (into (array-map) (map (fn [key [_ value]] [key value]) keys pairs))
        actual {:t :map :req (update-vals given second) :opt {} :fresh true :complete-keys? true}
        shapes (map-members ctx expected)]
    (concat
     (for [[code _ _ field :as problem] (problems ctx call-node actual expected)
           :when (not= "TSP2353" code)]
       [(or (when (= :value (first field)) (first (get given (second field)))) call-node) problem])
     (for [[key [node type]] given
           :when (and (qualified-keyword? key) (get-in ctx [:env :specs key])
                      (not-every? #(or (contains? (:req %) key) (contains? (:opt %) key)) shapes))
           problem (problems ctx node type (t/ref-t key))]
       [node problem]))))

(defn- keyword-regex-problems [ctx expected extra call-node]
  (if (odd? (count extra))
    [[call-node ["TSP2554" "s/keys* expects complete keyword/value pairs"]]]
    (let [pairs (partition 2 extra)
          slots (mapv (fn [i [[node _]]] (or (plain-local ctx node) i)) (range) pairs)
          domains (into {} (map (fn [slot [[_ type]]]
                                 [slot (finite-map-keys (:env ctx) (eff ctx type))])
                               slots pairs))
          identities (vec (distinct slots))
          choices (mapv domains identities)
          variants (when (and (every? seq choices) (every? keyword? (mapcat identity choices)))
                     (bounded-combinations [choices]))]
      (if variants
        (distinct (mapcat (fn [choice]
                            (let [by-slot (zipmap identities choice)]
                              (keyword-pair-problems ctx expected pairs (map by-slot slots) call-node)))
                          variants))
        (let [key-errors (for [[[node type]] pairs
                               problem (problems ctx node type (t/prim :keyword))]
                           [node problem])]
          (or (seq key-errors)
              (map #(vector call-node %) (problems ctx call-node t/unknown expected))))))))

(defn- keyword-tail-problems [ctx expected extra call-node]
  (let [env (:env ctx)
        [tail-node] (last extra)
        items (mapv (fn [[_ type]] (eff ctx type)) extra)
        source (destructuring-sequence-map (assoc ctx :quiet true) tail-node
                                            {:t :coll :kind :seq :items items})
        actual (apply t/union
                      (for [member (t/members env source)
                            :let [member (source-record-shape env member)]]
                        (cond
                          (or (#{:map :map-of} (:t member)) (= (t/prim :map) member)) member
                          (or (= :nil (:t member)) (guards/scalar-without-keys? member)) empty-map-shape
                          :else t/unknown)))
        actual (cond-> actual
                 (and (= :map (:t actual)) (:complete-keys? actual))
                 (vary-meta assoc ::known-map-fields true))
        unrestricted? (every? (fn [{:keys [inferred req opt]}]
                                (and inferred (empty? req)
                                     (every? (comp #{:unknown :any} :t) (vals opt))))
                              (map-members ctx expected))]
    (cond
      (= t/never source)
      [[tail-node ["TSP2345" (str "keyword arguments cannot append " (t/show (peek items)) " as map entries")]]]
      unrestricted? []
      :else
      (for [[code :as problem] (problems ctx call-node actual expected)
            :when (not= "TSP2353" code)]
        [tail-node problem]))))

(defn- arg-problems [ctx a arg-nodes arg-types call-node]
  (let [check-arg (fn [n at pt origins]
                    (when at
                      (if-let [[expected actual] (::callback-arity-error (meta at))]
                        [[n ["TSP2554" (str "callback expects " expected " parameter(s) in this call, got " actual)]]]
                        (for [[code msg details path :as problem] (problems ctx n at pt)
                              :let [related (cond-> (if (= "TSP2345" code) (vec origins) [])
                                              (::argument-origin ctx) (conj (::argument-origin ctx)))]]
                          [n (if (seq related)
                               [code msg (update details :related #(into (vec %) related)) path]
                               problem)]))))
        k (count (:params a))
        origins (::env/precondition-origins (meta a))
        fixed (mapcat (fn [i n actual expected] (check-arg n actual expected (get origins i)))
                      (range) arg-nodes arg-types (:params a))
        extra (drop k (map vector arg-nodes arg-types))]
    (concat
     fixed
     (when (:rest a) (mapcat (fn [[n at]] (check-arg n at (:rest a) nil)) extra))
     (when-let [kw (:kwargs a)]
       (cond
         (:keyword-regex? a) (keyword-regex-problems ctx kw extra call-node)
         (odd? (count extra)) (keyword-tail-problems ctx kw extra call-node)
         :else
         (let [given (into {} (for [[[kn _] [vn vt]] (partition 2 extra) :when (= :kw (:op kn))] [(:val kn) [vn vt]]))
               m (first (map-members ctx kw))]
           (concat
            (for [rk (keys (:req m)) :when (not (contains? given (keyword (name rk))))]
              [call-node ["TSP2741" (str "required key " (keyword (name rk)) " is missing")]])
            (for [[gk [vn vt]] given
                  :let [exp (keyword-parameter m gk)]
                  :when (and exp vt)
                  p (problems ctx vn vt exp)]
              [vn p]))))))))

(defn- unresolved-type?
  "Contains unknown/any or an unsolved variable. A rigid type parameter is a
  known type: its (possibly unknown) bound is not part of the value's type."
  [ty]
  (boolean (some #(and (map? %) (#{:ivar :var :unknown :any :all} (:t %)))
                 (tree-seq #(and (coll? %) (not (and (map? %) (= :rigid (:t %))))) seq ty))))

(defn- trusted-substitution
  "Candidates that may be used as types: not the ones the solver marks uncertain
  (an unknown lower bound or evidence it could not decompose)."
  [solved]
  (apply dissoc (:substitution solved) (:uncertain solved)))

(defn- resolve-generic-result [env type report!]
  (operators/materialize-conditionals env (t/resolve-dependent-types env type) report!))

(defn- generic-result [ctx node label state origin]
  (let [{:keys [status issues] :as solved} (solver/solve (:env ctx) state)
        issue (or (first (filter #(= :mismatch (:status %)) issues)) (first issues))
        bound? (= :bound (:origin issue))
        bound-text (when bound? (str " for generic bound " (:variable issue) " :< " (t/show (:declared-bound issue))))
        related (or (when origin [origin])
                    (when-let [declaration (and bound? (::generic-origin state))] [declaration]))
        ret (solver/substitute (:ret (first (:arities (:type state)))) (trusted-substitution solved))
        ;; Only the solver snapshot keeps unsolved ivars. Do not leak them, or an
        ;; incomplete candidate, into ordinary inference after the diagnostic.
        conditional-issue (volatile! nil)
        ret (resolve-generic-result (:env ctx)
                                    (solver/substitute ret (into {} (for [v (:vars state)] [(:id v) t/unknown])))
                                    (fn [code _ message] (when-not @conditional-issue (vreset! conditional-issue [code message]))))]
    ;; A solve snapshot is pure. Only this final solve emits, once per call.
    (when issue
      (if (= :mismatch status)
        (apply report! ctx node "TSP2345"
               (str label ": " (t/show (:left issue)) " is not assignable to " (t/show (:right issue)) bound-text)
               (when related [:related related]))
        (apply report! ctx node "TSP210-01"
               (str label ": generic call not checked" bound-text " ("
                    (str/join ", " (sort (map name (into #{} (mapcat :reasons issues))))) ")")
               :severity (if (:strict (:opts ctx)) :error :warning)
               :reasons (into #{} (mapcat :reasons issues))
               (when related [:related related]))))
    (when (and (not issue) @conditional-issue)
      (let [[code message] @conditional-issue]
        (report! ctx node code message :severity (if (:strict (:opts ctx)) :error :warning)
                 :reasons #{:deferred-conditional} :related related)))
    ;; The flag silences follow-up checks of a result that means nothing: after
    ;; a mismatch, or when the result itself is not known. A fully known result
    ;; of a merely unchecked call is still checked where it is used.
    (cond-> (cond
              (and issue (= :never (:t ret))) (t/unknown-from :unproved-never)
              ret ret
              :else t/unknown)
      (or issue @conditional-issue) (vary-meta assoc ::generic-unchecked true)
      (or @conditional-issue (= :mismatch status) (and (not= :proved status) (unresolved-type? ret)))
      (assoc :generic-failure true))))

(defn- ivar-ids [ty]
  (into #{} (keep #(when (and (map? %) (= :ivar (:t %))) (:id %))) (tree-seq coll? seq ty)))

(defn- callback-substitution
  "The partial solution as callbacks may see it. A variable that some callback
  returns can still grow from that callback's result, so its seed is only a
  start: a literal seed 0 means int?, and an empty collection says nothing."
  [partial callback-types]
  (let [growing (into #{} (mapcat #(ivar-ids (:ret (first (:arities %)))) callback-types))
        widen-all (fn [ty] (walk/postwalk
                            (fn [x] (cond (and (map? x) (= :lit (:t x))) (t/lit-prim (:val x))
                                          (and (map? x) (= :union (:t x))) (apply t/union (:types x))
                                          :else x)) ty))
        empty-seed? (fn [ty] (some #(and (map? %) (= :never (:t %))) (tree-seq coll? seq ty)))]
    (reduce (fn [sub id]
              (cond (not (contains? sub id)) sub
                    (empty-seed? (get sub id)) (dissoc sub id)
                    :else (update sub id widen-all)))
            partial growing)))

(defn- callback-context
  "Parameter types a callback may assume, or nil when they are not fully known."
  [expected partial]
  (let [context (solver/substitute expected partial)
        ca (first (:arities context))]
    (when (and (= :fn (:t context)) (= 1 (count (:arities context)))
               (not (:rest ca)) (not (:kwargs ca))
               (not-any? unresolved-type? (:params ca)))
      (:params ca))))

(defn- inline-callback? [ctx node]
  (or (= :fn-lit (:op node))
      (#{'fn 'fn* 'bound-fn} (builtin-head ctx (dissoc node :directives :meta)))))

(defn- callback-signature [ctx expected]
  (let [members (remove #(= :nil (:t %)) (t/members (:env ctx) expected))
        ty (first members)]
    (when (and (= 1 (count members)) (= :fn (:t ty)) (seq (:arities ty))
               (not-any? :kwargs (:arities ty)))
      ty)))

(defn- deferred-callback [ctx node]
  (when-let [sym (plain-local ctx node)]
    (::deferred-callback (meta (get-in ctx [:locals sym])))))

(defn- callback-node? [ctx node]
  (or (inline-callback? ctx node) (deferred-callback ctx node)))

(defn- argument-type [ctx ar args i]
  (let [fixed (count (:params ar))]
    (cond
      (< i fixed) (nth (:params ar) i)
      (:rest ar) (:rest ar)
      (and (:kwargs ar) (odd? (- i fixed)))
      (let [key (nth args (dec i))]
        (when (= :kw (:op key))
          (if (:keyword-regex? ar)
            (let [{:keys [type status]} (lookup-key ctx (:kwargs ar) (:val key))]
              (when (#{:req :opt} status) type))
            (keyword-parameter (first (map-members ctx (:kwargs ar))) (:val key))))))))

(defn- common-callback-signature [ctx fits args i]
  (let [signatures (mapv #(callback-signature ctx (argument-type ctx % args i)) fits)
        inputs (fn [signature] (mapv #(select-keys % [:params :rest]) (:arities signature)))]
    (when (and (seq signatures) (every? some? signatures)
               (apply = (map inputs signatures)))
      {:t :fn :arities (apply mapv (fn [& ars] (assoc (first ars) :ret (apply t/union (map :ret ars))))
                               (map :arities signatures))})))

(def ^:private cell-constructors {'atom :atom 'volatile! :volatile})

(defn- infer-with-expected [ctx node expected]
  (let [head (when expected (builtin-head ctx node))
        cell-kind (cell-constructors head)
        ty (when cell-kind
             (t/resolve-t (:env ctx) expected))
        tail-form? (#{'let 'letfn 'do 'and 'or 'if 'if-not 'when 'when-not 'if-let 'if-some 'when-let
                      'when-some 'when-first 'cond 'case} head)
        callback? (and expected (empty? (:directives node)) (inline-callback? ctx node))
        local (when expected (deferred-callback ctx node))
        signature (when (or tail-form? callback? local) (callback-signature ctx expected))]
    (let [ctx (cond-> ctx
                (and cell-kind (= cell-kind (:t ty))) (assoc :cell-content (:of ty))
                (and tail-form? signature) (assoc ::callback-result signature))]
      (cond
        (and local signature) (record! ctx node (force-callback ctx local signature))
        (and callback? signature) (infer ctx node signature)
        :else (infer ctx node)))))

(defn- infer-call-arguments [ctx call-node arg-nodes fits]
  (let [pending? (fn [i arg]
                   (and (callback-node? ctx arg)
                        (some #(callback-signature ctx (argument-type ctx % arg-nodes i)) fits)))
        types (mapv (fn [i arg]
                      (when-not (pending? i arg)
                        (let [params (when (cell-constructors (builtin-head ctx arg))
                                       (map #(argument-type ctx % arg-nodes i) fits))]
                          (infer-with-expected ctx arg (when (and (seq params) (apply = params)) (first params))))))
                    (range) arg-nodes)
        candidates (when (some nil? types)
                     (let [possible (filter #(every? (fn [[_ [code]]] (= "TSP210-01" code))
                                                    (arg-problems ctx % arg-nodes types call-node)) fits)]
                       (or (seq possible) (when (= 1 (count fits)) fits))))]
    (mapv (fn [i arg ty]
            (or ty (if-let [expected (common-callback-signature ctx candidates arg-nodes i)]
                     (infer ctx arg expected)
                     (infer ctx arg))))
          (range) arg-nodes types)))

(defn- generic-arity-state [state arity]
  (let [active (ivar-ids arity)]
    (-> state
        (assoc-in [:type :arities] [arity])
        (update :vars #(filterv (comp active :id) %)))))

(defn- contextual-generic-callback [ctx actual params]
  (let [exposed (t/dispatch-arity (get-in actual [:body :arities]) (count params))
        state (solver/instantiate (or (:partial-target actual) actual))
        inputs (into (vec (:captured-args actual)) params)
        arity (t/dispatch-arity (get-in state [:type :arities]) (count inputs))]
    (cond
      (or (nil? exposed) (nil? arity))
      {:mismatch :callback-arity :left actual
       :right {:t :fn :arities [{:params params :ret t/unknown}]}}

      (not (or (:composition exposed) (:kwargs arity)))
      (let [expected (concat (:params arity) (repeat (:rest arity)))
            state (reduce (fn [current [input target]]
                            (solver/constrain current input target :callback-argument))
                          (generic-arity-state state arity) (map vector inputs expected))
            solved (solver/solve (:env ctx) state)]
        (case (:status solved)
          :proved (let [ret (resolve-generic-result (:env ctx)
                                                    (solver/substitute (:ret arity) (trusted-substitution solved))
                                                    (fn [& _]))]
                    (when-not (unresolved-type? ret)
                      {:type {:t :fn :arities [{:params params :ret ret}]}}))
          :mismatch (assoc (first (filter #(= :mismatch (:status %)) (:issues solved))) :mismatch :callback-contract)
          nil)))))

(defn- constrain-generic-arguments [ctx state arity arguments]
  (let [parameters (concat (:params arity) (repeat (:rest arity)))
        entries (mapv (fn [i expected arg] (assoc arg :i i :expected expected))
                      (range) parameters arguments)
        ordinary-types (mapv (fn [{:keys [node type]}]
                               (or type (when-not (callback-node? ctx node)
                                          (or (infer ctx node) t/unknown))))
                             entries)
        later? (mapv (fn [{:keys [expected]} actual]
                       (or (nil? actual) (and (= :all (:t actual)) (= :fn (:t expected)))))
                     entries ordinary-types)
        ordinary-state (reduce (fn [st [entry actual]]
                                 (solver/constrain st (eff ctx actual) (:expected entry) {:argument (:i entry)}))
                               state
                               (keep (fn [[entry actual pending?]] (when-not pending? [entry actual]))
                                     (map vector entries ordinary-types later?)))
        pending (keep (fn [[entry pending?]] (when pending? (:expected entry)))
                      (map vector entries later?))
        partial (when (seq pending)
                  (callback-substitution (trusted-substitution (solver/solve (:env ctx) ordinary-state))
                                         pending))
        callbacks (mapv (fn [{:keys [node expected]} actual pending?]
                          (when pending?
                            (let [params (callback-context expected partial)]
                              (if actual
                                (or (when params (contextual-generic-callback ctx actual params)) {:type actual})
                                {:type (if params
                                         (infer ctx node {:t :fn :arities [{:params params :ret t/unknown}]})
                                         (do (infer ctx node) t/unknown))}))))
                        entries ordinary-types later?)
        state (reduce (fn [st [{:keys [i expected]} callback]]
                        (if-let [{:keys [mismatch left right type]} callback]
                          (solver/constrain st (if mismatch left (eff ctx type)) (if mismatch right expected)
                                            {:argument i :callback true} mismatch)
                          st))
                      ordinary-state (map vector entries callbacks))]
    [state (mapv #(or (:type %1) %2) callbacks ordinary-types)]))

(defn- call-generic
  "Infer ordinary arguments for the dispatched rank-1 arity before contextual callbacks.
  Typed arguments are used by apply-type; node arguments are visited at most once."
  [ctx node label ftype arg-nodes typed-args]
  (let [captured (:captured-args ftype)
        origin (::extern-origin (meta ftype))
        state (assoc (solver/instantiate (or (:partial-target ftype) ftype))
                     ::generic-origin (::generic-origin (meta ftype)))
        arities (get-in state [:type :arities])
        n (count (or typed-args arg-nodes))
        arity (t/dispatch-arity arities (+ n (count captured)))
        exposed (t/dispatch-arity (get-in ftype [:body :arities]) n)]
    (cond
      (some :kwargs arities)
      (do (when-not typed-args (run! #(infer ctx %) arg-nodes))
          (report! ctx node "TSP210-01" "generic keyword argument contracts are unsupported"
                   :severity (if (:strict (:opts ctx)) :error :warning))
          (assoc t/unknown :generic-failure true))
      (not arity)
      (do (when-not typed-args (run! #(infer ctx %) arg-nodes))
          (apply report! ctx node "TSP2554"
                 (str label " expects "
                      (str/join " or " (map #(str (t/arity-minimum %) (when (:rest %) "+"))
                                           (get-in ftype [:body :arities])))
                      " argument(s), got " n)
                 (when origin [:related [origin]]))
          (assoc t/unknown :generic-failure true))
      :else
      (let [state (generic-arity-state state arity)
            entries (concat (map #(hash-map :type %) captured)
                            (if typed-args (map #(hash-map :type %) typed-args)
                                (map #(hash-map :node %) arg-nodes)))
            [state types] (constrain-generic-arguments ctx state arity entries)]
        (if (some #(= :never (:t %)) types)
          t/never
          (let [ret (generic-result ctx node label state origin)
                ret (if (and (= :never (:t ret))
                             (some #(or (= :any (:t %)) (t/assumption %)) types))
                      (t/unknown-from :unproved-never) ret)
                steps (:composition exposed)]
            (when (and coverage/*state* (not (:generic-failure ret)) (not (::generic-unchecked (meta ret))))
              (coverage/checked! ctx node :call))
            (if (and steps (not (:generic-failure ret)))
              (or (run-composition ctx node steps ret) (assoc t/unknown :generic-failure true))
              ret)))))))

(defn- closest-arity-index [arg-nodes problems]
  (let [positions (zipmap arg-nodes (range))
        call-position (count arg-nodes)]
    (->> problems
         (map-indexed vector)
         (sort-by (fn [[i issues]]
                    (let [rejected (->> issues
                                        (keep (fn [[node [code]]]
                                                (when (not= "TSP210-01" code)
                                                  (get positions node call-position))))
                                        distinct
                                        sort)]
                      [(count rejected) (mapv - rejected) (- i)])))
         ffirst)))

(defn- fixed-unary-overloads? [fits]
  (and (<= 2 (bounded-count 9 fits) 8)
       (every? (fn [{:keys [params rest kwargs]}]
                 (and (= 1 (count params)) (not (or rest kwargs))))
               fits)))

(defn- failed-call-result [ctx node fits arg-nodes arg-types all]
  ;; Incomplete evidence is not a mismatch. Prefer a candidate whose known
  ;; arguments fit, but still emit its uncertainty.
  (let [incomplete? (fn [problems] (every? #(= "TSP210-01" (first (second %))) problems))
        incomplete (keep-indexed (fn [i ps] (when (and (seq ps) (incomplete? ps)) i)) all)
        non-nil (mapv #(t/remove-nil (:env ctx) (eff ctx %)) arg-types)
        non-nil-problems (map #(arg-problems (assoc ctx :quiet true) % arg-nodes non-nil node) fits)
        nil-only (first (keep-indexed (fn [i ps] (when (empty? ps) i)) non-nil-problems))
        nil-compatible (keep-indexed (fn [i ps] (when (incomplete? ps) i)) non-nil-problems)
        unchecked? (some #(= "TSP210-01" (first (second %))) (mapcat identity all))
        i (or (first incomplete) nil-only (if (next fits) (closest-arity-index arg-nodes all) 0))
        issues (if (and (::argument-origin ctx) (fixed-unary-overloads? fits)
                        (= (count incomplete) (count fits))
                        (= :unknown (:t (t/resolve-t (:env ctx) (first arg-types)))))
                 (let [domain (apply t/union (map (comp first :params) fits))]
                   (arg-problems ctx {:params [domain]} arg-nodes arg-types node))
                 (nth all i))]
    (doseq [[pn [code msg extra]] issues]
      (apply report! ctx pn code msg (mapcat identity extra)))
    (if unchecked?
      (do
        ;; A merely incomplete candidate must not hide a possible nil boundary
        ;; on another viable overload.
        (doseq [[pn [code msg extra]]
                (distinct (for [j nil-compatible
                                problem (nth all j)
                                :when (and (= "TSP2531" (first (second problem)))
                                           (not (some #{problem} (nth all i))))]
                            problem))]
          (apply report! ctx pn code msg (mapcat identity extra)))
        (let [possible (distinct (concat incomplete nil-compatible))
              returns (distinct (map :ret (if (seq possible) (map #(nth fits %) possible) fits)))]
          (if (next returns) t/unknown (first returns))))
      (:ret (nth fits i)))))

(defn- overload-gap! [ctx node reason message]
  (coverage/uncovered! ctx node reason)
  (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP410-02]))
    (report! ctx node "TSP410-02" message :severity :warning :reasons #{reason})))

(defn- written-overload-result [ctx node arities arg-types vague?]
  (let [env (assoc (:env ctx) :strict-nil true)
        returns (distinct (map #(or (specialize-call-return ctx node % arg-types) t/unknown) arities))]
    (if (next returns)
      (or (when (and (not vague?) (<= (count returns) 8))
            (first (filter (fn [candidate]
                             (every? #(= :proved (:status (t/contract-sub-result env candidate %))) returns))
                           (sort-by t/show returns))))
          (do (overload-gap! ctx node :overload-return "the matching overloads have no proved common result")
              t/unknown))
      (first returns))))

(declare ^:private check-protocol-call!)

(defn- never-type? [env type]
  (= :never (:t (if (= :ref (:t type)) (t/resolve-t env type) type))))

(defn- uncertain-call-return [ctx type]
  (if (never-type? (:env ctx) type) (t/unknown-from :unproved-never) type))

(defn- call-arguments-proved? [ctx arity node arg-nodes arg-types]
  (let [bypasses (volatile! #{})
        ctx (assoc ctx :quiet true ::compatibility-bypasses bypasses)]
    (and (not-any? t/assumption arg-types)
         (empty? (arg-problems ctx arity arg-nodes arg-types node))
         (empty? @bypasses))))

(defn- split-unary-overload [ctx node ftype fits arg-nodes [argument]]
  (when (and (or (::t/written-overloads (meta ftype)) (::extern-origin (meta ftype)))
             (not (::t/protocol-method (meta ftype)))
             (fixed-unary-overloads? fits)
             (not-any? #(or (:composition %) (:deferred-call %) (:record-fields %)) fits))
    (let [members (vec (take 9 (t/members (:env ctx) (eff ctx argument))))]
      (when (and (<= 2 (count members) 8)
                 (not (t/assumption argument))
                 (not-any? unresolved-type? members))
        (let [choices (binding [coverage/*state* nil]
                        (mapv (fn [member]
                                (filterv #(call-arguments-proved? ctx % node arg-nodes [member]) fits))
                              members))]
          (when (every? #(= 1 (count %)) choices)
            (apply t/union (map (comp :ret first) choices))))))))

(defn- call-fn [ctx node fname ftype arg-nodes & [typed-args]]
  (if (= :all (:t ftype))
    (call-generic ctx node fname ftype arg-nodes typed-args)
    (let [n (count arg-nodes)
          origin (::extern-origin (meta ftype))
          initial-fits (matching-arities ftype n)
          arg-types (or typed-args (infer-call-arguments ctx node arg-nodes initial-fits))
          stopped? (some #(= :never (:t %)) arg-types)
          target (contextual-call-target ctx ftype arg-types)
          ars (:arities (call-shape target))
          fits (if (identical? ftype target) initial-fits (matching-arities target n))]
    (cond
      (and (seq ars) (empty? fits)) (do (apply report! ctx node "TSP2554"
                                         (str fname " expects " (str/join " or " (distinct (map #(str (t/arity-minimum %) (when (or (:rest %) (:kwargs %)) "+")) ars)))
                                              " argument(s), got " n)
                                         (when origin [:related [origin]]))
                        (if stopped? t/never (uncertain-call-return ctx (apply t/union (map :ret ars)))))
      stopped? t/never
      (empty? ars) (or (:ret ftype) t/unknown)
      :else (let [argument-ctx (cond-> ctx origin (assoc ::argument-origin origin))
                  problems (map #(arg-problems argument-ctx % arg-nodes arg-types node) fits)
                  passing (keep-indexed (fn [i ps] (when (empty? ps) i)) problems)]
              (if-let [i (first passing)]
                (let [vague? (and (next fits)
                                  (some #(#{:unknown :any} (:t (t/resolve-t (:env ctx) %))) arg-types))
                      dispatch-proved? (if-let [[protocol method] (::t/protocol-method (meta target))]
                                         (check-protocol-call! ctx (or (first arg-nodes) node) protocol method n (first arg-types))
                                         true)
                      matches (map #(nth fits %) passing)
                      selected (nth fits (if vague? (last passing) i))
                      multiple? (and (::t/written-overloads (meta target)) (next passing))
                      result (cond
                               multiple? (written-overload-result ctx node matches arg-types vague?)
                               (and vague? (next (distinct (map :ret matches)))) t/unknown
                               :else (or (specialize-call-return ctx node selected arg-types) t/unknown))]
                  (when (and coverage/*state* dispatch-proved?) (coverage/checked! ctx node :call))
                  (if (and (never-type? (:env ctx) result)
                           (or (not dispatch-proved?)
                               (not-every? #(call-arguments-proved? ctx % node arg-nodes arg-types)
                                           (if multiple? matches [selected]))))
                    (t/unknown-from :unproved-never)
                    result))
                (if-let [ret (split-unary-overload ctx node target fits arg-nodes arg-types)]
                  (do (when coverage/*state* (coverage/checked! ctx node :call)) ret)
                  (uncertain-call-return ctx (failed-call-result argument-ctx node fits arg-nodes arg-types problems)))))))))

;; ---- inference ----

(defn- args-of [node] (vec (rest (:children node))))

(defn- record! [ctx node ty]
  (when coverage/*state* (coverage/visit! ctx node ty))
  (when (and *types* (:pos node) (not (:synthetic node)))
    (let [parameter (when (= :sym (:op node)) (get-in ctx [:contextual-params (:val node)]))
          evidence (when (get-in ctx [:opts ::capture-refinements])
                     (refinements/evidence ctx (evidence-subject ctx (stable-path ctx node))))]
      (swap! *types* conj (cond-> {:file (:file (:file ctx)) :pos (:pos node) :type ty :ns (:ns (:file ctx))}
                           evidence (assoc :refinements evidence)
                           parameter (assoc :context parameter)))))
  ty)

(defn- known-ns? [ctx ns-sym]
  (or (contains? (:nss (:env ctx)) ns-sym) (some? (core/stdlib-publics ns-sym))))

(def ^:private promoting-operators
  {'clojure.core/+' +' 'clojure.core/-' -' 'clojure.core/*' *'
   'clojure.core/inc' inc' 'clojure.core/dec' dec'})

(def ^:private fixed-step-operators
  {'clojure.core/inc 1 'clojure.core/dec -1})

(def ^:private arithmetic-operator-types
  (into {} (for [sym (concat (keys promoting-operators) (keys fixed-step-operators))]
             [sym (update (get core/table sym) :arities
                          #(mapv (fn [arity] (assoc arity ::arithmetic-operator sym)) %))])))

(def ^:private numeric-extremum-types
  (into {} (for [sym '[clojure.core/min clojure.core/max]]
             [sym (assoc-in (get core/table sym) [:arities 0 :deferred-call]
                            {:op :unary-identity :operator sym})])))

(def ^:private subvec-type
  (update (get core/table 'clojure.core/subvec) :arities
          #(mapv (fn [arity] (assoc arity :deferred-call {:op :vector-slice})) %)))

(defn- builtin-var-type [sym]
  (or (get arithmetic-operator-types sym)
      (get numeric-extremum-types sym)
      (when (= 'clojure.core/subvec sym) subvec-type)
      (get core/table sym)))

(defn- lookup-var-type [ctx sym]
  (or (var-type ctx sym)
      (when-let [source (get-in ctx [:env :var-imports sym])]
        (or (var-type ctx source) (builtin-var-type source)))
      (builtin-var-type sym)
      (when-let [class-name (get core/root-classes sym)]
        (t/platform (t/class-type class-name) class-name))))

(defn- resolve-var
  "Resolve a Var name without reading its root."
  [ctx sym node]
  (let [file (:file ctx) env (:env ctx)
        r (env/resolve-sym file sym)]
    (if-let [n (some-> (namespace r) symbol)]
      (let [ty (lookup-var-type ctx r)
            names (or (core/stdlib-publics n) (get-in env [:ns-defs n]))]
        (when (and names (not ty) (not (contains? names (symbol (name r)))))
          (if (core/stdlib-private? r)
            (when-not (or (:var-reference? ctx) (= n (:ns file)))
              (report! ctx node "TSP2305" (str "Var " r " is private")))
            (report! ctx node "TSP2305" (str n " has no var " (name r) (hint-suffix (symbol (name r)) names)))))
        {:sym r :type ty :known-ns? (boolean names)})
      (let [local (symbol (str (:ns file)) (name r))]
        (if (or (contains? (:var-declarations env) local) (get-in env [:vars local])
                (contains? (:var-imports env) local) (contains? (:macros env) local))
          {:sym local :type (lookup-var-type ctx local)}
          (let [c (env/referred-core-var file r)]
            {:sym (or c local) :type (when c (lookup-var-type ctx c))}))))))

(defn- root-initialized? [ctx sym initializers at]
  (or (contains? (:initialized-vars ctx) sym)
      (if (and (:load-time? ctx) (= (namespace sym) (str (get-in ctx [:file :ns]))))
        (some (fn [{:keys [file pos]}]
                (let [end ((juxt :end-row :end-col) pos)
                      start ((juxt :row :col) (:pos at))]
                  (and (= file (get-in ctx [:file :file]))
                       (every? number? (concat end start))
                       (not (pos? (compare end start))))))
              initializers)
        (seq initializers))))

(defn- record-var-use! [ctx sym node kind]
  (when (and *var-uses* (not (:quiet ctx)) (not (:synthetic node)) (:pos node)
             (or (= :var kind) (not (contains? (:possible-bindings ctx) (:val node)))))
    (when-let [entry (get-in ctx [:env :vars sym])]
      (when-not (:private? entry)
        (swap! *var-uses* conj {:var sym :kind kind :file (get-in ctx [:file :file]) :pos (:pos node)})))))

(defn- report-unbound-var! [ctx node sym]
  (report! ctx node "TSP721-01" (str "Var " sym " may be unbound at this read")
           :severity (if (:strict (:opts ctx)) :error :warning)
           :reasons #{:possibly-unbound-var}))

(defn- read-var [ctx sym node kind]
  (let [{full :sym :as resolved} (resolve-var ctx sym node)
        entry (get-in ctx [:env :vars full])
        origin (when (= :extern (:source entry))
                 (or (:argument-contract entry)
                     (select-keys entry [:file :pos])))
        {:keys [tracks-root? initializers]} (get-in ctx [:env :var-declarations full])]
    (record-var-use! ctx full node kind)
    (when coverage/*state*
      (when (= :extern (get-in ctx [:env :vars full :source])) (coverage/trusted! ctx :extern))
      (when (and (= :call kind) (= :trusted (get-in ctx [:env :guards full :mode])))
        (coverage/trusted! ctx :trusted-guard)))
    (if (and tracks-root? (not (root-initialized? ctx full initializers node)))
      (do (when-not (contains? (:possible-bindings ctx) sym)
            (report-unbound-var! ctx node full))
          (assoc resolved :type t/unknown))
      (cond-> resolved
        (and (:type resolved) (:file origin))
        (update :type vary-meta assoc ::extern-origin (assoc origin :message "external declaration"))
        (and (= :all (:t (:type resolved))) (get-in entry [:contract :file]) (get-in entry [:contract :pos]))
        (update :type vary-meta assoc ::generic-origin (assoc (:contract entry) :message "generic declaration"))))))

(defn- java-static?
  "Class name when `Foo/bar` refers to a Java class and not to a Clojure namespace."
  [ctx sym]
  (when-let [n (some-> (namespace sym) symbol)]
    (when-not (or (contains? (:aliases (:file ctx)) n) (known-ns? ctx n))
      (t/resolve-class (:imports (:file ctx)) n))))

(defn- compiler-static-field-class [ctx sym]
  (when-let [cname (java-static? ctx sym)]
    (java/field-class cname (name sym) true)))

(defn- compiler-var-class [ctx sym]
  (when-not (contains? (:locals ctx) sym)
    (let [file (:file ctx)
          resolved (env/resolve-sym file sym)
          full (if (qualified-symbol? resolved) resolved (symbol (str (:ns file)) (name resolved)))
          {:keys [constant hint]} (env/unique-var-initializer (:env ctx) full)
          core-root (if (or (qualified-symbol? resolved)
                            (contains? (get-in ctx [:env :ns-defs (:ns file)]) resolved))
                      full
                      (env/referred-core-var file resolved))]
      (or (:class constant) (:class hint) (get core/root-classes core-root)))))

(def ^:private primitive-type-fields
  (into {"java.lang.Void" Void/TYPE}
        (map (fn [[primitive ^Class boxed]] [(.getName boxed) (t/load-class (name primitive))]))
        primitive-boxes))

(def ^:private regex-flag-fields
  {"UNIX_LINES" Pattern/UNIX_LINES "CASE_INSENSITIVE" Pattern/CASE_INSENSITIVE
   "COMMENTS" Pattern/COMMENTS "MULTILINE" Pattern/MULTILINE "LITERAL" Pattern/LITERAL
   "DOTALL" Pattern/DOTALL "UNICODE_CASE" Pattern/UNICODE_CASE "CANON_EQ" Pattern/CANON_EQ
   "UNICODE_CHARACTER_CLASS" Pattern/UNICODE_CHARACTER_CLASS})

(defn- java-field-type [{^Class field-type :type :keys [nullness declaring name generic lower-bounds argument-bounds]}]
  (let [argument (:argument generic)
        class-name (or (t/java-argument-class argument) (.getName field-type))
        value-class (if (= "char" class-name) "java.lang.Character" class-name)
        primitive-class (when (= "TYPE" name) (get primitive-type-fields declaring))
        regex-flag (when (= "java.util.regex.Pattern" declaring) (get regex-flag-fields name))
        nullness (or (when primitive-class :non-null) nullness (:nullness generic))
        result (or (some-> regex-flag t/lit)
                   (immutable-empty-java-collection declaring name value-class)
                   (if nullness
                     (annotated-java-type value-class nullness (str (java/short-name declaring) "." name " may contain null"))
                     (t/platform (jvm-value-type value-class) (java/short-name class-name))))]
    (cond-> result
      (map? argument) (with-java-class-facts (nested-java-argument-facts argument))
      lower-bounds (with-java-class-facts (with-java-lower-bounds {} lower-bounds))
      argument-bounds (with-java-class-facts (assoc (captured-collection-facts argument-bounds)
                                                   :java-argument-bounds argument-bounds))
      primitive-class (assoc :java-class-target (.getName ^Class primitive-class)
                             :as (java/short-name class-name)))))

(defn- class-symbol-name [ctx node]
  (let [{:keys [file env]} ctx
        sym (:val node)]
    (when (and (= :sym (:op node)) (empty? (:directives node)) (not (env/tag-node node))
               (not (t/primitives (str sym))) (not (contains? (:locals ctx) sym))
               (not (contains? (:refers file) sym))
               (or (contains? (:local-source-class-names file) sym)
                   (not (contains? (get-in env [:ns-defs (:ns file)]) sym))))
      (t/resolve-class (:imports file) sym))))

(defn- dot-static-class [ctx node]
  (let [{:keys [file env]} ctx
        sym (:val node)]
    (when (and (= :sym (:op node)) (simple-symbol? sym) (not (t/primitives (name sym))))
      ;; The full dot form resolves a class from the namespace before looking at locals.
      (or (get (:imports file) sym)
          (when-not (or (contains? (:refers file) sym)
                        (contains? (get-in env [:ns-defs (:ns file)]) sym))
            (t/resolve-class (:imports file) sym))))))

(defn- literal-for-name-class [ctx node]
  (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
    (let [[head class-name & more] (:children node)
          sym (:val head)]
      (when (and (= :sym (:op head)) (empty? (:directives head)) (not (env/tag-node head))
                 (= "forName" (name sym)) (= "java.lang.Class" (java-static? ctx sym))
                 (= :str (:op class-name)) (literal-node? class-name) (empty? more))
        (when-let [^Class cls (t/load-class (:val class-name))]
          (when-not (.isPrimitive cls) cls))))))

(defn- probe [ctx f]
  (binding [*types* nil *diags* (atom []) *trust* (atom {:cast 0 :any 0 :ignore 0})
            *ignores* (atom []) *rets* (atom (when *rets* @*rets*))]
    (f (assoc ctx :quiet true))))

(defn- quietly [ctx node]
  (probe ctx #(infer % node)))

(defn- widen
  ([ty] (widen ty false))
  ([ty preserve-qualification?]
   (cond-> (case (:t ty)
             ;; Spec results carry validated alternatives through inferred returns.
             :lit (if (or (= conform/invalid-key (:val ty)) (::conform/literal-result (meta ty)))
                    ty
                    (let [value (:val ty)
                          widened (cond-> (t/lit-prim value)
                                    (and preserve-qualification? (ident? value))
                                    (assoc :qualified? (t/name-qualification ty)))]
                      (t/with-assumption widened (t/assumption ty))))
             :union (apply t/union (map #(widen % preserve-qualification?) (:types ty)))
             ty)
     (:platform ty) (assoc :platform true))))

(defn- finite-literal-type? [type predicate]
  (let [alternatives (if (= :union (:t type)) (:types type) [type])]
    (and (<= (count alternatives) 16)
         (every? #(and (#{:lit :nil} (:t %)) (predicate (:val %))) alternatives))))

(defn- inferred-return-type [ctx form result]
  (let [result (dissoc result :fresh)]
    (if (and (= 'case (builtin-head ctx form))
             (finite-literal-type? result #(or (nil? %) (keyword? %))))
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

(defn- widen-vector-growth [env ty]
  (when (= :union (:t ty))
    (let [members (t/members env ty)]
      (when (every? vector-member? members)
        (t/with-assumption
         {:t :coll :kind :vector :of (widen (apply t/union (map #(or (:of %) t/unknown) members)))}
         (t/assumption ty))))))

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
    (#{'assoc 'dissoc '->} (builtin-head ctx node))
    (let [[base & args] (args-of node)
          head (builtin-head ctx node)]
      (when-let [before (infer-map-edits ctx param base)]
        (if (= '-> head)
          (reduce (fn [edits step]
                    (when-let [next-edits (and edits (map-edits ctx (builtin-head ctx step) (args-of step)))]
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

(defn- fixed-literal? [type]
  (and (= :lit (:t type)) (int? (:val type)) (not (:ambiguous-number-box? type))))

(defn- fixed-long-bounds? [[lo hi]]
  (<= Long/MIN_VALUE lo hi Long/MAX_VALUE))

(defn- fixed-integer-interval [member]
  (if-let [[lo end] (:int-range member)]
    [lo (dec' end)]
    (when (fixed-literal? member)
      [(:val member) (:val member)])))

(defn- fixed-integer-bounds
  ([ctx type] (fixed-integer-bounds ctx type false))
  ([ctx type require-range?]
   (let [members (t/members (:env ctx) (eff ctx type))]
     (when (or (not require-range?) (some :int-range members))
       (let [bounds (mapv fixed-integer-interval members)]
         (when (and (seq bounds) (every? #(and % (fixed-long-bounds? %)) bounds))
           [(apply min (map first bounds)) (apply max (map second bounds))]))))))

(defn- promoting-unary-bounds [operator [lo hi :as bounds]]
  (case operator
    clojure.core/inc' [(inc' lo) (inc' hi)]
    clojure.core/dec' [(dec' lo) (dec' hi)]
    clojure.core/-' [(-' hi) (-' lo)]
    bounds))

(defn- promoting-binary-bounds [operator [lo hi] [other-lo other-hi]]
  (case operator
    clojure.core/+' [(+' lo other-lo) (+' hi other-hi)]
    clojure.core/-' [(-' lo other-hi) (-' hi other-lo)]
    clojure.core/*' (let [products [(*' lo other-lo) (*' lo other-hi)
                                    (*' hi other-lo) (*' hi other-hi)]]
                     [(apply min products) (apply max products)])))

(defn- promoting-range-result [ctx operator inputs]
  (let [[first-bounds & remaining :as bounds] (mapv #(fixed-integer-bounds ctx %) inputs)]
    (when (and first-bounds (every? some? bounds))
      (let [result (if (seq remaining)
                     (reduce (fn [current next-bounds]
                               (let [next-result (promoting-binary-bounds operator current next-bounds)]
                                 (if (fixed-long-bounds? next-result) next-result (reduced nil))))
                             first-bounds remaining)
                     (promoting-unary-bounds operator first-bounds))]
        (when (and result (fixed-long-bounds? result))
          (let [[lo hi] result]
            (t/fixed-int-range lo (inc' hi))))))))

(defn- promoting-result [ctx operator inputs]
  (when (and (not (:guards-disabled? ctx))
             (not (get-in ctx [:env :var-declarations operator :root-may-change?]))
             (<= (count inputs) map-path-budget))
    (when-let [result (if (every? fixed-literal? inputs)
                        (literal-type (apply (promoting-operators operator) (map :val inputs)))
                        (promoting-range-result ctx operator inputs))]
      (t/with-assumption result (some t/assumption inputs)))))

(defn- fixed-step-result [ctx operator [input :as inputs]]
  (when (and (= 1 (count inputs)) (not (:guards-disabled? ctx))
             (stable-proof-var? (:env ctx) operator))
    (when-let [[lower upper] (fixed-integer-bounds ctx input true)]
      (let [step (fixed-step-operators operator)
            lo (+' lower step)
            hi (+' upper step)]
        ;; Direct calls may inline unchecked arithmetic. Both compilation
        ;; modes agree when the entire result fits in a long.
        (when (fixed-long-bounds? [lo hi])
          (t/with-assumption (assoc (t/fixed-int-range lo (inc' hi)) :java-boxed-class "java.lang.Long")
                             (t/assumption input)))))))

(defn- specialize-call-return [ctx node arity arg-types]
  (let [inputs (if-let [captured (:captured-args arity)]
                 (into captured arg-types)
                 arg-types)
        steps (:composition arity)]
    (cond
      (:deferred-call arity) (let [result (run-deferred-call ctx node (:deferred-call arity) inputs)]
                               (if steps (run-composition ctx node steps result) result))
      (:record-fields arity)
      (let [inferred (specialize-record-return ctx node arity inputs)
            result (if (= t/unknown (:ret arity)) inferred (:ret arity))]
        (if steps (run-composition ctx node steps result) result))
      steps (let [[input default] inputs]
              (run-composition ctx node steps input default))
      (::arithmetic-operator arity)
      (let [operator (::arithmetic-operator arity)]
        (or (if (fixed-step-operators operator)
              (fixed-step-result ctx operator inputs)
              (promoting-result ctx operator inputs))
            (:ret arity)))
      :else (specialize-map-return ctx node arity (first arg-types)))))

(defn- spec-inference-bodies [entry arities]
  (let [bodies (into {} (map (fn [{:keys [params] :as body}]
                               (let [{:keys [fixed rest]} (env/split-params params)]
                                 [[(count fixed) (boolean rest)] body])))
                     (get-in entry [:parts :arities]))
        fixed (keep (fn [[n variadic?]] (when-not variadic? n)) (keys bodies))
        [variadic-prefix variadic-body] (some (fn [[[n variadic?] body]] (when variadic? [n body])) bodies)
        keyword-params? (= :map (-> variadic-body :params env/split-params :rest :op))]
    (mapv (fn [{:keys [params rest kwargs keyword-regex?] :as arity}]
            (let [n (count params)]
              (cond
                kwargs (when (and keyword-regex? keyword-params? (= n variadic-prefix) (empty? fixed))
                         variadic-body)
                rest (when (and (= n variadic-prefix) (not-any? #(t/arity-fits? arity %) fixed))
                       variadic-body)
                :else (or (get bodies [n false]) (when (and variadic-prefix (<= variadic-prefix n)) variadic-body)))))
          arities)))

(defn- arity-body-tail [ctx prefix {:keys [params rest rest-min kwargs]}]
  (cond
    kwargs (if (some #(empty? (:req %)) (map-members ctx kwargs)) (t/union kwargs t/nil-t) kwargs)
    rest
    (let [minimum (or rest-min 0)
          tail {:t :coll :kind :seq :of rest :min-count (max 1 minimum)}]
      (if (zero? minimum) (t/union t/nil-t tail) tail))
    (= prefix (count params)) t/nil-t
    :else (assoc (t/tuple (subvec params prefix)) :kind :seq)))

(defn- regex-initializer-type [ctx sym {:keys [file node]}]
  (let [literal? (= :regex (:op node))
        init-ctx {:env (:env ctx) :file file :opts (:opts ctx) :locals {} :load-time? true}
        head (builtin-head init-ctx node)
        source-head (:val (first (:children node)))]
    (when (or literal? (= 're-pattern head)
              (and (symbol? source-head) (= "compile" (name source-head))
                   (= "java.util.regex.Pattern" (java-static? init-ctx source-head))))
      (or (some-> *rets* deref (get sym))
          (do (when *rets* (swap! *rets* assoc sym t/unknown))
              (let [type (if literal? (regex-literal-type node) (quietly init-ctx node))]
                (when *rets* (swap! *rets* assoc sym type))
                type))))))

(defn- initializer-type [ctx sym {:keys [file node literal?]}]
  (or (get @*rets* sym)
      (do (swap! *rets* assoc sym t/unknown)
          (let [context {:env (:env ctx) :file file :opts (:opts ctx)
                         :locals {} :preserve-literals? true :load-time? true}
                type (dissoc (quietly context node) :fresh)
                type (cond-> type literal? (vary-meta assoc ::known-map-fields true))]
            (swap! *rets* assoc sym type)
            type))))

(defn- function-context [ctx {:keys [pfile bindings]}]
  (let [fctx {:env (:env ctx) :file pfile :opts (:opts ctx) :locals {} :quiet true}]
    (if (seq bindings)
      (binding [t/*cur-ns* (:ns pfile)
                *types* nil *trust* (atom {:cast 0 :any 0 :ignore 0}) *ignores* (atom [])]
        (-> (reduce bind-pairs (assoc fctx :load-time? true :pending-callbacks (volatile! [])) bindings)
            (dissoc :load-time? :pending-callbacks ::binding-stop)))
      fctx)))

(declare ^:private sequence-with-kind)

(defn- guard-instance-return [ctx param expr]
  (let [[test & body] (args-of expr)
        [clazz subject & extra] (args-of test)]
    (when (and (seq body) (empty? extra) (= 'instance? (builtin-head ctx test))
               (= param (plain-local ctx subject))
               (not (get-in ctx [:env :var-declarations 'clojure.core/instance? :root-may-change?]))
               (not-any? #(or (:directives %) (= 'recur (:val %)))
                         (tree-seq (comp seq :children) :children expr)))
      (when-let [^Class clazz (some-> (class-symbol-name ctx clazz) t/load-class)]
        (when-let [matched (first (refine-path ctx subject #(class-instance-parts ctx clazz subject %)))]
          (let [actual (probe matched #(infer-body % body))]
            (when-not (or (#{:any :unknown} (:t actual)) (t/assumption actual))
              {:op :instance-return :class-name (.getName clazz)
               :positive (inferred-return-type matched (last body) actual) :negative t/nil-t})))))))

(defn- forwarded-instance-return [ctx param expr]
  (let [head (first (:children expr))
        sym (:val head)
        [argument & extra] (args-of expr)]
    (when (and (= :list (:op expr)) (= :sym (:op head)) (= param (plain-local ctx argument))
               (empty? extra) (empty? (:directives head)) (empty? (:directives expr))
               (not (or (env/tag-node head) (env/tag-node expr) (contains? (:locals ctx) sym))))
      (let [{:keys [type sym]} (read-var ctx sym head :call)
            [arity & others] (:arities type)
            summary (:deferred-call arity)]
        (when (and (empty? others) (= :instance-return (:op summary))
                   (not (or (:captured-args arity) (:composition arity)
                            (get-in ctx [:env :var-declarations sym :root-may-change?]))))
          summary)))))

(defn- inferred-instance-return [ctx param expr]
  (case (builtin-head ctx expr)
    when (guard-instance-return ctx param expr)
    reverse
    (let [[source & extra] (args-of expr)]
      (when (and (empty? extra) (not (get-in ctx [:env :var-declarations 'clojure.core/reverse :root-may-change?])))
        (when-let [summary (forwarded-instance-return ctx param source)]
          (when (every? #(#{:coll :nil :never} (:t %))
                        (mapcat #(t/members (:env ctx) %) ((juxt :positive :negative) summary)))
            (let [reverse-type #(if (= t/never %) t/never (sequence-with-kind ctx % :seq (comp vec rseq)))]
              (-> summary (update :positive reverse-type) (update :negative reverse-type)))))))
    (forwarded-instance-return ctx param expr)))

(defn- java-collection-hint? [hint]
  (and (= :class (:t hint))
       (#{"java.lang.Iterable" "java.util.Collection" "java.util.List" "java.util.Set" "java.util.Map"}
        (:name hint))))

(defn- with-java-return-facts [env observed hint]
  (let [present (t/remove-nil env observed)]
    (cond
      (and (java-collection-hint? hint)
           (every? #(#{:coll :map :map-of} (:t %)) (t/members env present))
           (t/sub? env present hint)) observed

      (and (or (:java-element-class present) (:java-map-classes present) (:java-known-args present)
               (:java-generic-receiver present) (:java-element-upper-bound present) (:java-x509-factory? present)
               (:java-argument-bounds present)
               (:java-list-elements present) (:java-map-covariant-slots present) (:java-class-target present)
               (:java-empty-collection? present) (:java-random-access-list? present) (:java-optional present)
               (:java-map-content present) (:java-entry-items present) (:java-element-value present) (:java-exception present)
               (some? (:regex-groups present))
               (:java-write-non-null-args present) (:java-write-argument-types present))
           (t/sub? env present hint))
      (hinted-value-type env observed hint)

      :else hint)))

(defn var-type
  "Type of a var. A function with no declared return type gets it inferred from its body, once."
  [ctx sym]
  (if-let [v (get-in (:env ctx) [:vars sym])]
    (let [arities (get-in v [:type :arities])
          bodies (get-in v [:parts :arities])
          env (:env ctx)
          stable? (and (= 1 (get-in ctx [:env :root-definitions sym]))
                       (not (dynamic-definition? v)))
          never-return? (fn [{:keys [ret]}]
                          (and (seq bodies) (never-type? env ret)))
          declares-never? (some never-return? arities)
          fallback (if declares-never?
                     (update (:type v) :arities
                             (fn [arities]
                               (mapv #(cond-> % (never-return? %) (assoc :ret (t/unknown-from :unproved-never)))
                                     arities)))
                     (:type v))
          verify-never? (and declares-never? stable? (not (:generated-declaration? (:definition v))))
          missing-return? (some #(= :unknown (:t (:ret %))) arities)
          spec-bodies (when (or verify-never? (and missing-return? (= :fdef (:source v)) stable?))
                        (spec-inference-bodies v arities))
          infer-return? (and missing-return? (not (:generated-declaration? (:definition v)))
                             (or (= :hints (:source v)) (some some? spec-bodies)))
          java-result-hint? (fn [{:keys [ret]}]
                              (and stable? (= :hints (:source v))
                                   (not (:generated-declaration? (:definition v)))
                                   (= :class (:t ret)) (:platform ret)
                                   (or (#{"java.security.cert.CertificateFactory" "java.util.regex.Pattern"} (:name ret))
                                       (java/generic-class? (:name ret))
                                       (when-let [^Class cls (t/load-class (:name ret))]
                                         (.isAssignableFrom Throwable cls)))))
          shape-candidate? (and (#{:hints :sig :fdef} (:source v))
                                stable?
                                (= 1 (count arities) (count bodies))
                                (not (get-in v [:type :arities 0 :rest]))
                                (not (get-in v [:type :arities 0 :kwargs]))
                                (= 1 (count (get-in v [:type :arities 0 :params]))))]
      (cond
        (and (not stable?) (#{:hints :sig} (:source v)) (get-in ctx [:env :var-declarations sym :conditional-function?]))
        t/unknown
        (not (or infer-return? verify-never? shape-candidate? (some java-result-hint? arities))) fallback
        (contains? @*rets* sym) (get @*rets* sym)
        :else
        (do (swap! *rets* assoc sym fallback)
            (let [fctx (function-context ctx v)
                  ars (mapv (fn [a fallback-arity {:keys [params body]}]
                              (let [hinted? (java-result-hint? a)
                                    inferred? (and infer-return? (= :unknown (:t (:ret a))))
                                    verify? (and verify-never? (never-return? a))]
                                (if (or (nil? params) (not (or verify? shape-candidate? inferred? hinted?)))
                                  fallback-arity
                                  (let [{:keys [fixed rest]} (env/split-params params)
                                        c (reduce (fn [c [p ty]] (bind-pattern c p ty)) fctx (map vector fixed (:params a)))
                                        c (if rest
                                            (bind-pattern c rest (or (when (or spec-bodies (:rest a))
                                                                       (arity-body-tail c (count fixed) a))
                                                                    (:kwargs a) t/unknown))
                                            c)
                                        a (if (or inferred? hinted? verify?)
                                            (let [{:keys [forms tests]} (env/function-conditions params body)
                                                  facts (when tests
                                                          (let [file (assoc (:pfile v) :locals (set (keys (:locals fctx))))]
                                                            (seq (env/pre-facts (:env ctx) file params body))))
                                                  ret (binding [*types* nil *trust* (atom {:cast 0 :any 0 :ignore 0}) *ignores* (atom [])]
                                                        (infer-body (apply-body-preconditions c facts tests) forms))]
                                              (cond
                                                verify? (if (= :never (:t ret)) (assoc a :ret t/never) fallback-arity)
                                                inferred? (assoc a :ret (inferred-return-type c (last forms) ret) :inferred true)
                                                :else (assoc a :ret (with-java-return-facts env ret (:ret a)))))
                                            fallback-arity)
                                        param (first fixed)
                                        expr (first body)
                                        edits (when (and shape-candidate? (not rest) (= :sym (:op param)) (= 1 (count body))
                                                         (not-any? :directives (tree-seq (comp seq :children) :children expr)))
                                                (seq (infer-map-edits c (:val param) expr)))
                                        guarded-result (when (and shape-candidate? inferred? (= :hints (:source v))
                                                                  (= :sym (:op param)) (= 1 (count body))
                                                                  (= :unknown (:t (first (:params a))))
                                                                  (not (get-in env [:var-declarations sym :root-may-change?])))
                                                         (inferred-instance-return c (:val param) expr))]
                                    (cond-> a
                                      edits (assoc :map-edits (vec edits))
                                      guarded-result (assoc :deferred-call (assoc guarded-result :fallback (:ret a))))))))
                            arities (:arities fallback) (or spec-bodies bodies))
                  ty (assoc (:type v) :arities ars)]
              (swap! *rets* assoc sym ty)
              ty))))
    (if-let [{:keys [file node]} (get-in ctx [:env :atom-initializers sym])]
      (or (get @*rets* sym)
          (do (swap! *rets* assoc sym t/unknown)
              (let [ty (quietly {:env (:env ctx) :file file :opts (:opts ctx) :locals {} :load-time? true} node)]
                (swap! *rets* assoc sym ty)
                ty)))
      (let [{:keys [constant hint hinted-function literal-root collection-initializer
                    conversion-initializer regex-initializer]}
            (env/unique-var-initializer (:env ctx) sym)
            rewritten? (get-in ctx [:env :var-declarations sym :root-may-change?])]
        (or (:type constant)
            (when (and (:node constant) (or (:literal? constant) (not rewritten?)))
              (initializer-type ctx sym constant))
            hinted-function
            (when (and collection-initializer (java-collection-hint? (:type hint))
                       (not (:guards-disabled? ctx)) (env/stable-var-initializer (:env ctx) sym))
              (with-java-return-facts (:env ctx) (initializer-type ctx sym collection-initializer) (:type hint)))
            (when (and regex-initializer (not rewritten?) (not (:guards-disabled? ctx)))
              (when-let [type (regex-initializer-type ctx sym regex-initializer)]
                (if-let [expected (:type hint)] (with-java-return-facts (:env ctx) type expected) type)))
            (:type hint)
            (when (and (not rewritten?) (not (:guards-disabled? ctx)))
              (or literal-root
                  (when (and collection-initializer (env/stable-var-initializer (:env ctx) sym))
                    (initializer-type ctx sym collection-initializer))
                  (when conversion-initializer (initializer-type ctx sym conversion-initializer)))))))))

(defn- why-of [ctx init ty]
  (cond
    (= :sym (:op init)) (get-in ctx [:why (:val init)])
    (and (= :list (:op init)) (= :kw (:op (first (:children init)))) (second (:children init))
         (t/nilable? (:env ctx) ty))
    (let [k (:val (first (:children init)))
          mty (quietly ctx (second (:children init)))]
      (when (= :opt (:status (lookup-key ctx mty k)))
        (str k " is optional in " (t/show (t/remove-nil (:env ctx) mty)))))
    (and (= :list (:op init)) (= :sym (:op (first (:children init)))) (t/nilable? (:env ctx) ty))
    (str (parse/unparse (first (:children init))) " returns " (t/show ty))))

(def ^:private compiler-tagged-fns '#{str subs name format})

(defn- source-constructor [env sym]
  (or (get-in env [:constructor-macros sym])
      (get-in env [:constructor-macros (get-in env [:var-imports sym])])))

(defn- dotted-constructor-symbol [sym]
  (when (simple-symbol? sym)
    (let [text (name sym)]
      (when (and (> (count text) 1) (str/ends-with? text ".") (not (str/starts-with? text ".")))
        (symbol (subs text 0 (dec (count text))))))))

(defn- proxy-parents [ctx node]
  (let [[parents arguments] (args-of node)]
    (when (and (= :vector (:op parents) (:op arguments)) (seq (:children parents)))
      (let [[primary & interfaces :as names] (mapv #(class-symbol-name ctx %) (:children parents))]
        (when (and primary (every? #(some-> ^Class (t/load-class %) .isInterface) interfaces))
          names)))))

(declare ^:private reify-result-type ^:private compiler-value-class)

(defn- compiler-knows?
  "Does the Clojure compiler know the class of this expression (so the call is not reflective)?"
  [ctx node]
  (boolean
   (or (env/tag-node node)
       (#{:str :num :bool} (:op node))
       (and (= :sym (:op node))
            (or (contains? (:hinted ctx) (:val node))
                (class-symbol-name ctx node)
                (compiler-static-field-class ctx (:val node))
                (compiler-var-class ctx (:val node))))
       (when (= :list (:op node))
         (let [h (first (:children node))]
           (when (= :sym (:op h))
             (let [n (name (:val h))]
               (or (and (nil? (namespace (:val h)))
                        (or (str/starts-with? n ".") (str/ends-with? n ".") (= "new" n)
                            (compiler-tagged-fns (:val h))))
                   (case (builtin-head ctx node)
                     proxy (proxy-parents ctx node)
                     reify (reify-result-type ctx node)
                     if (compiler-value-class ctx node)
                     nil)
                   (java-static? ctx (:val h))
                   (and (not (contains? (:locals ctx) (:val h)))
                        (let [full (:sym (resolve-var (assoc ctx :quiet true) (:val h) h))]
                          (or (:class (source-constructor (:env ctx) full))
                              (:hinted-function (env/unique-var-initializer (:env ctx) full))
                              (core/stdlib-tagged? full)
                              (get-in (:env ctx) [:vars full :tagged?]))))))))))))

(def ^:private array-constructors
  {'boolean-array "[Z" 'byte-array "[B" 'char-array "[C" 'short-array "[S"
   'int-array "[I" 'long-array "[J" 'float-array "[F" 'double-array "[D"
   'object-array "[Ljava.lang.Object;"})

(defn- clone-compiler-class [class-name]
  (when-let [^Class array (some-> class-name t/load-class)]
    (when-let [^Class component (.getComponentType array)]
      ;; RT.aclone has one Object[] overload for all reference arrays.
      (if (.isPrimitive component) class-name "[Ljava.lang.Object;"))))

(defn- compiler-constant-form? [ctx node]
  (if (seq (:meta node))
    false
    (case (:op node)
      (:kw :str :num :bool :char :nil :regex :quote) true
      (:vector :map :set)
      (let [children (map #(compiler-constant-form? ctx %) (:children node))]
        (cond (every? true? children) true
              (some false? children) false))
      :sym (when (plain-local ctx node) false)
      :list (when (= 'quote (:val (first (:children node)))) true)
      nil)))

(defn- compiler-vector-class [ctx node]
  (when (= :vector (:op node))
    (case (compiler-constant-form? ctx node)
      true "clojure.lang.APersistentVector"
      false "clojure.lang.IPersistentVector"
      nil)))

(defn- compiler-value-class [ctx node]
  (if-let [tag (env/tag-node node)]
    (env/hint-class (:file ctx) tag)
    (if (= :sym (:op node))
      (or (get-in ctx [:compiler-local-classes (:val node)])
          (when (class-symbol-name ctx node) "java.lang.Class")
          (compiler-static-field-class ctx (:val node))
          (compiler-var-class ctx (:val node)))
      (let [head (builtin-head ctx node)
            imports (get-in ctx [:file :imports])]
        (case head
          aclone (when (= 2 (count (:children node)))
                   (clone-compiler-class (compiler-value-class ctx (second (:children node)))))
          new (let [class-node (first (args-of node))]
                (when (= :sym (:op class-node))
                  (t/resolve-class imports (:val class-node))))
          if (let [[_ then else & extra] (args-of node)]
               (when (and else (empty? extra))
                 (let [then-class (compiler-value-class ctx then)]
                   (when (and then-class (= then-class (compiler-value-class ctx else)))
                     then-class))))
          (or (compiler-vector-class ctx node)
              (get array-constructors head)
              (when (= :list (:op node))
                (when-let [class-sym (dotted-constructor-symbol (:val (first (:children node))))]
                  (t/resolve-class imports class-sym)))))))))

(defn- local-callback [ctx node]
  {:ctx ctx :node node :bodies (fn-bodies node)
   :types (atom {}) :checked-branches (volatile! #{})})

(defn- callback-local-type [callback]
  (with-meta {:t :fn} {::deferred-callback callback}))

(defn- callback-scope [{:keys [ctx group-scope]}]
  (if group-scope @group-scope ctx))

(defn- local-transducer [ctx node]
  (when-not (env/tag-node node)
    (get-in ctx [:local-transducers (plain-local ctx node)])))

(defn- capture-transducer [ctx node pending]
  (or (local-transducer ctx node)
      (when (known-transducer-form? ctx node)
        (let [capture (dissoc ctx :pending-callbacks :pending-transducers)
              type (probe capture #(transducer-construction % node))
              transducer {:ctx capture :node node :type type :used? (volatile! false)}]
          (vswap! pending conj transducer)
          transducer))))

(defn- checked-call-success-context [ctx node]
  (let [env (:env ctx)
        summaries (:normal-guards env)]
    (if-let [{:keys [arity checks]}
             (when (and (seq summaries) (= :list (:op node))
                        (not (:guards-disabled? ctx))
                        (empty? (:directives node)) (not (env/tag-node node)))
               (let [operator (first (:children node))
                     sym (guard-symbol ctx operator)]
                 (when-let [summary (get summaries sym)]
                   (when (root-initialized? ctx sym (get-in env [:var-declarations sym :initializers]) operator)
                     summary))))]
      (let [args (args-of node)]
        (if (= arity (count args))
          (reduce (fn [ctx {:keys [index path plan branch]}]
                    (let [subject (reduce (fn [form key]
                                            {:op :list :children [{:op :kw :val key} form]})
                                          (nth args index) path)
                          parts (refine-path ctx subject
                                             #(mapv (fn [ty] (when-not (= t/never ty) ty))
                                                    (guards/split (:env ctx) plan %)))]
                      (or (get parts branch) ctx)))
                  ctx checks)
          ctx))
      ctx)))

(defn- call-success-context [ctx node]
  (-> ctx (objects-success-context node) (checked-call-success-context node)))

(defn- bind-pairs [ctx bindings & [on-init]]
  (reduce (fn [ctx [p init]]
            (let [sym (when (= :sym (:op p)) (:val p))
                  pending (:pending-callbacks ctx)
                  defer? (and sym pending (not (env/tag-node p)) (not (env/tag-node init))
                              (empty? (:directives init)))
                  callback (when defer?
                             (or (deferred-callback ctx init)
                                 (when (inline-callback? ctx init)
                                   (let [callback (local-callback (dissoc ctx :pending-callbacks) init)]
                                     (vswap! pending conj callback)
                                     callback))))
                  transducer (when (and defer? (not callback) (:pending-transducers ctx))
                               (capture-transducer ctx init (:pending-transducers ctx)))
                  ty (cond
                       callback (callback-local-type callback)
                       transducer (record! ctx init (:type transducer))
                       :else (let [inferred (infer ctx init)]
                               (cond-> (dissoc inferred :fresh)
                                 (and (= :map (:t inferred)) (:fresh inferred) (not (:record inferred)))
                                 (assoc :plain-map? true))))
                  _ (when on-init (on-init ctx p init ty))
                  why (why-of ctx init ty)
                  captured (when (and sym (not (env/tag-node p))) (condition-capture ctx init))
                  compiler-class (when (and sym (not (env/tag-node p))) (compiler-value-class ctx init))
                  next-ctx (cond-> (note-binding-stop ctx ty) (not= t/never ty) (call-success-context init))
                  ctx' (bind-pattern next-ctx p ty why (stable-path ctx init))]
              (when-not callback (record! ctx p (get-in ctx' [:locals (:val p)] ty)))
              (cond-> ctx'
                (and transducer (not= t/never ty)) (assoc-in [:local-transducers sym] transducer)
                captured (assoc-in [:conditions sym] captured)
                compiler-class (assoc-in [:compiler-local-classes sym] compiler-class)
                (and sym (compiler-knows? ctx init)) (update :hinted (fnil conj #{}) sym))))
          ctx (partition 2 (:children bindings))))

(defn- non-seqable-input? [member]
  (case (:t member)
    :lit (not (seqable? (:val member)))
    :prim (contains? #{:boolean :double :keyword :symbol :uuid} (:name member))
    :class (when-let [^Class cls (t/load-class (:name member))]
             (and (Modifier/isFinal (.getModifiers cls)) (not (t/sub? {} member t/seqable-type))))
    false))

(defn- comprehension-stop [lower]
  (reduced {:lower 0 :upper 0 :no-normal-exit? (pos? lower)}))

(defn- comprehension-element [ctx member]
  (let [items (:items member)]
    (if (and (seq items) (<= (count items) 16)
             (every? #(and (= :lit (:t %)) (ident? (:val %))) items))
      (apply t/union items)
      (elem-type ctx member))))

(defn- bind-seq-pairs [ctx head bindings & [eager?]]
  (reduce (fn [{:keys [ctx lower upper assumption] :as state} [p init]]
            (if (= :kw (:op p))
              (case (:val p)
                :let (let [bound (bind-pairs ctx init)]
                       (if (and eager? (::binding-stop bound))
                         (comprehension-stop lower)
                         (assoc state :ctx bound)))
                (:when :while) (let [[yes no] (condition-contexts ctx init)]
                                 (cond
                                   yes (cond-> (assoc state :ctx yes) no (assoc :lower 0))
                                   (and eager? (nil? no)) (comprehension-stop lower)
                                   :else (reduced nil)))
                state)
              (let [source (eff ctx (infer ctx init))
                    {compatible false incompatible true} (group-by #(boolean (non-seqable-input? %))
                                                                    (t/members (:env ctx) source))
                    _ (when-let [bad (first incompatible)]
                        (report! ctx init "TSP2345" (str head " cannot sequence " (t/show bad))))
                    entries (apply t/union (map #(or (map-entry-sequence %) %) compatible))
                    {lo :lower hi :upper element :element} (sequence-summary ctx entries comprehension-element)]
                (if (and eager? (= t/never source))
                  (comprehension-stop lower)
                  {:ctx (bind-pattern ctx p (t/with-assumption element (t/assumption source)))
                   :lower (*' lower lo)
                   :upper (cond
                            (or (= 0 upper) (= 0 hi)) 0
                            (and upper hi) (*' upper hi))
                   :assumption (or assumption (t/assumption source))}))))
          {:ctx ctx :lower 1 :upper 1}
          (partition 2 (:children bindings))))

(defn- conditional-function [ctx form]
  (get-in ctx [:env :conditional-functions [(get-in ctx [:file :file]) (:pos form)]]))

(defn- body-initializers [ctx form]
  (case (builtin-head ctx form)
    (def defonce) (when-let [name (env/initialized-var (:file ctx) form)] [name])
    (defn defn-) (when-let [name (:sym (conditional-function ctx form))] [name])
    do (mapcat #(body-initializers ctx %) (args-of form))
    time (let [[expr & more] (args-of form)]
           (when (and expr (empty? more)) (body-initializers ctx expr)))
    clojure.test/with-test (when-let [definition (first (args-of form))]
                             (body-initializers ctx definition))
    nil))

(defn- form-continuation [ctx node]
  (let [[tracked continuation] (::form-continuation ctx)]
    (when (identical? node tracked)
      continuation)))

(defn infer-body
  ([ctx forms] (infer-body ctx forms nil))
  ([ctx forms expected] (infer-body ctx forms expected nil))
  ([ctx forms expected after]
   (loop [[form & more] forms, ctx ctx, result t/nil-t]
     (if form
       (let [reachable? (not= :never (:t result))
             continuation (when (and reachable? (or after (seq more))
                                     (let [head (builtin-head ctx form)]
                                       (or (#{'do 'if 'if-not 'when 'when-not 'if-let 'when-let 'if-some 'when-some 'when-first} head)
                                           (and (= 'assert head) (= :enabled (get-in ctx [:opts :assert-mode]))))))
                            (volatile! nil))
             analysis (cond-> ctx
                        (not reachable?) (dissoc :recur-target)
                        continuation (assoc ::form-continuation [form continuation]))
             ;; Keep diagnostics for later forms without adding dead loop edges.
             inferred (infer-with-expected analysis form (when-not (seq more) expected))
             result (if reachable? inferred result)
             ctx (if-let [surviving (some-> continuation deref)]
                   (cond-> (dissoc surviving ::form-continuation)
                     (::form-continuation ctx) (assoc ::form-continuation (::form-continuation ctx)))
                   ctx)
             ctx (if (and reachable? (or after (seq more)) (not= t/never inferred))
                   (call-success-context ctx form)
                   ctx)
             initialized (when (not= :never (:t result))
                           (seq (body-initializers ctx form)))]
         (recur more (cond-> ctx initialized (update :initialized-vars (fnil into #{}) initialized)) result))
       (do
         (when (and after (not= :never (:t result)))
           (vreset! after ctx))
         result)))))

(defn- infer-bound-body [ctx forms expected]
  (let [stopped (::binding-stop ctx)
        analysis (cond-> (dissoc ctx ::binding-stop)
                   stopped (dissoc :recur-target))
        result (infer-body analysis forms expected)]
    (or stopped result)))

(defn- fn-bodies [node]
  (if (= :fn-lit (:op node))
    (when-let [params (parse/reader-fn-parameters node)]
      [(assoc params :body [{:op :list :children (:children node) :pos (:pos node) :synthetic true}]
                     :reader? true)])
    (let [more (rest (:children node))
          more (if (= :sym (:op (first more))) (rest more) more)
          bodies (if (= :vector (:op (first more))) [more]
                     (for [l more :when (= :list (:op l))] (:children l)))]
      (mapv (fn [[params & body]] (assoc (env/split-params params) :params params :body body)) bodies))))

(declare ^:private check-return!)

(defn- infer-fn-branch [ctx {:keys [params fixed rest body reader?]} contracts]
  (binding-syntax! ctx params true)
  (check-primitive-arity! ctx params fixed rest)
  (check-tag-resolution! ctx params :return)
  (let [env (:env ctx)
        file (:file ctx)
        kwargs (when (= :map (:op rest)) (env/pattern-type env file rest))
        ptypes (mapv (fn [i p]
                       (if (seq contracts)
                         (apply t/union (map #(nth (:params %) i) contracts))
                         (env/pattern-type env file p)))
                     (range) fixed)
        c (reduce (fn [c [i p ty]]
                    (let [bound (cond-> (dissoc (bind-pattern (assoc c ::declared-hint? (empty? contracts)) p ty)
                                                ::declared-hint?)
                                  (and (seq contracts) (= :sym (:op p)))
                                  (assoc-in [:contextual-params (:val p)] {:source :callback :parameter (inc i) :type ty}))]
                      (when (seq contracts)
                        (record! bound p (get-in bound [:locals (:val p)] ty)))
                      bound))
                  (dissoc ctx ::binding-stop) (map vector (range) fixed ptypes))
        c (cond-> c (and reader? (seq ptypes)) (bind '% (first ptypes)))
        rest-of (when (and rest (not kwargs))
                  (if (seq contracts)
                    (apply t/union (mapcat #(concat (drop (count fixed) (:params %))
                                                   (when-let [r (:rest %)] [r])) contracts))
                    t/unknown))
        tail {:t :coll :kind :seq :of rest-of :min-count 1}
        c (if rest
            (bind-pattern c rest (cond kwargs kwargs
                                       (= t/never rest-of) t/nil-t
                                       (or (empty? contracts)
                                           (some #(= (count fixed) (t/arity-minimum %)) contracts))
                                       (t/union tail t/nil-t)
                                       :else tail))
            c)
        return-hint (env/hint-type file params)
        expected-result (or return-hint
                            (when (seq contracts)
                              (callback-signature ctx (apply t/union (map :ret contracts)))))
        {:keys [forms pre tests]} (env/function-conditions params body)
        facts (when (seq tests)
                (env/pre-facts env (assoc file :locals (set (keys (:locals ctx)))) params body))
        c (check-body-preconditions c params pre facts tests)
        c (assoc c :recur-target {:arity (+ (count fixed) (if rest 1 0))})
        result (infer-bound-body c forms expected-result)]
    (when return-hint
      (coverage/hint! ctx (env/tag-node params) :declared :return result return-hint)
      (when-let [result-node (last forms)]
        (check-return! c result-node result return-hint)))
    (cond-> {:params (if (seq contracts)
                       (mapv #(or (env/hint-type file %1) %2) fixed ptypes)
                       ptypes)
             :rest rest-of
             :ret (or return-hint (if (seq contracts) (eff ctx result) result))}
      kwargs (assoc :kwargs kwargs))))

(defn- callback-branch-shape [ctx {:keys [params fixed rest]}]
  (let [{:keys [env file]} ctx
        kwargs? (= :map (:op rest))]
    (cond-> {:params (mapv #(env/pattern-type env file %) fixed)
             :ret (or (env/hint-type file params) t/unknown)}
      kwargs? (assoc :kwargs (env/pattern-type env file rest))
      (and rest (not kwargs?)) (assoc :rest t/unknown))))

(defn- recursive-callback-type [ctx bodies positional? expected]
  (let [shape (with-meta {:t :fn :arities (mapv #(callback-branch-shape ctx %) bodies)}
                {::t/dispatch positional?})]
    ;; The callback's caller supplies types for its own calls. Recursion can
    ;; also use other arities implemented by the function.
    (if expected (vary-meta expected assoc ::recursive-callback-shape shape) shape)))

(defn- infer-callback [ctx node expected & [{:keys [bodies checked-branches finishing?]}]]
  (let [bodies (or bodies (fn-bodies node))
        shapes (mapv (fn [i {:keys [fixed rest]}]
                       {:i i :params (vec (repeat (count fixed) t/unknown)) :rest (when rest t/unknown)})
                     (range) bodies)
        positional? (not-any? #(= :map (:op (:rest %))) bodies)
        targets (:arities expected)
        plans (when positional? (mapv #(t/dispatch-plan shapes %) targets))
        contracts (group-by (comp :i first) (mapcat identity plans))
        branch-selected? (cond
                           finishing? (complement @checked-branches)
                           (and checked-branches expected positional?) contracts
                           :else (constantly true))
        name-node (second (:children node))
        name (when (and (= :list (:op node)) (= :sym (:op name-node))) (:val name-node))
        self-type (when name (recursive-callback-type ctx bodies positional? expected))
        siblings (when (and name positional? (> (count bodies) 1)) (volatile! #{}))
        ;; Bound repeated exploration of different arities even on an acyclic path.
        budget (when siblings (volatile! 64))
        ctx (dissoc ctx :recur-target :load-time?)]
    (letfn [(check-branch [analysis i contracts active]
              (when (and checked-branches (not (:quiet analysis)))
                (vswap! checked-branches conj i))
              (infer-fn-branch
               (if self-type
                 (bind analysis name
                       (cond-> self-type
                         siblings (vary-meta assoc ::contextual-self-call (partial check-sibling (conj active i)))))
                 analysis)
               (nth bodies i) contracts))
            (check-sibling [active caller arg-types]
              (when-let [{:keys [i]} (t/dispatch-arity shapes (count arg-types))]
                (when (and (not (contains? active i)) (pos? @budget))
                  (vswap! budget dec)
                  (when (or (:quiet ctx) (not (:quiet caller)))
                    (vswap! siblings conj i))
                  (let [analysis (cond-> ctx (:quiet caller) (assoc :quiet true))
                        arity (check-branch analysis i (:arities (direct-callback-context arg-types)) active)]
                    {:t :fn :arities [arity]}))))]
      (let [indices (range (count bodies))
            ;; Analyze the external entry arities before deciding which siblings
            ;; still need an ordinary check.
            contextual (when siblings
                         (into {} (for [i indices :when (and (branch-selected? i) (contains? contracts i))]
                                    [i (check-branch ctx i (map second (get contracts i)) #{})])))
            arities (mapv (fn [i]
                            (or (get contextual i)
                                (if (and (branch-selected? i)
                                         (not (and siblings (or expected finishing?) (contains? @siblings i))))
                                  (check-branch ctx i (map second (get contracts i)) #{})
                                  (callback-branch-shape ctx (nth bodies i)))))
                          indices)
            ft (with-meta {:t :fn :arities arities} {::t/dispatch positional? ::t/native-closure true})]
        (cond-> ft
          (and positional? (= 1 (count targets) (count shapes)) (nil? (first plans)) (not (:rest (first targets))))
          (vary-meta assoc ::callback-arity-error
                     [(count (:params (first targets))) (count (:params (first shapes)))]))))))

(defn- infer-fn [ctx node arg-types]
  (infer-callback ctx node (when arg-types (direct-callback-context (vec arg-types) false))))

(defn- same-type-metadata? [a b]
  ;; Structural equality of the types has already been established by the lookup.
  (or (identical? a b)
      (and (= (meta a) (meta b))
           (cond
             (map? a) (every? (fn [[k v]] (same-type-metadata? v (get b k))) a)
             (sequential? a) (every? true? (map same-type-metadata? a b))
             :else true))))

(defn- callback-analysis-context [ctx callback]
  (cond-> (callback-scope callback) (:quiet ctx) (assoc :quiet true)))

(defn- infer-deferred-callback [analysis {:keys [node active?] :as callback} expected]
  (if active?
    (do (vreset! active? true)
        (try
          (infer-callback analysis node expected callback)
          (finally (vreset! active? false))))
    (infer-callback analysis node expected callback)))

(defn- force-callback [ctx {:keys [node types active? bodies] :as callback} expected]
  (let [cached @types
        entry (get cached expected)]
    (cond
      (and entry (same-type-metadata? expected (:expected entry)))
      (do (when-let [escapes (seq (:escapes entry))]
            (swap! *trust* (fn [trust] (reduce #(update %1 %2 inc) trust escapes))))
          (:type entry))

      (and active? @active?)
      (recursive-callback-type (callback-scope callback) bodies
                               (not-any? #(= :map (:op (:rest %))) bodies) nil)

      :else
      (let [quiet? (:quiet ctx)
            analysis (callback-analysis-context ctx callback)
            before @*trust*
            ty (record! analysis node (infer-deferred-callback analysis callback expected))]
        (when-not quiet?
          (let [after @*trust*
                escapes (when-not (identical? before after)
                          (filterv #(> (get after % 0) (get before % 0)) [:cast :any]))]
            ;; t/satisfies must see the same evidence on a cache hit.
            (swap! types assoc expected {:expected expected :type ty :escapes escapes})))
        ty))))

(defn- finish-callback! [ctx {:keys [bodies types checked-branches] :as callback}]
  (when (< (count @checked-branches) (count bodies))
    (if (empty? @types)
      (force-callback ctx callback nil)
      (infer-deferred-callback (callback-analysis-context ctx callback)
                               (assoc callback :finishing? true) nil))))

(defn- return-type-without-arity [{:keys [t arities ret]}]
  (when (and (= :fn t) (empty? arities) ret (not= :unknown (:t ret)))
    ret))

(defn- apply-type
  "Result of calling a function type with these argument types; mismatches are reported at `at`."
  [ctx ftype arg-types at label & [require-match?]]
  (if (= :all (:t ftype))
    (call-generic ctx at label ftype nil arg-types)
    (if-let [fits (seq (matching-arities ftype (count arg-types)))]
    (let [bad (fn [ar] (first (for [[a p] (map vector arg-types (concat (:params ar) (repeat (:rest ar))))
                                    :when (and p (not (t/sub? (:env ctx) (eff ctx a) p)))]
                                [a p])))
          env (:env ctx)
          vague? (some #(#{:unknown :any} (:t (t/resolve-t env %))) arg-types)
          ok (remove bad fits)
          bad-non-nil (fn [ar] (first (for [[a p] (map vector arg-types (concat (:params ar) (repeat (:rest ar))))
                                            :when (and p (not (t/sub? env (t/remove-nil env (eff ctx a)) p)))]
                                        a)))
          nil-ok (remove bad-non-nil fits)
          ar (or (if vague? (last ok) (first ok)) (first nil-ok) (last fits))]
      (or (when-not (seq ok) (split-unary-overload ctx at ftype fits (repeat at) arg-types))
          (do
            (when-let [[a p] (bad ar)]
              (if (seq nil-ok)
                (report! ctx at "TSP2531" (str label " takes " (show-ref ctx p) ", but may get nil: " (show-ref ctx a)))
                (let [result (t/sub-result env (eff ctx a) p)]
                  (if (= :inconclusive (:status result))
                    (let [[code msg extra] (incomplete-problem ctx a p result)]
                      (apply report! ctx at code msg (mapcat identity extra)))
                    (report! ctx at "TSP2345" (str label " takes " (show-ref ctx p) ", but gets " (show-ref ctx a)))))))
            (let [multiple? (and (::t/written-overloads (meta ftype)) (next ok))
                  result (cond
                           multiple? (written-overload-result ctx at ok arg-types vague?)
                           (and vague? (next (distinct (map :ret ok)))) t/unknown
                           (seq ok) (or (specialize-call-return ctx at ar arg-types) t/unknown)
                           require-match? t/unknown
                           :else (:ret ar))]
              (if (and (never-type? env result)
                       (or (empty? ok)
                           (not-every? #(call-arguments-proved? ctx % at (repeat at) arg-types)
                                       (if multiple? ok [ar]))))
                (t/unknown-from :unproved-never)
                result)))))
    (if (seq (:arities ftype))
      (do (report! ctx at "TSP2554" (str label " is called with " (count arg-types) " argument(s)")) t/unknown)
      (or (return-type-without-arity ftype) t/unknown)))))

(defn- positional-callback-index [ctx node]
  (when (and (= :sym (:op node))
             (empty? (:directives node)) (not (env/tag-node node))
             (not (:guards-disabled? ctx)))
    (let [core-var (get '{first clojure.core/first second clojure.core/second}
                        (t/core-name (:file ctx) (:val node)))]
      (when (and core-var (= core-var (guard-symbol ctx node)))
        (if (= 'clojure.core/first core-var) 0 1)))))

(defn- checked-sequence-position [ctx node label input index]
  (let [input (eff ctx input)]
    (if-let [bad (unsupported-sequence-member ctx input)]
      (report! ctx node "TSP2345" (str label " cannot read a position from " (t/show bad)))
      (if (= t/never input) t/never (sequence-position-type ctx input index)))))

(defn- entry-callback-index [ctx node]
  (when (and (= :sym (:op node))
             (empty? (:directives node)) (not (env/tag-node node)))
    (let [head (t/core-name (:file ctx) (:val node))]
      (when (and (#{'key 'val} head)
                 (= (symbol "clojure.core" (name head)) (guard-symbol ctx node)))
        (if (= 'key head) 0 1)))))

(defn- checked-entry-position [ctx node label input index]
  (let [env (:env ctx)
        input (eff ctx input)
        members (t/members env input)
        expected (t/class-type "java.util.Map$Entry")
        vector-literal? (and (= :vector (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
        bad (some (fn [member]
                    (let [possible-entry? (or (and (= :prim (:t member)) (#{:vector :coll} (:name member)))
                                              (and (= :coll (:t member)) (#{nil :vector} (:kind member))
                                                   (not (:jvm-class member))))]
                      (when (and (not (#{:nil :never} (:t member)))
                                 (not (:map-entry? member))
                                 (or vector-literal? (not possible-entry?))
                                 (= :mismatch (:status (t/sub-result env member expected))))
                        member)))
                  members)]
    (cond
      (= t/never input) t/never
      bad (do (report! ctx node "TSP2345" (str label " expects a Map.Entry, got " (t/show bad))) t/unknown)
      (t/nilable? env input)
      (do (report! ctx node "TSP2531" (str label " may receive a nil Map.Entry")) t/unknown)
      (every? #(or (:map-entry? %) (:java-entry-fields %) (:java-entry-items %)) members)
      (positional-type ctx input index (map entry-positions members))
      :else t/unknown)))

(defn- entry-access [ctx node label index]
  (let [[arg :as args] (args-of node)
        inputs (mapv #(infer ctx %) args)]
    (if (= 1 (count inputs))
      (checked-entry-position ctx arg label (first inputs) index)
      (do (report! ctx node "TSP2554" (str label " expects one argument")) t/unknown))))

(defn- noncallable-scalar? [ty]
  (case (:t ty)
    :nil true
    :lit (not (ifn? (:val ty)))
    :prim (contains? #{:string :int :double :boolean} (:name ty))
    :union (every? noncallable-scalar? (:types ty))
    false))

(defn- refine-unary-result [ctx input fallback refine]
  (t/with-assumption
   (apply t/union
          (map #(if (= t/never %) t/never (or (refine %) fallback))
               (t/members (:env ctx) (eff ctx input))))
   (t/assumption input)))

(defn- namespace-member-result [member]
  (when-some [qualified? (t/name-qualification member)]
    (cond
      (not qualified?) t/nil-t
      (= :lit (:t member)) (t/lit (namespace (:val member)))
      :else (t/prim :string))))

(defn- fixed-int-result [member]
  (let [[yes no] (guards/fixed-integer-parts member)]
    (cond
      (= t/never yes) (t/lit false)
      (= t/never no) (t/lit true))))

(defn- parsed-string-member [parse result-type member]
  (when (and (= :lit (:t member)) (string? (:val member)))
    (if-some [value (parse (:val member))]
      (result-type value)
      t/nil-t)))

(defn- parsed-double-type [value]
  (if (Double/isNaN (double value)) (t/prim :double) (t/lit value)))

(def ^:private unary-callback-refiners
  {'namespace namespace-member-result
   'int? fixed-int-result
   'identity identity
   'parse-long (partial parsed-string-member parse-long t/lit)
   'parse-double (partial parsed-string-member parse-double parsed-double-type)
   'parse-boolean (partial parsed-string-member parse-boolean t/lit)
   'parse-uuid (partial parsed-string-member parse-uuid (constantly (t/prim :uuid)))})

(defn- core-callback-head [ctx node supported]
  (when (= :sym (:op node))
    (let [head (t/core-name (:file ctx) (:val node))]
      (when (and (supported head) (empty? (:directives node)) (not (env/tag-node node))
                 (= (symbol "clojure.core" (name head)) (guard-symbol ctx node)))
        head))))

(defn- core-callback-refiner [ctx node]
  (some-> (core-callback-head ctx node unary-callback-refiners) unary-callback-refiners))

(defn- refine-callback-result [ctx node inputs result]
  (if-let [refine (when (= 1 (count inputs)) (core-callback-refiner ctx node))]
    (refine-unary-result ctx (first inputs) result refine)
    result))

(defn- assoc-callback-result [ctx node inputs]
  (when (core-callback-head ctx node #{'assoc})
    (assoc-call ctx node (parse/unparse node) (repeat (count inputs) node) inputs)))

(defn apply-fn-node [ctx fnode arg-types & [require-match?]]
  (case (:op fnode)
    :kw (read-key ctx (first arg-types) (:val fnode) fnode)
    :set (t/union (first arg-types) t/nil-t)
    (let [ty (if (callback-node? ctx fnode)
               (infer ctx fnode (direct-callback-context arg-types false))
               (infer ctx fnode))
          ty (if (= :ref (:t ty)) (t/resolve-t (:env ctx) ty) ty)
          ty (contextual-call-target ctx ty arg-types)
          index (positional-callback-index ctx fnode)
          entry-index (when-not index (entry-callback-index ctx fnode))]
      (cond
        (some? index)
        (let [label (:val fnode)]
          (if (= 1 (count arg-types))
            (or (checked-sequence-position ctx fnode label (first arg-types) index) t/unknown)
            (do (report! ctx fnode "TSP2554" (str label " expects one argument")) t/unknown)))

        (some? entry-index)
        (let [label (:val fnode)]
          (if (= 1 (count arg-types))
            (checked-entry-position ctx fnode label (first arg-types) entry-index)
            (do (report! ctx fnode "TSP2554" (str label " expects one argument")) t/unknown)))

        (and (noncallable-scalar? ty) (not-any? #{t/never} arg-types))
        (do (report! ctx fnode "TSP2345" (str "callback expects a callable value, got " (t/show ty)))
            t/unknown)

        :else
        (let [label (parse/unparse fnode)
              result (or (assoc-callback-result ctx fnode arg-types)
                         (callable-data-result ctx fnode fnode label ty
                                               (repeat (count arg-types) fnode) arg-types)
                         (apply-type ctx ty arg-types fnode label require-match?))]
          (refine-callback-result ctx fnode arg-types result))))))

(defn- function-shape [ctx ty]
  (let [ty (t/resolve-t (:env ctx) (eff ctx ty))]
    (when (and (= :fn (:t ty)) (seq (:arities ty)) (not-any? :kwargs (:arities ty)))
      ty)))

(defn- unchecked-hof! [ctx node label reason]
  (report! ctx node "TSP210-01" (str label " (" (name reason) ")")
           :severity (if (:strict (:opts ctx)) :error :warning)
           :reasons #{reason}))

(defn- record-member? [env member]
  (or (:record member) (source-record-member? env member)))

(defn- noncallable-record [env members]
  (some #(when (and (record-member? env %) (not (t/sub? env % (t/class-type "clojure.lang.IFn")))) %)
        members))

(defn- report-record-call! [ctx node record]
  (report! ctx node "TSP2345"
           (str "record " (or (get-in record [:record :class]) (:name record))
                " cannot be called as a function")))

(defn- check-composable! [ctx node ty label]
  (let [env (:env ctx)
        ty (t/resolve-t env ty)]
    (if-let [record (noncallable-record env (t/members env ty))]
      (report-record-call! ctx node record)
      (if (or (= :nil (:t ty))
              (#{:string :int :double :number :boolean} (:name (if (= :lit (:t ty)) (t/lit-prim (:val ty)) ty))))
        (report! ctx node "TSP2345" (str label " expects a function, got " (t/show ty)))
        (unchecked-hof! ctx node (str label ": function signature not checked")
                        (if (= :unknown (:t ty)) :unknown :unsupported-function))))))

(defn- disjoint-scalars? [env a b]
  (let [scalar (fn [ty]
                 (case (:t ty)
                   :nil :nil
                   :lit (:name (t/lit-prim (:val ty)))
                   :prim (:name ty)
                   nil))
        domains #{:nil :string :keyword :symbol :boolean :number :int :double}
        numeric #{:number :int :double}]
    (every? (fn [b]
              (let [left (scalar a) right (scalar b)]
                (or (and (= :lit (:t a) (:t b)) (not= (:val a) (:val b)))
                    (and (domains left) (domains right) (not= left right)
                         (not (and (numeric left) (numeric right)))))))
            (t/members env b))))

(defn- comp-member [ctx stage fits input]
  ;; Earlier overloads may apply to part of a broad input. Keep their results
  ;; until an overload covers the entire input, without assuming disjoint maps.
  (let [env (:env ctx)
        param #(or (first (:params %)) (:rest %))]
    (loop [[a & more] fits returns [] unchecked #{}]
      (cond
        (= :never (:t input)) {:type t/never}
        (nil? a) {:reasons unchecked}
        :else
        (let [expected (param a)
              result (t/sub-result env input expected)]
          (if (= :proved (:status result))
            (if (= :any (:t input))
              {:type (apply t/union (map :ret fits))}
              (if-let [ret (specialize-call-return ctx stage a [input])]
                {:type (apply t/union (conj returns ret))}
                {:reported? true}))
            (recur more
                   (cond-> returns (not (disjoint-scalars? env input expected)) (conj (:ret a)))
                   (into unchecked (:reasons result)))))))))

(defn- report-comp-arity! [ctx stage]
  (report! ctx stage "TSP2554" "comp: every function except the rightmost must accept one argument"))

(defn- comp-link [ctx stage ftype input]
  (if-let [fits (seq (matching-arities ftype 1))]
    (let [input (eff ctx input)
          parts (mapv #(comp-member ctx stage fits %) (t/members (:env ctx) input))]
      (if-let [failure (first (remove :type parts))]
        (when-not (:reported? failure)
          (if-let [reason (first (sort (:reasons failure)))]
            (unchecked-hof! ctx stage "comp: input compatibility not checked" reason)
            (report! ctx stage "TSP2345"
                     (str "comp: " (show-ref ctx input) " is not accepted by " (t/show ftype)))))
        (apply t/union (map :type parts))))
    (report-comp-arity! ctx stage)))

(defn- literal-set-members [node]
  (when (and (= :set (:op node)) (empty? (:directives node)) (not (env/tag-node node))
             (every? literal-node? (:children node)))
    (mapv :val (:children node))))

(defn- set-call-result [ctx values input & [not-found]]
  (let [env (:env ctx)
        not-found (or not-found t/nil-t)
        by-value (zipmap values (map literal-type values))]
    (t/with-assumption
     (apply t/union
            (for [member (mapcat expand-boolean (t/members env (eff ctx input)))]
              (case (:t member)
                :never t/never
                (:nil :lit) (get by-value (:val member) not-found)
                (apply t/union not-found
                       (remove #(disjoint-scalars? env member %) (vals by-value))))))
     (t/assumption input))))

(defn- typed-set-call-result [ctx ty input & [not-found]]
  (if (= t/never input)
    t/never
    (let [env (:env ctx)
          inputs (t/members env (eff ctx input))]
      (t/with-assumption
       (apply t/union (or not-found t/nil-t)
              (remove (fn [stored] (every? #(disjoint-scalars? env % stored) inputs))
                      (t/members env (or (:of ty) t/unknown))))
       (or (t/assumption ty) (t/assumption input))))))

(defn- composition-projection [ctx node ty]
  (let [index (positional-callback-index ctx node)
        values (literal-set-members node)]
    (cond
      values {:kind :set :values values}
      (or (and (= :coll (:t ty)) (= :set (:kind ty))) (= (t/prim :set) (t/strip ty)))
      {:kind :typed-set :type ty}
      (and (= :lit (:t ty)) (keyword? (:val ty))) {:kind :key :key (:val ty)}
      (some? index) {:kind :position :index index :label (parse/unparse node)})))

(defn- composition-stage [ctx node ty]
  (let [ty (t/resolve-t (:env ctx) (eff ctx ty))]
    (or (composition-projection ctx node ty)
        (when-let [result (return-type-without-arity ty)]
          {:kind :return-only :type result})
        (if (= :all (:t ty))
          {:kind :generic :type ty :label (parse/unparse node)}
          (if-let [shape (function-shape ctx ty)]
            {:kind :function :type shape}
            (check-composable! ctx node ty "comp"))))))

(defn- composition-step [ctx node {:keys [kind values key index label type]} input default]
  (case kind
    :set (set-call-result ctx values input)
    :typed-set (typed-set-call-result ctx type input)
    :key (read-key ctx (eff ctx input) key node (or default t/nil-t) nil)
    :position (checked-sequence-position ctx node (str "comp: " label) input index)
    :return-only (if (= t/never input) t/never (t/with-assumption type (t/assumption input)))
    :generic (if (= t/never input)
               t/never
               (let [ret (call-generic ctx node (str "comp: " label) type nil [input])]
                 (when-not (:generic-failure ret) ret)))
    :function (comp-link ctx node type input)))

(defn- run-composition
  ([ctx node steps input] (run-composition ctx node steps input nil))
  ([ctx node steps input default]
   (loop [[step & more] steps, ty input, default default]
     (if (and step ty)
       (recur more (composition-step ctx node step ty default) nil)
       ty))))

(def ^:private positional-composition-input
  (t/union t/seqable-type (t/prim :coll)))

(defn- composition-entry [projection]
  (when-let [params (case (:kind projection)
                     :position [[positional-composition-input]]
                     :key [[t/any] [t/any t/any]]
                     (:set :typed-set) [[t/any]]
                     nil)]
    {:t :fn :arities (mapv #(hash-map :params % :ret t/unknown :composition [projection]) params)}))

(defn- unary-composition-stage? [{:keys [kind type]}]
  (case kind
    :function (seq (matching-arities type 1))
    :generic (seq (matching-arities (:body type) 1))
    true))

(defn- compose-shape [ctx inner stage]
  (let [arities (:arities inner)
        result (when (empty? arities) (:ret inner))
        deferred? (some #(or (:composition %) (:deferred-call %)) arities)
        expected (when (and inner (not deferred?) (callback-node? ctx stage))
                   {:t :fn :arities [{:params [(if result (eff ctx result)
                                                  (apply t/union (map (comp #(eff ctx %) :ret) arities)))]
                                      :ret t/unknown}]})
        ty (if expected (infer ctx stage expected) (infer ctx stage))]
    (when inner
      (when-let [step (composition-stage ctx stage ty)]
        (cond
          (and deferred? (not (unary-composition-stage? step))) (report-comp-arity! ctx stage)
          result (when-let [ret (composition-step ctx stage step result nil)] (assoc inner :ret ret))
          :else
          (let [arities (mapv (fn [arity]
                                (if (or (:composition arity) (:deferred-call arity))
                                  (update arity :composition (fnil conj []) step)
                                  (when-let [ret (composition-step ctx stage step (:ret arity) nil)]
                                    (assoc (dissoc arity :map-edits ::arithmetic-operator) :ret ret))))
                              arities)]
            (when (every? some? arities) (assoc inner :arities arities))))))))

(defn- compose-functions [ctx nodes]
  (let [[right & stages] (rseq nodes)
        ty (infer ctx right)
        resolved (t/resolve-t (:env ctx) (eff ctx ty))
        entry (composition-entry (composition-projection ctx right resolved))]
    (if-not (seq stages)
      (or entry ty)
      (let [generic? (= :all (:t resolved))
            shape (cond
                    entry entry
                    generic? (update (:body resolved) :arities
                                     #(mapv (fn [arity]
                                              (assoc arity :ret t/unknown :composition (or (:composition arity) [])))
                                            %))
                    :else (or (function-shape ctx resolved)
                              (when (return-type-without-arity resolved) resolved)
                              (check-composable! ctx right resolved "comp")))
            composed (reduce (partial compose-shape ctx) shape stages)]
        (if (and generic? composed)
          ;; Instantiation checks the original parameters and result first.
          ;; The public shape carries the later stages and any partial captures.
          (assoc resolved :body composed :partial-target (or (:partial-target resolved) resolved))
          composed)))))

(defn- partial-generic [ctx node ty args]
  (let [target (or (:partial-target ty) ty)
        captured (or (:captured-args ty) [])
        state (solver/instantiate target)
        [arity & overloads] (:arities (:type state))
        remaining (max 0 (- (count (:params arity)) (count captured)))]
    (cond
      (or (nil? arity) (seq overloads) (:kwargs arity))
      (do (run! #(infer ctx %) args)
          (unchecked-hof! ctx node "partial: multi-arity and generic keyword argument contracts not checked" :unsupported-function))

      (and (not (:rest arity)) (> (count args) remaining))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str "partial: no arity accepts " (count args) " captured argument(s)")))

      :else
      (let [entries (concat (map #(hash-map :type %) captured) (map #(hash-map :node %) args))
            [state types] (constrain-generic-arguments ctx state arity entries)
            issue (first (filter #(= :mismatch (:status %)) (:issues (solver/solve (:env ctx) state))))]
        (cond
          (some #{t/never} types) t/never
          issue (let [i (get-in issue [:origin :argument])
                      at (if (and (nat-int? i) (<= (count captured) i))
                           (or (nth args (- i (count captured)) nil) node)
                           node)]
                  (report! ctx at "TSP2345"
                           (str "partial: " (t/show (:left issue)) " is not assignable to " (t/show (:right issue)))))
          :else
          ;; Keep the original obligations until the remaining arguments arrive.
          ;; Captures are part of type identity so a union cannot discard them.
          (-> ty
              (assoc :partial-target target :captured-args types)
              (update-in [:body :arities 0 :params] #(vec (drop (count args) %)))))))))

(defn- partial-from-shape [ctx node shape args]
  (let [n (count args)
        fits (filterv #(or (:rest %) (<= n (count (:params %)))) (:arities shape))
        inputs (infer-call-arguments ctx node args fits)
        candidates (mapv (fn [arity] [arity (vec (arg-problems ctx arity args inputs node))]) fits)
        possible? (fn [[_ problems]] (every? #(= "TSP210-01" (first (second %))) problems))
        possible (filterv possible? candidates)
        incomplete (some (comp seq second) possible)
        rest-minimum (when (::t/dispatch (meta shape))
                       (some (fn [[a _]] (when (:rest a) (t/arity-minimum a))) possible))
        blocked (when rest-minimum
                  (into #{} (keep (fn [[a _]] (when-not (:rest a) (count (:params a)))))
                        (remove possible? candidates)))]
    (cond
      (empty? fits) (report! ctx node "TSP2554" (str "partial: no arity accepts " n " captured argument(s)"))
      (empty? possible)
      (doseq [[at [code message extra]] (second (apply min-key (comp count second) candidates))]
        (apply report! ctx at code message (mapcat identity extra)))
      (some #(> % rest-minimum) blocked)
      (unchecked-hof! ctx node "partial: residual dispatch not checked" :unsupported-function)
      :else
      (do
        (doseq [[at [code message extra]] incomplete]
          (apply report! ctx at code message (mapcat identity extra)))
        (assoc shape :arities
               (mapv (fn [[arity problems]]
                       ;; A rejected fixed branch at the variadic minimum still
                       ;; wins at runtime. The remaining rest arity starts above it.
                       (let [minimum (t/arity-minimum arity)
                             minimum (if (and (:rest arity) (contains? blocked minimum)) (inc minimum) minimum)
                             remaining (max 0 (- minimum (max n (count (:params arity)))))
                             residual (cond-> (-> arity
                                                  (update :params #(vec (drop n %)))
                                                  (dissoc :rest-min :map-edits :composition :captured-args))
                                        (pos? remaining) (assoc :rest-min remaining))
                             deferred? (or (:deferred-call arity)
                                           (and (:composition arity) (or (seq (:params residual)) (next possible))))]
                         (if (seq problems)
                           (assoc (select-keys residual [:params :rest :rest-min :kwargs :keyword-regex?])
                                  :ret t/unknown)
                           (cond-> residual
                             (or deferred? (::arithmetic-operator arity))
                             (assoc :captured-args (into (or (:captured-args arity) []) inputs))
                             (and deferred? (:composition arity)) (assoc :composition (:composition arity))
                             (and (not deferred?) (or (:map-edits arity) (:composition arity)))
                             (assoc :ret (or (specialize-call-return ctx node arity inputs) t/unknown))))))
                     possible))))))

(defn- partial-function [ctx node f args]
  (let [ty (t/resolve-t (:env ctx) (eff ctx (infer ctx f)))]
    (if (= :all (:t ty))
      (partial-generic ctx node ty args)
      (if-let [shape (function-shape ctx ty)]
        (partial-from-shape ctx node shape args)
        (if (return-type-without-arity ty)
          (if (some #{t/never} (mapv #(infer ctx %) args)) t/never ty)
          (do (run! #(infer ctx %) args)
              (check-composable! ctx f ty "partial")))))))

(defn- single-map [ctx ty]
  (let [ms (t/members (:env ctx) ty)]
    (when (and (= 1 (count ms)) (#{:map :map-of} (:t (first ms)))) (first ms))))

(defn- check-key-value!
  "Check a qualified key's Spec. Recover with the declaration after a definite mismatch."
  [ctx k vnode vtype]
  (if-let [{:keys [file pos schema-origins]} (when (qualified-keyword? k) (get-in (:env ctx) [:specs k]))]
    (let [actual (eff ctx vtype) expected (t/ref-t k)
          result (t/sub-result (:env ctx) actual expected)
          emit (fn [problem]
                 (let [[code message details] (annotate-schema-problem ctx expected problem)
                       details (cond-> details
                                 (and file pos (empty? schema-origins))
                                 (update :related (fnil conj []) {:file file :pos pos :message "key contract"}))]
                   (apply report! ctx vnode code message (mapcat identity details))))]
      (case (:status result)
        :inconclusive (emit (incomplete-problem ctx actual expected result))
        :mismatch (emit (or (nested-platform-problem ctx "TSP2322" actual expected result)
                            ["TSP2322" (str (t/show actual) " is not assignable to " (show-ref ctx expected))]))
        :proved nil)
      (if (= :mismatch (:status result)) expected vtype))
    vtype))

(defn- written-key-type [ctx k node vtype]
  (let [alternatives (if (= :union (:t vtype)) (:types vtype) [vtype])]
    (cond
      (and (qualified-keyword? k) (get-in ctx [:env :specs k]))
      (dissoc (check-key-value! ctx k node vtype) :fresh)
      (every? #(and (= :lit (:t %)) (keyword? (:val %))) alternatives)
      (dissoc vtype :fresh)
      :else (widen vtype))))

;; ---- Java interop ----

(defn- source-member-class [env member]
  (or (get-in member [:record :class])
      (when (and (= :class (:t member)) (contains? (:source-class-names env) (:name member)))
        (:name member))))

(defn- class-of [ctx ty]
  (let [env (:env ctx)
        [member & alternatives] (remove #(= :nil (:t %)) (t/read-members env ty))
        nominal (fn [member]
                  (or (source-member-class env member)
                      (when (= :class (:t member)) (:name member))))]
    (if (seq alternatives)
      (when-let [cname (nominal member)]
        (when (every? #(= cname (nominal %)) alternatives) cname))
      (case (:t member)
        :brand (class-of ctx (t/brand-base env member))
        :class (:name member)
        :map (get-in member [:record :class])
        :coll (:jvm-class member)
        :prim (or (:java-boxed-class member) (t/prim->class (:name member)))
        :lit (t/prim->class (:name (t/lit-prim (:val member))))
        nil))))

(defn- functional-return-type [ctx {:keys [ret clojure-comparator?]}]
  (cond
    clojure-comparator? (t/union (t/prim :number) (t/prim :boolean))
    (= "void" ret) nil
    ;; Reflector uses Clojure truthiness, while a direct adapter unboxes Boolean.
    (= "boolean" ret) (when (:java-direct? ctx) (t/prim :boolean))
    (= "char" ret) (t/class-type "java.lang.Character")
    (t/primitives ret) (t/union (t/prim :number) (t/class-type "java.lang.Character"))
    :else (t/union (t/class-type ret) t/nil-t)))

(defn- functional-input-type [cname]
  (if (= "java.lang.Object" cname) t/unknown (t/class-type cname)))

(defn- functional-parameter-problem [ctx params arity name]
  (let [env (:env ctx)
        expected (concat (:params arity) (repeat (:rest arity)))
        numeric? #(t/sub? env % (t/prim :number))]
    (some (fn [[i cname target]]
            (let [actual (functional-input-type cname)]
              (when (and target
                         (= :mismatch (:status (t/sub-result env actual target)))
                         (not (and (t/primitives cname) (t/primitives (:as target))
                                   (numeric? actual) (numeric? target))))
                ["TSP2345" (str "passes " (t/show actual) " to callback parameter " i
                               " for " name ", which expects " (t/show target))])))
          (map vector (iterate inc 1) params expected))))

(defn- functional-argument-problem [ctx fn-type {:keys [params name] :as method}]
  (let [n (count params)]
    (if-let [arity (t/dispatch-arity (:arities fn-type) n)]
      (or (functional-parameter-problem ctx params arity name)
          (when-let [expected (functional-return-type ctx method)]
            (let [actual (eff ctx (:ret arity))]
              (when (= :mismatch (:status (t/sub-result (:env ctx) actual expected)))
                ["TSP2345" (str "expects a callback returning " (t/show expected) " for " name ", got " (t/show actual))]))))
      ["TSP2554" (str "expects a callback accepting " n " argument(s) for " name)])))

(defn- java-arg-ok? [ctx a pclass]
  (let [p (if (= "char" pclass)
            (t/union (t/class-type "char") (t/class-type "java.lang.Character"))
            (t/class-type pclass))
        env (:env ctx)
        actual (t/resolve-t env a)
        known-fn? (or (= :fn (:t actual)) (some #(= :fn (:t %)) (:types actual)))
        wrong-box? (and (not (t/primitives pclass)) (#{:int :double} (t/class->prim pclass))
                        (every? (fn [member]
                                  (when-let [boxed (known-number-box member)]
                                    (not= pclass (.getName boxed))))
                                (t/read-members env (t/remove-nil env actual))))
        num? (fn [x] (t/sub? env x (t/prim :number)))]
    (if-let [method (when known-fn? (java/functional-method pclass))]
      (every? (fn [member]
                (if (= :fn (:t member))
                  (nil? (functional-argument-problem ctx member method))
                  (t/sub? env member p)))
              (t/members env (t/remove-nil env actual)))
      (and (not wrong-box?)
           (or (#{:unknown :any} (:t actual))
               (t/sub? env (if (t/primitives pclass) a (t/remove-nil env a)) p)
               (and (num? (t/remove-nil env a)) (num? p)))))))

(defn- java-required-value [ctx value]
  (let [env (assoc (:env ctx) :strict-nil true)
        members (t/members env value)
        present (map #(if (= :any (:t %)) t/some-t (t/non-nil-leaf %)) members)]
    (t/with-assumption (t/non-nil-leaf (apply t/union present)) (t/assumption value))))

(defn- class-object-type [class-name]
  (let [^Class boxed (get primitive-boxes (symbol class-name))
        argument (cond boxed (.getName boxed)
                       (= "void" class-name) "java.lang.Void"
                       :else class-name)]
    (assoc (t/class-type "java.lang.Class")
           :java-class-target class-name
           :java-generic-receiver (java-generic-receiver "java.lang.Class" [argument] nil))))

(defn- exact-class-object ^Class [ctx type]
  (some-> (:java-class-target (t/remove-nil (:env ctx) type)) t/load-class))

(defn- array-rank [^Class cls]
  (if cls (count (take-while #{\[} (.getName cls))) 0))

(defn- exact-array-type [^Class component rank size]
  (let [^Class cls (nth (iterate #(.arrayType ^Class %) component) rank)]
    (cond-> (assoc (t/class-type (.getName cls)) :exact-array? true)
      (some? size) (assoc :array-length size))))

(defn- literal-array-size [member]
  (let [value (:val member)]
    ;; The constructors have different numeric casts. An in-range
    ;; nonnegative size truncates to the same int in both paths.
    (when (and (= :lit (:t member)) (number? value) (<= 0 value Integer/MAX_VALUE))
      (int value))))

(defn- shared-length [lengths]
  (when (and (some? (first lengths)) (apply = lengths))
    (first lengths)))

(declare ^:private numeric-literals ^:private dimension-error)
(declare ^:private reflected-array-access ^:private reflected-array-store)

(defn- reflective-array-constructor? [method]
  (and (= "java.lang.reflect.Array" (:declaring method)) (= "newInstance" (:name method))))

(defn- reflective-array-access? [method]
  (and (= "java.lang.reflect.Array" (:declaring method))
       (or (str/starts-with? (:name method) "get")
           (str/starts-with? (:name method) "set"))))

(defn- reflected-array-result [ctx {:keys [params]} [target-node size-node] [target size-type]]
  (let [component (exact-class-object ctx target)
        scalar? (= "int" (peek params))
        sizes (t/members (:env ctx) size-type)
        rank (if scalar? 1 (shared-length (map :array-length sizes)))
        size (when scalar? (shared-length (map literal-array-size sizes)))
        problem (cond
                  (= Void/TYPE component) [target-node "cannot use void as its component"]
                  (= 0 rank) [size-node "requires at least one dimension"]
                  (and rank (> (+ (array-rank component) rank) 255))
                  [size-node "exceeds the JVM limit of 255 array dimensions"]
                  scalar? (when-let [message (some dimension-error (numeric-literals (:env ctx) size-node size-type))]
                            [size-node (str "cannot use this dimension (" message ")")]))]
    (cond
      problem (do (report! ctx (first problem) "TSP2345" (str "Array.newInstance " (second problem)))
                  t/never)
      (and component rank)
      (t/with-assumption (exact-array-type component rank size)
                         (or (t/assumption target) (t/assumption size-type)))
      :else (t/non-nil-leaf t/unknown))))

(defn- reflected-class-result [ctx node {:keys [name params class-target declaring]} arg-nodes arg-types]
  (when (= "java.lang.Class" declaring)
    (let [^Class target (when class-target (t/load-class class-target))
          class-value (fn [^Class cls] (if cls (class-object-type (.getName cls)) t/nil-t))
          unknown-class (fn [nullness]
                          (annotated-java-type "java.lang.Class" nullness (str "Class." name " may return null")))]
      (cond
        (and (= "isInstance" name) (= ["java.lang.Object"] params))
        (class-instance-result ctx target (first arg-nodes) (first arg-types))

        (and target (= "isAssignableFrom" name) (= ["java.lang.Class"] params))
        (when-let [^Class source (exact-class-object ctx (first arg-types))]
          (t/with-assumption (t/lit (.isAssignableFrom target source)) (t/assumption (first arg-types))))

        (empty? params)
        (case name
          ("getComponentType" "componentType")
          (if target (class-value (.getComponentType target)) (unknown-class :nullable))

          "getSuperclass"
          (if target (class-value (.getSuperclass target)) (unknown-class :nullable))

          "arrayType"
          (cond
            (or (= Void/TYPE target) (= 255 (array-rank target)))
            (do (report! ctx node "TSP2345"
                         (str "Class.arrayType cannot create an array class with component " class-target))
                t/never)
            target (class-value (.arrayType target))
            :else (unknown-class :non-null))

          ("getName" "getTypeName" "getCanonicalName" "getSimpleName")
          (let [fallback (if (= "getCanonicalName" name)
                           (annotated-java-type "java.lang.String" :nullable "Class.getCanonicalName may return null")
                           (annotated-java-type "java.lang.String" :non-null nil))]
            (if target
              (try
                (t/lit (case name
                         "getName" (.getName target)
                         "getTypeName" (.getTypeName target)
                         "getCanonicalName" (.getCanonicalName target)
                         "getSimpleName" (.getSimpleName target)))
                (catch LinkageError _ fallback)
                (catch SecurityException _ fallback))
              fallback))

          "isArray" (if target (t/lit (.isArray target)) (t/prim :boolean))
          "isPrimitive" (if target (t/lit (.isPrimitive target)) (t/prim :boolean))
          nil)))))

(defn- class-object-target [ctx type]
  (let [targets (into #{}
                      (comp (remove #(= :nil (:t %)))
                            (map (fn [member]
                                   (or (:java-class-target member)
                                       (let [{:keys [owner args]} (t/java-receiver-arguments member)]
                                         (when (= "java.lang.Class" owner)
                                           (t/java-argument-class (first args))))))))
                      (t/read-members (:env ctx) type))]
    (when (= 1 (count targets)) (first targets))))

(defn- runtime-cast-result [ctx node class-name value]
  (if (or (nil? class-name) (= "java.lang.Object" class-name))
    value
    (let [members (t/read-members (assoc (:env ctx) :strict-nil true) value)
          accepted (when-not (or (t/primitives class-name) (= "void" class-name))
                     (keep #(some-> (first (instance-parts ctx class-name %)) (dissoc :platform)) members))
          result (apply t/union (if (some t/may-be-nil-leaf? members) t/nil-t t/never) accepted)]
      (when (and (= t/never result) (not= t/never value))
        (report! ctx node "TSP2345" (str "cannot cast " (t/show value) " to " (java/short-name class-name))))
      (t/with-assumption result (t/assumption value)))))

(defn- java-class-cast? [method]
  (and (= "java.lang.Class" (:declaring method)) (= "cast" (:name method))))

(defn- java-list-of? [method]
  (and (= "java.util.List" (:declaring method)) (= "of" (:name method))))

(defn- java-list-copy? [method]
  (and (= "java.util.List" (:declaring method)) (= "copyOf" (:name method))
       (= ["java.util.Collection"] (:params method))))

(defn- java-map-of? [method]
  (and (= "java.util.Map" (:declaring method)) (= "of" (:name method))))

(defn- java-map-copy? [method]
  (and (= "java.util.Map" (:declaring method)) (= "copyOf" (:name method))
       (= ["java.util.Map"] (:params method))))

(defn- java-map-entry? [method]
  (and (= "java.util.Map" (:declaring method)) (= "entry" (:name method))
       (= ["java.lang.Object" "java.lang.Object"] (:params method))))

(defn- java-map-of-entries? [method]
  (and (= "java.util.Map" (:declaring method)) (= "ofEntries" (:name method))
       (= ["[Ljava.util.Map$Entry;"] (:params method))))

(defn- known-java-map-key [type]
  (case (:t type)
    :nil [:nil]
    :lit (let [value (:val type)]
           (cond
             (string? value) [:string value]
             (keyword? value) [:keyword value]
             (boolean? value) [:boolean value]
             (number? value)
             (when-let [boxed (known-number-box type)]
               (cond
                 (#{Byte Short Integer Long} boxed) [(.getName boxed) value]
                 ;; Clojure's type joins collapse the two signed zeros.
                 (and (= Double boxed) (not (zero? value))) [:double (Double/doubleToLongBits value)]
                 (and (= Float boxed) (not (zero? value))) [:float (Float/floatToIntBits value)]))))
    nil))

(defn- java-map-content-lookup [ctx member key-type]
  (when-let [{:keys [values entries]} (:java-map-content member)]
    (if (= t/never values)
      {:type t/never :optional? true}
      (let [keys (mapv known-java-map-key (mapcat expand-boolean (t/read-members (:env ctx) key-type)))
            complete? (and entries (every? some? keys))]
        {:type (if complete? (apply t/union (keep entries keys)) values)
         :optional? (or (not complete?) (not-every? #(contains? entries %) keys))}))))

(defn- java-map-pair-content [pairs]
  (let [keys (mapv first pairs)
        encoded (mapv known-java-map-key keys)
        values (mapv #(dissoc (second %) :fresh) pairs)]
    {:keys (apply t/union keys)
     :values (apply t/union values)
     :entries (when (every? some? encoded) (zipmap encoded values))}))

(defn- java-map-content-type [content lower upper]
  (length/with-bounds (assoc (annotated-java-type "java.util.Map" :non-null nil) :java-map-content content)
                      lower upper))

(defn- java-map-content-entry [member]
  (when-let [{:keys [keys values]} (:java-map-content member)]
    (if (= t/never values)
      t/never
      (assoc (annotated-java-type "java.util.Map$Entry" :non-null nil) :java-entry-items [keys values]))))

(defn- java-map-factory-result [ctx name nodes inputs nullable?]
  (let [args (if nullable? inputs (mapv (partial java-required-value ctx) inputs))
        pairs (partition 2 args)
        entries (mapv (comp known-java-map-key first) pairs)
        duplicate (when-not nullable?
                    (first (keep-indexed (fn [i key]
                                           (when (and key (some #{key} (subvec entries 0 i))) i))
                                         entries)))]
    (cond
      (some #{t/never} args) t/never
      (some? duplicate)
      (do (report! ctx (nth nodes (* 2 duplicate)) "TSP2345" (str "Map." name " cannot use a duplicate key")) t/never)
      :else
      (t/with-assumption
       (java-map-content-type (assoc (java-map-pair-content pairs) :unmodifiable? (not nullable?))
                              (count entries) (count entries))
       (some t/assumption inputs)))))

(defn- java-map-entry-result [ctx args]
  (let [items (mapv #(dissoc (java-required-value ctx %) :fresh) args)]
    (if (some #{t/never} items)
      t/never
      (t/with-assumption
       (assoc (annotated-java-type "java.util.Map$Entry" :non-null nil) :java-entry-items items)
       (some t/assumption args)))))

(defn- java-map-of-entries-result [ctx node source]
  (let [env (assoc (:env ctx) :strict-nil true)
        source (java-required-value ctx source)
        vector-node (when (= 'into-array (builtin-head ctx node)) (last (args-of node)))
        forms (when (and (= :vector (:op vector-node)) (<= (count (:children vector-node)) 64))
                (:children vector-node))
        items (when forms (:items (quietly ctx vector-node)))
        present (mapv (partial java-required-value ctx) items)
        [size & other-sizes] (distinct (map :array-length (t/read-members env source)))
        size (when (empty? other-sizes) size)]
    (when-let [i (first (keep-indexed #(when (t/nilable? env %2) %1) items))]
      (report! ctx (nth forms i) "TSP2531" "Map.ofEntries requires non-nil entries"))
    (t/with-assumption
     (cond
       (or (= t/never source) (some #{t/never} present)) t/never
       (and (some? items) (every? :java-entry-items present))
       (java-map-factory-result ctx "ofEntries" (mapcat #(repeat 2 %) forms) (mapcat :java-entry-items present) false)
       (= 0 size) (java-map-factory-result ctx "ofEntries" [] [] false)
       :else
       (let [opaque (t/non-nil-leaf t/unknown)]
         (java-map-content-type {:keys opaque :values opaque :unmodifiable? true} (or size 0) size)))
     (t/assumption source))))

(defn- java-map-copy-source [member]
  (cond
    (:java-map-content member) [(:java-map-content member) (length/bounds member)]
    (:java-empty-collection? member) [(java-map-pair-content []) [0 0]]
    (and (= :map (:t member)) (:complete-keys? member) (not (:map-index member)))
    (let [optional (remove (comp #{t/never} val) (:opt member))
          pairs (map (fn [[k v]]
                       [(cond-> (literal-type k) (number? k) (assoc :ambiguous-number-box? true)) v])
                     (concat (:req member) optional))
          lower (count (:req member))]
      [(cond-> (java-map-pair-content pairs) (seq optional) (dissoc :entries))
       [lower (+ lower (count optional))]])
    (= :map-of (:t member)) [{:keys (:k member) :values (:v member)} (length/bounds member)]
    :else [{:keys (or (java-map-entry-type member 0) t/unknown)
            :values (or (java-map-value-type member) t/unknown)} (length/bounds member)]))

(defn- java-map-copy-result [ctx node source]
  (let [env (assoc (:env ctx) :strict-nil true)
        parts (map java-map-copy-source (remove #(= :nil (:t %)) (t/read-members env source)))
        nullable-content? (fn [[{:keys [keys values]} [_ upper]]]
                            (and (not= 0 upper) (or (t/nilable? env keys) (t/nilable? env values))))]
    (when (some nullable-content? parts)
      (report! ctx node "TSP2531" "Map.copyOf source may contain nil keys or values"))
    (t/with-assumption
     (apply t/union
            (for [[{:keys [keys values entries]} [lower upper]] parts
                  :let [key-type (java-required-value ctx keys)
                        value-type (java-required-value ctx values)
                        entries (some-> entries (update-vals #(java-required-value ctx %)))
                        possible? (and (not= t/never key-type) (not= t/never value-type))]]
              (cond
                (= 0 upper) (java-map-content-type (assoc (java-map-pair-content []) :unmodifiable? true) 0 0)
                (or (contains? entries [:nil]) (some #{t/never} (vals entries))) t/never
                possible? (java-map-content-type {:keys key-type :values value-type :entries entries :unmodifiable? true}
                                                 lower upper)
                (pos? lower) t/never
                :else (java-map-content-type (assoc (java-map-pair-content []) :unmodifiable? true) 0 0))))
     (t/assumption source))))

(defn- java-array-as-list? [method]
  (and (= "java.util.Arrays" (:declaring method)) (= "asList" (:name method))
       (= ["[Ljava.lang.Object;"] (:params method))))

(defn- java-optional-factory? [method]
  (and (= "java.util.Optional" (:declaring method))
       (#{["empty" []] ["of" ["java.lang.Object"]] ["ofNullable" ["java.lang.Object"]]}
        [(:name method) (:params method)])))

(defn- java-optional-result [ctx presence value]
  (assoc (annotated-java-type "java.util.Optional" :non-null nil)
         :java-optional {:presence presence :value (dissoc (java-required-value ctx value) :fresh)}))

(defn- java-optional-factory-result [ctx name input]
  (let [value (java-required-value ctx input)
        presence (cond
                   (or (= "empty" name) (= t/never value)) :empty
                   (= "of" name) :present
                   (some t/may-be-nil-leaf? (t/read-members (assoc (:env ctx) :strict-nil true) input)) :maybe
                   :else :present)]
    (if (and (= "of" name) (= :empty presence))
      t/never
      (t/with-assumption (java-optional-result ctx presence (if (= :empty presence) t/never value))
                         (t/assumption input)))))

(defn- java-optional-facts [ctx member]
  (when (and (= :class (:t member)) (= "java.util.Optional" (:name member)))
    (or (:java-optional member)
        (let [argument (java-super-argument-info member "java.util.Optional" 0)]
          {:presence :maybe
           :value (java-required-value ctx (java-element-type argument (some-> (first argument) java/short-name)))}))))

(defn- java-stream-result [element lower upper]
  (length/with-bounds
   (assoc (annotated-java-type "java.util.stream.Stream" :non-null nil)
          :java-element-value (if (= 0 upper) t/never (dissoc element :fresh)))
   lower upper))

(defn- java-optional-stream [{:keys [presence value]}]
  (java-stream-result value (if (= :present presence) 1 0) (if (= :empty presence) 0 1)))

(defn- java-stream-factory? [method]
  (and (= "java.util.stream.Stream" (:declaring method))
       (#{["empty" []] ["ofNullable" ["java.lang.Object"]]
          ["of" ["java.lang.Object"]] ["of" ["[Ljava.lang.Object;"]]} [(:name method) (:params method)])))

(defn- java-stream-factory-result [ctx {:keys [name params]} value]
  (t/with-assumption
   (case [name params]
     ["empty" []] (java-stream-result t/never 0 0)
     ["of" ["java.lang.Object"]] (java-stream-result value 1 1)
     ["ofNullable" ["java.lang.Object"]]
     (java-optional-stream (java-optional-facts ctx (java-optional-factory-result ctx "ofNullable" value)))
     (apply t/union
            (for [member (t/read-members (:env ctx) (java-required-value ctx value))]
              (if (= :never (:t member))
                t/never
                (let [size (:array-length member)]
                  (java-stream-result (array-read-type member) (or size 0) size))))))
   (t/assumption value)))

(defn- java-pattern-compile? [method]
  (and (= "java.util.regex.Pattern" (:declaring method)) (= "compile" (:name method))))

(defn- java-pattern-matcher? [method]
  (and (= "java.util.regex.Pattern" (:declaring method)) (= "matcher" (:name method))
       (= ["java.lang.CharSequence"] (:params method))))

(defn- java-compiled-pattern [ctx [source flags]]
  (let [text (:val (t/resolve-t (:env ctx) source))
        mask (if flags (:val (t/resolve-t (:env ctx) flags)) 0)
        facts (when (and (string? text) (integer? mask) (<= Integer/MIN_VALUE mask Integer/MAX_VALUE))
                (regex/capture-facts text mask))]
    (if (= t/nil-t source)
      t/never
      (merge (annotated-java-type "java.util.regex.Pattern" :non-null nil) facts))))

(def ^:private java-factory-list-type
  (assoc (annotated-java-type "java.util.List" :non-null nil)
         :java-random-access-list? true :java-factory-list? true))

(defn- immutable-java-list [ctx inputs]
  (let [items (mapv (partial java-required-value ctx) inputs)]
    (if (some #{t/never} items)
      t/never
      (t/with-assumption
       (with-java-list-items java-factory-list-type items)
       (some t/assumption inputs)))))

(defn- copied-java-list [ctx node source]
  (let [env (assoc (:env ctx) :strict-nil true)
        members (remove #(= :nil (:t %)) (t/read-members env source))
        elements (keep (fn [member]
                         (when-not (= 0 (second (sequence-member-bounds member)))
                           (member-element member))) members)
        nullable-elements? (some (fn [element] (some #(= :nil (:t %)) (t/read-members env element))) elements)]
    (if nullable-elements?
      (report! ctx node "TSP2531" "List.copyOf source may contain nil elements")
      (when (seq elements) (assignable! ctx node (apply t/union elements) t/some-t)))
    (t/with-assumption
     (apply t/union
            (for [member members
                  :let [[lower upper] (sequence-member-bounds member)
                        items (ordered-list-items member)
                        element (java-required-value ctx (member-element member))]]
              (cond
                (= 0 upper) (with-java-list-items java-factory-list-type [])
                items (immutable-java-list ctx items)
                (and (= t/never element) (pos? lower)) t/never
                (= t/never element) (with-java-list-items java-factory-list-type [])
                :else (length/with-bounds (assoc java-factory-list-type :java-list-elements element) lower upper))))
     (t/assumption source))))

(defn- owned-array-vector [ctx source]
  (let [members (t/members (:env ctx) source)]
    (t/with-assumption
     (apply t/union
            (for [member members
                  :let [size (:array-length member)
                        component (array-component member)
                        element (cond
                                  (= 0 size) t/never
                                  (or (nil? component) (= Object component)) t/unknown
                                  :else (array-read-type member))]]
              (length/with-bounds {:t :coll :kind :vector :of element
                                   :jvm-class "clojure.lang.IPersistentVector"}
                                  (or size 0) size)))
     (t/assumption source))))

(defn- array-backed-list [ctx source]
  (let [members (remove #(= :nil (:t %)) (t/members (:env ctx) source))
        components (mapv array-component members)]
    (when (and (seq members) (every? #(and % (not (.isPrimitive ^Class %))) components))
      (t/with-assumption
       (apply t/union
              (map (fn [member ^Class component]
                     (let [class-name (.getName component)
                           exact? (or (:exact-array? member) (fixed-array-component? component))
                           size (:array-length member)]
                       (cond-> (assoc (annotated-java-type "java.util.List" :non-null nil) :java-random-access-list? true)
                         (not= "java.lang.Object" class-name)
                         (assoc :java-element-class class-name :java-element-nullness :nullable)
                         exact? (assoc :java-known-args [class-name])
                         (not exact?) (assoc :java-element-upper-bound class-name)
                         (some? size) (length/with-bounds size size))))
                   members components))
       (t/assumption source)))))

(defn- copied-array [ctx {:keys [name params ret]} arg-nodes [source start end :as arg-types]]
  (when-let [^Class parameter (t/load-class (first params))]
    (let [destination? (= "java.lang.Class" (peek params))
          destination (when destination? (exact-class-object ctx (peek arg-types)))
          members (remove #(= :nil (:t %)) (t/members (:env ctx) source))
          known? (and (not destination?) (seq members)
                      (every? (fn [member]
                                (and (= :class (:t member))
                                     (when-let [^Class actual (t/load-class (:name member))]
                                       (.isAssignableFrom parameter actual))))
                              members))
          int-literal (fn [type]
                        (let [value (:val (t/strip type))]
                          (when (and (integer? value) (<= 0 value Integer/MAX_VALUE)) (int value))))
          from (int-literal start)
          to (int-literal end)
          size (if (= "copyOf" name) from (when (and from to (<= from to)) (- to from)))
          results (cond
                    destination [(assoc (t/class-type (.getName destination)) :exact-array? true)]
                    known? members
                    :else [(t/class-type ret)])]
      (if (and destination (not (.isAssignableFrom parameter destination)))
        (do (report! ctx (peek arg-nodes) "TSP2345"
                     (str "Arrays." name " requires a reference array class for the destination"))
            t/never)
        (t/with-assumption
         (apply t/union
                (for [member results]
                  (cond-> (annotated-java-type (:name member) :non-null nil)
                    (:exact-array? member) (assoc :exact-array? true)
                    (some? size) (assoc :array-length size))))
         (some t/assumption arg-types))))))

(declare ^:private java-callback-return)

(defn- java-objects-null-result [ctx method value]
  (let [env (assoc (:env ctx) :strict-nil true)
        null? (= "isNull" method)]
    (t/with-assumption
     (apply t/union
            (map (fn [member]
                   (case (:t member)
                     :never t/never
                     :nil (t/lit null?)
                     (if (t/may-be-nil-leaf? member) (t/prim :boolean) (t/lit (not null?)))))
                 (t/read-members env value)))
     (t/assumption value))))

(defn- java-objects-fallback-result [ctx method args [source alternative]]
  (let [present (java-required-value ctx source)
        env (assoc (:env ctx) :strict-nil true)]
    (if (some t/may-be-nil-leaf? (t/read-members env source))
      (let [supplier? (= "requireNonNullElseGet" method)
            result (if supplier?
                     (if (= t/nil-t alternative) t/never (or (java-callback-return ctx alternative 0) t/unknown))
                     alternative)]
        (when (and supplier? (or (t/nilable? env alternative) (t/nilable? env result)))
          (report! ctx (second args) "TSP2531" "Objects.requireNonNullElseGet needs a supplier and a non-nil result when the input is nil"))
        (t/union present (java-required-value ctx result)))
      present)))

(defn- java-objects-index-check? [{:keys [declaring name params]}]
  (and (= "java.util.Objects" declaring)
       (= (count params) ({"checkIndex" 2 "checkFromToIndex" 3 "checkFromIndexSize" 3} name))
       (#{"int" "long"} (first params))
       (apply = params)))

(defn- java-objects-index-result [ctx method inputs]
  (let [env (:env ctx)
        int? (= "int" (:ret method))
        low (if int? Integer/MIN_VALUE Long/MIN_VALUE)
        high (if int? Integer/MAX_VALUE Long/MAX_VALUE)
        literal (fn [input]
                  (let [value (:val (t/resolve-t env input))]
                    (when (and (integer? value) (<= low value high)) value)))
        [index parameter length :as known] (mapv literal inputs)
        name (:name method)
        upper (case name
                "checkIndex" (dec' (or parameter high))
                "checkFromToIndex" (min (or parameter high) (or length high))
                "checkFromIndexSize" (-' (or length high) (or parameter 0)))
        exceeds-length? (and (= "checkFromToIndex" name) parameter length (> parameter length))
        invalid? (or (some neg? (keep identity known)) (neg? upper)
                     (and index (> index upper)) exceeds-length?)]
    (if invalid?
      t/never
      (t/with-assumption
       (assoc (if-some [position (or index (when (zero? upper) 0))]
                (if int? (t/lit (int position)) (t/lit (long position)))
                (t/fixed-int-range 0 (inc' upper)))
              :java-boxed-class (if int? "java.lang.Integer" "java.lang.Long"))
       (some t/assumption inputs)))))

(defn- java-ret [ctx node cname m arg-nodes arg-types]
  (let [nullness (:return-nullness m)
        base (jvm-value-type (:ret m))
        shown (java/short-name (:ret m))
        nil-explanation (str (java/short-name (:declaring m)) "." (:name m) " may return null")
        property-default? (and (#{"java.lang.System" "java.util.Properties"} (:declaring m))
                               (= "getProperty" (:name m))
                               (= ["java.lang.String" "java.lang.String"] (:params m)))
        fallback (when property-default? (eff ctx (second arg-types)))
        reflected-class (reflected-class-result ctx node m arg-nodes arg-types)
        empty-collection (when (empty? (:params m))
                           (immutable-empty-java-collection (:declaring m) (:name m) (:ret m)))
        nullable? (if property-default?
                    (some t/may-be-nil-leaf? (t/members (:env ctx) fallback))
                    (java/nullable-return? cname (:name m) (:params m)))]
    (cond
      (java-class-cast? m)
      (runtime-cast-result ctx (first arg-nodes) (or (:class-target m) (:ret m)) (first arg-types))

      reflected-class reflected-class

      empty-collection empty-collection

      (reflective-array-constructor? m)
      (reflected-array-result ctx m arg-nodes arg-types)

      (reflective-array-access? m)
      (reflected-array-access ctx m arg-nodes arg-types)

      (java-pattern-compile? m)
      (java-compiled-pattern ctx arg-types)

      (java-pattern-matcher? m)
      (annotated-java-type "java.util.regex.Matcher" :non-null nil)

      (java-list-of? m)
      (if (:varargs m)
        java-factory-list-type
        (immutable-java-list ctx arg-types))

      (java-list-copy? m)
      (copied-java-list ctx (first arg-nodes) (first arg-types))

      (java-map-of? m)
      (java-map-factory-result ctx (:name m) arg-nodes arg-types false)

      (java-map-entry? m)
      (java-map-entry-result ctx arg-types)

      (java-map-of-entries? m)
      (java-map-of-entries-result ctx (first arg-nodes) (first arg-types))

      (java-map-copy? m)
      (java-map-copy-result ctx (first arg-nodes) (first arg-types))

      (and (= "java.util.Collections" (:declaring m)) (= "singletonMap" (:name m)))
      (java-map-factory-result ctx (:name m) arg-nodes arg-types true)

      (java-optional-factory? m)
      (java-optional-factory-result ctx (:name m) (or (first arg-types) t/never))

      (java-stream-factory? m)
      (java-stream-factory-result ctx m (first arg-types))

      (and (= "java.util.Collections" (:declaring m)) (= "singletonList" (:name m)))
      (t/with-assumption (with-java-list-items (annotated-java-type (:ret m) :non-null nil) arg-types)
                         (some t/assumption arg-types))

      (and (= "java.lang.Class" (:declaring m)) (= "forName" (:name m))
           (= ["java.lang.String"] (:params m)))
      (let [^Class cls (t/load-class (:val (first arg-types)))]
        (if (and cls (not (.isPrimitive cls)))
          (class-object-type (.getName cls))
          (annotated-java-type "java.lang.Class" :non-null nil)))

      (and (= "clojure.lang.LazilyPersistentVector" (:declaring m))
           (= "createOwning" (:name m))
           (= ["[Ljava.lang.Object;"] (:params m)))
      (owned-array-vector ctx (first arg-types))

      (java-array-as-list? m)
      (or (array-backed-list ctx (first arg-types))
          (assoc (annotated-java-type (:ret m) :non-null nil) :java-random-access-list? true))

      (and (= "java.util.Arrays" (:declaring m))
           (#{["copyOf" 2] ["copyOf" 3] ["copyOfRange" 3] ["copyOfRange" 4]} [(:name m) (count (:params m))]))
      (or (copied-array ctx m arg-nodes arg-types) (t/platform base shown))

      (and (= "java.security.cert.CertificateFactory" (:declaring m))
           (= "getInstance" (:name m))
           (= (t/lit "X.509") (t/strip (first arg-types))))
      (assoc (annotated-java-type (:ret m) :non-null nil-explanation) :java-x509-factory? true)

      (and (= "java.util.Objects" (:declaring m)) (= "requireNonNull" (:name m)))
      (java-required-value ctx (first arg-types))

      (and (= "java.util.Objects" (:declaring m)) (#{"requireNonNullElse" "requireNonNullElseGet"} (:name m)))
      (java-objects-fallback-result ctx (:name m) arg-nodes arg-types)

      (and (= "java.util.Objects" (:declaring m)) (#{"isNull" "nonNull"} (:name m)))
      (java-objects-null-result ctx (:name m) (first arg-types))

      (java-objects-index-check? m)
      (java-objects-index-result ctx m arg-types)

      nullness (annotated-java-type (:ret m) nullness nil-explanation)
      nullable? (with-meta (t/union base t/nil-t) {:null-return nil-explanation})
      (:type-variable-nullness m) (annotated-java-type (:ret m) (:type-variable-nullness m) nil-explanation)
      property-default? (t/with-assumption base (t/assumption fallback))
      (#{:nil :any} (:t base)) base
      :else (t/platform base shown))))

(defn- java-rejected-args [ctx alternatives params]
  (into []
        (keep-indexed (fn [i [members pclass]]
                        (when-not (some #(java-arg-ok? ctx % pclass) members) i)))
        (map vector alternatives params)))

(defn- java-unmatched-argument [ctx alternatives fits]
  (first (keep-indexed
          (fn [i members]
            (when (some (fn [member]
                          (not-any? #(java-arg-ok? ctx member (nth (:params %) i)) fits))
                        members)
              i))
          alternatives)))

(defn- java-rejection-summary [[params rejected]]
  (let [param-name #(or (some-> ^Class (t/load-class %) .getTypeName java/short-name) %)]
    (str "(" (str/join ", " (map param-name params)) ") rejects "
         (if (next rejected) "arguments " "argument ")
         (str/join ", " (map inc rejected)))))

(defn- report-java-argument-mismatch! [ctx node method-name arg-nodes arg-types fits]
  (let [alternatives (mapv #(t/members (:env ctx) %) arg-types)]
    (if-let [i (java-unmatched-argument ctx alternatives fits)]
      (let [pclass (nth (:params (first fits)) i)
            members (remove #(= :nil (:t %)) (nth alternatives i))
            methods (when (and (seq members) (every? #(= :fn (:t %)) members))
                      (distinct (keep #(java/functional-method (nth (:params %) i)) fits)))
            [code message] (when (= 1 (count methods))
                             (some #(functional-argument-problem ctx % (first methods)) members))]
        (if code
          (report! ctx (nth arg-nodes i) code (str method-name " " message))
          (report! ctx (nth arg-nodes i) "TSP2345"
                   (str (t/show (nth arg-types i)) " is not assignable to " (java/short-name pclass) ", "
                        (if (= 1 (count fits)) "the parameter" "a parameter") " of " method-name))))
      ;; A union can be accepted by different overloads at runtime.
      (let [rejected (mapv #(java-rejected-args ctx alternatives (:params %)) fits)]
        (when (every? seq rejected)
          (let [closest (->> (map vector (map :params fits) rejected)
                             (sort-by (fn [[params args]] [(count args) params]))
                             (take 2))]
            (report! ctx node "TSP2345"
                     (str "No overload of " method-name " accepts these arguments. "
                          (str/join ". " (map java-rejection-summary closest))))))))))

(defn- ambiguous-direct-callback [ctx arg-nodes arg-types fits]
  (when (and (:java-direct? ctx) (next fits))
    (let [args (mapv vector arg-nodes arg-types)
          callbacks (keep-indexed (fn [i [node ty]]
                                    (when (and (= :fn (:t ty)) (not (env/tag-node node))
                                               (inline-callback? ctx node))
                                      i)) args)]
      (when (= 1 (count callbacks))
        (let [i (first callbacks)
              same-parameters? (fn [j] (apply = (map #(nth (:params %) j) fits)))
              others-fit? (every? (fn [j]
                                    (or (= i j)
                                        (let [[node ty] (nth args j)]
                                          (and (compiler-knows? ctx node)
                                               (same-parameters? j)
                                               (java-arg-ok? ctx ty (nth (:params (first fits)) j))))))
                                  (range (count args)))]
          (when others-fit?
            (when-let [targets (seq (java/ambiguous-functional-targets (map #(nth (:params %) i) fits)))]
              [(nth arg-nodes i) targets])))))))

(defn- check-java-null-arguments! [ctx label arg-nodes arg-types candidates]
  (doseq [[i arg type] (map vector (range) arg-nodes arg-types)
          :when (and (every? #(or (t/primitives (get (:params %) i))
                                 (= :non-null (or (get (:parameter-nullness %) i)
                                                  (get-in % [:generic-inputs i :nullness]))))
                             candidates)
                     (t/nilable? (:env ctx) (eff ctx type)))]
    (report! ctx arg "TSP2531"
             (str "argument " (inc i) " to " label (if (= t/nil-t type) " is nil" " may be nil")))))

(defn- boxed-numeric-argument? [class-name]
  (#{:int :double} (t/class->prim class-name)))

(defn- persistent-java-contents [ctx node class-name args member]
  (let [env (:env ctx)]
    (if (and (:java-empty-collection? member) (t/sub? env member (t/class-type class-name)))
      (vec (repeat (count args) t/never))
      (case class-name
        ("java.lang.Iterable" "java.util.Collection" "java.util.List" "java.util.Set")
        (when (and (or (= :coll (:t member)) (:java-list-elements member))
                   (t/sub? env member (t/class-type class-name)))
          [(cond
             (= 0 (second (length/bounds member))) t/never
             (and (seq (:items member)) (boxed-numeric-argument? (first args)))
             (let [forms (when (= :vector (:op node)) (:children node))]
               (apply t/union (map-indexed #(boxed-java-value-type ctx (get forms %1) %2) (:items member))))
             :else (member-element member))])

        "java.util.Map"
        (case (:t member)
          :map-of (if (= 0 (:max-count member)) [t/never t/never] [(:k member) (:v member)])
          :map (when (and (:complete-keys? member) (not (:map-index member)))
                 (let [entries (remove (comp #{t/never} val) (concat (:req member) (:opt member)))]
                   [(apply t/union (map (comp literal-type key) entries))
                    (apply t/union (map val entries))]))
          :class (when-let [{:keys [keys values]} (:java-map-content member)]
                   [keys values])
          nil)
        nil))))

(defn- direct-java-construction [ctx node]
  (when (= :list (:op node))
    (let [head (builtin-head ctx node)
          args (args-of node)
          [target arguments] (if (= 'new head)
                               [(:val (first args)) (rest args)]
                               [(dotted-constructor-symbol head) args])]
      (when (symbol? target)
        (when-let [class-name (t/resolve-class (get-in ctx [:file :imports]) target)]
          {:class class-name :args arguments})))))

(def ^:private empty-java-collection-arities
  {"java.util.ArrayList" #{0}
   "java.util.concurrent.ArrayBlockingQueue" #{1 2}})

(defn- empty-java-collection? [ctx node type]
  (when-let [arities (get empty-java-collection-arities (:name type))]
    (when (::exact-jvm-class (meta type))
      (let [{:keys [class args]} (direct-java-construction ctx node)]
        (and (= class (:name type)) (contains? arities (count args)))))))

(defn- fresh-java-collection-element [ctx node type]
  (cond
    (or (identical? node (::fresh-java-argument ctx)) (empty-java-collection? ctx node type)) t/never

    (and (contains? empty-java-collection-arities (:name type)) (= 'doto (builtin-head ctx node)))
    (let [[receiver & steps] (args-of node)]
      (when (empty-java-collection? ctx receiver type)
        (let [elements (mapv (fn [step]
                               (let [[argument & more] (args-of step)]
                                 (when (and argument (empty? more))
                                   (case (builtin-head ctx step)
                                     .add (quietly ctx argument)
                                     .addAll (elem-type ctx (quietly ctx argument))
                                     nil))))
                             steps)]
          (when (every? some? elements) (apply t/union elements)))))

    :else nil))

(declare ^:private check-java-generic-argument!)

(defn- check-persistent-java-contents! [ctx node class-name argument actual]
  (let [args (:args argument)]
    (when (seq args)
      (let [env (:env ctx)
            fresh-element (when (and (= :class (:t actual)) (= 1 (count args))
                                     (contains? empty-java-collection-arities (:name actual))
                                     (t/sub? env actual (t/class-type class-name)))
                            (fresh-java-collection-element ctx node actual))
            contents (if fresh-element [[fresh-element]]
                         (mapv #(persistent-java-contents ctx node class-name args %) (t/members env actual)))]
        (when (and (seq contents) (every? #(= (count %) (count args)) contents))
          (doseq [[i values slot] (map vector (range) (apply map vector contents) args)
                  :when (not (#{:super :unbounded} (get (:variance argument) i)))]
            (let [class-name (t/java-argument-class slot)
                  values (apply t/union values)
                  required? (= :non-null (get (:nullness argument) i))
                  variance (get (:variance argument) i)
                  subject (if (= "java.util.Map" (:class argument))
                            (if (zero? i) "A map key" "A map value")
                            "A collection element")
                  node {:pos (:pos node) :display subject}]
              (cond
                (= :null-only variance)
                (assignable! ctx node values (if required? t/never t/nil-t))

                (map? slot)
                (do (when (and required? (t/nilable? env values))
                      (report! ctx node "TSP2531" (str subject " may be nil")))
                    (check-java-generic-argument! ctx node values class-name slot))

                (boxed-numeric-argument? class-name)
                (report-store-problem! ctx node (boxed-class-problems ctx subject node values
                                                                      {:t :class :name class-name} (not required?)))

                :else
                (let [base (t/class-type class-name)]
                  (assignable! ctx node values (if required? base (t/union base t/nil-t)))))))
          true)))))

(defn- java-argument-type [argument]
  (cond-> {:t :class :name (t/java-argument-class argument)}
    (map? argument) (assoc :java-type-args (:args argument))))

(defn- java-bound-problem [env expected i observed]
  (let [variance (get (:variance expected) i)
        bound (get (:args expected) i)
        bound-nullness (get (:nullness expected) i)
        actual-variance (:variance observed)
        actual (:argument observed)
        actual-nullness (:nullness observed)]
    (cond
      (= :unbounded variance) nil
      (nil? actual) {:unchecked? true}
      (= :null-only variance)
      {:message (if (= :non-null bound-nullness) "must be empty" "must contain only nil")}

      (and (= :extends variance) (= "java.lang.Object" bound) (not= :non-null bound-nullness))
      nil

      (and actual-variance (not= actual-variance variance)
           (not (and (= :extends variance) (= :unbounded actual-variance))))
      {:message "has incompatible wildcard variance"}

      :else
      (let [bound-type (java-argument-type bound)
            actual-type (java-argument-type actual)
            [source target] (if (= :super variance) [bound-type actual-type] [actual-type bound-type])
            [source-argument target-argument] (if (= :super variance) [bound actual] [actual bound])
            result (:status (t/sub-result env source target))
            invariant-result (when (nil? variance) (:status (t/sub-result env target source)))
            requires-non-null? (and (not= :super variance) (= :non-null bound-nullness) (= :nullable actual-nullness))
            requires-nullable? (and (not= :extends variance) (= :nullable bound-nullness) (= :non-null actual-nullness))]
        (cond
          (or (= :mismatch result) (= :mismatch invariant-result))
          {:message (str "must " (case variance :extends "extend " :super "be a supertype of " "equal ")
                         (t/show bound-type) ", got " (t/show actual-type))}

          requires-non-null? {:message "must be non-null" :nullness? true}
          requires-nullable? {:message "must accept nil" :nullness? true}
          (or (= :inconclusive result) (= :inconclusive invariant-result)) {:unchecked? true}
          (and (map? source-argument) (map? target-argument))
          (when-let [{:keys [path]}
                     (java/argument-nullness-conflict
                      (:class source-argument)
                      (java-generic-receiver (:class source-argument) (:args source-argument) (:nullness source-argument))
                      target-argument)]
            {:message "has incompatible nullability" :path path :nullness? true}))))))

(defn- java-bound-receiver [member]
  (if-let [bounds (:java-argument-bounds member)]
    (assoc bounds :owner (:class bounds))
    (t/java-receiver-arguments member)))

(defn- check-java-bounds! [ctx node actual expected]
  (let [env (:env ctx)
        owner (:class expected)
        problems (for [member (t/members env actual)
                       :when (not (#{:never :any} (:t member)))
                       :let [observed (when (= :class (:t member))
                                        (java/super-type-arguments (:name member) (java-bound-receiver member) owner))]
                       i (range (count (:args expected)))
                       :let [problem (java-bound-problem env expected i (get observed i))]
                       :when problem]
                   [i problem])
        [i {:keys [message path nullness?]}] (first (remove (comp :unchecked? second) problems))]
    (when-let [assumption (and coverage/*state* (t/assumption actual))]
      (coverage/trusted! ctx assumption))
    (cond
      message (apply report! ctx node "TSP2345"
                     (str (java/short-name owner) " type argument " (str/join "." (into [(inc i)] path)) " " message)
                     (when nullness? [:reasons #{:java-type-argument-nullness}]))
      (seq problems) (report! ctx node "TSP210-01" (str "compatibility not checked: " (java/short-name owner) " type arguments")
                              :severity (if (:strict (:opts ctx)) :error :warning) :reasons #{:java-type-arguments})
      :else (when coverage/*state* (coverage/checked! ctx nil :assignment)))))

(defn- check-java-generic-argument! [ctx node type class-name argument]
  (let [env (:env ctx)
        actual (t/remove-nil env (eff ctx type))
        expected (cond-> (t/class-type class-name) argument (assoc :java-type-args (:args argument)))
        wrong-box (when (#{:int :double} (:name expected))
                    (some (fn [member]
                            (when-let [^Class box (t/literal-number-class member)]
                              (when-not (t/sub? env member {:t :class :name class-name})
                                (.getName box))))
                          (t/members env actual)))]
    (cond
      wrong-box
      (report! ctx node "TSP2345"
               (str (java/short-name wrong-box) " cannot be stored as " (java/short-name class-name)))

      (check-persistent-java-contents! ctx node class-name argument actual) nil

      (or (seq (:variance argument))
          (and (seq (:args argument)) (some :java-argument-bounds (t/members env actual))))
      (when-not (:generic-failure actual) (check-java-bounds! ctx node actual argument))

      :else
      (if-let [{:keys [path required]}
               (when argument
                 (some (fn [member]
                         (when (= :class (:t member))
                           (java/argument-nullness-conflict (:name member) (t/java-receiver-arguments member) argument)))
                       (t/members env actual)))]
        (report! ctx node "TSP2345"
                 (str (java/short-name class-name) " type argument " (str/join "." path)
                      (if (= :non-null required) " must be non-null" " must accept nil"))
                 :reasons #{:java-type-argument-nullness})
        (assignable! ctx node actual expected)))))

(defn- parameterized-java-callback [class-name argument]
  (when-let [{:keys [name params ret] :as erased} (when (seq (:args argument))
                                                   (java/functional-method class-name))]
    (when-let [receiver (java/functional-receiver class-name argument)]
      (when-let [method (some #(when (= params (:params %)) %)
                              (java/methods-named class-name name false receiver))]
        (let [inputs (mapv (fn [i]
                             (when-let [{input-class :class :keys [nullness argument]} (get-in method [:generic-inputs i])]
                               (let [nullness (or (get-in method [:parameter-nullness i]) nullness)]
                                 (if (= "java.lang.Object" input-class)
                                   (if (= :non-null nullness) t/some-t t/unknown)
                                   (java-element-type [input-class nullness nil argument] (java/short-name input-class))))))
                           (range (count params)))
              output (:ret method)
              nullness (or (:return-nullness method) (:type-variable-nullness method))
              arguments (:type-arguments method)]
          (cond-> (assoc erased :generic-input-types inputs :receiver receiver)
            (or (not= ret output) nullness (seq arguments))
            (assoc :generic-output {:class output
                                    :nullness nullness
                                    :argument (when (seq arguments)
                                                {:class output :args arguments
                                                 :nullness (:type-argument-nullness method)})})))))))

(defn- check-parameterized-java-callback! [ctx node type class-name argument]
  (when-let [{:keys [params generic-input-types generic-output]} (parameterized-java-callback class-name argument)]
    (doseq [member (t/read-members (:env ctx) type)
            :when (= :fn (:t member))
            :let [arity (t/dispatch-arity (:arities member) (count params))]
            :when arity]
      (doseq [[provided expected] (map vector generic-input-types (concat (:params arity) (repeat (:rest arity))))
              :when (and provided expected)]
        (assignable! ctx node provided expected))
      (when-let [{:keys [class nullness argument]} generic-output]
        (let [result (:ret arity)]
          (when (and (= :non-null nullness) (t/nilable? (:env ctx) (eff ctx result)))
            (report! ctx node "TSP2531" "Java callback result may be nil"))
          (check-java-generic-argument! ctx node result class argument))))))

(defn- check-java-generic-arguments! [ctx arg-nodes arg-types candidates]
  (when (some :generic-inputs candidates)
    (doseq [[i node type] (map vector (range) arg-nodes arg-types)
            :let [[constraint & others]
                  (distinct (map (fn [candidate]
                                   (select-keys (get-in candidate [:generic-inputs i])
                                                [:class :argument :callback-argument :null-only? :alternatives]))
                                 candidates))]
            :when (empty? others)]
      (cond
        (:null-only? constraint)
        (assignable! ctx node type t/nil-t)

        (seq (:alternatives constraint))
        (doseq [argument (sort-by pr-str (:alternatives constraint))]
          (check-java-generic-argument! ctx node type (t/java-argument-class argument) (when (map? argument) argument)))

        :else
        (let [{class-name :class :keys [argument callback-argument]} constraint
              callback-type (or callback-argument argument)
              callback-class (or (:class callback-argument) class-name)]
          (cond
            (and callback-type (some #(= :fn (:t %)) (t/read-members (:env ctx) type))
                 (java/functional-method callback-class))
            (check-parameterized-java-callback! ctx node type callback-class callback-type)

            class-name (check-java-generic-argument! ctx node type class-name argument)))))))

(defn- compiler-java-argument [ctx {:keys [op val] :as node}]
  (or (some-> (compiler-value-class ctx node) t/load-class)
      (case op
        :nil ::java-null
        :str String
        :bool Boolean
        :num (cond (instance? Long val) Long/TYPE
                   (instance? Double val) Double/TYPE
                   :else (class val))
        nil)))

(defn- more-specific-parameters? [left right]
  (and (not= left right)
       (every? true? (map (fn [^Class a ^Class b] (.isAssignableFrom b a)) left right))))

(defn- resolved-reference-signatures [inputs signatures]
  (let [applicable (filterv (fn [[_ params]]
                              (every? true? (map (fn [actual ^Class expected]
                                                  (Reflector/paramArgTypeMatch expected
                                                                               (when-not (= ::java-null actual) actual)))
                                                inputs params)))
                            signatures)]
    (when (every? (fn [[_ params]]
                    (every? true? (map (fn [actual ^Class expected]
                                        (and (not (.isPrimitive expected))
                                             (or (= ::java-null actual)
                                                 (.isAssignableFrom expected ^Class actual))))
                                      inputs params)))
                  applicable)
      (let [maximal (filterv (fn [[_ params]]
                               (not-any? #(more-specific-parameters? (second %) params) applicable))
                             applicable)
            shadowed (remove (set maximal) applicable)]
        ;; Clojure compares candidates in reflection order. This condition
        ;; only reports ambiguity when every maximal candidate beats every
        ;; discarded candidate, so reflection order cannot break the tie.
        (when (and (seq maximal)
                   (every? (fn [[_ inferior]]
                             (every? #(more-specific-parameters? (second %) inferior) maximal))
                           shadowed))
          (mapv first maximal))))))

(defn- resolve-java-overload [ctx arg-nodes candidates]
  (when (and (:java-direct? ctx) (next candidates) (<= (count candidates) 24))
    (let [inputs (mapv #(compiler-java-argument ctx %) arg-nodes)
          signatures (mapv #(vector % (mapv t/load-class (:params %))) candidates)]
      (when (and (every? some? inputs) (every? #(every? some? (second %)) signatures))
        (if-let [[exact & others] (seq (keep (fn [[method params]] (when (= inputs params) method)) signatures))]
          (when (empty? others) [exact])
          (resolved-reference-signatures inputs signatures))))))

(defn- checked-java-overloads [ctx node label arg-nodes arg-types candidates]
  ;; Clojure calls the JVM descriptor directly, with one array argument for varargs.
  (let [fits (filterv #(= (count arg-nodes) (count (:params %))) candidates)]
    (if (empty? fits)
      (report! ctx node "TSP2554"
               (str label " takes " (str/join " or " (distinct (map #(count (:params %)) candidates)))
                    " argument(s), got " (count arg-nodes)))
      (if-let [[arg targets] (ambiguous-direct-callback ctx arg-nodes arg-types fits)]
        (report! ctx arg "TSP2345"
                 (str label " has more than one matching overload for the Clojure callback ("
                      (str/join ", " targets) "). Use Java parameter tags to select one."))
        (let [argument-ctx (cond-> ctx (next fits) (dissoc :java-direct?))
              resolved (resolve-java-overload ctx arg-nodes fits)
              considered (or resolved fits)
              ok (filterv #(every? boolean (map (partial java-arg-ok? argument-ctx) arg-types (:params %))) considered)]
          (cond
            (next resolved)
            (let [methods (sort-by (juxt :params :declaring :descriptor) resolved)]
              (report! ctx node "TSP7022"
                       (str label " has ambiguous JVM overloads "
                            (str/join ", " (map #(str "(" (str/join ", " (map java/short-name (:params %))) ")")
                                                methods)))
                       :jvm-candidates (mapv #(select-keys % [:declaring :descriptor :params]) methods)))
            (seq ok)
            (do (check-java-null-arguments! argument-ctx label arg-nodes arg-types ok)
                (check-java-generic-arguments! argument-ctx arg-nodes arg-types ok)
                ok)
            :else
            (do (report-java-argument-mismatch! argument-ctx node label arg-nodes arg-types considered)
                considered)))))))

(defn- java-parameter-tags [member]
  (let [tags (some #(case (:op %)
                      :vector %
                      :map (env/attr-get % :param-tags)
                      nil)
                   (:meta member))]
    (when-not (= :nil (:op tags)) tags)))

(defn- tagged-java-overload [ctx tags label methods]
  (if-not (= :vector (:op tags))
    (report! ctx tags "TSP2345" "Java parameter tags must be a vector")
    (let [tag-classes (mapv #(if (= '_ (:val %)) '_ (env/hint-class (:file ctx) %)) (:children tags))
          matches (filter (fn [{:keys [params]}]
                            (and (= (count params) (count tag-classes))
                                 (every? true? (map #(or (= '_ %1) (= %1 %2)) tag-classes params))))
                          methods)]
      (if (= 1 (count matches))
        matches
        (report! ctx tags "TSP2345" (str "Parameter tags " (parse/unparse tags)
                                        " must identify one overload of " label))))))

(defn- possible-java-argument? [ctx ty pclass]
  (or (nil? ty)
      ;; The other arguments can rule out overloads before callback inference.
      ;; A callback's Clojure arity does not select a JVM descriptor.
      (some #(or (= :fn (:t %)) (java-arg-ok? ctx % pclass))
            (t/members (:env ctx) ty))))

(defn- java-callback-argument [method position]
  (let [{:keys [callback-argument argument]} (get-in method [:generic-inputs position])]
    (or callback-argument argument)))

(defn- java-callback-context [fits i]
  (let [methods (mapv (fn [candidate]
                        (let [class-name (nth (:params candidate) i)]
                          (when-let [{:keys [params] :as method} (java/functional-method class-name)]
                            (let [generic (parameterized-java-callback class-name (java-callback-argument candidate i))
                                  known (get-in candidate [:callback-input-types i])]
                              (assoc method :input-types
                                     (mapv (fn [j physical]
                                             (or (when (= "java.util.Optional" (:declaring candidate)) (get known j))
                                                 (get (:generic-input-types generic) j)
                                                 (get known j) (functional-input-type physical)))
                                           (range) params))))))
                      fits)]
    (when (and (seq methods) (every? some? methods) (apply = (map (juxt :params :input-types) methods)))
      {:t :fn :arities [{:params (:input-types (first methods)) :ret t/unknown}]})))

(defn- java-reify-context [fits i]
  (let [[argument & others] (distinct (map #(java-callback-argument % i) fits))]
    (when (and argument (empty? others))
      (when-let [callback (parameterized-java-callback (:class argument) argument)]
        {:argument argument :callback callback}))))

(defn- infer-java-arguments [ctx args candidates]
  (let [fits (filterv #(= (count args) (count (:params %))) candidates)
        infer-argument (fn [arg] (java-expression-type arg (infer ctx arg)))
        pending (mapv (fn [i arg]
                        (cond
                          (and (seq fits) (callback-node? ctx arg)
                               (some #(java/functional-method (nth (:params %) i)) fits)) :fn
                          (and (= 'reify (builtin-head ctx arg))
                               (some #(java-callback-argument % i) fits)) :reify))
                      (range) args)]
    (if (some identity pending)
      (let [types (mapv #(when-not %2 (infer-argument %1)) args pending)
            possible (filterv #(every? identity (map (partial possible-java-argument? ctx) types (:params %))) fits)]
        (mapv (fn [i arg ty kind]
                (case kind
                  :fn (infer ctx arg (java-callback-context possible i))
                  :reify (if-let [target (java-reify-context possible i)]
                           (java-expression-type arg (infer (assoc ctx ::java-reify-context [arg target]) arg))
                           (infer-argument arg))
                  ty))
              (range) args types pending))
      (mapv infer-argument args))))

(defn- java-receiver-fact [ctx receiver cname owner fact]
  (let [env (:env ctx)]
    (when (and receiver (t/sub? env (t/class-type cname) (t/class-type owner)))
      (fact (t/remove-nil env receiver)))))

(defn- java-receiver-element [ctx receiver cname owner]
  (java-receiver-fact ctx receiver cname owner #(java-element-info % owner)))

(defn- java-callback-return [ctx callback arity]
  (let [members (t/read-members (:env ctx) (eff ctx callback))
        signatures (map #(when (= :fn (:t %)) (seq (matching-arities % arity))) members)]
    (when (and (seq members) (every? some? signatures))
      (apply t/union (map #(eff ctx (:ret %)) (mapcat identity signatures))))))

(defn- optional-mapped-result [ctx presence returned]
  (let [empty (java-optional-result ctx :empty t/never)
        mapped (if (= t/never returned) t/never (java-optional-factory-result ctx "ofNullable" returned))]
    (case presence
      :empty empty
      :present mapped
      (t/union mapped empty))))

(defn- optional-filtered-result [ctx presence value returned]
  (cond
    (or (= :empty presence) (= (t/lit false) returned)) (java-optional-result ctx :empty t/never)
    (= t/never returned) (if (= :present presence) t/never (java-optional-result ctx :empty t/never))
    :else (java-optional-result ctx (if (= (t/lit true) returned) presence :maybe) value)))

(defn- optional-callback-result [ctx node name returned]
  (let [env (assoc (:env ctx) :strict-nil true)
        expected (t/class-type "java.util.Optional")
        unknown-result (java-optional-result ctx :maybe t/unknown)]
    (if returned
      (let [present (java-required-value ctx returned)]
        (when (t/nilable? env returned)
          (report! ctx node "TSP2531" (str "Optional." name " callback may return nil")))
        (when-not (= t/never present) (assignable! ctx node present expected))
        (t/with-assumption
         (apply t/union
                (for [member (t/read-members env present)]
                  (cond
                    (java-optional-facts ctx member) member
                    (= :never (:t member)) t/never
                    (or (not= :mismatch (:status (t/sub-result env member expected)))
                        (t/sub? env expected member)) unknown-result
                    :else t/never)))
         (t/assumption returned)))
      unknown-result)))

(defn- java-count-result [ret lower upper]
  (let [int? (= "int" ret)]
    (when (and upper (<= upper (if int? Integer/MAX_VALUE Long/MAX_VALUE)))
      (if (= lower upper)
        (if int? (t/lit (int lower)) (t/lit (long lower)))
        (assoc (t/fixed-int-range lower (inc' upper))
               :java-boxed-class (if int? "java.lang.Integer" "java.lang.Long"))))))

(defn- java-optional-method-result [ctx node receiver method arg-nodes arg-types]
  (when (and receiver (= "java.util.Optional" (:declaring method)))
    (when-let [operation (case [(:name method) (:params method)]
                           (["get" []] ["orElseThrow" []]) :value
                           ["orElse" ["java.lang.Object"]] :fallback
                           ["orElseGet" ["java.util.function.Supplier"]] :supplier
                           ["map" ["java.util.function.Function"]] :map
                           ["flatMap" ["java.util.function.Function"]] :flat-map
                           ["or" ["java.util.function.Supplier"]] :or
                           ["filter" ["java.util.function.Predicate"]] :filter
                           ["isEmpty" []] :empty
                           ["isPresent" []] :present
                           nil)]
      (let [facts (keep #(java-optional-facts ctx %) (t/read-members (:env ctx) receiver))
            arg (first arg-types)
            callback? (#{:supplier :map :filter :flat-map :or} operation)
            return-type (when callback? (java-callback-return ctx arg (if (#{:supplier :or} operation) 0 1)))
            called? (case operation
                      :flat-map (some #(not= :empty (:presence %)) facts)
                      :or (some #(not= :present (:presence %)) facts)
                      false)
            optional-return (when called? (optional-callback-result ctx (first arg-nodes) (:name method) return-type))
            nullable-supplier? (and (= :supplier operation) (some #(not= :present (:presence %)) facts)
                                    (some #(= :nil (:t %)) (t/read-members (assoc (:env ctx) :strict-nil true) arg)))
            fallback (if (= :supplier operation)
                       (if (= t/nil-t arg) t/never (or return-type t/unknown))
                       arg)]
        (when (seq facts)
          (when (and (= :value operation) (every? #(= :empty (:presence %)) facts))
            (report! ctx node "TSP2345" (str "Optional." (:name method) " requires a present value")))
          (when nullable-supplier?
            (report! ctx (first arg-nodes) "TSP2531" "Optional.orElseGet requires a supplier when empty"))
          (t/with-assumption
           (if (and (#{:map :filter :flat-map :or} operation) (= t/nil-t arg))
             t/never
             (apply t/union
                    (for [{:keys [presence value]} facts]
                      (case operation
                        :value value
                        (:fallback :supplier) (case presence
                                                :present value
                                                :empty fallback
                                                (t/union value fallback))
                        :map (optional-mapped-result ctx presence (or return-type t/unknown))
                        :filter (optional-filtered-result ctx presence value return-type)
                        :flat-map (case presence
                                    :present optional-return
                                    :empty (java-optional-result ctx :empty t/never)
                                    (t/union optional-return (java-optional-result ctx :empty t/never)))
                        :or (case presence
                              :empty optional-return
                              :present (java-optional-result ctx :present value)
                              (t/union (java-optional-result ctx :present value) optional-return))
                        (if (= :maybe presence) (t/prim :boolean) (t/lit (= operation presence)))))))
           (or (t/assumption receiver) (some t/assumption arg-types))))))))

(defn- java-list-method-result [ctx node receiver cname {:keys [name params ret]} arg-nodes arg-types]
  (when-let [operation (case [name params]
                         ["size" []] :size
                         ["isEmpty" []] :empty
                         ["get" ["int"]] :index
                         ["getFirst" []] :first
                         ["getLast" []] :last
                         ["subList" ["int" "int"]] :slice
                         ["reversed" []] :reverse
                         (["add" ["java.lang.Object"]] ["add" ["int" "java.lang.Object"]]
                          ["addFirst" ["java.lang.Object"]] ["addLast" ["java.lang.Object"]]
                          ["set" ["int" "java.lang.Object"]] ["remove" ["int"]]
                          ["removeFirst" []] ["removeLast" []]) :mutate
                         nil)]
    (java-receiver-fact
     ctx receiver cname "java.util.List"
     (fn [type]
       (let [env (:env ctx)
             members (t/read-members env type)
             items (ordered-list-items type)
             [lower upper] (length/bounds type)
             size (when (= lower upper) upper)
             [from to] (map (fn [argument]
                              (let [value (:val (t/resolve-t (:env ctx) argument))]
                                (when (and (integer? value) (<= Integer/MIN_VALUE value Integer/MAX_VALUE)) (int value))))
                            arg-types)
             index (case operation :first 0 :last (some-> size dec) :index from nil)
             view-type (cond-> (annotated-java-type ret :non-null nil)
                         (:java-factory-list? type) (assoc :java-factory-list? true)
                         (and (= :slice operation) (:java-random-access-list? type))
                         (assoc :java-random-access-list? true))
             view (fn [items] (with-java-list-items view-type items))
             fallback (cond-> view-type
                        (:java-list-elements type) (assoc :java-list-elements (:java-list-elements type)))
             failed (fn [site message] (report! ctx site "TSP330-02" message) t/never)
             result (case operation
                      (:size :empty)
                      (let [results (for [member members
                                          :let [[lo hi] (length/bounds member)]]
                                      (case operation
                                        :size (java-count-result "int" lo hi)
                                        :empty (cond (= 0 hi) (t/lit true) (pos? lo) (t/lit false))))]
                        (when (every? some? results) (apply t/union results)))

                      :mutate
                      (when (and (seq members) (every? :java-factory-list? members))
                        (report! ctx node "TSP2345" (str "List." name " cannot modify an unmodifiable list"))
                        t/never)

                      :slice
                      (cond
                        (not (and (some? from) (some? to))) fallback
                        (or (not (<= 0 from to)) (and upper (> to upper)))
                        (failed node (str "List.subList range [" from ", " to ") is invalid"
                                          (when upper (str " for size " (length/describe type)))))
                        items (view (subvec items from to))
                        (= from to) (view [])
                        :else (length/with-bounds fallback (- to from) (- to from)))

                      :reverse (if items (view (vec (rseq items))) (length/with-bounds fallback lower upper))

                      (cond
                        (and (some? index) (or (neg? index) (and upper (>= index upper))))
                        (failed (or (first arg-nodes) node)
                                (str "List." name " index " index " is out of bounds"
                                     (when upper (str " for size " (length/describe type)))))
                        (and items (some? index)) (nth items index)
                        :else (:java-list-elements type)))]
         (when result
           (t/with-assumption result (or (t/assumption type) (some t/assumption arg-types)))))))))

(defn- java-receiver-map-entry [ctx receiver cname i]
  (java-receiver-fact ctx receiver cname "java.util.Map" #(java-map-entry-info % i)))

(defn- covariant-write-input [members upper-bound]
  (when (some upper-bound members)
    {:null-only? true}))

(defn- java-input-from-element [[class-name nullness _ argument upper-bound :as info]]
  (when info
    (cond-> {:class class-name :nullness nullness :argument argument}
      upper-bound (assoc :null-only? true))))

(defn- java-write-input [members slot input]
  (let [types (into #{} (mapcat #(get (t/java-write-argument-types %) slot)) members)]
    (cond-> input
      (some #(contains? (t/java-non-null-write-args %) slot) members) (assoc :nullness :non-null)
      (and (seq types) (or (not (:class input)) (next types))) (assoc :alternatives types))))

(defn- java-collection-write-inputs [ctx receiver cname mname params]
  (let [[owner i] (case [mname params]
                    ["add" ["java.lang.Object"]]
                    [(if (t/sub? {} (t/class-type cname) (t/class-type "java.util.ListIterator"))
                       "java.util.ListIterator" "java.util.Collection") 0]
                    ["offer" ["java.lang.Object"]] ["java.util.Queue" 0]
                    (["addFirst" ["java.lang.Object"]] ["addLast" ["java.lang.Object"]])
                    ["java.util.SequencedCollection" 0]
                    (["offerFirst" ["java.lang.Object"]] ["offerLast" ["java.lang.Object"]]
                     ["push" ["java.lang.Object"]]) ["java.util.Deque" 0]
                    (["put" ["java.lang.Object"]] ["offer" ["java.lang.Object" "long" "java.util.concurrent.TimeUnit"]])
                    ["java.util.concurrent.BlockingQueue" 0]
                    (["putFirst" ["java.lang.Object"]] ["putLast" ["java.lang.Object"]]
                     ["offerFirst" ["java.lang.Object" "long" "java.util.concurrent.TimeUnit"]]
                     ["offerLast" ["java.lang.Object" "long" "java.util.concurrent.TimeUnit"]])
                    ["java.util.concurrent.BlockingDeque" 0]
                    (["transfer" ["java.lang.Object"]] ["tryTransfer" ["java.lang.Object"]]
                     ["tryTransfer" ["java.lang.Object" "long" "java.util.concurrent.TimeUnit"]])
                    ["java.util.concurrent.TransferQueue" 0]
                    ["set" ["java.lang.Object"]] ["java.util.ListIterator" 0]
                    (["add" ["int" "java.lang.Object"]]
                     ["set" ["int" "java.lang.Object"]]) ["java.util.List" 1]
                    nil)]
    (when owner
      (let [members (java-receiver-fact ctx receiver cname owner #(t/read-members (:env ctx) %))]
        (when-let [element (java-write-input members 0
                                            (or (covariant-write-input members :java-element-upper-bound)
                                                (java-input-from-element (java-receiver-element ctx receiver cname owner))))]
          {i element})))))

(defn- java-map-write-inputs [ctx receiver cname mname params]
  (if (= [mname params] ["setValue" ["java.lang.Object"]])
    (java-receiver-fact ctx receiver cname "java.util.Map$Entry"
                        (fn [type]
                          (when-let [input (java-write-input (t/read-members (:env ctx) type) 1
                                                            (java-input-from-element (second (:java-entry-fields type))))]
                            {0 input})))
    (let [positions (case [mname params]
                      (["put" ["java.lang.Object" "java.lang.Object"]]
                       ["putIfAbsent" ["java.lang.Object" "java.lang.Object"]]
                       ["replace" ["java.lang.Object" "java.lang.Object"]]) [0 1]
                      ["replace" ["java.lang.Object" "java.lang.Object" "java.lang.Object"]] [0 1 1]
                      nil)
          members (when positions
                    (java-receiver-fact ctx receiver cname "java.util.Map" #(t/read-members (:env ctx) %)))]
      (not-empty
       (into {}
             (keep-indexed (fn [i position]
                             (let [entry (or (covariant-write-input members #(java-map-upper-bound % position))
                                             (java-input-from-element (java-receiver-map-entry ctx receiver cname position)))]
                               (when-let [entry (java-write-input members position entry)]
                                 [i entry]))))
             positions)))))

(defn- java-bulk-write-inputs [ctx receiver cname mname params]
  (when-let [[owner source-class argument-position arity]
             (case [mname params]
               ["addAll" ["java.util.Collection"]] ["java.util.Collection" "java.util.Collection" 0 1]
               ["addAll" ["int" "java.util.Collection"]] ["java.util.List" "java.util.Collection" 1 1]
               ["putAll" ["java.util.Map"]] ["java.util.Map" "java.util.Map" 0 2]
               nil)]
    (let [members (java-receiver-fact ctx receiver cname owner #(t/read-members (:env ctx) %))]
      (when (some #(or (:java-write-argument-types %) (:java-write-non-null-args %)
                       (:java-element-upper-bound %) (:java-map-covariant-slots %)) members)
        (let [requirements
              (for [slot (range arity)
                    :let [{:keys [alternatives nullness]} (java-write-input members slot nil)
                          upper-bound? (some (if (= 1 arity) :java-element-upper-bound
                                                 #(contains? (:java-map-covariant-slots %) slot)) members)
                          variance (if upper-bound? :null-only :extends)]
                    argument (cond
                               upper-bound? ["java.lang.Object"]
                               (seq alternatives) alternatives
                               nullness ["java.lang.Object"])]
                {:class source-class
                 :args (assoc (vec (repeat arity "java.lang.Object")) slot argument)
                 :nullness (assoc (vec (repeat arity nil)) slot nullness)
                 :variance (assoc (vec (repeat arity :unbounded)) slot variance)})]
          (when (seq requirements)
            {argument-position {:class source-class :alternatives (set requirements)}}))))))

(defn- java-read-element [ctx receiver cname mname params]
  (case [mname params]
    ["next" []] (java-receiver-element ctx receiver cname "java.util.Iterator")
    ["nextElement" []] (java-receiver-element ctx receiver cname "java.util.Enumeration")
    ["previous" []] (java-receiver-element ctx receiver cname "java.util.ListIterator")
    (["get" ["int"]] ["set" ["int" "java.lang.Object"]])
    (java-receiver-element ctx receiver cname "java.util.List")
    (["peek" []] ["poll" []] ["poll" ["long" "java.util.concurrent.TimeUnit"]])
    (some-> (java-receiver-element ctx receiver cname "java.util.Queue") (assoc 1 nil))
    (["peekFirst" []] ["peekLast" []] ["pollFirst" []] ["pollLast" []]
     ["pollFirst" ["long" "java.util.concurrent.TimeUnit"]] ["pollLast" ["long" "java.util.concurrent.TimeUnit"]])
    (some-> (java-receiver-element ctx receiver cname "java.util.Deque") (assoc 1 nil))
    (["get" ["java.lang.Object"]]
     ["remove" ["java.lang.Object"]]
     ["put" ["java.lang.Object" "java.lang.Object"]]
     ["putIfAbsent" ["java.lang.Object" "java.lang.Object"]]
     ["replace" ["java.lang.Object" "java.lang.Object"]])
    (some-> (java-receiver-map-entry ctx receiver cname 1) (assoc 1 nil))
    ["getOrDefault" ["java.lang.Object" "java.lang.Object"]]
    (java-receiver-map-entry ctx receiver cname 1)
    nil))

(defn- java-returned-element [ctx receiver cname mname params]
  (case [mname params]
    ["iterator" []] (or (java-receiver-element ctx receiver cname "java.lang.Iterable")
                        (java-receiver-element ctx receiver cname "java.util.stream.Stream"))
    (["listIterator" []] ["listIterator" ["int"]])
    (java-receiver-element ctx receiver cname "java.util.List")
    ["subList" ["int" "int"]] (java-receiver-element ctx receiver cname "java.util.List")
    ["reversed" []] (java-receiver-element ctx receiver cname "java.util.SequencedCollection")
    (["stream" []] ["parallelStream" []])
    (java-receiver-element ctx receiver cname "java.util.Collection")
    ["filter" ["java.util.function.Predicate"]]
    (java-receiver-element ctx receiver cname "java.util.stream.Stream")
    ["values" []]
    (java-receiver-map-entry ctx receiver cname 1)
    ["keySet" []]
    (java-receiver-map-entry ctx receiver cname 0)
    ["entrySet" []]
    (when-let [fields (java-receiver-fact ctx receiver cname "java.util.Map" java-map-entry-fields)]
      ["java.util.Map$Entry" :non-null fields])
    nil))

(defn- java-method-element [ctx receiver cname mname method]
  (let [[class-name nullness fields argument :as inherited] (java-returned-element ctx receiver cname mname (:params method))]
    (if-let [declared (:element-class method)]
      (let [same-class? (= declared class-name)]
        (let [nullness (or (:element-nullness method) (when same-class? nullness))]
          (if (and same-class? argument)
            [declared nullness fields argument]
            (cond-> [declared nullness] (and same-class? fields) (conj fields)))))
      inherited)))

(defn- java-view-upper-bound [ctx receiver cname {:keys [name params] :as method}]
  (or (:element-upper-bound method)
      (when-let [slot (case [name params]
                        ["keySet" []] 0
                        ["values" []] 1
                        nil)]
        (java-receiver-fact ctx receiver cname "java.util.Map" #(java-map-upper-bound % slot)))
      (let [owners (case [name params]
                     ["iterator" []] ["java.lang.Iterable" "java.util.stream.Stream"]
                     (["listIterator" []] ["listIterator" ["int"]] ["subList" ["int" "int"]]) ["java.util.List"]
                     ["reversed" []] ["java.util.SequencedCollection"]
                     (["stream" []] ["parallelStream" []]) ["java.util.Collection"]
                     ["filter" ["java.util.function.Predicate"]] ["java.util.stream.Stream"]
                     nil)]
        (some #(java-receiver-fact ctx receiver cname % :java-element-upper-bound) owners))))

(defn- java-view-write-facts [ctx receiver cname {:keys [name params]}]
  (let [collection-owner (case [name params]
                           (["listIterator" []] ["listIterator" ["int"]] ["subList" ["int" "int"]]) "java.util.List"
                           ["reversed" []] "java.util.SequencedCollection"
                           nil)]
    (cond
      collection-owner
      (java-receiver-fact ctx receiver cname collection-owner
                          #(select-keys % [:java-write-non-null-args :java-write-argument-types]))

      (#{["keySet" []] ["values" []]} [name params])
      (let [slot (if (= "keySet" name) 0 1)]
        (java-receiver-fact ctx receiver cname "java.util.Map"
                            #(let [types (get (:java-write-argument-types %) slot)]
                               (cond-> {}
                                 (contains? (t/java-non-null-write-args %) slot) (assoc :java-write-non-null-args #{0})
                                 (seq types) (assoc :java-write-argument-types {0 types}))))))))

(defn- java-view-argument-bounds [ctx receiver cname {:keys [name params ret argument-bounds]}]
  (or argument-bounds
      (when (and (= "java.util.List" ret) (#{["subList" ["int" "int"]] ["reversed" []]} [name params]))
        (java-receiver-fact
         ctx receiver cname ret
         (fn [member]
           (when (:java-argument-bounds member)
             (let [[slot] (java/super-type-arguments (:name member) (java-bound-receiver member) ret)]
               (when (:variance slot)
                 {:class ret :args [(:argument slot)] :variance [(:variance slot)] :nullness [(:nullness slot)]}))))))))

(defn- java-map-content-members [ctx receiver]
  (let [members (remove #(= :nil (:t %)) (t/read-members (:env ctx) receiver))]
    (when (and (seq members) (every? :java-map-content members)) members)))

(defn- java-map-callback-values [ctx receiver name params]
  (when (and receiver (= ["forEach" ["java.util.function.BiConsumer"]] [name params]))
    (when-let [members (java-map-content-members ctx receiver)]
      (let [contents (map :java-map-content members)]
        [(apply t/union (map :keys contents)) (apply t/union (map :values contents))]))))

(defn- java-stream-callback? [name params]
  (#{["map" ["java.util.function.Function"]] ["filter" ["java.util.function.Predicate"]]} [name params]))

(defn- java-stream-callback-values [ctx receiver cname name params]
  (when (and receiver (java-stream-callback? name params)
             (t/sub? (:env ctx) (t/class-type cname) (t/class-type "java.util.stream.Stream")))
    (let [members (remove #(= :nil (:t %)) (t/read-members (:env ctx) receiver))]
      (when (and (seq members) (every? :java-element-value members))
        (let [element (apply t/union (map :java-element-value members))]
          (when-not (= t/never element) [element]))))))

(defn- java-callback-inputs [ctx receiver cname mname params]
  (or (java-map-callback-values ctx receiver mname params)
      (java-stream-callback-values ctx receiver cname mname params)
      (if (and (= "java.util.Optional" cname)
               (#{["map" ["java.util.function.Function"]] ["flatMap" ["java.util.function.Function"]]
                  ["filter" ["java.util.function.Predicate"]]} [mname params]))
        (let [value (apply t/union (keep #(:value (java-optional-facts ctx %)) (t/read-members (:env ctx) receiver)))]
          (when-not (= t/never value) [value]))
        (let [elements (case [mname params]
                         ["forEach" ["java.util.function.Consumer"]]
                         [(java-receiver-element ctx receiver cname "java.lang.Iterable")]
                         ["filter" ["java.util.function.Predicate"]]
                         [(java-receiver-element ctx receiver cname "java.util.stream.Stream")]
                         ["forEach" ["java.util.function.BiConsumer"]]
                         [(java-receiver-map-entry ctx receiver cname 0)
                          (java-receiver-map-entry ctx receiver cname 1)]
                         nil)]
          (when (some some? elements)
            (mapv #(java-element-type % (some-> (first %) java/short-name)) elements))))))

(defn- unavailable-java-contract! [ctx node cname reason]
  (let [code (if (#{:class-not-found :class-dependency-not-found} reason) "TSP510-01" "TSP510-02")]
    (coverage/uncovered! ctx node reason)
    (when (#{:warning :error} (get-in ctx [:opts :levels (symbol code)]))
      (report! ctx node code (str "cannot read JVM contract for " cname " (" (name reason) ")")
               :severity :warning :reasons #{reason}))))

(defn- java-map-default-method? [ctx cname method]
  (and (= "getOrDefault" (:name method))
       (= "(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;" (:descriptor method))
       (not= :non-null (:return-nullness method))
       (t/sub? (:env ctx) (t/class-type (:lookup-class method cname)) (t/class-type "java.util.Map"))))

(defn- java-map-key-presence [{:keys [type optional?]}]
  (cond (= t/never type) false
        (not optional?) true))

(defn- java-map-method-result [ctx node receiver {:keys [name params ret]} args]
  (when-let [operation (case [name params]
                         (["get" ["java.lang.Object"]] ["getOrDefault" ["java.lang.Object" "java.lang.Object"]]) :lookup
                         ["containsKey" ["java.lang.Object"]] :contains
                         ["size" []] :size
                         ["isEmpty" []] :empty
                         (["keySet" []] ["values" []] ["entrySet" []]) :view
                         (["put" ["java.lang.Object" "java.lang.Object"]]
                          ["putAll" ["java.util.Map"]] ["clear" []]
                          ["putIfAbsent" ["java.lang.Object" "java.lang.Object"]]
                          ["remove" ["java.lang.Object"]] ["remove" ["java.lang.Object" "java.lang.Object"]]
                          ["replace" ["java.lang.Object" "java.lang.Object"]]
                          ["replace" ["java.lang.Object" "java.lang.Object" "java.lang.Object"]]
                          ["compute" ["java.lang.Object" "java.util.function.BiFunction"]]
                          ["computeIfAbsent" ["java.lang.Object" "java.util.function.Function"]]
                          ["computeIfPresent" ["java.lang.Object" "java.util.function.BiFunction"]]
                          ["merge" ["java.lang.Object" "java.lang.Object" "java.util.function.BiFunction"]]
                          ["replaceAll" ["java.util.function.BiFunction"]]) :mutate
                         nil)]
    (when-let [members (java-map-content-members ctx receiver)]
      (if (= :mutate operation)
        (when (every? #(get-in % [:java-map-content :unmodifiable?]) members)
          (report! ctx node "TSP2345" (str "Map." name " cannot modify an unmodifiable map"))
          t/never)
        (let [results (for [member members]
                        (case operation
                          :size (apply java-count-result "int" (length/bounds member))
                          :empty (let [[lo hi] (length/bounds member)]
                                   (cond (= 0 hi) (t/lit true) (pos? lo) (t/lit false)))
                          :view (let [element (case name
                                                "keySet" (java-map-entry-type member 0)
                                                "values" (java-map-entry-type member 1)
                                                (java-map-content-entry member))]
                                  (apply length/with-bounds
                                         (assoc (annotated-java-type ret :non-null nil) :java-element-value element)
                                         (length/bounds member)))
                          :contains (let [present? (java-map-key-presence (java-map-content-lookup ctx member (first args)))]
                                      (if (some? present?) (t/lit present?) (t/prim :boolean)))
                          :lookup (let [{:keys [type optional?]} (java-map-content-lookup ctx member (first args))]
                                    (if optional? (t/union type (get args 1 t/nil-t)) type))))]
          (when (every? some? results)
            (t/with-assumption (apply t/union results) (or (t/assumption receiver) (some t/assumption args)))))))))

(defn- java-element-method-result [ctx receiver cname {:keys [name params ret]}]
  (case [name params]
    ["iterator" []]
    (when-let [element (or (java-receiver-fact ctx receiver cname "java.lang.Iterable" :java-element-value)
                          (java-receiver-fact ctx receiver cname "java.util.stream.BaseStream" :java-element-value))]
      (assoc (annotated-java-type ret :non-null nil) :java-element-value element))

    ["next" []]
    (java-receiver-fact ctx receiver cname "java.util.Iterator" :java-element-value)

    (["size" []] ["isEmpty" []])
    (java-receiver-fact ctx receiver cname "java.util.Collection"
                        (fn [type]
                          (when (:java-element-value type)
                            (let [[lower upper] (length/bounds type)]
                              (if (= "size" name)
                                (java-count-result "int" lower upper)
                                (cond (= 0 upper) (t/lit true) (pos? lower) (t/lit false)))))))

    nil))

(def ^:private throwable-cause-type (t/union t/nil-t (t/class-type "java.lang.Throwable")))
(def ^:private throwable-message-type (t/union t/nil-t (t/prim :string)))

(defn- stored-exception-value [ctx value expected]
  (let [env (assoc (:env ctx) :strict-nil true)
        value (t/resolve-t env value)]
    (if (guards/proves? env value expected) value expected)))

(defn- java-exception-value [cname fields arguments]
  (t/with-assumption
   (vary-meta (assoc (annotated-java-type cname :non-null nil) :java-exception fields)
              assoc ::exact-jvm-class true)
   (some t/assumption arguments)))

(defn- exception-info-value [ctx [message data cause :as arguments]]
  (let [env (assoc (:env ctx) :strict-nil true)
        map-type (t/prim :map)
        data (apply t/union
                    (for [member (t/read-members env data)]
                      (cond
                        (= t/nil-t member) empty-map-shape
                        (guards/proves? env member map-type) (dissoc member :fresh)
                        :else map-type)))
        fields {:data data
                :message (stored-exception-value ctx message throwable-message-type)
                :cause (stored-exception-value ctx (or cause t/nil-t) throwable-cause-type)}]
    (java-exception-value "clojure.lang.ExceptionInfo" fields arguments)))

(defn- standard-exception-constructor-result [ctx cname candidates [message cause :as arguments]]
  (when (and (#{"java.lang.Throwable" "java.lang.Exception" "java.lang.RuntimeException"
                "java.lang.IllegalArgumentException" "java.lang.IllegalStateException"
                "java.lang.UnsupportedOperationException" "java.lang.NumberFormatException"} cname)
             (= 1 (count candidates)))
    (let [fields (case (:params (first candidates))
                   [] {:message t/nil-t}
                   ["java.lang.String"] {:message (stored-exception-value ctx message throwable-message-type)}
                   ["java.lang.String" "java.lang.Throwable"]
                   {:message (stored-exception-value ctx message throwable-message-type)
                    :cause (stored-exception-value ctx cause throwable-cause-type)}
                   ["java.lang.Throwable"]
                   {:message (if (= t/nil-t message) t/nil-t throwable-message-type)
                    :cause (stored-exception-value ctx message throwable-cause-type)}
                   nil)]
      (when fields (java-exception-value cname fields arguments)))))

(defn- java-exception-method-result [ctx node receiver cname {:keys [name params]} arguments]
  (if (= ["initCause" ["java.lang.Throwable"]] [name params])
    (java-receiver-fact
     ctx receiver cname "java.lang.Throwable"
     (fn [type]
       (when-let [fields (:java-exception type)]
         (if (contains? fields :cause)
           (do (report! ctx node "TSP2345" "Throwable.initCause requires an uninitialized cause") t/never)
           (let [cause (first arguments)]
             (t/with-assumption
              (assoc-in type [:java-exception :cause] (stored-exception-value ctx cause throwable-cause-type))
              (or (t/assumption receiver) (t/assumption cause))))))))
    (when (empty? params)
      (when-let [[owner key] (case name
                               ("getMessage" "getLocalizedMessage") ["java.lang.Throwable" :message]
                               "getCause" ["java.lang.Throwable" :cause]
                               "getData" ["clojure.lang.IExceptionInfo" :data]
                               nil)]
        (java-receiver-fact ctx receiver cname owner #(get-in % [:java-exception key]))))))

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

(defn- java-call [ctx node member-node cname mname static? arg-nodes field-fallback
                  & [{:keys [tags receiver overloads source-class]}]]
  (let [member (when receiver (t/remove-nil (:env ctx) receiver))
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
                (or overloads (java/methods-named cname mname static? receiver-type)))
        field (when (and (empty? arg-nodes)
                               (case field-fallback
                                 :no-methods (empty? ms)
                                 :no-zero-arg-method (not-any? #(empty? (:params %)) ms)
                                 false))
                (java/field-info cname mname static? receiver-type))
        shown (java/short-name (or source-class cname))
        label (str shown "." mname)
        methods (when (and (not field) (seq ms)) (if tags (tagged-java-overload ctx tags label ms) ms))
        arg-types (infer-java-arguments ctx arg-nodes methods)
        failure (when (and (not source-class) (not field) (empty? ms))
                  (java/method-resolution-failure cname))
        result
        (cond
          failure (do (unavailable-java-contract! ctx member-node cname failure) (t/unknown-from :unresolved-java))
          (not (java/has-class? cname)) t/unknown
          field (java-field-type field)
          (empty? ms) (do (report! ctx member-node "TSP2339"
                                   (str shown " has no " (when static? "static ") "method " mname
                                        (hint-suffix (symbol mname) (map symbol (java/method-names cname)))))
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
                                                         (java-receiver-fact ctx receiver owner "java.util.Map$Entry" :java-entry-items))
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
                                             (java-ret ctx member-node owner
                                                       (cond-> method
                                                         element (assoc :ret element)
                                                         (and x509? (= "generateCertificate" mname))
                                                         (assoc :ret "java.security.cert.X509Certificate")
                                                         (and element-nullness (nil? (:return-nullness method)))
                                                         (assoc :return-nullness element-nullness))
                                                       arg-nodes arg-types))
                                  result (cond-> result
                                           fields (with-java-class-facts {:java-entry-fields fields})
                                           argument (with-java-class-facts (nested-java-argument-facts argument))
                                           (and x509? (= "generateCertificates" mname))
                                           (with-java-class-facts {:java-element-upper-bound "java.security.cert.X509Certificate"}))]]
                        result))]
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
              ;; The overloads still share these return contracts.
              (cond
                (and (seq candidates) (every? java-list-of? candidates)) (annotated-java-type "java.util.List" :non-null nil)
                (and (seq candidates) (every? java-stream-factory? candidates)) (annotated-java-type "java.util.stream.Stream" :non-null nil)
                index-check? (apply t/union rets)
                :else t/unknown))))]
    (if (some #(= :never (:t %)) (cons receiver arg-types)) t/never result)))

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
      failure (t/unknown-from :unresolved-java)
      (:record source-match)
      (let [record (specialize-record-return ctx node source-match arg-types)]
        (if-let [extension-index (:record-extension-index source-match)]
          (record-with-extension ctx record (nth arg-types extension-index))
          record))
      (and (= "clojure.lang.ExceptionInfo" cname) (#{2 3} (count arg-types)))
      (exception-info-value ctx arg-types)
      ;; Direct instantiation of Object produces a concrete value.
      (= cname "java.lang.Object") (with-meta {:t :class :name cname} {::exact-jvm-class true})
      (= cname "java.lang.Boolean") (assoc (t/class-type cname) ::guards/new-boolean true)
      cname (or (standard-exception-constructor-result ctx cname candidates arg-types)
                (vary-meta (jvm-value-type cname) assoc ::exact-jvm-class true))
      :else t/unknown)))

(defn- java-receiver-type [ctx target]
  (let [actual (java-expression-type target (infer ctx target))
        hinted (env/hint-type (:file ctx) target)
        env (:env ctx)]
    ;; Compatible hints must not erase known nullability or its provenance.
    (eff ctx (if (and hinted
                      (or (#{:unknown :any} (:t actual))
                          (not (t/sub? env (t/remove-nil env actual) hinted))))
               (hinted-value-type env actual hinted) actual))))

(defn- check-nil-receiver! [ctx target ty]
  (when (t/nilable? (:env ctx) ty)
    (report! ctx target "TSP2531"
             (str (if (= :nil (:op target)) "Receiver" (parse/unparse target))
                  (if (= :nil (:t ty)) " is nil" " may be nil")
                  (when-let [w (or (:null-return (meta ty)) (when (= :sym (:op target)) (get-in ctx [:why (:val target)])))]
                    (str ": " w))))))

(defn- qualified-instance-call [ctx node member cname args]
  (let [[target & arg-nodes] args
        mname (munge (subs (name (:val member)) 1))]
    (if-not target
      (do (report! ctx node "TSP2554" (str (:val member) " expects a receiver"))
          t/unknown)
      (let [actual (java-receiver-type ctx target)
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

(defn- instance-field-read [ctx target member-node fname]
  (let [ty (java-receiver-type ctx target)]
    (if (= :never (:t ty))
      t/never
      (java-field-read ctx member-node (instance-field-owner ctx target ty) fname false ty))))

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

(defn- interface-overloads [interfaces mname]
  (->> (for [owner interfaces
             method (java/methods-named owner mname false)]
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

(defn- method-call [ctx node target member-node mname arg-nodes field-fallback]
  (let [tty (java-receiver-type ctx target)
        env (:env ctx)
        inferred (class-of ctx tty)
        hinted (if-let [tag (env/tag-node target)]
                 (env/hint-class (:file ctx) tag)
                 (case (:op target)
                   :sym (or (get-in ctx [:compiler-local-classes (:val target)])
                            (compiler-var-class ctx (:val target)))
                   :vector (compiler-vector-class ctx target)
                   nil))
        member (single-member ctx (t/remove-nil env tty))
        multiple-parents? (anonymous-java-parents? env member)
        hinted-arity? (when (and multiple-parents? hinted)
                        (some #(= (count arg-nodes) (count (:params %)))
                              (java/methods-named hinted mname false)))
        direct? (cond
                  (and multiple-parents? hinted) hinted-arity?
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
                    source-class (interface-overloads interfaces mname)
                    generated-parents (interface-overloads generated-parents mname))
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
        (when (and (#{:unknown :any} (:t unclassified)) (not (compiler-knows? ctx target)))
          (report! ctx node "TSP7020" (str "reflective call: the type of " (parse/unparse target) " is unknown")
                   :severity :warning))
        (if (some #(= :never (:t %)) arg-types) t/never t/unknown))
      :else
      (do
        (check-nil-receiver! ctx target tty)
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
                         :fixes [{:title (str "Add hint ^" hint) :risk (receiver-hint-risk ctx tty (or source-class cname) methods arg-nodes)
                                  :edits [{:range {:start [(:row (:pos target)) (:col (:pos target))]
                                                   :end [(:row (:pos target)) (:col (:pos target))]}
                                           :text (str "^" hint " ")}]}])))))
        (java-call (assoc ctx :java-direct? direct?)
                   node member-node cname mname false arg-nodes field-fallback
                   {:receiver tty :overloads overloads :source-class source-class})))))

;; ---- special forms ----

(defmulti special (fn [_ctx _node head] head) :default ::none)

(doseq [head env/potemkin-import-macros]
  (defmethod special head [ctx node _]
    (let [imports (env/imported-vars head node)]
      (doseq [{:keys [source node]} imports
              :when (qualified-symbol? (env/resolve-sym (:file ctx) source))]
        (resolve-var ctx source node))
      (cond
        (seq imports) (t/class-type "clojure.lang.Var")
        (and (#{'potemkin/import-vars 'potemkin.namespaces/import-vars} head)
             (empty? (args-of node))) t/nil-t
        :else t/unknown))))
(defmethod special ::none [_ _ _] ::none)

(defn- regex-match-type [{groups :regex-groups required :regex-required-groups}]
  (let [text (t/prim :string)]
    (if (zero? groups)
      text
      (t/tuple (into [text]
                     (map #(if (contains? required %) text (t/union text t/nil-t)))
                     (range 1 (inc groups)))))))

(defn- regex-literal-type [node]
  (let [facts (when (and (empty? (:directives node)) (not (env/tag-node node)))
                (some-> (:pattern node) regex/capture-facts))]
    (merge (t/class-type "java.util.regex.Pattern") facts)))

(defn- fresh-matcher-pattern [ctx node matcher-type]
  (when (and (= :list (:op node)) (= "java.util.regex.Matcher" (:name matcher-type))
             (not (:guards-disabled? ctx)) (empty? (:directives node)) (not (env/tag-node node)))
    (let [[operator receiver match-input & extra] (:children node)
          head (builtin-head ctx node)
          sym (:val operator)
          pattern (cond
                    (= 're-matcher head)
                    (when (and match-input (empty? extra)
                               (not (get-in ctx [:env :var-declarations 'clojure.core/re-matcher :root-may-change?])))
                      receiver)

                    (or (= '.matcher head)
                        (and (symbol? sym) (= ".matcher" (name sym))
                             (= "java.util.regex.Pattern" (java-static? ctx sym))))
                    (when (and match-input (empty? extra)) receiver)

                    (= '. head)
                    (when (and (= 'matcher (:val match-input)) (= 1 (count extra))) receiver))]
      (when pattern
        (let [type (t/resolve-t (:env ctx) (quietly ctx pattern))]
          (when (= "java.util.regex.Pattern" (:name type)) type))))))

(defn- checked-regex-match [ctx node operation result-type]
  (let [head (first (:children node))
        args (args-of node)
        {:keys [type]} (read-var ctx (:val head) head :call)
        arg-types (mapv #(infer ctx %) args)
        arity (count args)
        pattern (case arity
                  2 (t/resolve-t (:env ctx) (first arg-types))
                  1 (when (= 're-find operation)
                      (fresh-matcher-pattern ctx (first args) (t/resolve-t (:env ctx) (first arg-types))))
                  nil)
        groups (:regex-groups pattern)
        type (if (and (some? groups) (< groups map-path-budget))
               (update type :arities
                       (fn [arities]
                         (mapv #(if (= arity (t/arity-minimum %))
                                  (assoc % :ret (t/union t/nil-t (result-type (regex-match-type pattern)))) %)
                               arities)))
               type)]
    (call-fn ctx node (str (:val head)) type args arg-types)))

(doseq [head '[re-find re-matches]]
  (defmethod special head [ctx node operation]
    (checked-regex-match ctx node operation identity)))

(defmethod special 're-seq [ctx node operation]
  (checked-regex-match ctx node operation #(length/with-bounds {:t :coll :kind :seq :of %} 1 nil)))

(defmethod special 're-pattern [ctx node _]
  (let [head (first (:children node))
        args (args-of node)
        {:keys [type]} (read-var ctx (:val head) head :call)
        arg-types (mapv #(infer ctx %) args)
        ret (call-fn ctx node (str (:val head)) type args arg-types)
        source (when (= 1 (count args)) (t/resolve-t (:env ctx) (first arg-types)))
        facts (if (and (= :lit (:t source)) (string? (:val source)))
                (regex/capture-facts (:val source))
                (select-keys source [:regex-groups :regex-required-groups]))]
    (cond-> ret
      (and (seq facts) (= "java.util.regex.Pattern" (:name ret))) (merge facts))))

(defn- literal-regex-alternatives [pattern]
  (when (and pattern (<= (count pattern) 256))
    (let [alternatives (re-seq #"(?:\\[\\|.*+?()\[\]{}^$nrtfae]|[^\\|.*+?()\[\]{}^$])+" pattern)]
      (when (and (seq alternatives) (= pattern (str/join "|" alternatives)))
        (mapv #(str/replace % #"\\(.)"
                            (fn [[_ ch]] (get {"n" "\n" "r" "\r" "t" "\t" "f" "\f"
                                               "a" "\u0007" "e" "\u001b"} ch ch)))
              alternatives)))))

(defn- regex-replacement-keys [ctx operation pattern text]
  (when-let [alternatives (literal-regex-alternatives (:pattern pattern))]
    (let [{:keys [t val]} (t/resolve-t (:env ctx) text)]
      (if (and (= :lit t) (string? val) (<= (count val) 4096))
        ;; The restricted pattern contains only literal strings and alternation.
        (let [matches (re-seq (Pattern/compile (:pattern pattern)) val)]
          (distinct (if (= operation 'clojure.string/replace-first) (take 1 matches) matches)))
        (distinct alternatives)))))

(defn- regex-replacement-map-signature [ctx operation pattern text replacement source input]
  (when (and (= (t/prim :string) input) (spread-map-target? (t/members (:env ctx) source)))
    (when-let [keys (regex-replacement-keys ctx operation pattern text)]
      (let [values (map #(apply-map-lookup ctx replacement "replacement map" source [(t/lit %)]) keys)]
        {:t :fn :arities [{:params [input] :ret (apply t/union values)}]}))))

(doseq [operation '[clojure.string/replace clojure.string/replace-first]]
  (defmethod special operation [ctx node _]
    (let [[text pattern replacement :as args] (args-of node)
          head (first (:children node))
          {:keys [type]} (read-var ctx (:val head) head :call)]
      (if (not= 3 (count args))
        (call-fn ctx node (str (:val head)) type args)
        (let [text-type (infer ctx text)
              pattern-type (infer ctx pattern)
              shape (t/resolve-t (:env ctx) pattern-type)
              groups (:regex-groups shape)
              input (when (and (some? groups) (< groups map-path-budget))
                      (cond-> (regex-match-type shape)
                        (pos? groups) (vary-meta assoc ::t/tuple-contract true)))
              type (cond-> type
                     input (update :arities
                                   (fn [arities]
                                     (mapv #(if (= :fn (get-in % [:params 2 :t]))
                                              (assoc-in % [:params 2 :arities 0 :params 0] input)
                                              %)
                                           arities))))
              expected (when (and input (callback-node? ctx replacement))
                         (direct-callback-context [input] false))
              replacement-type (infer ctx replacement expected)
              replacement-type (or (regex-replacement-map-signature ctx operation pattern text-type
                                                                   replacement replacement-type input)
                                   replacement-type)]
          (call-fn ctx node (str (:val head)) type args [text-type pattern-type replacement-type]))))))

(defmethod special '. [ctx node _]
  (let [[receiver raw-member & trailing :as args] (args-of node)
        grouped? (= :list (:op raw-member))
        [member & arg-nodes] (if grouped? (:children raw-member) (cons raw-member trailing))]
    (cond
      (< (count args) 2)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" ". expects a receiver and a member")
          t/unknown)

      (not= :sym (:op member))
      (do (infer ctx receiver)
          (run! #(infer ctx %) arg-nodes)
          (report! ctx (or member raw-member) "TSP2345" "Expected a Java member name")
          t/unknown)

      :else
      (let [member-name (name (:val member))
            static-class (dot-static-class ctx receiver)
            field-fallback (when-not grouped? :no-zero-arg-method)]
        (when static-class (record! ctx receiver (t/class-type "java.lang.Class")))
        (cond
          (and (not grouped?) (empty? arg-nodes) (str/starts-with? member-name "-"))
          (let [fname (munge (subs member-name 1))]
            (if static-class
              (java-field-read ctx member static-class fname true)
              (instance-field-read ctx receiver member fname)))

          static-class
          (java-call ctx node member static-class (munge member-name) true arg-nodes field-fallback)

          :else
          (method-call ctx node receiver member (munge member-name) arg-nodes field-fallback))))))

(defmethod special '.. [ctx node _]
  (let [[receiver & members] (args-of node)]
    (if (seq members)
      (infer ctx (reduce (fn [target member]
                           {:op :list :pos (:pos member) :synthetic true
                            :children [{:op :sym :val '.} target member]})
                         receiver members))
      (do (report! ctx node "TSP2554" ".. expects a receiver and at least one member")
          t/unknown))))

(def ^:private opaque-declarations
  (into '#{ns comment declare require import in-ns defmacro defprotocol defmulti
           definterface clojure.spec.alpha/def clojure.spec.alpha/fdef}
        (concat env/potemkin-record-macros env/potemkin-protocol-macros
                env/potemkin-interface-macros env/potemkin-type-macros env/potemkin-map-type-macros)))

(doseq [h opaque-declarations]
  (defmethod special h [_ _ _] t/unknown))

(defmethod special 'clojure.spec.alpha/with-gen [ctx node _]
  (let [inputs (mapv #(infer ctx %) (args-of node))]
    (cond
      (not= 2 (count inputs))
      (do (report! ctx node "TSP2554" "s/with-gen expects two arguments") t/unknown)

      (some #{t/never} inputs) t/never
      :else t/unknown)))

(defmethod special 'clojure.spec.alpha/conform [ctx node _]
  (let [[spec value :as args] (args-of node)]
    (if (= 2 (count args))
      (let [spec-type (infer ctx spec)
            value-type (infer ctx value)
            form (when (or (and (= :kw (:op spec)) (literal-node? spec))
                           (#{'clojure.spec.alpha/or 'clojure.spec.alpha/spec
                              'clojure.spec.alpha/and 'clojure.spec.alpha/with-gen
                              'clojure.spec.alpha/nonconforming 'clojure.spec.alpha/nilable
                              'clojure.spec.alpha/keys 'clojure.spec.alpha/tuple
                              'clojure.spec.alpha/merge 'clojure.spec.alpha/map-of
                              'clojure.spec.alpha/coll-of}
                            (builtin-head ctx spec)))
                   (parse/node->data spec))
            result (when form
                     (conform/value-result (:env ctx)
                                            (assoc (env/type-ctx (:file ctx) nil)
                                                   :locals (:locals ctx)
                                                   :defined-symbols (get-in ctx [:env :ns-defs (get-in ctx [:file :ns])]))
                                            form))]
        (when (and *spec-uses* (qualified-keyword? form) (not (:quiet ctx)) (not (:synthetic node)))
          (swap! *spec-uses* conj {:spec form :kind :conform :file (get-in ctx [:file :file]) :pos (:pos spec)}))
        (if (some #{t/never} [spec-type value-type]) t/never (or result t/unknown)))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "s/conform expects two arguments")
          t/unknown))))

(defmethod special 'clojure.spec.alpha/invalid? [ctx node _]
  (let [[value :as args] (args-of node)]
    (if (= 1 (count args))
      (let [leaves (t/members (:env ctx) (eff ctx (infer ctx value)))
            parts (map #(invalid-parts ctx %) leaves)]
        (apply t/union (concat (when (some first parts) [(t/lit true)])
                               (when (some second parts) [(t/lit false)]))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "s/invalid? expects one argument")
          t/unknown))))

(defn- var-object-type [sym]
  (assoc (t/class-type "clojure.lang.Var") :var-symbols #{sym}))

(defn- var-reference [ctx [target & more]]
  (if (and (= :sym (:op target)) (empty? more))
    (let [{:keys [sym]} (resolve-var (assoc ctx :var-reference? true) (:val target) target)]
      (record-var-use! ctx sym target :var)
      (var-object-type sym))
    t/unknown))

(defmethod special 'var [ctx node _]
  (var-reference ctx (args-of node)))

(defn- known-var-value [ctx node sym]
  (let [env (:env ctx)
        {:keys [dynamic? tracks-root? initializers root-may-change?]} (get-in env [:var-declarations sym])
        definition (get-in env [:vars sym])]
    (when-not (or dynamic? (dynamic-definition? definition))
      (cond
        (and tracks-root? (not (root-initialized? ctx sym initializers node)))
        (do (report-unbound-var! ctx node sym) t/unknown)

        (and (not root-may-change?) (= 1 (get-in env [:root-definitions sym])))
        (var-type ctx sym)

        (and (not root-may-change?) (contains? core/table sym))
        (lookup-var-type ctx sym)))))

(defn- referenced-var-value [ctx node member]
  (when (and (:var-symbols member) (not (:guards-disabled? ctx)))
    (let [value (apply t/union (map #(or (known-var-value ctx node %) t/unknown) (:var-symbols member)))]
      (when-not (= :unknown (:t value))
        (t/with-assumption value (t/assumption member))))))

(defn- list-value-type [ctx items]
  (assoc (t/tuple items (literal-element-type ctx items))
         :kind :seq
         :jvm-class (if (seq items) "clojure.lang.PersistentList" "clojure.lang.PersistentList$EmptyList")))

(defn- quoted-data-type [ctx node]
  (let [children (:children node)]
    (case (:op node)
      (:sym :kw :str :num :bool) (t/lit (:val node))
      :nil t/nil-t
      :char (t/class-type "java.lang.Character")
      :list (list-value-type ctx (mapv #(quoted-data-type ctx %) children))
      :vector (let [items (mapv #(quoted-data-type ctx %) children)]
                (t/tuple items (literal-element-type ctx items)))
      :map (let [pairs (partition 2 children)
                 keys (map (fn [[k]] (if (#{:sym :kw :str :bool} (:op k)) (:val k) (integer-map-key k))) pairs)]
             (if (every? some? keys)
               (assoc empty-map-shape :req
                      (into (array-map) (map (fn [k [_ v]] [k (quoted-data-type ctx v)]) keys pairs)))
               (t/prim :map)))
      :set (t/prim :set)
      :quote (list-value-type ctx [(t/lit 'quote) (quoted-data-type ctx (first children))])
      :var (list-value-type ctx [(t/lit 'var) (quoted-data-type ctx (first children))])
      t/unknown)))

(defmethod special 'quote [ctx node _]
  (quoted-data-type ctx (second (:children node))))

(defn- core-call-result [ctx node]
  (let [head (first (:children node))
        sym (:val head)
        args (args-of node)
        {:keys [type]} (read-var ctx sym head :call)
        inputs (infer-call-arguments ctx node args (matching-arities type (count args)))]
    [inputs (call-fn ctx node (str sym) type args inputs)]))

(defn- stable-exception-core-var? [ctx head]
  (let [operator (symbol "clojure.core" (name head))]
    (and (not (:guards-disabled? ctx))
         (not (get-in ctx [:env :var-declarations operator :root-may-change?])))))

(defmethod special 'ex-info [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (= "clojure.lang.ExceptionInfo" (:name result)) (#{2 3} (count inputs))
             (stable-exception-core-var? ctx 'ex-info))
      (exception-info-value ctx inputs)
      result)))

(doseq [[head [^Class owner key]] {'ex-data [clojure.lang.IExceptionInfo :data]
                                  'ex-message [Throwable :message]
                                  'ex-cause [Throwable :cause]}]
  (defmethod special head [ctx node _]
    (let [[inputs result] (core-call-result ctx node)]
      (if (and (= 1 (count inputs)) (not= t/never result) (stable-exception-core-var? ctx head))
        (refine-unary-result ctx (first inputs) result
                             (fn [member]
                               (or (get-in member [:java-exception key])
                                   (when (or (= :nil (:t member))
                                             (when-let [^Class actual (known-object-class ctx nil member)]
                                               (not (.isAssignableFrom owner actual))))
                                     t/nil-t))))
        result))))

(defmethod special 'instance? [ctx node _]
  (let [[[clazz value :as inputs] result] (core-call-result ctx node)]
    (if (and (= 2 (count inputs)) (not= t/never result) (not (:guards-disabled? ctx)))
      (t/with-assumption (class-instance-result ctx (exact-class-object ctx clazz) (second (args-of node)) value)
                         (t/assumption clazz))
      result)))

(doseq [head '[byte short int long float double]]
  (defmethod special head [ctx node _]
    (let [[inputs result] (core-call-result ctx node)]
      (if (and (= 1 (count inputs)) (= :prim (:t result)))
        (assoc result :java-boxed-class (.getName ^Class (primitive-boxes head)))
        result))))

(doseq [head '[= not=]]
  (defmethod special head [ctx node _]
    (let [[a b & extra] (args-of node)
          tag-read (when (and b (empty? extra))
                     (cond
                       (and (literal-node? b) (keyword-tag-lookup a (:val b))) a
                       (and (literal-node? a) (keyword-tag-lookup b (:val a))) b))]
      (second (core-call-result (cond-> ctx tag-read (assoc ::tag-read tag-read)) node)))))

(doseq [head '[+ - * / +' -' *']]
  (defmethod special head [ctx node _]
    (let [[inputs result] (core-call-result ctx node)
          env (:env ctx)]
      (if (and (= (t/prim :number) (t/strip result))
               (some #(guards/proves? env % (t/prim :double)) inputs)
               (every? #(guards/proves? env % (t/prim :number)) inputs))
        (t/with-assumption (t/prim :double) (or (t/assumption result) (some t/assumption inputs)))
        result))))

(doseq [[head [class-name owner]] '{file-seq ["clojure.lang.LazySeq"]
                                   iterator-seq ["clojure.lang.LazySeq" "java.util.Iterator"]
                                   enumeration-seq ["clojure.lang.EnumerationSeq" "java.util.Enumeration"]}]
  (defmethod special head [ctx node _]
    (let [[inputs result] (core-call-result ctx node)
          env (:env ctx)
          sources (when (and owner (= 1 (count inputs)))
                    (remove #(= :nil (:t %)) (t/members env (first inputs))))
          [element & others] (distinct (map #(java-element-info % owner) sources))
          element-type (if (and (seq sources) (every? :java-element-value sources))
                         (apply t/union (map :java-element-value sources))
                         (when (and element (empty? others)) (java-element-type element (first element))))]
      (t/with-assumption
       (apply t/union
              (for [member (t/members env result)]
                (cond-> member
                  (= :coll (:t member)) (assoc :jvm-class class-name)
                  (and (= :coll (:t member)) element-type) (assoc :of element-type))))
       (t/assumption result)))))

(defn- core-unary-result [ctx node refine]
  (let [[inputs fallback] (core-call-result ctx node)]
    (if (= 1 (count inputs))
      (refine-unary-result ctx (first inputs) fallback refine)
      fallback)))

(defmethod special 'namespace [ctx node _]
  (core-unary-result ctx node namespace-member-result))

(doseq [head '[qualified-keyword? simple-keyword? qualified-symbol? simple-symbol?
               qualified-ident? simple-ident? ident?]]
  (defmethod special head [ctx node _]
    (core-unary-result
     ctx node
     (fn [member]
       (let [[yes no] (guards/qualification-parts (:env ctx) (t/qualification-target head) member)]
         (cond (= t/never yes) (t/lit false)
               (= t/never no) (t/lit true)))))))

(defmethod special 'name [ctx node _]
  (core-unary-result
   ctx node
   (fn [member]
     (let [value (:val member)]
       (when (and (= :lit (:t member)) (or (string? value) (ident? value)))
         (t/lit (name value)))))))

(defmethod special 'identity [ctx node _]
  (core-unary-result ctx node identity))

(defmethod special 'cast [ctx node _]
  (let [[inputs fallback] (core-call-result ctx node)
        [target value] inputs]
    (cond
      (or (not= 2 (count inputs)) (= t/never fallback)) fallback
      (= t/nil-t target) t/never
      :else (runtime-cast-result ctx (second (args-of node)) (class-object-target ctx target) value))))

(defmethod special 'var-get [ctx node _]
  (core-unary-result ctx node #(referenced-var-value ctx node %)))

(defmethod special 'make-hierarchy [ctx node _]
  (let [[inputs fallback] (core-call-result ctx node)]
    (if (empty? inputs)
      (assoc empty-map-shape :req {:parents empty-map-shape
                                  :descendants empty-map-shape
                                  :ancestors empty-map-shape})
      fallback)))

(defmethod special 'derive [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (when (and (= 2 (count inputs)) (not= t/never result))
      (doseq [[arg type role] (map vector (args-of node) inputs ["child" "parent"])
              :when (some #(false? (t/name-qualification %))
                          (t/members (:env ctx) (eff ctx type)))]
        (report! ctx arg "TSP2345" (str "derive in the global hierarchy expects a namespace-qualified " role " name"))))
    result))

(defmethod special 'descendants [ctx node _]
  (let [[inputs result] (core-call-result ctx node)
        env (:env ctx)]
    (when (and (#{1 2} (count inputs)) (not= t/never result)
               (some #(guards/proves? env % (t/class-type "java.lang.Class"))
                     (t/members env (eff ctx (peek inputs)))))
      (report! ctx (peek (args-of node)) "TSP2345" "descendants does not accept a Class as its tag"))
    result))

(defn- known-interned-var? [ctx sym node]
  (let [ns-sym (symbol (namespace sym))
        initializers (get-in ctx [:env :var-declarations sym :initializers])]
    (or (root-initialized? ctx sym initializers node)
        (contains? (core/stdlib-publics ns-sym) (symbol (name sym))))))

(defmethod special 'find-var [ctx node _]
  (let [[inputs result] (core-call-result ctx node)
        env (:env ctx)]
    (if (= 1 (count inputs))
      (let [input (first inputs)]
        (when (some #(and (false? (t/name-qualification %))
                          (t/sub? env % (t/prim :symbol)))
                    (t/members env input))
          (report! ctx (first (args-of node)) "TSP2345" "find-var expects a namespace-qualified symbol"))
        (refine-unary-result ctx input result
                             #(let [sym (:val %)]
                                (when (and (= :lit (:t %)) (qualified-symbol? sym)
                                           (known-interned-var? ctx sym node))
                                  (var-object-type sym)))))
      result)))

(defmethod special 'requiring-resolve [ctx node _]
  (let [env (:env ctx)]
    (core-unary-result
     ctx node
     (fn [member]
       (when (and (= :lit (:t member)) (qualified-symbol? (:val member)))
         (let [sym (:val member)
               ns-sym (symbol (namespace sym))]
           ;; A quoted alias is looked up through the caller's dynamic *ns*.
           (when (and (= sym (env/resolve-sym (:file ctx) sym))
                      (or (known-interned-var? ctx sym node)
                          (and (not= ns-sym (get-in ctx [:file :ns]))
                               (contains? (:var-imports env) sym))))
             (var-object-type sym))))))))

(doseq [[head arities] '{resolve #{1 2} ns-resolve #{2 3}}]
  (defmethod special head [ctx node _]
    (let [[inputs result] (core-call-result ctx node)
          env (:env ctx)
          variable (t/union (t/class-type "clojure.lang.Var") t/nil-t)]
      (if (and (arities (count inputs)) (not= t/never result))
        (refine-unary-result ctx (peek inputs) result
                             #(when (and (true? (t/name-qualification %))
                                         (t/sub? env % (t/prim :symbol)))
                                variable))
        result))))

(defmethod special 'force [ctx node _]
  (core-unary-result ctx node
                     (fn [member]
                       (or (:delay-result member)
                           (when (or (#{:lit :nil} (:t member)) (:future-result member)) member)))))

(defmethod special 'bound-fn* [ctx node _]
  (core-unary-result ctx node #(when (#{:fn :all} (:t %)) %)))

(defmethod special 'constantly [ctx node _]
  (let [[inputs fallback] (core-call-result ctx node)]
    (if (= 1 (count inputs))
      (let [value (dissoc (first inputs) :fresh)]
        (if (= t/never value)
          value
          (t/with-assumption {:t :fn :arities [{:params [] :rest t/any :ret value}]}
                             (t/assumption value))))
      fallback)))

(doseq [head '[int? parse-long parse-double parse-boolean parse-uuid]]
  (defmethod special head [ctx node _]
    (core-unary-result ctx node (unary-callback-refiners head))))

(defn- qualified-name-type [kind qualified?]
  (cond-> (t/prim kind) (some? qualified?) (assoc :qualified? qualified?)))

(defn- named-constructor-result [ctx node kind construct single-result]
  (let [[inputs fallback] (core-call-result ctx node)
        env (:env ctx)
        fallback (if (and (= :keyword kind) (= t/unknown fallback))
                   (t/union (t/prim :keyword) t/nil-t)
                   fallback)]
    (case (count inputs)
      1 (refine-unary-result ctx (first inputs) fallback single-result)
      2 (let [[qualifier local-name] (mapv #(t/resolve-t env (eff ctx %)) inputs)
              value (:val qualifier)
              exact? (or (= :nil (:t qualifier)) (and (= :lit (:t qualifier)) (string? value)))]
          (t/with-assumption
           (cond
             (some #{t/never} [qualifier local-name]) t/never
             (not (guards/proves? env local-name (t/prim :string))) fallback
             (and exact? (= :lit (:t local-name))) (t/lit (construct value (:val local-name)))
             (= :nil (:t qualifier)) (qualified-name-type kind false)
             (guards/proves? env qualifier (t/prim :string)) (qualified-name-type kind true)
             :else fallback)
           (some t/assumption inputs)))
      fallback)))

(defmethod special 'keyword [ctx node _]
  (named-constructor-result
   ctx node :keyword keyword
   (fn [member]
     (let [value (:val member)]
       (case (:t member)
         :lit (if (or (string? value) (ident? value)) (t/lit (keyword value)) t/nil-t)
         (:nil :map :map-of :coll :atom) t/nil-t
         :prim (case (:name member)
                 (:keyword :symbol) (qualified-name-type :keyword (t/name-qualification member))
                 :string (t/prim :keyword)
                 :fn nil
                 t/nil-t)
         nil)))))

(defmethod special 'symbol [ctx node _]
  (named-constructor-result
   ctx node :symbol symbol
   (fn [member]
     (let [value (:val member)]
       (cond
         (and (= :lit (:t member)) (or (string? value) (ident? value))) (t/lit (symbol value))
         (and (= :prim (:t member)) (#{:keyword :symbol} (:name member)))
         (qualified-name-type :symbol (t/name-qualification member))
         (seq (:var-symbols member))
         (apply t/union (map t/lit (:var-symbols member)))
         (and (= :class (:t member)) (= "clojure.lang.Var" (:name member)))
         (qualified-name-type :symbol true))))))

(defmethod special 'do [ctx node _]
  (infer-body (dissoc ctx ::callback-result) (args-of node) (::callback-result ctx) (form-continuation ctx node)))

(defmethod special 'time [ctx node _]
  (let [[expr & more :as args] (args-of node)]
    (if (and expr (empty? more))
      (infer ctx expr)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "time expects one expression")
          t/unknown))))

(doseq [[head class-name result-key] '[[future "java.util.concurrent.Future" :future-result]
                                       [delay "clojure.lang.Delay" :delay-result]]]
  (defmethod special head [ctx node _]
    (let [value (infer-body (dissoc ctx :recur-target) (args-of node))]
      (assoc (t/class-type class-name) result-key (dissoc value :fresh)))))

(def ^:private promise-type
  ;; The reify class name is generated by the running Clojure version.
  (assoc (t/class-type (.getName (class (promise)))) :as "clojure.lang.IBlockingDeref"))

(defmethod special 'promise [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (empty? inputs) promise-type result)))

(defn- bounded-str-result [ctx inputs result]
  (let [bounds (when (and (= :string (:name result)) (not (length/constrained? result)))
                 (mapv #(string-argument-bounds ctx %) inputs))]
    (if (and bounds (every? some? bounds))
      (let [lower (reduce +' 0 (map first bounds))
            upper (min Integer/MAX_VALUE (reduce +' 0 (map second bounds)))]
        (if (> lower upper)
          t/never
          (t/with-assumption (length/with-bounds result lower upper)
                             (or (t/assumption result) (some t/assumption inputs)))))
      result)))

(defn- explicit-nil-alternative? [env type]
  (let [members (t/members (dissoc env :strict-nil) type)]
    (and (some #(= :nil (:t %)) members)
         (not-any? #(or (:platform %)
                        (::t/platform-origin (meta %))
                        (#{:unknown :any :rigid :var :ivar :all} (:t %)))
                   members))))

(defmethod special 'str [ctx node _]
  (let [head (first (:children node))
        args (args-of node)
        {:keys [sym type]} (read-var ctx (:val head) head :call)
        inputs (mapv #(infer ctx %) args)]
    (when (and (not (:quiet ctx))
               (#{:off :warning :error} (get-in ctx [:opts :levels 'TSP820-01]))
               (= 'clojure.core/str sym) (= 1 (count args))
               (not-any? :synthetic [node head (first args)])
               (explicit-nil-alternative? (:env ctx) (first inputs)))
      (report! ctx (first args) "TSP820-01"
               (str "str turns nil into an empty string. Argument type is " (show-ref ctx (first inputs)))
               :severity :warning))
    (bounded-str-result ctx inputs (call-fn ctx node (str (:val head)) type args inputs))))

(defn- substring-bounds [ctx [source start end :as inputs]]
  (when-let [[start-min start-max] (fixed-integer-bounds ctx start)]
    (when (<= 0 start-min start-max Integer/MAX_VALUE)
      (when-let [[end-min end-max] (if (= 3 (count inputs))
                                    (fixed-integer-bounds ctx end)
                                    (string-argument-bounds ctx source))]
        (when (and (<= 0 end-min end-max Integer/MAX_VALUE) (<= start-min end-max))
          [(max 0 (- end-min start-max)) (- end-max start-min)])))))

(defmethod special 'subs [ctx node _]
  (let [[inputs result] (core-call-result ctx node)
        declaration (get-in ctx [:env :var-declarations 'clojure.core/subs])
        bounds (when (and (= :string (:name result)) (#{2 3} (count inputs))
                          (not (or (:root-may-change? declaration) (:root-rebound? declaration))))
                 (substring-bounds ctx inputs))]
    (if-let [[lower upper] bounds]
      (t/with-assumption (length/with-bounds result lower upper)
                         (or (t/assumption result) (some t/assumption inputs)))
      result)))

(defmethod special 'with-out-str [ctx node _]
  (let [body (args-of node)
        result (infer-body (dissoc ctx :recur-target) body)]
    (cond
      (= t/never result) result
      (empty? body) (t/lit "")
      :else (t/prim :string))))

(defmethod special 'with-in-str [ctx node _]
  (if-let [[input & body] (seq (args-of node))]
    (let [type (infer ctx input)]
      (assignable! ctx input type (t/prim :string))
      (if (= t/never type)
        t/never
        (infer-body (dissoc ctx :recur-target) body)))
    (do (report! ctx node "TSP2554" "with-in-str expects an input string")
        t/unknown)))

(defn- check-thread-binding-keys! [ctx bindings type]
  (let [env (:env ctx)
        var-type (t/class-type "clojure.lang.Var")]
    (doseq [member (t/members env type)
            :let [keys (case (:t member)
                         :map (apply t/union (map (comp t/lit key) (concat (:req member) (:opt member))))
                         :map-of (:k member)
                         nil)]
            :when (and keys (= :mismatch (:status (t/sub-result env keys var-type))))]
      (assignable! ctx bindings keys var-type))))

(defmethod special 'with-bindings [ctx node _]
  (if-let [[bindings & body] (seq (args-of node))]
    (let [env (:env ctx)
          type (eff ctx (infer ctx bindings))
          expected (t/class-type "clojure.lang.Associative")]
      (when (= :mismatch (:status (t/sub-result env type expected)))
        (assignable! ctx bindings type expected))
      (check-thread-binding-keys! ctx bindings type)
      (if (= t/never type)
        t/never
        (infer-body (dissoc ctx :recur-target) body)))
    (do (report! ctx node "TSP2554" "with-bindings expects a binding map")
        t/unknown)))

(defmethod special 'locking [ctx node _]
  (if-let [[monitor & body] (seq (args-of node))]
    (let [type (infer ctx monitor)
          env (:env ctx)]
      (assignable! ctx monitor type t/some-t)
      (if (= t/never (t/remove-nil env type))
        t/never
        (let [locked (or (first (some-contexts ctx monitor)) ctx)]
          (infer-body (dissoc locked :recur-target) body))))
    (do (report! ctx node "TSP2554" "locking expects a monitor")
        t/unknown)))

(defmethod special 'clojure.test/with-test [ctx node _]
  (let [[definition & body] (args-of node)]
    (if definition
      (let [ty (infer ctx definition)]
        (when-not (= t/never ty)
          (infer-body (dissoc ctx :load-time? :recur-target) body))
        ty)
      (do (report! ctx node "TSP2554" "with-test expects a definition")
          t/unknown))))

(defn- function-arities-and-results [env type]
  (apply t/union
         (for [member (t/members env type)]
           (if (= :fn (:t member))
             (update member :arities
                     (fn [arities]
                       (mapv (fn [{:keys [params rest] :as arity}]
                               (cond-> (assoc arity :params (vec (repeat (count params) t/unknown)))
                                 rest (assoc :rest t/unknown)))
                             arities)))
             member))))

(doseq [h '[def defonce]]
  (defmethod special h [ctx node _]
    (when-let [init (env/definition-initializer node)]
      (let [actual (infer ctx init)
            target (second (:children node))]
        (if-let [signature (env/hinted-var-function (:file ctx) target)]
          (check-return! ctx init (function-arities-and-results (:env ctx) actual) signature)
          (check-hint! ctx target actual "type of the initializer" :var))))
    t/unknown))

(defn- fresh-let-java-argument [ctx bindings body]
  (let [[binding init] (take-last 2 (:children bindings))
        sym (:val binding)
        type (get-in ctx [:locals sym])]
    (when (and (= 1 (count body)) (= :sym (:op binding))
               (empty-java-collection? ctx init type))
      (when-let [{:keys [args]} (direct-java-construction ctx (first body))]
        (let [local? #(and (= :sym (:op %)) (= sym (:val %)))
              argument (first (filter local? args))]
          ;; The collection reaches the constructor without a previous use or escaping through another argument.
          (when (and argument
                     (= 1 (count (take 2 (filter local? (mapcat #(tree-seq :children :children %) args))))))
            argument))))))

(defmethod special 'let [ctx node _]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [bindings & body] (args-of node)
        pending (volatile! [])
        transducers (volatile! [])
        c (bind-pairs (assoc (dissoc ctx ::binding-stop) :pending-callbacks pending
                            :pending-transducers transducers) bindings)
        fresh-argument (fresh-let-java-argument c bindings body)
        analysis (cond-> (dissoc c :pending-callbacks :pending-transducers)
                   fresh-argument (assoc ::fresh-java-argument fresh-argument))
        result (infer-bound-body analysis body expected)]
    (doseq [{:keys [ctx node used?]} (rseq @transducers) :when (not @used?)]
      (transducer-construction ctx node))
    ;; Later bindings may provide context for earlier callbacks.
    (doseq [callback (rseq @pending)]
      (finish-callback! ctx callback))
    result))

(defmethod special 'letfn [ctx node _]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [bindings & body] (args-of node)
        scope (volatile! nil)
        callbacks (into []
                        (keep (fn [definition]
                                (let [[name & declarations] (:children definition)]
                                  (when (and (= :list (:op definition)) (= :sym (:op name)))
                                    (let [head {:op :sym :val 'clojure.core/fn :synthetic true}
                                          init (assoc definition :children (into [head name] declarations))
                                          callback (assoc (local-callback nil init)
                                                          :group-scope scope :active? (volatile! false))]
                                      [name callback])))))
                        (:children bindings))
        analysis (reduce (fn [c [name callback]]
                           (bind c (:val name) (callback-local-type callback)))
                         ctx callbacks)]
    (vreset! scope (dissoc analysis :pending-callbacks))
    (let [result (infer-body analysis body expected)]
      (doseq [[_ callback] (rseq callbacks)]
        (finish-callback! ctx callback))
      result)))

(defmethod special 'loop [ctx node _]
  (let [[bindings & body] (args-of node)
        pairs (vec (partition 2 (:children bindings)))
        scope (dissoc ctx ::binding-stop)
        ;; Initializers have let-like scope and are checked exactly once.
        [initial seeds] (reduce (fn [[c ts] [p init]]
                                  (let [ty (widen (infer c init))]
                                    [(bind-pattern (note-binding-stop c ty) p ty) (conj ts ty)]))
                                [scope []] pairs)
        bind-loop (fn [ts calls]
                    (reduce (fn [c [[p _] ty]] (bind-pattern c p ty))
                            (assoc scope :recur-target {:arity (count ts) :calls calls}) (map vector pairs ts)))
        stopped (::binding-stop initial)
        ;; Join back edges, not just initializers: recur can change a local's
        ;; type. Bound structural growth and keep trial diagnostics/caches local.
        stable (when-not stopped
                 (binding [*types* nil *diags* (atom [])
                           *trust* (atom {:cast 0 :any 0 :ignore 0})
                           *ignores* (atom []) *rets* (atom @*rets*)]
                   (loop [ts seeds n 0]
                     (let [calls (atom [])
                           _ (infer-body (assoc (bind-loop ts calls) :quiet true) body)
                           next-ts (mapv (fn [i ty]
                                           (let [joined (widen (apply t/union ty (map #(nth % i) @calls)))]
                                             ;; Repeated vector appends may grow the shape on every back edge.
                                             (or (when (and (>= n 2) (not= ty joined))
                                                   (widen-vector-growth (:env ctx) joined))
                                                 joined)))
                                         (range (count ts)) ts)]
                       (cond (= ts next-ts) ts
                             (>= n 7) (vec (repeat (count ts) t/unknown))
                             :else (recur next-ts (inc n)))))))]
    (if stopped
      (infer-bound-body initial body nil)
      (infer-body (bind-loop stable nil) body))))

(defmethod special 'recur [ctx node _]
  (let [inputs (mapv #(infer ctx %) (args-of node))
        {:keys [arity calls crosses-try?]} (:recur-target ctx)]
    (cond
      crosses-try? (report! ctx node "TSP420-02" "recur cannot cross a try boundary")
      (and arity (not= arity (count inputs)))
      (report! ctx node "TSP2554" (str "recur expects " arity " argument(s), got " (count inputs)))
      (and calls (not-any? #{t/never} inputs)) (swap! calls conj inputs)))
  t/never)

(defmethod special 'while [ctx node _]
  (let [[test & body] (args-of node)]
    (if test
      (let [recur-form {:op :list :synthetic true :children [{:op :sym :val 'recur}]}
            branch {:op :list :synthetic true
                    :children (into [{:op :sym :val 'clojure.core/when} test] (concat body [recur-form]))}
            loop-form {:op :list :synthetic true
                       :children [{:op :sym :val 'clojure.core/loop} {:op :vector :children []} branch]}]
        (special ctx loop-form 'loop))
      (do (report! ctx node "TSP2554" "while expects a test")
          t/unknown))))

(doseq [[head value] {'true? true 'false? false}]
  (defmethod special head [ctx node _]
    (let [args (args-of node)
          [actual :as inputs] (mapv #(eff ctx (infer ctx %)) args)]
      (cond
        (not= 1 (count inputs))
        (do (report! ctx node "TSP2554" (str head " expects one argument")) t/unknown)
        (= t/never actual) t/never
        (:guards-disabled? ctx) t/unknown
        :else (let [[yes no] (guards/split (:env ctx) [:boolean-identity value] actual)]
                (cond
                  (= t/never yes) (t/lit false)
                  (= t/never no) (t/lit true)
                  :else (t/prim :boolean)))))))

(defmethod special 'throw [ctx node _]
  (let [[exception :as args] (args-of node)]
    (if (= 1 (count args))
      ;; The JVM also accepts a null reference here and raises an NPE.
      (assignable! ctx exception (infer ctx exception)
                   (t/union (t/class-type "java.lang.Throwable") t/nil-t))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "throw expects exactly one argument"))))
  t/never)

(defmethod special 'assert [ctx node _]
  (if (= 'assert (t/core-name (:file ctx) (:val (first (:children node)))))
    (let [[test message :as args] (args-of node)
          mode (get-in ctx [:opts :assert-mode])]
      (cond
        (not (<= 1 (count args) 2))
        (do (when-not (= :disabled mode) (run! #(infer ctx %) args))
            (report! ctx node "TSP2554" "assert expects one or two arguments")
            t/nil-t)

        (= :disabled mode) t/nil-t

        :else
        (let [[success failure] (condition-contexts ctx test)]
          (when (and message failure)
            (infer failure message))
          (when (and (= :enabled mode) success)
            (when-let [continuation (form-continuation ctx node)]
              (vreset! continuation success)))
          (if (and (= :enabled mode) (nil? success)) t/never t/nil-t))))
    t/unknown))

(doseq [h '[some? nil?]]
  (defmethod special h [ctx node head]
    (let [[ty :as types] (mapv #(eff ctx (infer ctx %)) (args-of node))]
      (cond
        (not= 1 (count types))
        (do (report! ctx node "TSP2554" (str head " expects one argument")) t/unknown)

        (= t/never ty) t/never

        :else
        (let [env (:env ctx)]
          (cond
            (= t/never (t/remove-nil env ty)) (t/lit (= head 'nil?))
            (= t/never (nil-part env ty)) (t/lit (= head 'some?))
            :else (t/prim :boolean)))))))

(defn- conditional-result [ctx node contexts types]
  (when-let [continuation (form-continuation ctx node)]
    (let [[surviving & others] (keep identity (map (fn [branch type]
                                                   (when (or (not= :never (:t type)) (t/assumption type))
                                                     branch))
                                                 contexts types))]
      (when (and surviving (empty? others))
        (vreset! continuation surviving))))
  (apply t/union types))

(defn- if-form [ctx node inverted?]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [test then else] (args-of node)
        branches (condition-contexts ctx test)
        [tc fc] (if inverted? (reverse branches) branches)]
    (conditional-result ctx node [tc fc]
                        [(if tc (infer-with-expected tc then expected) t/never)
                         (if fc (if else (infer-with-expected fc else expected) t/nil-t) t/never)])))

(defmethod special 'if [ctx node _] (if-form ctx node false))

(defmethod special 'if-not [ctx node _] (if-form ctx node true))

(defn- when-form [ctx node inverted?]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [test & body] (args-of node)
        branches (condition-contexts ctx test)
        [tc fc] (if inverted? (reverse branches) branches)]
    (conditional-result ctx node [tc fc]
                        [(if tc (infer-body tc body expected) t/never)
                         (if fc t/nil-t t/never)])))

(defmethod special 'when [ctx node _] (when-form ctx node false))
(defmethod special 'when-not [ctx node _] (when-form ctx node true))

(defn- binding-test-contexts [ctx init some?]
  (or (emptiness-contexts ctx init some?)
      (if some? (some-contexts ctx init) (truth-contexts ctx init))
      [ctx ctx]))

(defn- bind-conditional-pattern [ctx pattern init ty]
  (let [ty (dissoc ty :fresh)
        captured (when (and (= :sym (:op pattern)) (not (env/tag-node pattern))
                            (= 'find (builtin-head ctx init)))
                   (condition-capture ctx init))
        projection (when-let [{:keys [type path] :as source} (stable-path ctx init)]
                     ;; A binding can be narrowed even when its source path could not be split.
                     (when (= ty (dissoc (projected-type ctx type path) :fresh))
                       source))]
    (cond-> (bind-pattern (dissoc ctx ::binding-stop) pattern ty nil projection)
      captured (assoc-in [:conditions (:val pattern)] captured))))

(defn- if-let-form [ctx node some?]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [bindings then else] (args-of node)
        [p init] (:children bindings)
        ty (eff ctx (infer ctx init))
        positive (if some? (t/remove-nil (:env ctx) ty) (truth-part (:env ctx) ty true))
        negative (if some? (nil-part (:env ctx) ty) (truth-part (:env ctx) ty false))
        [tc fc] (binding-test-contexts ctx init some?)]
    (conditional-result ctx node [tc fc]
                        [(if (or (nil? tc) (= :never (:t positive))) t/never
                             (infer-bound-body (bind-conditional-pattern tc p init positive) [then] expected))
                         (if (or (nil? fc) (= :never (:t negative))) t/never
                             (if else (infer-with-expected fc else expected) t/nil-t))])))

(defmethod special 'if-let [ctx node _] (if-let-form ctx node false))
(defmethod special 'if-some [ctx node _] (if-let-form ctx node true))

(defn- when-bound [ctx node p init body some?]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        ty (eff ctx (infer ctx init))
        positive (if some? (t/remove-nil (:env ctx) ty) (truth-part (:env ctx) ty true))
        negative (if some? (nil-part (:env ctx) ty) (truth-part (:env ctx) ty false))
        [tc fc] (binding-test-contexts ctx init some?)]
    (conditional-result ctx node [tc fc]
                        [(if (or (nil? tc) (= :never (:t positive))) t/never
                             (infer-bound-body (bind-conditional-pattern tc p init positive) body expected))
                         (if (or (nil? fc) (= :never (:t negative))) t/never t/nil-t)])))

(defn- when-let-form [ctx node some?]
  (let [[bindings & body] (args-of node)
        [p init] (:children bindings)]
    (when-bound ctx node p init body some?)))

(defmethod special 'when-let [ctx node _] (when-let-form ctx node false))
(defmethod special 'when-some [ctx node _] (when-let-form ctx node true))

(defmethod special 'when-first [ctx node _]
  (let [[bindings & body] (args-of node)
        [pattern source & extra] (:children bindings)]
    (if (and (= :vector (:op bindings)) source (empty? extra))
      (let [temporary {:op :sym :val (gensym "when_first__") :synthetic true
                       :pos (:pos source) :display (parse/unparse source)}
            prefix {:op :list :pos (:pos source) :synthetic true}
            sequence (assoc prefix :children [{:op :sym :val 'clojure.core/seq} source])
            element (assoc prefix :children [{:op :sym :val 'clojure.core/first} temporary]
                                  :display (str "(first " (parse/unparse source) ")"))
            bound-body (assoc prefix :children (into [{:op :sym :val 'clojure.core/let}
                                                     {:op :vector :children [pattern element]}]
                                                    body))]
        (when-bound ctx node temporary sequence [bound-body] false))
      (do (report! ctx node "TSP2554" "when-first expects a two-form binding vector")
          t/unknown))))

(defmethod special 'cond [ctx node _]
  (let [expected (::callback-result ctx)]
    (loop [ctx (dissoc ctx ::callback-result) pairs (partition 2 (args-of node)) out []]
      (cond
        (nil? ctx) (apply t/union out)
        (empty? pairs) (apply t/union (conj out t/nil-t))
        :else (let [[test branch] (first pairs)
                    [tc fc] (condition-contexts ctx test)]
                (recur fc (rest pairs) (cond-> out tc (conj (infer-with-expected tc branch expected)))))))))

(defn- logical-form [ctx args and? expected]
  (if (empty? args)
    (t/lit and?)
    (let [[a & more] args
          ty (infer-with-expected ctx a (when (or (not and?) (empty? more)) expected))]
      (if (empty? more)
        ty
        (let [branches (narrow ctx a)
              [proceed stop] (if and? branches (reverse branches))
              ety (eff ctx ty)
              proceed-type (truth-part (:env ctx) ety and?)
              stop-type (truth-part (:env ctx) ety (not and?))]
          (t/union (if stop stop-type t/never)
                   (if (and proceed (not= :never (:t proceed-type)))
                     (logical-form proceed more and? expected)
                     t/never)))))))

(defmethod special 'and [ctx node _]
  (logical-form (dissoc ctx ::callback-result) (args-of node) true (::callback-result ctx)))
(defmethod special 'or [ctx node _]
  (logical-form (dissoc ctx ::callback-result) (args-of node) false (::callback-result ctx)))

(defn- case-int? [v]
  (and (integer? v) (<= Integer/MIN_VALUE v Integer/MAX_VALUE)))

(defn- case-labels [node]
  (case (:op node)
    :list (:children node)
    :quote (cons {:op :sym :val 'quote :pos (:pos node)} (:children node))
    [node]))

(defn- case-label? [node]
  (or (literal-node? node)
      (and (= :sym (:op node)) (empty? (:directives node)) (not (env/tag-node node))
           (not (reader-parameter-token? (:val node))))))

(defn- case-tag-type? [int-mode? {:keys [t val]}]
  (or (= :nil t)
      (and (= :lit t)
           (or (ident? val) (string? val) (boolean? val)
               ;; Hash-based case can distinguish equal numbers by JVM representation.
               (and int-mode? (case-int? val))))))

(defn- case-count-contexts [ctx test sizes]
  (short-circuit-contexts ctx sizes
                          (fn [active size]
                            (or (count-equality-contexts active test size) [active active]))
                          false))

(defmethod special 'case [ctx node _]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [test & clauses] (args-of node)
        env (:env ctx)
        tty (infer ctx test)
        default? (odd? (count clauses))
        pairs (partition 2 clauses)
        labels (mapcat (comp case-labels first) pairs)
        literal-labels? (every? case-label? labels)
        subject (stable-path ctx test)
        int-mode? (every? #(case-int? (:val %)) labels)
        count-test? (and literal-labels? int-mode? (some? (count-source ctx test)))
        paths (when (and subject literal-labels?)
                (for [[member rebuild] (path-alternatives ctx (:type subject) (:path subject))
                      leaf (expand-boolean member)]
                  [leaf rebuild]))
        leaves (if subject (map first paths) (mapcat expand-boolean (t/members env (eff ctx tty))))
        closed? (and literal-labels? (seq leaves) (every? #(case-tag-type? int-mode? %) leaves))
        variants (when closed? paths)
        members (distinct leaves)
        handled (set (map :val labels))
        missing (remove #(contains? handled (:val %)) members)
        local (plain-local ctx test)
        infer-variant (fn [base labels branch]
                        (if-let [branch-ctx (cond
                                             (or (nil? base) (not closed?)) base
                                             variants (refine-alternatives base subject variants
                                                                           #(when (contains? labels (:val %)) %))
                                             (some #(contains? labels (:val %)) members) base)]
                          (infer-with-expected branch-ctx branch expected)
                          t/never))]
    (when closed?
      (doseq [l labels :when (not (some #(= (:val l) (:val %)) members))]
        (report! ctx l "TSP2678" (str (pr-str (:val l)) " is not a possible value of " (show-ref ctx tty)
                                      (hint-suffix (:val l) (map :val members)))))
      (when (and (not default?) (seq missing))
        (report! ctx node "TSP8001" (str "case is not exhaustive: " (str/join ", " (map #(pr-str (:val %)) missing))
                                        (if (next missing) " are" " is") " not handled"))))
    (apply t/union
           (concat
            (for [[c branch] pairs
                  :let [branch-labels (case-labels c)
                        values (map :val branch-labels)
                        branch-ctx (cond
                                     count-test? (first (case-count-contexts ctx test values))
                                     (and local (not closed?) (every? case-label? branch-labels))
                                     (assoc-in ctx [:locals local] (apply t/union (map literal-type values)))
                                     :else ctx)]]
              (infer-variant branch-ctx (set values) branch))
            (when default?
              [(infer-variant (if count-test? (second (case-count-contexts ctx test (map :val labels))) ctx)
                              (set (map :val missing)) (last clauses))])))))

(defn- literal-domain [ctx expr]
  (when-let [{:keys [type path]} (stable-path ctx expr)]
    (let [leaves (mapcat (comp expand-boolean first) (path-alternatives ctx type path))]
      (when (and (seq leaves) (every? finite-value? leaves))
        (distinct (map :val leaves))))))

(defn- match-scalar-literal? [pattern]
  (contains? #{:kw :str :bool :nil :num :char} (:op pattern)))

(defn- match-literal? [pattern]
  (or (match-scalar-literal? pattern)
      (and (= :set (:op pattern)) (every? match-scalar-literal? (:children pattern)))))

(defn- match-literal-value [pattern]
  (if (= :set (:op pattern))
    (into #{} (map :val) (:children pattern))
    (:val pattern)))

(defn- group-match-patterns [nodes]
  (loop [[pattern & rest] nodes, patterns []]
    (if pattern
      (let [[operator predicate & remaining] rest]
        (if (= :guard (:val operator))
          (recur remaining (conj patterns {:op :list :children [pattern operator predicate]}))
          (recur rest (conj patterns pattern))))
      patterns)))

(defn- match-guard-operator [ctx predicate]
  (if-let [values (literal-set-members predicate)]
    ;; A set returns the element itself. A hit on false or nil still fails the guard.
    (into #{} (filter identity) values)
    (when-not (:guards-disabled? ctx)
      (let [head (builtin-head ctx {:op :list :children [predicate]})]
        (if (and (or (primitive-predicates head) (#{'nil? 'some?} head))
                 (= head (t/core-name (:file ctx) (:val predicate))))
          head
          (let [summary (get-in ctx [:env :guards (guard-symbol ctx predicate)])]
            (when (and (= :checked (:mode summary)) (not (:projections summary))) summary)))))))

(defn- match-pattern [ctx pattern]
  (let [value (:val pattern)]
    (cond
      (= '_ value) '_
      (match-literal? pattern) #{(match-literal-value pattern)}
      (and (= :sym (:op pattern)) (simple-symbol? value) (not= '& value))
      (if (contains? (:locals ctx) value) {:local value} value)
      (= :vector (:op pattern))
      (let [elements (mapv #(match-pattern ctx %) (group-match-patterns (:children pattern)))]
        (when (every? some? elements) elements))
      (= :map (:op pattern))
      (let [entries (mapv (fn [[key value]]
                            [(when (#{:kw :str} (:op key)) (:val key))
                             (match-pattern ctx value)])
                          (partition 2 (:children pattern)))]
        (when (every? #(every? some? %) entries) {:fields entries}))
      (= :list (:op pattern))
      (let [[head marker predicate & extra :as children] (:children pattern)
            alternatives (rest children)]
        (cond
          (and (= :or (:val head)) (seq alternatives) (every? match-literal? alternatives))
          (into #{} (map match-literal-value) alternatives)

          (and (= :guard (:val marker)) (empty? extra))
          (when-let [guard (match-guard-operator ctx predicate)]
            (when-let [inner (match-pattern ctx head)]
              {:guard guard :pattern inner})))))))

(defn- match-pattern-children [pattern]
  (cond (vector? pattern) (seq pattern)
        (:guard pattern) [(:pattern pattern)]
        (:fields pattern) (map second (:fields pattern))))

(defn- match-row [ctx vector-input? width pattern]
  (let [grouped (when (= :vector (:op pattern)) (group-match-patterns (:children pattern)))
        patterns (cond
                   (= :else (:val pattern)) (vec (repeat width '_))
                   (not vector-input?) [(match-pattern ctx pattern)]
                   (= width (count grouped)) (mapv #(match-pattern ctx %) grouped))
        bindings (filter #(and (simple-symbol? %) (not= '_ %))
                         (tree-seq match-pattern-children match-pattern-children patterns))]
    (when (and patterns (every? some? patterns) (= (count bindings) (count (distinct bindings))))
      patterns)))

(declare ^:private match-columns)

(defn- match-vector-member [ctx member patterns]
  (let [width (count patterns)
        known-vector? (vector-member? member)
        [minimum maximum] (when known-vector? (length/bounds member))]
    (when (if known-vector?
            (and (<= minimum width) (or (nil? maximum) (<= width maximum)))
            (not (or (finite-value? member) (#{:map :map-of} (:t member))
                     (#{:seq :list :set} (:kind member)))))
      (let [elements (or (when known-vector? (:items member))
                         (repeat width (or (when known-vector? (:of member)) t/unknown)))]
        (when-let [matched (match-columns ctx elements patterns)]
          (update matched :certain? #(and % known-vector? (= width minimum maximum))))))))

(defn- match-alternatives [ctx actual match-member]
  (let [members (t/members (:env ctx) (eff ctx actual))
        matches (keep match-member members)]
    (when (seq matches)
      {:certain? (and (= (count members) (count matches)) (every? :certain? matches))
       :bindings (apply merge-with t/union (map :bindings matches))})))

(declare ^:private match-column)

(def ^:private match-missing-key (t/lit :clojure.core.match/not-found))

(defn- match-map-field [ctx member known-lookup? [key pattern]]
  (let [env (:env ctx)
        {:keys [status type]} (when known-lookup? (lookup-key ctx member key true))
        present-type (or type t/unknown)]
    (if (symbol? pattern)
      ;; Bare bindings and _ test for key presence. Other patterns receive
      ;; the lookup's raw result, including core.match's missing-key value.
      (when-not (= :absent status)
        (let [members (remove #(and (= :lit (:t %)) (= (:val match-missing-key) (:val %)))
                              (t/members env present-type))]
          (when (seq members)
            (when-let [matched (match-column ctx (apply t/union members) pattern)]
              (update matched :certain?
                      #(and % (= :req status)
                            (= :mismatch (:status (t/sub-result env match-missing-key present-type)))))))))
      (match-column ctx (case status
                          :req present-type
                          :absent match-missing-key
                          (t/union present-type match-missing-key))
                    pattern))))

(defn- match-map-member [ctx member fields]
  (when-not (or (finite-value? member) (#{:seq :list :set} (:kind member))
                (and (= :prim (:t member)) (scalar-primitives (:name member))))
    (let [known-lookup? (or (vector-member? member) (#{:map :map-of} (:t member))
                            (= (t/prim :map) (t/strip member)))
          matches (mapv #(match-map-field ctx member known-lookup? %) fields)]
      (when (every? some? matches)
        {:certain? (and known-lookup? (every? :certain? matches))
         :bindings (into {} (mapcat :bindings) matches)}))))

(defn- match-set-guard-parts [ctx values member]
  (reduce (fn [[yes no] value]
            (if no
              (let [[hit miss] (equality-parts ctx value no)]
                [(t/union yes hit) miss])
              (reduced [yes nil])))
          [t/never member] values))

(defn- match-guard [ctx actual {:keys [guard pattern]}]
  (let [env (:env ctx)
        members (t/members env (eff ctx actual))
        parts (cond
                (set? guard) (map #(match-set-guard-parts ctx guard %) members)
                (map? guard) [(guards/apply-summary env guard (eff ctx actual))]
                (#{'nil? 'some?} guard)
                (let [parts [(nil-part env actual) (t/remove-nil env actual)]]
                  [(if (= 'nil? guard) parts (rseq parts))])
                :else
                (let [target (t/prim (first (primitive-predicates guard)))]
                  (map #(predicate-parts ctx guard target %) members)))
        positive (apply t/union (keep first parts))]
    (when-not (= t/never positive)
      (when-let [matched (match-column ctx positive pattern)]
        (update matched :certain? #(and % (not-any? (fn [[_ no]] (and no (not= t/never no))) parts)))))))

(defn- comparable-literal? [{:keys [val] :as type}]
  (and (finite-value? type) (not (and (number? val) (Double/isNaN (double val))))))

(defn- match-literal-type [env type]
  (cond
    (comparable-literal? type) type
    (= :set (:kind type))
    (let [[minimum maximum] (length/bounds type)]
      (if (= 0 minimum maximum)
        (t/lit #{})
        (let [elements (t/members env (:of type))
              values (into #{} (map :val) elements)]
          (when (and (= minimum maximum (count values)) (every? comparable-literal? elements))
            (t/lit values)))))))

(defn- match-literals [ctx actual values]
  (let [env (:env ctx)
        members (map #(match-literal-type env %)
                     (mapcat expand-boolean (t/members env (eff ctx actual))))
        matches (fn [type] (and type (contains? values (:val type))))]
    (when (some #(or (nil? %) (matches %)) members)
      {:certain? (every? matches members)})))

(defn- match-local [ctx actual local]
  (let [env (:env ctx)
        type (get-in ctx [:locals local])
        members (map #(match-literal-type env %)
                     (mapcat expand-boolean (t/members env (eff ctx type))))]
    (if (and (seq members) (every? some? members))
      (let [values (into #{} (map :val) members)]
        (some-> (match-literals ctx actual values)
                (update :certain? #(and % (= 1 (count values))))))
      {:certain? false})))

(defn- match-column [ctx actual pattern]
  (cond
    (= '_ pattern) {:certain? true}
    (symbol? pattern) {:certain? true :bindings {pattern actual}}
    (vector? pattern) (match-alternatives ctx actual #(match-vector-member ctx % pattern))
    (:fields pattern) (match-alternatives ctx actual #(match-map-member ctx % (:fields pattern)))
    (:guard pattern) (match-guard ctx actual pattern)
    (:local pattern) (match-local ctx actual (:local pattern))
    :else (match-literals ctx actual pattern)))

(defn- match-columns [ctx state patterns]
  (let [columns (mapv #(match-column ctx %1 %2) state patterns)]
    (when (every? some? columns)
      {:certain? (every? :certain? columns)
       :bindings (into {} (mapcat :bindings) columns)})))

(defn- report-match-skip! [ctx node]
  (report! ctx (first (:children node)) "TSP7031"
           "match uses unsupported patterns: result branches were skipped" :severity :warning))

(defn- infer-match-branches [ctx node actual rows]
  (let [domains (mapv #(mapcat expand-boolean (t/members (:env ctx) (eff ctx %))) actual)
        states (or (bounded-combinations [domains]) [actual])]
    (loop [[[patterns result] & more] rows, remaining states, results [], skipped? false]
      (if (and result (seq remaining))
        (if patterns
          (let [matched (keep (fn [state]
                                (when-let [match (match-columns ctx state patterns)]
                                  (assoc match :state state)))
                              remaining)
                certain (into #{} (comp (filter :certain?) (map :state)) matched)
                bindings (apply merge-with t/union (map :bindings matched))]
            (recur more (remove certain remaining)
                   (cond-> results (seq matched) (conj (infer (reduce-kv bind ctx bindings) result)))
                   skipped?))
          (recur more remaining results true))
        (do (when skipped? (report-match-skip! ctx node))
            (apply t/union (cond-> results skipped? (conj t/unknown))))))))

(defmethod special 'clojure.core.match/match [ctx node _]
  (let [[input & clauses] (args-of node)
        vector-input? (= :vector (:op input))
        occurrences (if vector-input? (:children input) (when input [input]))
        types (mapv #(infer ctx %) occurrences)
        pairs (partition 2 clauses)
        rows (mapv (fn [[pattern result]] [(match-row ctx vector-input? (count types) pattern) result]) pairs)]
    (cond
      (nil? input)
      (do (report! ctx node "TSP2554" "match expects at least one argument") t/unknown)

      (some #{t/never} types) t/never

      (and (seq occurrences) (or (not vector-input?) (even? (count clauses)))
           (not-any? #(= :else (:val (first %))) (butlast pairs)))
      (infer-match-branches ctx node types rows)

      :else
      (do (report-match-skip! ctx node) t/unknown))))

(defn- condp-clauses [nodes]
  (loop [[test branch result & more :as left] nodes out []]
    (cond
      (nil? branch) {:pairs out :default test}
      (and (= :>> (:val branch)) result) (recur more (conj out [test result true]))
      :else (recur (drop 2 left) (conj out [test branch false])))))

(defmethod special 'condp [ctx node _]
  (let [[pred expr & clauses] (args-of node)
        pred-type (infer ctx pred)
        expr-type (infer ctx expr)
        equality? (= '= (builtin-head ctx {:op :list :children [pred]}))
        {:keys [pairs default]} (condp-clauses clauses)
        finite? (and equality? (every? (comp equality-literal-type first) pairs) (seq (literal-domain ctx expr)))]
    (loop [ctx ctx [[test result invoke?] & more] pairs out []]
      (cond
        (nil? ctx) (apply t/union out)
        (nil? test) (if default
                      (apply t/union (conj out (infer ctx default)))
                      (do (when-let [missing (and finite? (seq (literal-domain ctx expr)))]
                            (report! ctx node "TSP8001" (str "condp is not exhaustive: " (str/join ", " (map pr-str missing))
                                                            (if (next missing) " are" " is") " not handled")))
                          (apply t/union out)))
        :else (let [test-type (infer ctx test)
                    matched (apply-type ctx pred-type [test-type expr-type] test "condp predicate")
                    [yes no] (or (when-let [literal (and equality? (equality-literal-type test))]
                                  (equality-contexts ctx expr (:val literal)))
                                [ctx ctx])
                    present (truth-part (:env ctx) matched true)
                    absent (truth-part (:env ctx) matched false)
                    yes (when-not (= :never (:t present)) yes)
                    no (when-not (= :never (:t absent)) no)]
                (recur no more
                       (cond-> out yes
                         (conj (if invoke?
                                 (apply-fn-node yes result [present])
                                 (infer yes result))))))))))

(defmethod special 'fn [ctx node _] (infer-fn ctx node nil))
(defmethod special 'fn* [ctx node _] (infer-fn ctx node nil))
(defmethod special 'bound-fn [ctx node _] (infer-fn ctx node nil))

(defn- direct-thrown-values [ctx body]
  (let [[form & more] body
        [operand & extra] (args-of form)]
    (when (and (empty? more) (= 'throw (builtin-head ctx form)) operand (empty? extra))
      (let [local (plain-local ctx operand)
            type (cond
                   (and (= :nil (:op operand)) (literal-node? operand)) t/nil-t
                   (and local (not (env/tag-node operand))) (get-in ctx [:locals local]))
            env (assoc (:env ctx) :strict-nil true)]
        (when type
          (let [null-exception [NullPointerException (t/class-type "java.lang.NullPointerException")]
                values (mapv (fn [member]
                               (case (:t member)
                                 :nil null-exception
                                 :class (when-let [class (t/load-class (:name member))]
                                          (when (.isAssignableFrom Throwable class) [class member]))
                                 nil))
                             (t/members env type))]
            (when (and (seq values) (every? some? values))
              (cond-> values
                (and (contains? (:hinted ctx) local) (not (::java-non-null (meta type))))
                (conj null-exception)))))))))

(defn- catch-result-types [ctx clauses thrown]
  (let [imports (:imports (:file ctx))]
    (loop [[clause & more] clauses, caught [], remaining thrown, types []]
      (if clause
        (let [[class-name local & body] (args-of clause)
              name (when (= :sym (:op class-name)) (t/resolve-class imports (:val class-name)))
              class (when name (t/load-class name))
              binding? (and (= :sym (:op local)) (simple-symbol? (:val local)))
              throwable? (or (nil? class) (.isAssignableFrom Throwable class))
              shadow (when (and class throwable?)
                       (some (fn [[^Class earlier at]] (when (.isAssignableFrom earlier class) at)) caught))
              _ (cond
                  (or (not= :sym (:op class-name)) (not binding?))
                  (report! ctx (or (when (= :sym (:op class-name)) local) class-name clause)
                           "TSP420-02" "catch expects an exception class and a local symbol")
                  (not throwable?)
                  (report! ctx class-name "TSP420-02" (str name " is not a subclass of Throwable"))
                  (and (nil? class) (:strict (:opts ctx)))
                  (report! ctx class-name "TSP420-03" (str "cannot check catch class " (:val class-name)))
                  (and shadow (#{:warning :error} (get-in ctx [:opts :levels 'TSP420-04])))
                  (report! ctx class-name "TSP420-04" (str name " is already handled by an earlier catch")
                           :severity :warning
                           :related [{:file (:file (:file ctx)) :pos (:pos shadow) :message "earlier catch class"}]))
              candidates (when class
                           (distinct
                            (keep (fn [[^Class exception value]]
                                    (cond
                                      (.isAssignableFrom ^Class class exception) value
                                      (.isAssignableFrom exception class) (t/class-type name)))
                                  remaining)))
              reachable? (and binding? (= :sym (:op class-name)) throwable? (nil? shadow)
                              (or (nil? remaining) (seq candidates) (and (nil? class) (seq remaining))))
              known-catch? (and class reachable? (.isAssignableFrom Throwable class))
              actual (when (and reachable? (seq candidates) (nil? (next candidates))) (first candidates))
              narrowed? (and actual (not= (:name actual) name))
              type (or actual (when name (t/class-type name)) t/unknown)
              body-ctx (if binding?
                         (bind ctx (:val local) (cond-> type narrowed? (vary-meta assoc ::catch-class name))
                               :hinted true :compiler-class (when narrowed? name))
                         ctx)
              value (infer-body body-ctx body)]
          (recur more
                 (cond-> caught (and class binding? throwable? (nil? shadow)) (conj [class class-name]))
                 (if (and known-catch? (some? remaining))
                   (filterv (fn [[^Class exception]] (not (.isAssignableFrom ^Class class exception))) remaining)
                   remaining)
                 (cond-> types reachable? (conj value))))
        types))))

(defmethod special 'try [ctx node _]
  (let [ctx (cond-> ctx (:recur-target ctx) (update :recur-target assoc :crosses-try? true :calls nil))
        [body clauses] (split-with (complement parse/try-clause) (args-of node))
        [catches [cleanup & after]] (split-with #(= 'catch (parse/try-clause %)) clauses)
        finally? (= 'finally (parse/try-clause cleanup))
        _ (when (and cleanup (or (seq after) (not finally?)))
            (if finally?
              (report! ctx cleanup "TSP420-02" "finally must be the last clause of try")
              (report! ctx cleanup "TSP420-02" "only catch or finally may follow catch")))
        normal (apply t/union (infer-body ctx body)
                      (catch-result-types ctx catches (direct-thrown-values ctx body)))
        cleanup-type (when finally? (infer-body ctx (args-of cleanup)))]
    (doseq [form (cond-> after (and cleanup (not finally?)) (conj cleanup))]
      (case (parse/try-clause form)
        catch (catch-result-types ctx [form] nil)
        finally (infer-body ctx (args-of form))
        (infer ctx form)))
    (if (= t/never cleanup-type) t/never normal)))

(defn- mentions-symbol? [node sym]
  (or (and (= :sym (:op node)) (= sym (:val node)))
      (some #(mentions-symbol? % sym) (:children node))))

(defn- threaded-step [ctx step first? previous display input hinted?]
  (let [locals (:locals ctx)
        sym (if (or (contains? locals '__threaded) (mentions-symbol? step '__threaded))
              (let [step-names (into #{} (keep #(when (= :sym (:op %)) (:val %)))
                                     (tree-seq (comp seq :children) :children step))]
                (first (remove #(or (contains? locals %) (contains? step-names %))
                               (map #(symbol (str "__threaded_" %)) (range)))))
              '__threaded)
        acc {:op :sym :val sym :pos (:pos previous) :synthetic true :display display}
        call (if (= :list (:op step))
               (let [[h & args] (:children step)]
                 (assoc step :children (vec (if first? (concat [h acc] args) (concat [h] args [acc])))))
               {:op :list :pos (:pos step) :children [step acc]})]
    (infer (bind ctx sym input :why (why-of ctx previous input) :hinted hinted?) call)))

(defn- thread [ctx node first? some?]
  (let [[x & steps] (args-of node) env (:env ctx)]
    (loop [ty (infer ctx x) prev x steps steps maybe-nil? false shown (parse/unparse x) n 0]
      (if (empty? steps)
        (if (and some? maybe-nil?) (t/union ty t/nil-t) ty)
        (let [step (first steps)
              arrow (parse/unparse (first (:children node)))
              display (if (zero? n) shown (str "(" arrow " " shown ")"))
              in (if some? (t/remove-nil env ty) ty)]
          (recur (threaded-step ctx step first? prev display in (compiler-knows? ctx prev))
                 step (rest steps) (or maybe-nil? (t/nilable? env ty))
                 (str shown " " (parse/unparse step)) (inc n)))))))

(defmethod special '-> [ctx node _] (thread ctx node true false))
(defmethod special '->> [ctx node _] (thread ctx node false false))
(defmethod special 'some-> [ctx node _] (thread ctx node true true))
(defmethod special 'some->> [ctx node _] (thread ctx node false true))

(defmethod special 'doseq [ctx node _]
  (let [[bindings & body] (args-of node)]
    (when-let [body-ctx (:ctx (bind-seq-pairs ctx 'doseq bindings))]
      (infer-body body-ctx body))
    t/nil-t))

(defn- lazy-seq-shape [type]
  (case (:t type)
    :coll (assoc type :jvm-class "clojure.lang.LazySeq")
    :union (update type :types #(mapv lazy-seq-shape %))
    type))

(defmethod special 'for [ctx node _]
  (let [[bindings & body] (args-of node)]
    (if-let [{body-ctx :ctx :keys [lower upper assumption]} (bind-seq-pairs ctx 'for bindings)]
      (t/with-assumption
       (lazy-seq-shape
        (length/with-bounds {:t :coll :kind :seq :of (widen (dissoc (infer-body body-ctx body) :fresh))}
                            lower upper))
       assumption)
      (lazy-seq-shape (length/with-bounds {:t :coll :kind :seq :of t/never} 0 0)))))

(defmethod special 'dotimes [ctx node _]
  (let [[bindings & body] (args-of node)
        [s n] (:children bindings)]
    (infer ctx n)
    (infer-body (bind ctx (:val s) (t/prim :int)) body)
    t/nil-t))

(defn- close-receiver-class [ctx member init]
  (or (class-of ctx member)
      (:jvm-class member)
      (case (:t member)
        (:atom :volatile) (t/cell-classes (:t member))
        :map (when (= :map (:op init)) "clojure.lang.APersistentMap")
        :coll (case (:op init)
                :vector "clojure.lang.PersistentVector"
                :set "clojure.lang.PersistentHashSet"
                nil)
        nil)))

(defn- check-close! [ctx binding init actual]
  (let [env (:env ctx)
        hint (when (#{:unknown :any} (:t (t/resolve-t env actual)))
               (env/hint-type (:file ctx) binding))
        members (t/members env (eff ctx (or hint actual)))
        classes (distinct (map #(close-receiver-class ctx % init)
                               (remove #(#{:any :nil :never} (:t %)) members)))]
    (when (some #(= :nil (:t %)) members)
      (report! ctx init "TSP2531" "with-open resource may be nil when close is called"))
    (doseq [cname classes
            :when (and cname (java/has-class? cname))
            :let [methods (java/methods-named cname "close" false)
                  shown (java/short-name cname)]]
      (cond
        (empty? methods)
        (report! ctx init "TSP2339" (str "with-open resource " shown " has no instance method close"))

        (not-any? #(empty? (:params %)) methods)
        (report! ctx init "TSP2554" (str "with-open resource " shown " has no zero-argument close method"))))
    (when (and (:strict (:opts ctx))
               (some #(not (some-> % java/has-class?)) classes))
      (report! ctx init "TSP210-01" "with-open resource close method is not checked"
               :reasons #{:close-method}))))

(defmethod special 'with-open [ctx node _]
  (let [[bindings & body] (args-of node)
        forms (:children bindings)]
    (if (and (= :vector (:op bindings)) (even? (count forms))
             (every? #(= :sym (:op %)) (take-nth 2 forms)))
      (let [reachable? (volatile! true)
            c (bind-pairs ctx bindings
                          (fn [c binding init actual]
                            (when @reachable?
                              (if (= t/never actual)
                                (vreset! reachable? false)
                                (check-close! c binding init actual)))))
            result (infer-body (cond-> c (not @reachable?) (dissoc :recur-target)) body)]
        (if @reachable? result t/never))
      (do (report! ctx (or bindings node) "TSP2345" "with-open expects a binding vector of symbol and initializer pairs")
          (when (= :vector (:op bindings))
            (run! #(infer ctx %) (take-nth 2 (rest forms))))
          (infer-body ctx body)))))

(doseq [h '[binding with-redefs with-local-vars]]
  (defmethod special h [ctx node _]
    (let [[bindings & body] (args-of node)
          inputs (mapv #(infer ctx (second %)) (partition 2 (:children bindings)))
          analysis (cond-> (reduce note-binding-stop (dissoc ctx ::binding-stop) inputs)
                     (= 'with-redefs h) (assoc :guards-disabled? true))]
      (infer-bound-body analysis body nil))))

(defmethod special 'doto [ctx node _]
  (if-let [[receiver & forms] (seq (args-of node))]
    (let [type (java-receiver-type ctx receiver)
          display (parse/unparse receiver)
          hinted? (compiler-knows? ctx receiver)
          body-ctx (dissoc ctx :recur-target)]
      (if (or (= t/never type)
              (some #(= t/never (threaded-step body-ctx % true receiver display type hinted?)) forms))
        t/never
        type))
    (do (report! ctx node "TSP2554" "doto expects a receiver")
        t/unknown)))

(defmethod special 'as-> [ctx node _]
  (let [[x nm & forms] (args-of node)]
    (reduce (fn [ty f] (infer (bind ctx (:val nm) (dissoc ty :fresh)) f)) (infer ctx x) forms)))

(defn- conditional-thread [ctx node first?]
  (let [[x & clauses] (args-of node)
        source-local (plain-local ctx x)
        initial (infer ctx x)]
    (if (or (nil? x) (odd? (count clauses)))
      (do (report! ctx node "TSP2554" "conditional threading requires a value followed by test/step pairs")
          t/unknown)
      (loop [ty initial, previous x, hinted? (compiler-knows? ctx x), pairs (seq (partition 2 clauses))]
        (if (and pairs (not= t/never ty))
          (let [[[test step] & more] pairs
                [on off] (condition-contexts ctx test)
                ;; Before any step can run, the accumulator still aliases the original local.
                input (fn [branch] (or (when (identical? previous x) (get-in branch [:locals source-local])) ty))
                executed (if on (threaded-step on step first? previous (parse/unparse previous) (input on) hinted?) t/never)
                joined (t/union executed (if off (input off) t/never))]
            ;; Bound the number of shapes produced by independent optional steps.
            (recur (if (> (count (:types joined)) 32) t/unknown joined)
                   (if on step previous)
                   (if on (and (not off) (compiler-knows? on step)) hinted?)
                   (seq more)))
          ty)))))

(defmethod special 'cond-> [ctx node _] (conditional-thread ctx node true))
(defmethod special 'cond->> [ctx node _] (conditional-thread ctx node false))

;; maps

(defn- read-map-of [ctx source key-type not-found]
  (let [env (:env ctx)
        members (t/members env source)
        key-members (t/members env key-type)
        overlaps? (fn [keys domain] (not-every? #(disjoint-scalars? env % domain) keys))
        plain-member? #(#{:map-of :nil :never} (:t %))
        values (cond
                 (every? plain-member? members)
                 (for [{:keys [k v] :as member} members
                       :when (and (= :map-of (:t member)) (not= 0 (:max-count member))
                                  (overlaps? key-members k))]
                   v)

                 (and (some :map-index members)
                      (every? #(or (plain-member? %) (:map-index %) (:complete-keys? %)) members))
                 (mapcat (fn [member]
                           (let [fields (merge (:opt member) (:req member))
                                 index (if (= :map-of (:t member)) member (:map-index member))
                                 unlisted (remove #(and (= :lit (:t %)) (contains? fields (:val %))) key-members)]
                             (cond-> (for [[k value] fields :when (overlaps? key-members (t/lit k))] value)
                               (and index (not= 0 (:max-count index)) (overlaps? unlisted (:k index)))
                               (conj (:v index)))))
                         members))]
    (if values
      (t/with-assumption
       (apply t/union not-found values)
       (or (t/assumption source) (t/assumption key-type)))
      t/unknown)))

(defn- read-literal-map-key [ctx source k not-found]
  (let [{:keys [status type]} (lookup-key ctx source k)]
    (case status
      :req (if (t/nilable? (:env ctx) source) (t/union type not-found) type)
      :opt (t/union type not-found)
      (:nil :absent) not-found
      t/unknown)))

(defn- found-map-entry [key-type value-type optional?]
  (if (= t/never value-type)
    t/nil-t
    (let [entry (t/map-entry-type key-type value-type)]
      (if optional? (t/union entry t/nil-t) entry))))

(defn- find-map-entry [ctx source key-type]
  (case (:t source)
    :nil t/nil-t
    :map (if (finite-value? key-type)
           (let [{:keys [status type]} (lookup-key ctx source (:val key-type))]
             (case status
               (:nil :absent) t/nil-t
               (:req :opt :unknown) (found-map-entry key-type type (not= :req status))
               t/unknown))
           (if-let [domain (map-index-domain source)]
             (recur ctx domain key-type)
             t/unknown))
    :map-of (found-map-entry key-type (read-map-of ctx source key-type t/never) true)
    :class (let [env (:env ctx)
                 field (when (= :lit (:t key-type)) (source-record-field env source (:val key-type)))]
             (cond
               field (found-map-entry key-type (source-record-field-type field) false)
               (:java-map-content source)
               (let [{:keys [type optional?]} (java-map-content-lookup ctx source key-type)]
                 (found-map-entry key-type type optional?))
               (t/sub? env source (t/class-type "java.util.Map"))
               (found-map-entry key-type (or (java-map-value-type source) t/unknown) true)
               :else t/unknown))
    t/unknown))

(defn- vector-element-at [member index]
  (cond
    (= :absent (length/position member index)) t/never
    (:items member) (nth (:items member) (int index))
    :else (or (:of member) t/unknown)))

(defn- indexed-get-source? [member]
  (or (vector-member? member)
      (= :string (:name member))
      (string? (:val member))
      (array-component member)))

(defn- indexed-get-index [member value]
  (when ((if (vector-member? member) integer? number?) value)
    (lookup-index value)))

(defn- indexed-get-position [[lower upper] index]
  (cond
    (or (nil? index) (neg? index) (and upper (>= index upper))) :absent
    (< index lower) :present
    :else :possible))

(defn- vector-interval-read [ctx member [lo hi] guarded? not-found]
  (if (= :nil (:t member))
    (or not-found t/nil-t)
    (let [[minimum maximum] (length/bounds member)
          start (max 0 lo)
          value (when (and (<= start hi) (or (nil? maximum) (< start maximum)))
                  (if-let [items (:items member)]
                    (apply t/union (subvec items start (min (inc' hi) maximum)))
                    (elem-type ctx member)))
          missed (when (and (not guarded?) (or (neg? lo) (>= hi minimum))) not-found)]
      (t/union (or value t/never) (or missed t/never)))))

(defn- vector-interval-miss [member [lo hi]]
  (when (vector-member? member)
    (let [[_ maximum] (length/bounds member)]
      (cond
        (or (neg? hi) (and maximum (>= (max 0 lo) maximum))) :absent
        (or (neg? lo) (and maximum (>= hi maximum))) :possible))))

(defn- report-nth-range-miss! [ctx index accesses]
  (let [misses (keep (fn [[member interval]]
                       (when-let [status (vector-interval-miss member interval)]
                         [member interval status]))
                     accesses)]
    (when-let [[member [lo hi]] (first misses)]
      (let [certain? (and (= (count misses) (count accesses))
                          (every? #(= :absent (nth % 2)) misses))]
        (report! ctx index "TSP330-02"
                 (str "index range " lo " to " hi
                      (if certain? " is" " may be")
                      " out of bounds for length " (length/describe member)))))))

(defn- read-vector-position-ranges [ctx operator source index index-type members not-found]
  (when (and (not (:guards-disabled? ctx)) (stable-proof-var? (:env ctx) operator))
    (when (every? #(or (vector-member? %) (= :nil (:t %))) members)
      (let [indices (vec (take (inc map-path-budget) (t/members (:env ctx) index-type)))
            intervals (when (some :int-range indices) (mapv fixed-integer-interval indices))
            guards (::index-below-count ctx)]
        (when (and (seq intervals) (<= (* (count intervals) (count members)) map-path-budget)
                   (every? #(and % (fixed-long-bounds? %)) intervals))
          (let [guarded? (and (seq guards) (contains? guards (local-index-pair ctx source index))
                              (every? #(<= 0 (first %)) intervals))
                vectors (if guarded? (remove #(= :nil (:t %)) members) members)]
            (when (or guarded?
                      (and (every? (fn [[lo hi]] (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE)) intervals)
                           (every? #(not (:platform %)) vectors)))
              (let [accesses (for [member vectors, interval intervals] [member interval])]
                (when (and (nil? not-found) (not guarded?))
                  (report-nth-range-miss! ctx index accesses))
                (apply t/union (map (fn [[member interval]]
                                      (vector-interval-read ctx member interval guarded? not-found))
                                    accesses))))))))))

(defn- read-indexed-get [ctx sources key-type not-found]
  (let [env (:env ctx)
        keys (t/members env key-type)]
    (apply t/union
           (for [member sources
                 :let [vector? (vector-member? member)
                       [_ upper :as bounds] (sequence-member-bounds member)
                       element (if (array-component member) (array-read-type member) (member-element member))]
                 key keys]
             (cond
               (= :nil (:t member)) not-found
               (or (= :never (:t member)) (= :never (:t key))) t/never

               (= :lit (:t key))
               (let [index (indexed-get-index member (:val key))]
                 (case (indexed-get-position bounds index)
                   :absent not-found
                   :present (if vector? (vector-element-at member index) element)
                   :possible (t/union element not-found)))

               (or (= 0 upper)
                   (= "java.lang.Character" (:name key))
                   (and vector? (= :double (:name key)))
                   (disjoint-scalars? env key (t/prim :number))) not-found

               :else (t/union element not-found))))))

(defn- find-vector-entry [ctx source key-type]
  (let [value (read-indexed-get ctx [source] key-type t/never)
        index (when (= :lit (:t key-type)) (indexed-get-index source (:val key-type)))
        position (indexed-get-position (sequence-member-bounds source) index)]
    ;; entryAt uses the converted index to read the slot but returns the original key.
    (found-map-entry key-type value (not= :present position))))

(def ^:private associative-lookup-classes [clojure.lang.Associative java.util.Map])
(def ^:private membership-lookup-classes (conj associative-lookup-classes clojure.lang.IPersistentSet java.util.Set))
(def ^:private get-lookup-classes (conj membership-lookup-classes clojure.lang.ILookup))

(defn- unsupported-lookup-member? [member supported-classes]
  (or (contains? #{:string :boolean :double :keyword :symbol :uuid}
                 (:name (if (= :lit (:t member)) (t/lit-prim (:val member)) member)))
      (when-let [^Class cls (if (= :class (:t member))
                             (t/load-class (:name member))
                             (t/literal-number-class member))]
        (and (Modifier/isFinal (.getModifiers cls))
             (not-any? #(.isAssignableFrom ^Class % cls) supported-classes)))))

(defn- constructed-list-node? [ctx node]
  (and (not (:guards-disabled? ctx)) (= 'list (builtin-head ctx node))))

(defn- unsupported-find-literal? [ctx source]
  (or (and (= :set (:op source)) (empty? (:directives source)) (not (env/tag-node source)))
      (constructed-list-node? ctx source)))

(defmethod special 'find [ctx node _]
  (let [args (args-of node)
        [source key-type :as types] (mapv #(eff ctx (infer ctx %)) args)
        key-type (quoted-map-key-type (second args) key-type)]
    (cond
      (not= 2 (count args))
      (do (report! ctx node "TSP2554" "find expects two arguments") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [env (:env ctx)
            target (first args)
            unsupported? (unsupported-find-literal? ctx target)
            {supported false unsupported true}
            (group-by #(boolean (or unsupported? (unsupported-lookup-member? % associative-lookup-classes)))
                      (t/members env source))]
        (when-let [bad (first unsupported)]
          (report! ctx target "TSP2345" (str "find cannot look up an entry in " (t/show bad))))
        (t/with-assumption
         (apply t/union
                (for [member supported
                      key (t/members env key-type)]
                  (if (vector-member? member)
                    (find-vector-entry ctx member key)
                    (find-map-entry ctx member key))))
         (or (t/assumption source) (t/assumption key-type)))))))

(defn- set-type? [member]
  (or (= :set (:kind member)) (= (t/prim :set) (t/strip member))))

(defn- fixed-set-values [env member]
  (let [[lower upper] (length/bounds member)]
    (when (= lower upper)
      (if (zero? upper)
        []
        (let [elements (mapcat expand-boolean (t/members env (:of member)))
              values (mapv :val elements)]
          (when (and (every? #(and (finite-value? %) (not (:ambiguous-number-box? %))) elements)
                     (not-any? #(and (number? %) (Double/isNaN (double %))) values)
                     (= lower (count (distinct values))))
            values))))))

(defn- contains-known-value [ctx source key-type]
  (cond
    (= :nil (:t source)) false
    (:java-map-content source) (java-map-key-presence (java-map-content-lookup ctx source key-type))
    (not (finite-value? key-type)) nil
    (indexed-get-source? source)
    (case (indexed-get-position (sequence-member-bounds source)
                                (indexed-get-index source (:val key-type)))
      :absent false
      :present true
      :possible nil)
    (set-type? source)
    (when-let [values (fixed-set-values (:env ctx) source)]
      (contains? (set values) (:val key-type)))
    (= :map (:t source))
    (let [key (:val key-type)]
      (cond
        (contains? (:req source) key) true
        (= t/never (get (:opt source) key)) false
        (and (:complete-keys? source) (not (contains? (:opt source) key))) false))
    (and (= :map-of (:t source)) (= 0 (:max-count source))) false
    (source-record-field (:env ctx) source (:val key-type)) true))

(defmethod special 'contains? [ctx node _]
  (let [[target key-node :as args] (args-of node)
        [source key-type :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 2 (count args))
      (do (report! ctx node "TSP2554" "contains? expects two arguments") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [env (:env ctx)
            key-type (quoted-map-key-type key-node key-type)
            unsupported? (constructed-list-node? ctx target)
            {supported false unsupported true}
            (group-by #(boolean (or unsupported?
                                    (and (not (indexed-get-source? %))
                                         (unsupported-lookup-member? % membership-lookup-classes))))
                      (t/members env source))]
        (when-let [bad (first unsupported)]
          (report! ctx target "TSP2345" (str "contains? cannot test membership in " (t/show bad))))
        (t/with-assumption
         (apply t/union
                (for [member supported
                      key (mapcat expand-boolean (t/members env key-type))]
                  (if-some [present? (contains-known-value ctx member key)]
                    (t/lit present?)
                    (t/prim :boolean))))
         (or (t/assumption source) (t/assumption key-type)))))))

(defn- read-set-get [ctx members key-type not-found]
  (apply t/union
         (for [member members]
           (case (:t member)
             :never t/never
             :nil not-found
             (if-let [values (fixed-set-values (:env ctx) member)]
               (set-call-result ctx values key-type not-found)
               (typed-set-call-result ctx member key-type not-found))))))

(defn- read-map-get [ctx type key-node key-type not-found]
  (if (= :kw (:op key-node))
    (read-key ctx type (:val key-node) key-node not-found t/unknown)
    (let [env (:env ctx)
          source (eff ctx type)
          keys (when (some #(or (= :map (:t %)) (source-record-member? env %)) (t/members env source))
                 (finite-lookup-keys env key-type))]
      (if keys
        (t/with-assumption
         (apply t/union (map #(read-literal-map-key ctx source % not-found) keys))
         (or (t/assumption source) (t/assumption key-type)))
        (read-map-of ctx source key-type not-found)))))

(defn- java-map-get-step [ctx member key-type]
  (or (java-map-content-lookup ctx member key-type)
      {:type (or (java-map-value-type member) t/never)
       :optional? (not= :never (:t member))}))

(defn- read-java-map-get [ctx members key-type not-found]
  (apply t/union
         (for [member members
               :let [{:keys [type optional?]} (java-map-get-step ctx member key-type)]]
           (if optional? (t/union type not-found) type))))

(defn- get-source-kind [env member]
  (cond
    (#{:nil :never} (:t member)) (:t member)
    (indexed-get-source? member) :indexed
    (set-type? member) :set
    (or (#{:map :map-of} (:t member))
        (= (t/prim :map) (t/strip member))
        (source-record-member? env member)) :map
    (or (:java-map-content member) (java-map-entry-info member 1)) :java-map
    (or (= {:t :class :name "java.lang.Object"} (t/strip member))
        (unsupported-lookup-member? member get-lookup-classes)) :fallback
    :else :other))

(defmethod special 'get [ctx node _]
  (let [[m k default & extra :as arguments] (args-of node)
        mty (infer ctx m)]
    (if (or (nil? k) (seq extra))
      (do (run! #(infer ctx %) (rest arguments))
          (report! ctx node "TSP2554" (str "get is called with " (count arguments) " argument(s)"))
          t/unknown)
      (let [source (eff ctx mty)
            key-type (quoted-map-key-type k (eff ctx (infer ctx k)))
            not-found (if default (infer ctx default) t/nil-t)
            env (:env ctx)
            members (t/members env source)
            groups (group-by (partial get-source-kind env) members)
            kinds (set (keys (dissoc groups :nil :never)))
            assumption (or (t/assumption source) (t/assumption key-type))]
        (cond
          (some #{t/never} [source key-type not-found])
          t/never

          (= #{:indexed} kinds)
          (t/with-assumption
           (or (read-vector-position-ranges ctx 'clojure.core/get m k key-type members not-found)
               (read-indexed-get ctx members key-type not-found))
           assumption)

          (= #{:set} kinds)
          (t/with-assumption (read-set-get ctx members key-type not-found) assumption)

          (= #{:java-map} kinds)
          (t/with-assumption (read-java-map-get ctx members key-type not-found) assumption)

          (= #{:fallback} kinds)
          (t/with-assumption not-found assumption)

          (and (< 1 (count kinds)) (not (contains? kinds :other)))
          (t/with-assumption
           (apply t/union
                  (for [[kind group] groups]
                    (case kind
                      :map (read-map-get ctx (apply t/union group) k key-type not-found)
                      :java-map (read-java-map-get ctx group key-type not-found)
                      :set (read-set-get ctx group key-type not-found)
                      :indexed (read-indexed-get ctx group key-type not-found)
                      (:nil :fallback) not-found
                      :never t/never)))
           assumption)

          :else
          (read-map-get ctx mty k key-type not-found))))))

(defn- numeric-path-value [ctx members key]
  (let [env (:env ctx)
        vector-type (t/prim :vector)]
    (apply t/union
           (for [member members]
             (if (indexed-get-source? member)
               (read-indexed-get ctx [member] (t/lit key) t/never)
               (case (:t member)
                 ;; A kindless coll-of can be a map whose entries fit the
                 ;; element spec. get returns the value of an entry there.
                 :coll (if (nil? (:kind member))
                         (if (some #(or (t/sub? env % vector-type)
                                        (not= :mismatch (:status (t/sub-result env vector-type %))))
                                   (t/members env (:of member)))
                           t/unknown (:of member))
                         t/never)
                 :map (or (get (:req member) key)
                          (get (:opt member) key)
                          (if-let [index-type (:map-index member)]
                            (or (t/map-of-entry env index-type key) t/never)
                            (if (:complete-keys? member) t/never t/unknown)))
                 :map-of (read-map-of ctx member (t/lit key) t/never)
                 :prim (if (#{:map :coll} (:name member)) t/unknown t/never)
                 :any t/any
                 (:class :unknown :var :rigid :ivar) t/unknown
                 t/never))))))

(defn- literal-path-key? [value]
  (or (keyword? value) (string? value) (symbol? value) (number? value) (boolean? value) (nil? value)))

(defn- non-set-path-step [ctx source node value]
  (if (number? value)
    (let [members (t/members (:env ctx) source)]
      {:type (numeric-path-value ctx members value)
       :optional? (not (every? (fn [member]
                                 (or (and (= :map (:t member)) (contains? (:req member) value))
                                     (and (indexed-get-source? member)
                                          (= :present (indexed-get-position (sequence-member-bounds member)
                                                                            (indexed-get-index member value))))))
                               members))})
    (key-info ctx source value node true)))

(defn- literal-path-step [ctx source node value]
  (let [env (:env ctx)
        path-source-kind (fn [member]
                           (case (get-source-kind env member)
                             :set :set
                             :java-map :java-map
                             :fallback :absent
                             :indexed (if (number? value) :other :absent)
                             :other))
        {sets :set java-maps :java-map absent :absent others :other}
        (group-by path-source-kind (t/members env source))]
    (if (and (empty? sets) (empty? java-maps) (empty? absent))
      (non-set-path-step ctx source node value)
      (let [key-type (literal-type value)
            ;; This path only carries Clojure equality for numeric keys.
            java-key (cond-> key-type (number? value) (assoc :ambiguous-number-box? true))
            steps (cond->
                   (mapv (fn [member]
                           (if-let [values (fixed-set-values env member)]
                             (let [type (set-call-result ctx values key-type t/never)]
                               {:type type :optional? (= t/never type)})
                             {:type (typed-set-call-result ctx member key-type t/never) :optional? true}))
                         sets)
                    (seq java-maps) (into (map #(java-map-get-step ctx % java-key) java-maps))
                    (seq others) (conj (non-set-path-step ctx (apply t/union others) node value)))]
        {:type (apply t/union (map :type steps))
         :optional? (boolean (or (seq absent) (some :optional? steps)))}))))

(defn- computed-path-step [ctx source node key-type]
  (let [env (:env ctx)
        keys (mapcat expand-boolean (t/members env key-type))
        members (t/members env source)]
    (cond
      (every? #(or (#{:map-of :nil :never} (:t %)) (= :java-map (get-source-kind env %))) members)
      (let [steps (map #(if (= :java-map (get-source-kind env %))
                          (java-map-get-step ctx % key-type)
                          {:type (read-map-of ctx % key-type t/never) :optional? true}) members)]
        {:type (apply t/union (map :type steps))
         :optional? (boolean (some :optional? steps))})

      (every? #(and (finite-value? %) (literal-path-key? (:val %))) keys)
      (let [steps (mapv #(literal-path-step ctx source node (:val %)) keys)]
        {:type (apply t/union (map :type steps))
         :optional? (boolean (some :optional? steps))})

      (some :map-index members)
      {:type (read-map-of ctx source key-type t/never) :optional? true})))

(defn- path-value [ctx ty path steps not-found]
  (loop [ty ty, steps (seq steps), missing? false]
    (if (and steps (not= :never (:t ty)))
      (let [[[key key-type] & more] steps
            current (eff ctx ty)
            key-type (quoted-map-key-type key (eff ctx key-type))]
        (if-let [{:keys [type optional?]} (if (and (literal-node? key) (literal-path-key? (:val key)))
                                         (literal-path-step ctx current key (:val key))
                                         (computed-path-step ctx current (or key path) key-type))]
          (recur (t/with-assumption type (or (t/assumption current) (t/assumption key-type)))
                 more (or missing? optional?))
          t/unknown))
      (if missing? (t/union ty not-found) ty))))

(defn- path-key-nodes [path]
  (when (and (= :vector (:op path)) (empty? (:directives path)) (not (env/tag-node path)))
    (:children path)))

(defn- invalid-path-source [ctx type]
  (some (fn [member]
          (when (or (non-seqable-input? member)
                    (and (= :prim (:t member)) (= :int (:name member))))
            member))
        (t/members (:env ctx) type)))

(defn- get-in-input-types [ctx source path path-type not-found label]
  (let [path-type (eff ctx path-type)
        key-nodes (path-key-nodes path)]
    (if (some #{t/never} [source path-type not-found])
      t/never
      (if-let [invalid (invalid-path-source ctx path-type)]
        (do (report! ctx path "TSP2345" (str label " cannot read a path from " (t/show invalid)))
            t/unknown)
        (t/with-assumption
         (apply t/union
                (for [{:keys [items] :as member} (t/members (:env ctx) path-type)]
                  (cond
                    (= :nil (:t member)) source
                    (= :never (:t member)) t/never
                    (some #{t/never} items) t/never
                    items (path-value ctx source path (map vector (concat key-nodes (repeat nil)) items) not-found)
                    :else t/unknown)))
         (t/assumption path-type))))))

(defmethod special 'get-in [ctx node _]
  (let [[m path default & extra :as arguments] (args-of node)
        mty (infer ctx m)]
    (if (or (nil? path) (seq extra))
      (do (run! #(infer ctx %) (rest arguments))
          (report! ctx node "TSP2554" (str "get-in is called with " (count arguments) " argument(s)"))
          t/unknown)
      (get-in-input-types ctx mty path (infer ctx path) (if default (infer ctx default) t/nil-t) "get-in"))))

(defn- map-assoc-source? [member]
  (or (#{:map :map-of :nil} (:t member)) (= (t/prim :map) (t/strip member))))

(defn- record-write-value [ctx shape key value node input]
  (if-let [boxed (boxed-record-field (:env ctx) shape key)]
    (do
      (when node (assignable! ctx node input (t/prim :number)))
      boxed)
    value))

(defn- assoc-key-type [ctx ty k value & [value-node input]]
  (let [env (:env ctx)
        members (mapv #(source-record-shape env %) (t/members env ty))]
    (if (every? map-assoc-source? members)
      (t/with-assumption
       (apply t/union
              (for [member members
                    :let [shape (case (:t member)
                                  :nil empty-map-shape
                                  :prim unchecked-map-shape
                                  :map-of (indexed-map-shape member)
                                  member)]]
                (t/assoc-map-field shape k (record-write-value ctx shape k value value-node input))))
       (t/assumption ty))
      ty)))

(defn- forget-map-keys [ctx ty]
  (apply t/union (for [member (t/members (:env ctx) ty)]
                   (cond (= :map (:t member)) (t/prim :map)
                         (or (:items member) (length/constrained? member))
                         (assoc (dissoc member :items :min-count :max-count :entry-map) :of t/unknown)
                         :else member))))

(defn- literal-map-key-type? [ty]
  (some? (selector-literal-key ty)))

(defn- map-path-key-type? [ty]
  (or (literal-map-key-type? ty)
      (and (= :prim (:t ty)) (#{:keyword :string :symbol} (:name ty)))))

(defn- path-write-key-type? [ty]
  (or (#{:nil :unknown :any} (:t ty)) (some? (map-lookup-key ty)) (map-path-key-type? ty)))

(defn- fixed-map-key-sequences [ctx path path-type supported-key?]
  (let [env (:env ctx)
        key-nodes (concat (path-key-nodes path) (repeat path))
        choices (fn [node ty]
                  (let [keys (mapcat expand-boolean
                                     (t/members env (quoted-map-key-type node (eff ctx ty))))]
                    (when (every? supported-key? keys)
                      (mapv (fn [key-type] [node key-type]) keys))))
        paths (mapv (fn [member]
                      (if (= :nil (:t member))
                        []
                        (when-let [items (:items member)] (mapv choices key-nodes items))))
                    (t/members env path-type))]
    (when (every? #(and (some? %) (every? seq %)) paths)
      (bounded-combinations paths))))

(defn- fixed-write-paths [ctx node type]
  (when-let [paths (fixed-map-key-sequences ctx node type path-write-key-type?)]
    ;; Destructuring the empty path supplies nil as the final key.
    (mapv #(if (seq %) % [[node t/nil-t]]) paths)))

(defn- grow-map-of [ty]
  (if (length/constrained? ty)
    (let [[lo hi] (length/bounds ty)]
      (length/with-bounds ty (max 1 lo) (some-> hi inc')))
    ty))

(defn- map-path-entry [ctx member key-node key-type]
  (let [env (:env ctx)
        k (:val key-type)
        m (if (= :nil (:t member)) empty-map-shape member)]
    (case (:t m)
      (:coll :prim)
      [(read-indexed-get ctx [m] key-type t/nil-t)
       (fn [value _] (assoc-vector-value ctx m key-node key-type value))]

      :map-of
      (if (= 0 (:max-count m))
        (recur ctx empty-map-shape key-node key-type)
        [(if (finite-value? key-type)
           (t/union (or (t/map-of-entry env m k) t/never) t/nil-t)
           (read-map-of ctx m key-type t/nil-t))
         (fn [value _]
           (grow-map-of (cond-> (update m :v t/union value)
                          (not (t/sub? env key-type (:k m))) (update :k t/union key-type))))])

      :map
      (if (finite-value? key-type)
        [(cond
           (contains? (:req m) k) (get (:req m) k)
           (contains? (:opt m) k) (t/union (get (:opt m) k) t/nil-t)
           (:map-index m) (t/union (or (t/map-of-entry env (:map-index m) k) t/never) t/nil-t)
           (:complete-keys? m) t/nil-t
           (get-in env [:specs k]) (t/union (t/ref-t k) t/nil-t)
           :else t/unknown)
         (fn [value node]
           (t/assoc-map-field m k (record-write-value ctx m k value node value)))]
        (if-let [domain (map-index-domain m)]
          (recur ctx domain key-node key-type)
          (when (and (:complete-keys? m) (empty? (:req m)) (empty? (:opt m)))
            [t/nil-t (fn [value _] {:t :map-of :k key-type :v value})]))))))

(defn- unresolved-map-path-write [member more]
  (let [sized (if (= :map (:t member)) (t/map-length member) member)
        previous (cond
                   (or (= :nil (:t member)) (= 0 (second (length/bounds sized)))) t/nil-t
                   (and (empty? more) (= :map-of (:t member))) (t/union (:v member) t/nil-t)
                   :else t/unknown)]
    [previous (fn [_ _] (t/prim :map))]))

(defn- path-writes
  "Find the previous leaf and rebuild each possible root after a map-path write."
  [ctx root keys budget]
  (let [env (:env ctx)
        unchecked [t/unknown (constantly t/unknown)]]
    (letfn [(walk [ty [[key key-type] & more]]
              (let [k (:val key-type)
                    unresolved-key? (#{:unknown :any} (:t key-type))
                    members (mapv (partial source-record-shape env)
                                  (take (inc @budget) (t/members env (eff ctx ty))))]
                (if (neg? (vswap! budget - (count members)))
                  [unchecked]
                  (into []
                        (mapcat
                         (fn [member]
                           (cond
                             (and unresolved-key? (map-assoc-source? member) (not (:record member)))
                             [(unresolved-map-path-write member more)]

                             (or (#{:map :nil :map-of} (:t member))
                                 (and (integer? k) (vector-member? member)))
                             (if-let [[previous store] (map-path-entry ctx member key key-type)]
                               (if (seq more)
                                 (for [[leaf rebuild] (walk previous more)]
                                   [leaf (fn [value node]
                                           (let [child (rebuild value node)]
                                             (when-not (= :unknown (:t child)) (check-key-value! ctx k key child))
                                             (store child key)))])
                                 [[previous store]])
                               [unchecked])
                             (= :never (:t member)) []
                             (or (#{:any :unknown :class :var :rigid :ivar} (:t member))
                                 (and unresolved-key? (vector-member? member))
                                 (= (t/prim :map) (t/strip member))) [unchecked]
                             :else
                             (do (report! ctx key "TSP2339" (str "cannot write " (or k (t/show key-type)) " into " (t/show member)))
                                 [])))
                        members)))))]
      (walk root keys))))

(defn- prepare-map-path-writes [ctx mty paths]
  (let [budget (volatile! map-path-budget)]
    (into []
          (keep (fn [keys]
                  (when-let [writes (seq (path-writes ctx mty keys budget))]
                    [(:val (second (peek keys))) writes])))
          paths)))

(defn- store-map-path-writes [ctx mty selector-type value vty branches]
  (let [stored (into {} (for [k (distinct (map first branches))]
                         [k (dissoc (check-key-value! ctx k value vty) :fresh)]))]
    (t/with-assumption
     (apply t/union (for [[key writes] branches, [_ rebuild] writes]
                      (rebuild (get stored key) value)))
     (or (t/assumption mty) (t/assumption selector-type)))))

(defn- update-map-path-writes [ctx source selector-type callback branches invoke]
  (t/with-assumption
   (apply t/union
          (for [[key writes] branches
                :let [value (invoke (apply t/union (map first writes)))]
                :when (not= t/never value)
                :let [stored (dissoc (check-key-value! ctx key callback value) :fresh)]
                [_ rebuild] writes]
            (rebuild stored callback)))
   (or (t/assumption source) (t/assumption selector-type))))

(defn- write-map-paths [ctx mty selector-type paths value arg-types update?]
  (let [writes (prepare-map-path-writes ctx mty paths)
        evaluated (into [mty selector-type] arg-types)]
    (if (and update? (seq writes))
      (let [result (update-map-path-writes ctx mty selector-type value writes
                                           #(apply-fn-node ctx value (into [%] arg-types)))]
        (if (some #{t/never} evaluated) t/never result))
      (let [vty (infer ctx value)]
        (cond
          (some #{t/never} (conj evaluated vty)) t/never
          (nil? paths) t/unknown
          :else (store-map-path-writes ctx mty selector-type value vty writes))))))

(defn- write-path-alternatives [ctx node type label]
  (if-let [invalid (invalid-path-source ctx type)]
    (report! ctx node "TSP2345" (str label " cannot read a path from " (t/show invalid)))
    (fixed-write-paths ctx node type)))

(defn- write-path [ctx node update?]
  (let [[m path value & args :as arguments] (args-of node)
        mty (infer ctx m)
        label (if update? "update-in" "assoc-in")]
    (if (or (nil? value) (and (not update?) (seq args)))
      (do (run! #(infer ctx %) (rest arguments))
          (report! ctx node "TSP2554" (str label " is called with " (count arguments) " argument(s)"))
          t/unknown)
      (let [path-type (eff ctx (infer ctx path))
            paths (write-path-alternatives ctx path path-type label)
            arg-types (mapv #(infer ctx %) args)]
        (write-map-paths ctx mty path-type paths value arg-types update?)))))

(defmethod special 'assoc-in [ctx node _] (write-path ctx node false))
(defmethod special 'update-in [ctx node _] (write-path ctx node true))

(defn- assoc-unresolved-key [ctx source key-type value]
  (let [env (:env ctx)
        members (t/members env source)]
    (if (some #(record-member? env %) members)
      (let [written (dissoc (widen value) :fresh)]
        (t/with-assumption
         (apply t/union
                (for [member members
                      :let [shape (source-record-shape env member)]]
                  (cond
                    (:record shape)
                    (let [update-fields (fn [fields]
                                          (into {}
                                                (map (fn [[key previous]]
                                                       (let [fits? (not= :mismatch (:status (t/sub-result env (literal-type key) key-type)))]
                                                         [key (if fits?
                                                                (or (boxed-record-field env shape key) (t/union previous written))
                                                                previous)])))
                                                fields))]
                      (-> shape
                          (dissoc :fresh :map-index :complete-keys? :unchecked-keys)
                          (assoc :unchecked-extra-keys? true)
                          (update :req update-fields)
                          (update :opt update-fields)))
                    (= :nil (:t member)) (t/prim :map)
                    :else (forget-map-keys ctx member))))
         (or (t/assumption source) (t/assumption key-type) (t/assumption value))))
      (forget-map-keys ctx source))))

(defn- assoc-vector-position [ctx shape node index value]
  (let [[lower upper] (length/bounds shape)]
    (cond
      (and index (or (neg? index) (and upper (> index upper))))
      (do (report! ctx node "TSP330-02" (str "index " index " is out of bounds for length " (length/describe shape)))
          t/never)

      (and index (:items shape))
      (t/tuple (assoc (:items shape) index value))

      (= :prim (:t shape)) shape

      :else
      (let [result (update (dissoc shape :items) :of t/union (widen value))]
        (if index
          (let [written-length (inc' index)]
            (length/with-bounds result (max lower written-length) (some-> upper (max written-length))))
          (dissoc result :max-count))))))

(defn- finite-vector-indices [ctx shape key-type limit]
  (let [keys (vec (take (inc limit) (t/members (:env ctx) (eff ctx key-type))))
        indices (mapv #(when (= :lit (:t %)) (indexed-get-index shape (:val %))) keys)]
    (when (and (<= 1 (count indices) limit) (every? some? indices))
      (distinct indices))))

(defn- assoc-vector-value [ctx shape node key-type value & [budget]]
  (assignable! ctx node key-type t/integer-type)
  (if-let [indices (finite-vector-indices ctx shape key-type (or budget map-path-budget))]
    (t/with-assumption
     (apply t/union (map #(assoc-vector-position ctx shape node % value) indices))
     (t/assumption key-type))
    (assoc-vector-position ctx shape node nil value)))

(defn- assoc-entries [ctx base entries]
  (reduce (fn [ty [[k v] [kt vt]]]
            (let [literal-key (if (= :kw (:op k)) (:val k) (stable-map-key k))
                  written (when (some? literal-key) (written-key-type ctx literal-key v vt))
                  env (:env ctx)
                  members (t/members env ty)
                  maps? (every? #(or (map-assoc-source? %) (source-record-member? env %)) members)
                  keys (when (and (nil? literal-key) maps?)
                         (finite-lookup-keys env (eff ctx kt)))
                  add (fn [base shape]
                        (cond
                          (and (nil? literal-key) (record-member? env shape))
                          (assoc-unresolved-key ctx base kt vt)

                          (and (nil? literal-key) (:map-index shape))
                          (let [domain (map-index-domain shape)] (recur domain domain))

                          (and (= :map-of (:t shape)) (nil? literal-key))
                          (let [fits? (and (t/sub? env kt (:k shape)) (t/sub? env vt (:v shape)))]
                            (if (and fits? (not (length/constrained? shape)))
                              base
                              (grow-map-of (cond-> shape
                                             (not fits?) (update :k t/union (widen kt))
                                             (not fits?) (update :v t/union (widen vt))))))
                          (vector-member? shape)
                          (assoc-vector-value ctx shape k kt vt
                                              (max 1 (quot map-path-budget (count members))))
                          (some? literal-key)
                          (assoc-key-type ctx base literal-key written v vt)
                          (= :nil (:t shape)) (t/prim :map)
                          :else (assoc-unresolved-key ctx base kt vt)))]
              (cond
                (t/symbolic-row? ty)
                (if (and (keyword? literal-key) (t/sub? env ty (t/prim :map)))
                  (t/row-edit ty [[:assoc literal-key written]])
                  (t/unknown-from :unresolved-row-write))
                keys
                (let [written (mapv #(written-key-type ctx % v vt) keys)]
                  (if (<= (* (count keys) (count members)) map-path-budget)
                    (t/with-assumption
                     (apply t/union (map #(assoc-key-type ctx ty %1 %2 v vt) keys written))
                     (or (t/assumption ty) (t/assumption kt)))
                    (t/remove-nil env (assoc-unresolved-key ctx ty kt vt))))

                (and (next members)
                     (some #(or (= :map-of (:t %)) (= :vector (:kind %)) (= (t/prim :vector) %)
                                (and (nil? literal-key)
                                     (or (:map-index %) (and maps? (= :nil (:t %)))))) members))
                (apply t/union (map #(add % %) members))

                :else (add ty (first members)))))
          base entries))

(defmethod special 'assoc [ctx node _]
  (let [args (args-of node)]
    (assoc-call ctx node "assoc" args (mapv #(infer ctx %) args))))

(defn- dissoc-map-keys [member keys track-absence?]
  (let [shape (cond
                (and (seq keys) (= :map-of (:t member))) (indexed-map-shape member)
                (= (t/prim :map) (t/strip member)) unchecked-map-shape
                :else member)]
    (if (= :map (:t shape))
      (reduce (fn [shape k]
                (t/dissoc-map-field shape k (or track-absence? (:map-index shape) (string? k) (symbol? k))))
              (dissoc shape :fresh) keys)
      shape)))

(defn- dissoc-computed-record-key [env member key-type]
  (let [possible (into [] (comp (filter #(not= :mismatch (:status (t/sub-result env (literal-type %) key-type))))
                               (take (inc map-path-budget)))
                        (keys (:req member)))
        unchanged (cond-> (dissoc member :fresh)
                    (:map-index member) (update :map-index dissoc :min-count))]
    (if (<= (count possible) map-path-budget)
      (apply t/union unchanged (map #(t/dissoc-map-field unchanged % true) possible))
      (t/prim :map))))

(defn- dissoc-input-types [ctx mty ks typed-keys]
  (let [env (:env ctx)
        members (mapv (partial source-record-shape env) (t/members env mty))
        map-shapes? (every? map-assoc-source? members)
        keys (mapv #(if (= :kw (:op %)) (:val %) (stable-map-key %)) ks)]
    (cond
      (empty? ks) mty
      (t/symbolic-row? mty)
      (if (and (every? keyword? keys) (t/sub? env mty (t/prim :map)))
        (t/row-edit mty (mapv #(vector :dissoc %) keys))
        (t/unknown-from :unresolved-row-write))
      (and map-shapes? (every? some? keys))
      (apply t/union (map #(dissoc-map-keys % keys false) members))
      :else
      (let [key-types (mapv #(eff ctx %) (or typed-keys (map #(infer ctx %) ks)))
            choices (when map-shapes?
                      (mapv (fn [key ty] (if (some? key) [key] (finite-lookup-keys env ty)))
                            keys key-types))
            variants (when (and choices (every? seq choices))
                       (bounded-combinations [(into [members] choices)]))]
        (cond
          (some #{t/never} key-types) t/never
          variants (t/with-assumption
                    (apply t/union (map (fn [[member & keys]] (dissoc-map-keys member keys true)) variants))
                    (or (t/assumption mty) (some t/assumption key-types)))
          :else
          (let [key-type (when (= 1 (count key-types)) (first key-types))]
            (apply t/union
                   (for [member members]
                     (if (and key-type (:record member))
                       (t/with-assumption (dissoc-computed-record-key env member key-type)
                                          (or (t/assumption mty) (t/assumption key-type)))
                       (or (map-index-domain member) (forget-map-keys ctx member)))))))))))

(defmethod special 'dissoc [ctx node _]
  (let [args (args-of node)]
    (dissoc-call ctx node "dissoc" args (mapv #(infer ctx %) args))))

(defn- map-update-paths [ctx source node key-type]
  (if-let [key (stable-map-key node)]
    [[[node (t/with-assumption (t/lit key) (t/assumption key-type))]]]
    (let [env (:env ctx)
          members (map #(source-record-shape env %) (t/members env (eff ctx source)))]
      (when (every? #(or (#{:map :map-of :nil :never} (:t %)) (vector-member? %)) members)
        (let [keys (vec (take (inc map-path-budget) (mapcat expand-boolean (t/members env (eff ctx key-type)))))
              supported-key? (if (some #(and (= :map (:t %)) (not (:map-index %))) members)
                               lookup-key-choice path-write-key-type?)]
          (when (and (<= 1 (count keys) map-path-budget) (every? supported-key? keys))
            (mapv (fn [key] [[node key]]) keys)))))))

(defn- vector-update? [ctx source]
  (every? vector-member? (t/members (:env ctx) (eff ctx source))))

(defn- update-vector-value [ctx source key key-type f invoke]
  (let [members (t/members (:env ctx) (eff ctx source))
        indices (finite-vector-indices ctx (first members) key-type (quot map-path-budget (count members)))]
    (if (and indices (or (next indices) (next members)))
      (do
        (assignable! ctx key key-type t/integer-type)
        (t/with-assumption
         (apply t/union
                (for [member members, index indices
                      :let [previous (read-indexed-get ctx [member] (t/lit index) t/nil-t)
                            value (invoke previous)]
                      :when (not= t/never value)]
                  (assoc-vector-position ctx member key index value)))
         (or (t/assumption source) (t/assumption key-type))))
      (let [previous (read-indexed-get ctx members (eff ctx key-type) t/nil-t)
            value (invoke previous)]
        (if (some #{t/never} [key-type value])
          t/never
          (assoc-entries ctx source [[[key f] [key-type value]]]))))))

(defmethod special 'update [ctx node _]
  (let [[m k f & args :as arguments] (args-of node)
        mty (infer ctx m)
        arg-types (mapv #(infer ctx %) args)]
    (cond
      (nil? f)
      (do (when k (infer ctx k)) (apply-arity! ctx node "update" ["3+"] (count arguments)))

      (vector-update? ctx mty)
      (update-vector-value ctx mty k (infer ctx k) f #(apply-fn-node ctx f (into [%] arg-types)))

      (= :kw (:op k))
      (let [cur (read-key ctx mty (:val k) k)
            ret (apply-fn-node ctx f (into [cur] arg-types))]
        (assoc-key-type ctx mty (:val k) (written-key-type ctx (:val k) f ret) f ret))

      :else
      (let [key-type (infer ctx k)]
        (if-let [paths (map-update-paths ctx mty k key-type)]
          (write-map-paths ctx mty key-type paths f arg-types true)
          (do (infer ctx f) (forget-map-keys ctx mty)))))))

(defn- merged-map-index [left right]
  (when (every? #(or (:complete-keys? %) (:map-index %)) [left right])
    (when-let [indexes (seq (keep :map-index [left right]))]
      {:t :map-of :k (apply t/union (map :k indexes)) :v (apply t/union (map :v indexes))})))

(defn- merge-map-shapes [env left right]
  (let [field (fn [shape key]
                (or (get (:req shape) key) (optional-map-value env shape key) t/unknown))
        keys (distinct (mapcat keys [(:req left) (:req right) (:opt left) (:opt right)]))
        index (merged-map-index left right)
        complete? (and (:complete-keys? left) (:complete-keys? right))
        shape (cond-> (assoc empty-map-shape :complete-keys? (boolean complete?))
                (and (not complete?) (or (:unchecked-extra-keys? left) (:unchecked-extra-keys? right)))
                (assoc :unchecked-extra-keys? true)
                index (assoc :map-index index)
                (and (or complete? (= (t/prim :string) (:k index)))
                     (or (:string-keys? left) (:string-keys? right))
                     (every? string? keys)) (assoc :string-keys? true))]
    (reduce (fn [result key]
              (let [right-required (get (:req right) key)
                    required? (or right-required (contains? (:req left) key))
                    value (or right-required
                              (let [a (field left key) b (field right key)]
                                (if (or (= t/unknown a) (= t/unknown b)) t/unknown (t/union a b))))]
                (cond-> (assoc-in result [(if required? :req :opt) key] value)
                  (and (not required?) (or (recursive/presence-unchecked? left key)
                                           (recursive/presence-unchecked? right key)))
                  (update :unchecked-keys (fnil conj #{}) key))))
            shape keys)))

(defn- finish-map-merge [env record shape]
  (if record
    (reduce (fn [shape [key boxed]]
              (if boxed (assoc-in shape [:req key] boxed) shape))
            (assoc shape :record record)
            (:record-fields (source-record-layout env (:class record))))
    (dissoc shape :record)))

(defn- open-merged-record [left]
  (assoc unchecked-map-shape :req (zipmap (keys (:req left)) (repeat t/unknown))))

(defn- field-value-node [node field]
  (or (when (= :map (:op node))
        (some (fn [[key value]] (when (= field (map-literal-key key)) value))
              (partition 2 (:children node))))
      node))

(defn- check-record-field-writes! [ctx record-shape node entries]
  (when (and (:record record-shape) node)
    (doseq [[field value] entries
            :when (not= t/never value)]
      (record-write-value ctx record-shape field value (field-value-node node field) value))))

(defn- merge-map-branch [env members]
  (let [[left & overlays :as maps] (remove #(= :nil (:t %)) members)
        record (:record (first members))
        indexed? #(or (:map-index %) (= :map-of (:t %)))
        shape (cond
                (nil? left) t/nil-t
                (empty? overlays) left
                (and (indexed? left) (every? #(and (:complete-keys? %) (empty? (:opt %))) overlays))
                (let [base (if (= :map-of (:t left)) (indexed-map-shape left) left)]
                  (reduce #(reduce-kv t/assoc-map-field %1 (:req %2)) base overlays))
                (and record (some indexed? maps)) (open-merged-record left)
                :else (reduce (partial merge-map-shapes env)
                              (map #(case (:t %)
                                      :prim (assoc empty-map-shape :complete-keys? false)
                                      :map-of (indexed-map-shape %)
                                      %) maps)))]
    ;; merge starts with its first argument, using {} when that argument is nil.
    (finish-map-merge env record shape)))

(defn- merge-input-types [ctx inputs & [nodes]]
  (let [env (:env ctx)]
    (if (some #{t/never} inputs)
      t/never
      (let [domains (mapv #(mapv (partial source-record-shape env) (t/members env %)) inputs)
            [base & overlays] domains
            untyped? #(#{:unknown :any} (:t %))
            ;; Conjoining an overlay into a persistent map can overwrite values but cannot remove keys.
            domains (if (and (some untyped? (mapcat identity overlays))
                             (every? #(and (map-assoc-source? %) (not= :nil (:t %))) base))
                      (into [base]
                            (map (fn [choices] (mapv #(if (untyped? %) unchecked-map-shape %) choices)))
                            overlays)
                      domains)
            branches (when (every? map-assoc-source? (mapcat identity domains)) (bounded-combinations [domains]))]
        (if branches
          (t/with-assumption
           (apply t/union
                  (for [[base & overlays :as members] branches]
                    (do (doseq [[overlay node] (map vector overlays (rest nodes))]
                          (check-record-field-writes! ctx base node (concat (:req overlay) (:opt overlay))))
                        (merge-map-branch env members))))
           (some t/assumption inputs))
          t/unknown)))))

(defmethod special 'merge [ctx node _]
  (let [args (args-of node)]
    (merge-input-types ctx (mapv #(infer ctx %) args) args)))

(defn- merge-spread-maps [ctx inputs tail]
  (when (seq inputs)
    (let [members (t/members (:env ctx) (eff ctx tail))]
      (when (and (seq members)
                 (every? #(and (= :map (:t %)) (:complete-keys? %)
                               (empty? (:opt %)) (nil? (:map-index %)))
                         members))
        ;; With a map accumulator, conjoining each entry has the same effect
        ;; as merging the tail once. An empty tail contributes no argument.
        (t/with-assumption
         (apply t/union (map #(merge-input-types ctx (cond-> inputs (seq (:req %)) (conj %))) members))
         (t/assumption tail))))))

(defn- combine-map-fields [env combine left right]
  (let [old-fields (merge (:opt left) (:req left))
        new-fields (merge (:opt right) (:req right))
        closed-left? (:complete-keys? left)
        closed-right? (:complete-keys? right)
        left-index (:map-index left)
        right-index (:map-index right)
        index (cond-> (merged-map-index left right)
                (and left-index right-index (not-any? #{t/never} (mapcat (juxt :k :v) [left-index right-index])))
                (update :v t/union (combine (:v left-index) (:v right-index))))
        shape (cond-> (assoc empty-map-shape :complete-keys? (boolean (and closed-left? closed-right?)))
                index (assoc :map-index index)
                (or (:unchecked-extra-keys? left) (:unchecked-extra-keys? right))
                (assoc :unchecked-extra-keys? true))]
    (reduce (fn [result key]
              (let [old-required? (contains? (:req left) key)
                    new-required? (contains? (:req right) key)
                    required? (or old-required? new-required?)
                    old (or (get old-fields key) (optional-map-value env left key))
                    new (or (get new-fields key) (optional-map-value env right key))
                    value (cond
                            (or (= t/never old) (and (nil? old) closed-left?))
                            (or new (if closed-right? t/never t/unknown))
                            (or (= t/never new) (and (nil? new) closed-right?))
                            (or old (if closed-left? t/never t/unknown))
                            (or (nil? old) (nil? new)) t/unknown
                            :else (cond-> (combine old new)
                                    (not new-required?) (t/union old)
                                    (not old-required?) (t/union new)))]
                (cond-> (assoc-in result [(if required? :req :opt) key] (dissoc value :fresh))
                  (and (not required?) (or (recursive/presence-unchecked? left key)
                                           (recursive/presence-unchecked? right key)))
                  (update :unchecked-keys (fnil conj #{}) key))))
            shape
            (distinct (concat (keys old-fields) (keys new-fields))))))

(defn- merge-with-map-branch [ctx types combine at]
  (let [env (:env ctx)
        false-value? #(and (= :lit (:t %)) (false? (:val %)))]
    (cond
      (some #{t/never} types) t/never
      (every? #(or (= :nil (:t %)) (false-value? %)) types) t/nil-t
      (= 1 (count types)) (first types)
      :else
      (let [members (cond-> (mapv #(source-record-shape env %) types)
                      (false-value? (first types)) (assoc 0 t/nil-t))
            record (:record (first members))
            maps (map #(if (= :map-of (:t %)) (indexed-map-shape %) %) (remove #(= :nil (:t %)) members))
            shape (cond
                    (every? #(= :map (:t %)) maps)
                    (reduce (fn [left right]
                              (let [result (combine-map-fields env combine left right)]
                                (check-record-field-writes! ctx left at (:req result))
                                (finish-map-merge env record result)))
                            (finish-map-merge env record (first maps)) (rest maps))
                    (and (some :record maps) (every? map-assoc-source? maps))
                    (if record
                      (finish-map-merge env record (open-merged-record (first members)))
                      (t/prim :map)))
            shape (if (and (:map-index shape) (empty? (:req shape)) (empty? (:opt shape)) (not (:record shape)))
                    (:map-index shape)
                    shape)]
        (or shape t/unknown)))))

(defn- merge-with-input-types [ctx types combine at]
  (let [env (:env ctx)
        types (mapv #(t/resolve-t env (eff ctx %)) types)
        branches (if (some #(= :union (:t %)) types)
                   (bounded-combinations [(mapv #(t/members env %) types)])
                   [types])
        combine (if (next branches) (memoize combine) combine)]
    (if branches
      (t/with-assumption (apply t/union (map #(merge-with-map-branch ctx % combine at) branches))
                         (some t/assumption types))
      t/unknown)))

(defn- merge-with-source-callback [ctx f maps]
  (let [called? (volatile! false)
        result (merge-with-input-types ctx maps
                                       (fn [old value]
                                         (vreset! called? true)
                                         (apply-fn-node ctx f [old value]))
                                       f)]
    (when-not @called? (infer ctx f))
    result))

(defmethod special 'merge-with [ctx node _]
  (if-let [[f & args] (seq (args-of node))]
    (merge-with-source-callback ctx f (mapv #(infer ctx %) args))
    (do (report! ctx node "TSP2554" "merge-with expects a function") t/unknown)))

(defn- known-renames [env ty]
  (cond
    (= t/nil-t ty) {}
    (and (= :map (:t ty)) (:complete-keys? ty) (empty? (:opt ty)))
    (let [entries (into {} (map (fn [[old new]] [old (selector-literal-key (t/resolve-t env new))])) (:req ty))]
      (when (every? some? (vals entries)) entries))))

(defn- remove-renamed-index-keys [ctx shape renames]
  (if-let [keys (get-in shape [:map-index :k])]
    (let [untouched (remove #(and (finite-value? %) (contains? renames (:val %)))
                            (t/members (:env ctx) keys))]
      (assoc-in shape [:map-index :k] (apply t/union untouched)))
    shape))

(defn- rename-map-fields [ctx source renames]
  (cond
    (or (empty? renames) (#{:nil :never} (:t source))) source
    (#{:map :map-of} (:t source))
    (reduce-kv
     (fn [shape new olds]
       (let [entries (keep (fn [old]
                             (let [{:keys [status type]} (lookup-key ctx source old)]
                               (when-not (or (= :absent status) (= t/never type))
                                 [status (or type t/unknown)])))
                           olds)
             required? (some #(= :req (first %)) entries)
             prior (when-not required?
                     (or (get (:req shape) new) (get (:opt shape) new)
                         (when-let [index (:map-index shape)]
                           (t/map-of-entry (:env ctx) index new))))
             value (apply t/union (concat (map second entries) (when prior [prior])))]
         (cond
           (empty? entries) shape
           (or required? (contains? (:req shape) new)) (t/assoc-map-field shape new value)
           :else (assoc-in shape [:opt new] value))))
     (remove-renamed-index-keys ctx (dissoc-map-keys source (keys renames) true) renames)
     (group-by renames (keys renames)))
    :else t/unknown))

(defmethod special 'clojure.set/rename-keys [ctx node _]
  (let [args (args-of node)
        [source mapping :as types] (mapv #(eff ctx (infer ctx %)) args)
        env (:env ctx)]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "rename-keys expects two arguments") t/unknown)
      (some #{t/never} types) t/never
      :else
      (if-let [renames (known-renames env (t/resolve-t env mapping))]
        (t/with-assumption
         (apply t/union (map #(rename-map-fields ctx % renames) (t/members env source)))
         (or (t/assumption source) (t/assumption mapping)))
        t/unknown))))

(defn- project-map-keys [ctx source keys]
  (reduce (fn [shape [node key-type]]
            (let [k (:val key-type)
                  {:keys [type optional? declared? unchecked-presence?]} (key-info ctx source k node)]
              (if (= t/never type)
                shape
                (cond-> (assoc-in shape [(if (or optional? (not declared?)) :opt :req) k] type)
                  unchecked-presence? (update :unchecked-keys (fnil conj #{}) k)))))
          empty-map-shape keys))

(defmethod special 'select-keys [ctx node _]
  (let [args (args-of node)
        [mty keys-type :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 2 (count args))
      (do (report! ctx node "TSP2554" "select-keys expects two arguments") t/unknown)

      (some #{t/never} types) t/never

      :else
      (if-let [paths (fixed-map-key-sequences ctx (second args) keys-type (comp some? map-lookup-key))]
        (t/with-assumption
         (apply t/union (map #(project-map-keys ctx mty %) paths))
         (or (t/assumption mty) (t/assumption keys-type)))
        t/unknown))))

;; collections

(defn- coll-of [kind ty] {:t :coll :kind kind :of (widen (dissoc ty :fresh))})

(defn- forget-list-kind [type]
  (if (:list-kind? type)
    (-> type (dissoc :list-kind? :jvm-class) (assoc :kind nil))
    type))

(defn- unsupported-sequence-member [ctx ty]
  (some (fn [member]
          (when (#{:int :double :number :boolean :keyword :symbol :uuid :inst}
                 (:name (if (= :lit (:t member)) (t/lit-prim (:val member)) member)))
            member))
        (t/members (:env ctx) ty)))

(defn- report-invalid-sequence-args! [ctx head args sources]
  (let [invalid (keep (fn [[arg source]]
                        (when-let [member (unsupported-sequence-member ctx source)]
                          [arg member]))
                      (map vector args sources))]
    (doseq [[arg member] invalid]
      (report! ctx arg "TSP2345" (str head " cannot sequence " (t/show member))))
    (boolean (seq invalid))))

(defn- unary-sequence-source [ctx node head]
  (let [args (args-of node)]
    (if (= 1 (count args))
      (let [arg (first args)
            source (infer ctx arg)]
        (if-let [bad (unsupported-sequence-member ctx (eff ctx source))]
          (report! ctx arg "TSP2345" (str head " cannot sequence " (t/show bad)))
          source))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head " expects one argument"))))))

(defn- unordered-collection? [member]
  (or (#{:map :map-of} (:t member))
      (#{:map :set} (or (:kind member) (:name member)))))

(defn- spread-element-type [ctx member]
  (if (array-component member)
    (array-read-type member)
    (elem-type ctx member)))

(defn- spread-tail-types [ctx tail members]
  (let [form (if (= :quote (:op tail)) (first (:children tail)) tail)]
    (if (and (= :list (:op form)) (empty? (:children form)) (empty? (:directives tail)))
      [[]]
      (mapv (fn [member]
              (cond
                (= :nil (:t member)) []
                (:items member) (:items member)
                (:java-list-items member) (:java-list-items member)
                :else (let [[lo hi] (sequence-member-bounds member)]
                        (when (and (= lo hi) (<= lo 64))
                          (vec (repeat lo (spread-element-type ctx member)))))))
            members))))

(declare ^:private spread-seqable?)

(defn- finite-spreads [ctx spreads members]
  (if (every? some? spreads)
    spreads
    (let [choices (map (fn [items member]
                         (if items [items]
                             (when (or (= :coll (:t member))
                                       (and (or (:java-list-elements member) (:java-element-value member))
                                            (spread-seqable? member)))
                               (let [[lo hi] (length/bounds member)
                                     element (spread-element-type ctx member)]
                                 (when (and hi (<= hi 64))
                                   (map #(vec (repeat % element)) (range lo (inc hi))))))))
                       spreads members)]
      (when (every? some? choices)
        (let [spreads (vec (take 65 (mapcat identity choices)))]
          (when (<= (count spreads) 64) spreads))))))

(defn- spread-tail-nodes [tail items]
  (if (and (= :vector (:op tail)) (empty? (:directives tail)) (not (env/tag-node tail))
           (= (count items) (count (:children tail))))
    (:children tail)
    (mapv (fn [i ty]
            (cond-> {:op :spread :pos (:pos tail) :synthetic true
                     :display (str (parse/unparse tail) " at index " i)}
              (and (= :lit (:t ty)) (keyword? (:val ty))) (assoc :op :kw :val (:val ty))))
          (range) items)))

(defn- checkable-spread-contract? [ty]
  (or (= :all (:t ty))
      (some (fn [{:keys [params rest kwargs]}]
              (or (not rest) kwargs
                  (some #(not (#{:unknown :any} (:t %))) (conj params rest))))
            (:arities ty))))

(defn- spread-seqable? [ty]
  (case (:t ty)
    (:nil :never :coll :map :map-of) true
    :lit (string? (:val ty))
    :prim (#{:coll :seq :vector :set :map :string} (:name ty))
    :class (when-let [^Class cls (t/load-class (:name ty))]
             (or (.isArray cls)
                 (some #(.isAssignableFrom ^Class % cls)
                       [clojure.lang.Seqable java.lang.Iterable java.lang.CharSequence java.util.Map])))
    false))

(defn- impossible-spread-member [members]
  (some (fn [member]
          (when (and (= :class (:t member)) (not (spread-seqable? member)))
            (when-let [^Class class (t/load-class (:name member))]
              (when (java.lang.reflect.Modifier/isFinal (.getModifiers class))
                member))))
        members))

(defn- spread-length-bounds [ctx member items]
  (cond
    (some? items) [(count items) (count items)]
    (= t/never (spread-element-type ctx member)) [0 0]
    (= :map (:t member)) (length/bounds (t/map-length member))
    :else (sequence-member-bounds member)))

(defn- impossible-spread-arity? [ctx shape prefix-size members spreads]
  (let [arities (:arities shape)]
    (and (= :fn (:t shape)) (seq arities) (every? spread-seqable? members)
         (not-any? (fn [[member items]]
                     (let [[lower upper] (spread-length-bounds ctx member items)
                           lower (+ prefix-size lower)
                           upper (when upper (+ prefix-size upper))]
                       (some (fn [arity]
                               (let [minimum (t/arity-minimum arity)]
                                 (and (or (nil? upper) (<= minimum upper))
                                      (or (:rest arity) (:kwargs arity) (<= lower minimum)))))
                             arities)))
                   (map vector members spreads)))))

(defn- spread-call-candidates [ctx shape prefix-size members spreads]
  (let [arities (:arities shape)]
    (when (and (= :fn (:t shape)) (seq arities) (not-any? :kwargs arities)
               (every? spread-seqable? members))
      ;; Above the last fixed arity and every variadic minimum, only
      ;; homogeneous rest parameters are added. One call covers that region.
      (let [limit (max 1 (- (inc (apply max (map t/arity-minimum arities))) prefix-size))]
        (when (<= limit 64)
          (let [choices (map (fn [member items]
                               (if items
                                 [{:items items :exact? true}]
                                 (let [element (spread-element-type ctx member)
                                       [lo hi] (spread-length-bounds ctx member items)
                                       low (min lo limit)
                                       high (min (or hi limit) limit)]
                                   (map (fn [n] {:items (vec (repeat n element))})
                                        (range low (inc high))))))
                             members spreads)
                candidates (vec (take 65 (mapcat identity choices)))]
            (when (and (<= (count candidates) 64)
                       (every? #(seq (matching-arities shape (+ prefix-size (count (:items %)))))
                               candidates))
              candidates)))))))

(defn- apply-arity! [ctx node label expected actual]
  (report! ctx node "TSP2554"
           (str label " expects " (str/join " or " expected) " argument(s), got " actual))
  t/unknown)

(defn- sorted-map-by-result [ctx node label at [comparator & pairs :as inputs] fixed?]
  (cond
    (nil? comparator) (apply-arity! ctx node label ["1+"] 0)
    (some #{t/never} inputs) t/never
    (and fixed? (odd? (count pairs)))
    (do (report! ctx node "TSP2554" (str label " expects complete key/value pairs")) t/unknown)
    :else
    (let [contract (t/union (t/prim :fn) (t/class-type "java.util.Comparator"))
          contract (if (< (count pairs) 4) (t/union contract t/nil-t) contract)]
      (when (= :mismatch (:status (t/sub-result (:env ctx) (eff ctx comparator) contract)))
        (assignable! ctx at comparator contract))
      (t/class-type "clojure.lang.PersistentTreeMap"))))

(defmethod special 'sorted-map-by [ctx node _]
  (let [args (args-of node)]
    (sorted-map-by-result ctx node "sorted-map-by" (first args) (mapv #(infer ctx %) args) true)))

(defn- check-collection-target! [ctx node type class-name]
  (let [expected (t/union t/nil-t (t/class-type class-name))]
    (when (= :mismatch (:status (t/sub-result (:env ctx) (eff ctx type) expected)))
      (assignable! ctx node type expected))))

(defn- assoc-call [ctx node label nodes inputs]
  (let [arity (count inputs)]
    (cond
      (< arity 3) (apply-arity! ctx node label ["3+"] arity)
      (even? arity) (do (report! ctx node "TSP2554" (str label " expects complete key/value pairs")) t/unknown)
      (some #{t/never} inputs) t/never
      :else (let [target (first inputs)]
              (check-collection-target! ctx (first nodes) target "clojure.lang.Associative")
              (assoc-entries ctx target
                             (map (fn [[key _ :as pair] [kt vt]]
                                    [pair [(quoted-map-key-type key kt) vt]])
                                  (partition 2 (rest nodes)) (partition 2 (rest inputs))))))))

(defn- dissoc-call [ctx node label nodes inputs]
  (cond
    (empty? inputs) (apply-arity! ctx node label ["1+"] 0)
    (some #{t/never} inputs) t/never
    :else
    (let [target (first inputs)]
      (when (next inputs)
        (check-collection-target! ctx (first nodes) target "clojure.lang.IPersistentMap"))
      (dissoc-input-types ctx target (rest nodes) (subvec inputs 1)))))

(defn- apply-key-lookup [ctx node label key args]
  (let [[source not-found] args
        not-found (or not-found t/nil-t)
        env (:env ctx)]
    (if-not (#{1 2} (count args))
      (apply-arity! ctx node label [1 2] (count args))
      (t/with-assumption
       (apply t/union
              (for [member (t/read-members env (eff ctx source))]
                (case (:t member)
                  :never t/never
                  (:map :map-of) (read-literal-map-key ctx member key not-found)
                  (:nil :lit) not-found
                  :coll (case (:kind member)
                          :vector not-found
                          :set (t/union (t/remove-nil env (typed-set-call-result ctx member (t/lit key))) not-found)
                          t/unknown)
                  :prim (if (scalar-primitives (:name member)) not-found t/unknown)
                  t/unknown)))
       (some t/assumption args)))))

(defn- spread-map-target? [members]
  (every? #(and (not (:record %))
                (or (#{:map :map-of} (:t %)) (= (t/prim :map) (t/strip %))))
          members))

(defn- apply-map-lookup [ctx node label source args]
  (let [[key not-found] args
        not-found (or not-found t/nil-t)
        env (:env ctx)]
    (if-not (#{1 2} (count args))
      (apply-arity! ctx node label [1 2] (count args))
      (t/with-assumption
       (apply t/union
              (for [member (t/members env source)
                    key-member (mapcat expand-boolean (t/members env (eff ctx key)))]
                (cond
                  (and (= :map (:t member)) (#{:lit :nil} (:t key-member)))
                  (read-literal-map-key ctx member (:val key-member) not-found)
                  (or (= :map-of (:t member)) (:map-index member))
                  (read-map-of ctx member key-member not-found)
                  (:complete-keys? member)
                  (apply t/union not-found (vals (merge (:req member) (:opt member))))
                  :else t/unknown)))
       (or (t/assumption source) (some t/assumption args))))))

(defn- spread-set-target? [members]
  (every? set-type? members))

(defn- apply-set-lookup [ctx node f label source args]
  (if (not= 1 (count args))
    (apply-arity! ctx node label [1] (count args))
    (let [input (first args)]
      (if-let [values (literal-set-members f)]
        (set-call-result ctx values input)
        (t/with-assumption
         (apply t/union (map #(typed-set-call-result ctx % input) (t/members (:env ctx) source)))
         (t/assumption source))))))

(defn- apply-vector-lookup [ctx node label vectors arg-nodes args]
  (if (not= 1 (count args))
    (apply-arity! ctx node label [1] (count args))
    (let [env (:env ctx)
          index-node (first arg-nodes)
          index (eff ctx (first args))
          indices (t/members env index)]
      (if (= :mismatch (:status (t/sub-result env index (t/prim :int))))
        (do (assignable! ctx index-node index (t/prim :int)) t/unknown)
        (let [parts (for [vector vectors
                          position indices
                          :let [value (:val position)]]
                      (cond
                        (and (= :lit (:t position)) (integer? value))
                        (let [i (lookup-index value)
                              element (vector-element-at vector i)]
                          (when (= :absent (length/position vector i))
                            (report! ctx index-node "TSP330-02"
                                     (str "index " i " is out of bounds for length " (length/describe vector))))
                          element)
                        (= 0 (second (length/bounds vector)))
                        (do (report! ctx index-node "TSP330-02" "cannot index an empty vector") t/never)
                        :else (or (:of vector) t/unknown)))]
          (t/with-assumption (apply t/union parts) (t/assumption index)))))))

(defn- callable-data-result [ctx node target label type arg-nodes arg-types]
  (let [env (:env ctx)
        members (t/members env type)]
    (cond
      (and (= :lit (:t type)) (ident? (:val type)))
      (apply-key-lookup ctx node label (:val type) arg-types)

      (some #(record-member? env %) members)
      (if-let [record (noncallable-record env members)]
        (do (report-record-call! ctx (or target node) record)
            (if (= 1 (count members)) t/never t/unknown))
        t/unknown)

      (spread-map-target? members)
      (apply-map-lookup ctx node label type arg-types)

      (spread-set-target? members)
      (apply-set-lookup ctx node target label type arg-types)

      (every? vector-member? members)
      (t/with-assumption (apply-vector-lookup ctx node label members arg-nodes arg-types)
                         (t/assumption type)))))

(defn- constructed-vector [ctx types]
  (if (some #{t/never} types)
    t/never
    (let [items (mapv #(dissoc % :fresh) types)]
      (t/with-assumption
       (t/tuple items (literal-element-type ctx items))
       (some t/assumption types)))))

(defn- call-inferred-target [ctx node {:keys [type label projection]} args]
  (if-let [[kind index] projection]
    (if (= 1 (count args))
      (case kind
        :sequence (checked-sequence-position ctx node label (first args) index)
        :entry (checked-entry-position ctx node label (first args) index))
      (do (report! ctx node "TSP2554" (str label " expects one argument")) t/unknown))
    (let [arg-nodes (vec (repeat (count args) node))]
      (or (callable-data-result ctx node nil label type arg-nodes args)
          (apply-type ctx type args node label true)))))

(defn- invoke-spread-callback [ctx f callback inputs]
  (let [type (t/resolve-t (:env ctx) (eff ctx callback))
        type (or (referenced-var-value ctx f type) type)]
    (cond
      (some #{t/never} (cons type inputs)) t/never
      (noncallable-scalar? type)
      (do (report! ctx f "TSP2345" (str "callback expects a callable value, got " (t/show type)))
          t/unknown)
      :else (refine-callback-result ctx f inputs
                                   (or (assoc-callback-result ctx f inputs)
                                       (call-inferred-target ctx f {:type type :label (parse/unparse f)} inputs))))))

(defn- apply-merge-with [ctx node label [f] [callback & maps] contextual?]
  (if callback
    (if contextual?
      (merge-with-source-callback ctx f maps)
      (merge-with-input-types ctx maps #(invoke-spread-callback ctx f callback [%1 %2]) f))
    (apply-arity! ctx node label ["1+"] 0)))

(defn- apply-get-in [ctx node label [_ path] [source path-type not-found :as inputs]]
  (if (#{2 3} (count inputs))
    (get-in-input-types ctx source path path-type (or not-found t/nil-t) label)
    (apply-arity! ctx node label [2 3] (count inputs))))

(defn- apply-assoc-in [ctx node label [_ path value-node] [source path-type value :as inputs]]
  (cond
    (not= 3 (count inputs)) (apply-arity! ctx node label [3] (count inputs))
    (some #{t/never} inputs) t/never
    :else (let [path-type (eff ctx path-type)]
            (if-let [paths (write-path-alternatives ctx path path-type label)]
              (store-map-path-writes ctx source path-type value-node value
                                     (prepare-map-path-writes ctx source paths))
              t/unknown))))

(defn- apply-update [ctx node label [_ selector f] [source selector-type callback & args :as inputs] nested? contextual?]
  (if callback
    (let [selector-type (eff ctx (quoted-map-key-type selector selector-type))
          invoke (if contextual?
                   #(apply-fn-node ctx f (into [%] args))
                   #(invoke-spread-callback ctx f callback (into [%] args)))]
      (if (and (not nested?) (vector-update? ctx source))
        (update-vector-value ctx source selector selector-type f invoke)
        (let [paths (if nested?
                      (write-path-alternatives ctx selector selector-type label)
                      (map-update-paths ctx source selector selector-type))
              writes (prepare-map-path-writes ctx source paths)]
          (if (seq writes)
            (update-map-path-writes ctx source selector-type f writes invoke)
            (do (when contextual? (infer ctx f))
                t/unknown)))))
    (apply-arity! ctx node label ["3+"] (count inputs))))

(defn- some-fn-result [ctx node stages args]
  (if (> (* (count stages) (count args)) map-path-budget)
    t/unknown
    (let [env (:env ctx)
          [prefix rest-args] (split-at 3 args)
          few-stages? (<= (count stages) 3)
          keep-last? (and few-stages? (empty? rest-args))
          prefix-calls (for [stage stages, arg prefix] [stage arg])
          rest-calls (if few-stages?
                       (for [arg rest-args, stage stages] [stage arg])
                       (for [stage stages, arg rest-args] [stage arg]))]
      (loop [[[stage arg] & more] (concat prefix-calls rest-calls) result t/never]
        (if stage
          (let [value (eff ctx (call-inferred-target ctx node stage [arg]))
                found (t/union result (truth-part env value true))]
            (cond
              (and keep-last? (empty? more)) (t/union result value)
              (= t/never (truth-part env value false)) found
              :else (recur more found)))
          (t/union result t/nil-t))))))

(defn- run-deferred-call [ctx node {:keys [op stages spread target defaults operator] :as descriptor} args]
  (case op
    :vector-slice (subvec-result ctx node args)
    :unary-identity (if (or (:guards-disabled? ctx)
                            (get-in ctx [:env :var-declarations operator :root-may-change?]))
                      t/unknown
                      (first args))
    :instance-return (let [{:keys [class-name positive negative fallback]} descriptor]
                       (if-let [target (when-not (:guards-disabled? ctx) (t/load-class class-name))]
                         (let [input (first args)
                               members (t/read-members (assoc (:env ctx) :strict-nil true) input)
                               parts (map #(class-instance-parts ctx target nil %) members)]
                           (t/with-assumption (t/union (if (some first parts) positive t/never)
                                                       (if (some second parts) negative t/never))
                                              (t/assumption input)))
                         fallback))
    :completion-stage (let [{:keys [type label collection-reducer]} target]
                        (cond
                          (noncallable-scalar? type)
                          (do (report! ctx node "TSP2345" (str "completing: " label " is not callable")) t/unknown)
                          collection-reducer
                          (reduction-result ctx node (with-meta type {::collection-reducer collection-reducer}) args)
                          :else (call-inferred-target ctx node target args)))
    :some-fn (some-fn-result ctx node stages args)
    :juxt (let [prefix (constructed-vector ctx (mapv #(call-inferred-target ctx node % args) stages))]
            (if (or (nil? spread) (= t/never prefix))
              prefix
              (let [{:keys [callback lower upper]} spread
                    value (call-inferred-target ctx node callback args)]
                (if (= t/never value)
                  (if (pos? lower) t/never prefix)
                  (let [suffix (length/with-bounds (coll-of :vector value) lower upper)]
                    (append-to-vectors ctx prefix [prefix] suffix))))))
    :fnil (let [env (:env ctx)
                inputs (mapv (fn [i argument]
                               (if-let [default (get defaults i)]
                                 (if (t/nilable? env argument)
                                   (t/with-assumption (t/union (t/remove-nil env argument) default)
                                                      (or (t/assumption argument) (t/assumption default)))
                                   argument)
                                 argument))
                             (range) args)]
            (call-inferred-target ctx node target inputs))))

(defmethod special 'vector [ctx node _]
  (constructed-vector ctx (mapv #(infer ctx %) (args-of node))))

(defn- constructed-list [ctx types]
  (if (some #{t/never} types)
    t/never
    (t/with-assumption (list-value-type ctx (mapv #(dissoc % :fresh) types))
                       (some t/assumption types))))

(defn- constructed-map [ctx node head types & [arg-nodes]]
  (cond
    (some #{t/never} types) t/never
    (odd? (count types))
    (do (report! ctx node "TSP2554" (str head " expects complete key/value pairs")) t/never)
    :else
    (let [pairs (mapv (fn [[k v]] [(t/resolve-t (:env ctx) (eff ctx k)) (dissoc v :fresh)])
                      (partition 2 types))
          last-fields (into {} (keep-indexed (fn [index [key]]
                                               (when (and (= :lit (:t key)) (qualified-keyword? (:val key)))
                                                 [(:val key) index]))) pairs)
          pairs (into []
                      (keep-indexed (fn [index [key value :as pair]]
                                      (if-some [last-index (get last-fields (:val key))]
                                        (when (= index last-index)
                                          [key (check-key-value! ctx (:val key)
                                                                 (nth arg-nodes (inc (* 2 index)) node) value)])
                                        pair)))
                      pairs)]
      (t/with-assumption
       (if (every? #(literal-map-key-type? (first %)) pairs)
         (vary-meta (reduce (fn [shape [k v]] (t/assoc-map-field shape (:val k) v)) empty-map-shape pairs)
                    assoc ::known-map-fields true)
         (length/with-bounds {:t :map-of
                              :k (apply t/union (map first pairs))
                              :v (apply t/union (map second pairs))}
                             1 (count pairs)))
       (some t/assumption types)))))

(doseq [head '[hash-map array-map]]
  (defmethod special head [ctx node _]
    (let [args (vec (args-of node))]
      (constructed-map ctx node head (mapv #(infer ctx %) args) args))))

(defn- sorted-key-kind [type]
  (when (= :lit (:t type))
    (let [value (:val type)]
      (cond
        (number? value) :number
        (or (ident? value) (string? value) (boolean? value)) (:name (t/lit-prim value))))))

(defn- incompatible-sorted-literal [ctx inputs arg-nodes]
  (let [keys (for [[at type] (map vector arg-nodes inputs)
                   :let [type (t/resolve-t (:env ctx) (eff ctx type))
                         kind (sorted-key-kind type)]
                   :when kind]
               [at type kind])
        [_ first-type kind] (first keys)
        [at type] (first (remove #(= kind (nth % 2)) (rest keys)))]
    (when at [at type first-type])))

(defn- constructed-sorted-map [ctx node label inputs arg-nodes]
  (let [[at type first-type] (when (and (even? (count inputs)) (not-any? #{t/never} inputs))
                              (incompatible-sorted-literal ctx (take-nth 2 inputs) (take-nth 2 arg-nodes)))]
    (if at
      (do (report! ctx at "TSP2345" (str label " cannot compare " (t/show type) " with " (t/show first-type)))
          t/never)
      (let [result (constructed-map ctx node label inputs arg-nodes)]
        (cond-> result
          (#{:map :map-of} (:t result)) (assoc :jvm-class "clojure.lang.PersistentTreeMap"))))))

(defmethod special 'sorted-map [ctx node _]
  (let [args (args-of node)]
    (constructed-sorted-map ctx node 'sorted-map (mapv #(infer ctx %) args) args)))

(defn- constructed-set [types]
  (if (some #{t/never} types)
    t/never
    (let [size (when (every? finite-value? types) (count (set (map :val types))))
          elements (apply t/union types)
          result (if size {:t :coll :kind :set :of elements} (coll-of :set elements))]
      (t/with-assumption
       (length/with-bounds result (or size (min 1 (count types))) (or size (count types)))
       (some t/assumption types)))))

(defn- literal-sorted-set [types]
  (when (and (<= (count types) map-path-budget)
             (every? #(and (not (:ambiguous-number-box? %))
                           (or (= t/nil-t %) (sorted-key-kind %))) types))
    (try (apply sorted-set (map :val types))
         (catch RuntimeException _ nil))))

(defn- tree-set-type [element lower upper]
  (length/with-bounds {:t :coll :kind :set :of element :jvm-class "clojure.lang.PersistentTreeSet"}
                      lower upper))

(defmethod special 'sorted-set [ctx node _]
  (let [args (args-of node)
        inputs (mapv #(eff ctx (infer ctx %)) args)]
    (if (some #{t/never} inputs)
      t/never
      (if-let [[at type first-type] (incompatible-sorted-literal ctx inputs args)]
        (do (report! ctx at "TSP2345" (str "sorted-set cannot compare " (t/show type) " with " (t/show first-type)))
            t/never)
        (let [values (literal-sorted-set inputs)
              size (when values (count values))
              elements (if values (map literal-type values) inputs)]
          (t/with-assumption
           (tree-set-type (apply t/union elements) (or size (min 1 (count inputs))) (or size (count inputs)))
           (some t/assumption inputs)))))))

(defmethod special 'sorted-set-by [ctx node _]
  (if-let [[comparator & values] (seq (args-of node))]
    (let [env (:env ctx)
          inputs (mapv #(infer ctx %) values)
          element (apply t/union inputs)
          comparing? (< 1 (count inputs))
          params [element element]
          expected-fn {:t :fn :arities [{:params params :ret t/unknown}]}
          comparison (if (and comparing? (callback-node? ctx comparator))
                       (infer ctx comparator expected-fn)
                       (infer ctx comparator))
          members (t/members env (eff ctx comparison))
          comparator-type (t/with-assumption
                           (apply t/union
                                  (map #(if (#{:fn :all} (:t %)) (t/class-type "clojure.lang.AFunction") %) members))
                           (t/assumption comparison))
          contract (t/class-type "java.util.Comparator")
          contract (if comparing? contract (t/union contract t/nil-t))]
      (if (some #{t/never} (cons comparison inputs))
        t/never
        (do
          (assignable! ctx comparator comparator-type contract)
          (when comparing?
            (doseq [member members :when (#{:fn :all} (:t member))]
              (let [ret (apply-type ctx member params comparator "sorted-set-by comparator")]
                (when (or (= :all (:t member)) (seq (matching-arities member 2)))
                  (assignable! ctx comparator ret (t/union (t/prim :number) (t/prim :boolean)))))))
          (t/with-assumption (tree-set-type element (min 1 (count inputs)) (count inputs))
                             (some t/assumption inputs)))))
    (apply-arity! ctx node "sorted-set-by" ["1+"] 0)))

(defmethod special 'hash-set [ctx node _]
  (constructed-set (mapv #(infer ctx %) (args-of node))))

(defn- checked-key-selection [ctx node label [key-node & values] [key-type & types]]
  (let [infer-key #(or key-type (when key-node (infer ctx key-node)))]
    (cond
      (empty? values)
      (do (infer-key)
          (report! ctx node "TSP2554" (str label " expects a key function and at least one value"))
          t/unknown)

      (some #{t/never} types) (do (infer-key) t/never)
      (= t/never key-type) t/never
      (empty? (rest values)) (if (= t/never (infer-key)) t/never (first types))

      :else
      (let [value (apply t/union types)
            score (if (and key-type (:synthetic key-node))
                    (call-inferred-target ctx key-node {:type key-type :label label} [value])
                    (apply-fn-node ctx key-node [value]))
            number (t/prim :number)]
        (when (= :mismatch (:status (t/sub-result (:env ctx) (eff ctx score) number)))
          (assignable! ctx key-node score number))
        (if (= t/never score) t/never value)))))

(doseq [head '[min-key max-key]]
  (defmethod special head [ctx node _]
    (let [[_ & values :as args] (args-of node)]
      (checked-key-selection ctx node head args (cons nil (mapv #(infer ctx %) values))))))

(defn- apply-contextual-callback [ctx constructor prefix tail]
  (when-let [index (case constructor (map merge-with) 0 (update update-in) 2 nil)]
    (let [in-tail? (>= index (count prefix))
          callback (if in-tail?
                     (when (and (#{'merge-with 'update 'update-in} constructor)
                                (= :vector (:op tail)) (empty? (:directives tail)) (not (env/tag-node tail)))
                       (get (:children tail) (- index (count prefix))))
                     (get prefix index))]
      (when (and (callback-node? ctx callback) (empty? (:directives callback)) (not (env/tag-node callback)))
        {:callback-node callback :index index :in-tail? in-tail?}))))

(defmethod special 'apply [ctx node _]
  (let [[f & args] (args-of node)]
    (if (empty? args)
      (do (when f (infer ctx f))
          (report! ctx node "TSP2554" "apply expects a function and a final sequence argument")
          t/unknown)
      (let [prefix (vec (butlast args))
            tail (last args)
            constructor (core-callback-head ctx f #{'vector 'list 'str 'hash-map 'array-map 'hash-set
                                                    'merge 'merge-with 'dissoc 'assoc 'assoc-in 'get-in 'conj 'update 'update-in 'concat
                                                    'map 'juxt 'sorted-map 'sorted-map-by})
            {:keys [callback-node index in-tail?]} (apply-contextual-callback ctx constructor prefix tail)
            infer-arg #(if (identical? callback-node %) (t/prim :fn) (infer ctx %))
            prefix-types (mapv infer-arg prefix)
            tail-type (if in-tail?
                        (record! ctx tail (constructed-vector ctx (mapv infer-arg (:children tail))))
                        (infer ctx tail))
            tail-members (mapv #(or (map-entry-sequence %) %) (t/members (:env ctx) (eff ctx tail-type)))
            spreads (spread-tail-types ctx tail tail-members)
            known-spreads (finite-spreads ctx spreads tail-members)
            exact? (some? known-spreads)
            selector (core-callback-head ctx f #{'min-key 'max-key})
            positional-index (when exact? (positional-callback-index ctx f))
            entry-index (when exact? (entry-callback-index ctx f))
            unary-refiner (when exact? (core-callback-refiner ctx f))
            callback? (and exact? (callback-node? ctx f))
            individual-context (fn [items] (direct-callback-context (into prefix-types items) false))
            shared-context (when (and callback? (next known-spreads) (apply distinct? (map count known-spreads)))
                             {:t :fn :arities (into [] (mapcat (comp :arities individual-context)) known-spreads)})
            spread-context (fn [items] (or shared-context (individual-context items)))
            ftype (when-not callback?
                    (let [type (t/resolve-t (:env ctx) (infer ctx f))]
                      (or (referenced-var-value ctx f type) type)))
            shape (call-shape ftype)
            candidates (when-not exact? (spread-call-candidates ctx shape (count prefix) tail-members spreads))
            merged-maps (when (= 'merge constructor) (merge-spread-maps ctx prefix-types tail-type))
            invalid-tail (or (unsupported-sequence-member ctx tail-type)
                             (impossible-spread-member tail-members))
            contextual-callback? (and callback-node exact? (not invalid-tail)
                                      (not-any? #{t/never} (conj prefix-types tail-type)))
            prefix-types (if (and callback-node (not contextual-callback?))
                           (let [type (infer ctx callback-node)]
                             (if in-tail? prefix-types (assoc prefix-types index type)))
                           prefix-types)]
        (cond
          (some #(= :never (:t %)) (into [ftype tail-type] prefix-types))
          (do (when callback? (infer ctx f (some-> (first known-spreads) spread-context)))
              t/never)

          invalid-tail
          (do (report! ctx tail "TSP2345" (str "apply cannot spread " (t/show invalid-tail)))
              t/unknown)

          merged-maps merged-maps

          exact?
          (let [label (str "apply " (parse/unparse f))]
            (apply t/union
                   (map
                    (fn [items]
                      (let [ty (if callback?
                                 (t/resolve-t (:env ctx) (infer ctx f (spread-context items)))
                                 ftype)
                            types (into prefix-types items)
                            nodes (into prefix (spread-tail-nodes tail items))]
                        (cond
                          (= :never (:t ty)) t/never
                          (= 'vector constructor) (constructed-vector ctx types)
                          (= 'list constructor) (constructed-list ctx types)
                          (#{'hash-map 'array-map} constructor) (constructed-map ctx node label types)
                          (= 'hash-set constructor) (constructed-set types)
                          (= 'sorted-map constructor) (constructed-sorted-map ctx node label types nodes)
                          (= 'sorted-map-by constructor) (sorted-map-by-result ctx node label (first nodes) types true)
                          (= 'merge constructor) (merge-input-types ctx types nodes)
                          (= 'concat constructor) (checked-concat ctx nodes types)
                          (= 'map constructor) (apply-map-sequences ctx node label nodes types contextual-callback?)
                          (= 'juxt constructor)
                          (if (seq types)
                            (juxt-type (mapv #(checked-call-target ctx 'juxt %1 %2) nodes types))
                            (apply-arity! ctx node label ["1+"] 0))
                          (= 'merge-with constructor) (apply-merge-with ctx node label nodes types contextual-callback?)
                          (#{'update 'update-in} constructor)
                          (apply-update ctx node label nodes types (= 'update-in constructor) contextual-callback?)
                          (= 'assoc constructor) (assoc-call ctx node label nodes types)
                          (= 'assoc-in constructor) (apply-assoc-in ctx node label nodes types)
                          (= 'get-in constructor) (apply-get-in ctx node label nodes types)
                          (= 'conj constructor)
                          (let [[target & items] types]
                            (when (seq items)
                              (check-collection-target! ctx (first nodes) target "clojure.lang.IPersistentCollection"))
                            (conj-input-types ctx target (rest nodes) items))
                          (= 'dissoc constructor) (dissoc-call ctx node label nodes types)
                          selector (checked-key-selection ctx node label nodes types)
                          (or (some? positional-index) (some? entry-index))
                          (if (= 1 (count types))
                            (if (some? positional-index)
                              (or (checked-sequence-position ctx (first nodes) label (first types) positional-index)
                                  t/unknown)
                              (checked-entry-position ctx (first nodes) label (first types) entry-index))
                            (apply-arity! ctx node label [1] (count types)))
                          (or (= :all (:t ty)) (seq (:arities ty)) (return-type-without-arity ty))
                          (let [result (call-fn ctx node label ty nodes types)]
                            (cond
                              (= 'str constructor) (bounded-str-result ctx types result)
                              (and unary-refiner (= 1 (count types)))
                              (refine-unary-result ctx (first types) result unary-refiner)
                              :else result))
                          :else
                          (or (callable-data-result ctx node f label ty nodes types)
                              (do (when-not (= :any (:t ty)) (check-composable! ctx f ty "apply"))
                                  t/unknown)))))
                    known-spreads)))

          (and (= 'concat constructor) (every? #(#{:coll :nil} (:t %)) tail-members))
          (concatenated-spread ctx prefix prefix-types tail tail-type tail-members)

          (and (= 'vector constructor) (every? spread-seqable? tail-members))
          (let [base (constructed-vector ctx prefix-types)]
            (t/with-assumption
             (apply t/union (map #(append-to-vectors ctx base [base] %) tail-members))
             (t/assumption tail-type)))

          (and (= 'juxt constructor) (every? #(#{:coll :nil} (:t %)) tail-members))
          (spread-juxt-type ctx prefix prefix-types tail tail-type)

          (and (= 'sorted-map-by constructor) (seq prefix))
          (sorted-map-by-result ctx node (str "apply " (parse/unparse f)) (first prefix) prefix-types false)

          (and (nil? candidates) (impossible-spread-arity? ctx shape (count prefix) tail-members spreads))
          (do (report! ctx tail "TSP2554" (str "apply " (parse/unparse f) " has no arity for the possible argument counts"))
              t/unknown)

          candidates
          (let [label (str "apply " (parse/unparse f))
                element-node {:op :spread :pos (:pos tail) :synthetic true
                              :display (str "element of " (parse/unparse tail))}
                ;; A representative call without a prefix cannot specialize a
                ;; map edit for an arbitrarily positioned spread element.
                general (if (seq prefix) shape (update shape :arities #(mapv (fn [a] (dissoc a :map-edits)) %)))]
            (t/with-assumption
             (apply t/union
                    (for [{:keys [items exact?]} candidates]
                      (let [nodes (if exact? (spread-tail-nodes tail items) (repeat (count items) element-node))
                            nodes (into prefix nodes)
                            types (into prefix-types items)]
                        (if selector
                          (checked-key-selection ctx node label nodes types)
                          (call-fn ctx node label (if exact? shape general) nodes types)))))
             (t/assumption tail-type)))

          :else
          (do (when (or (:strict (:opts ctx)) (checkable-spread-contract? ftype))
                (report! ctx tail "TSP410-01" "apply cannot verify the length or positions of the final argument"
                         :severity (if (:strict (:opts ctx)) :error :warning) :reasons #{:apply-tail}))
              (or (some-> (return-type-without-arity ftype)
                          (t/with-assumption (t/assumption tail-type)))
                  t/unknown)))))))

(defn- prefixed-sequence [ctx prefix source]
  (let [size (count prefix)]
    (apply t/union
           (for [member (t/members (:env ctx) source)
                 :let [member (or (map-entry-sequence member) member)
                       [lo hi] (sequence-member-bounds member)
                       tail-items (or (:items member)
                                      (when (and (= lo hi) (<= lo 64))
                                        (vec (repeat lo (member-element member)))))
                       items (when tail-items (into prefix tail-items))
                       element (if items (apply t/union items)
                                   (apply t/union (member-element member) prefix))]]
             (cond-> (length/with-bounds (coll-of :seq element) (+' size lo) (when hi (+' size hi)))
               items (assoc :items items))))))

(defn- check-prefixed-sequence [ctx node head]
  (let [args (args-of node)
        types (mapv #(eff ctx (infer ctx %)) args)
        cons? (= 'cons head)]
    (cond
      (if cons? (not= 2 (count types)) (empty? types))
      (do (report! ctx node "TSP2554"
                   (str head (if cons? " expects two arguments" " expects at least one argument")))
          t/unknown)

      (some #{t/never} types) t/never
      :else
      (let [tail (peek args)
            source (peek types)
            prefix (mapv #(dissoc % :fresh) (pop types))]
        (if (report-invalid-sequence-args! ctx head [tail] [source])
          t/unknown
          (t/with-assumption
           (if (empty? prefix)
             (sequence-tail ctx source 0 true)
             (prefixed-sequence ctx prefix source))
           (some t/assumption types)))))))

(doseq [head '[cons list*]]
  (defmethod special head [ctx node _]
    (check-prefixed-sequence ctx node head)))

(defmethod special 'lazy-seq [ctx node _]
  (let [forms (args-of node)
        body (eff ctx (infer-body (dissoc ctx :recur-target) forms))
        bad (or (unsupported-sequence-member ctx body)
                (impossible-spread-member (t/members (:env ctx) body)))]
    (lazy-seq-shape
     (cond
       bad (do (report! ctx (last forms) "TSP2345" (str "lazy-seq cannot realize a sequence from " (t/show bad)))
               (coll-of :seq t/unknown))
       (= t/never body) (coll-of :seq t/never)
       :else (sequence-tail ctx body 0 false)))))

(doseq [[h i] {'first 0 'second 1}]
  (defmethod special h [ctx node _]
    (if-let [source (unary-sequence-source ctx node h)]
      (if (= t/never source) t/never (sequence-position-type ctx source i))
      t/unknown)))

(defmethod special 'key [ctx node _]
  (entry-access ctx node 'key 0))

(defmethod special 'val [ctx node _]
  (entry-access ctx node 'val 1))

(defmethod special 'ffirst [ctx node _]
  (if-let [source (unary-sequence-source ctx node 'ffirst)]
    (if (= t/never source)
      t/never
      (or (checked-sequence-position ctx (first (args-of node)) "ffirst"
                                     (sequence-position-type ctx source 0) 0)
          t/unknown))
    t/unknown))

(defmethod special 'rand-nth [ctx node _]
  (if-let [source (unary-sequence-source ctx node 'rand-nth)]
    (let [arg (first (args-of node))
          members (t/members (:env ctx) (eff ctx source))
          known-empty? #(and (not= :nil (:t %)) (= 0 (second (sequence-member-bounds %))))]
      (when-let [bad (first (filter unordered-collection? members))]
        (report! ctx arg "TSP2345" (str "rand-nth cannot index " (t/show bad))))
      (when (some #(and (not (unordered-collection? %)) (known-empty? %)) members)
        (report! ctx arg "TSP330-02" "rand-nth cannot index an empty collection"))
      (t/with-assumption
       (apply t/union
              (for [member members]
                (cond
                  (#{:nil :never} (:t member)) member
                  (or (unordered-collection? member) (known-empty? member)) t/never
                  (:items member) (apply t/union (:items member))
                  :else (member-element member))))
       (t/assumption source)))
    t/unknown))

(defn- infer-nth-positions [ctx index members values default-type]
  (let [candidates (mapv (fn [value] [value (checked-int-index value)]) values)
        positions (vec (distinct (keep second candidates)))
        accesses (for [i positions, member members
                       :let [bounds (when (or (= :coll (:t member)) (= :string (:name member)) (:java-random-access-list? member)
                                              (literal-string-size member) (array-component member))
                                      (sequence-member-bounds member))]]
                   [i member bounds (when bounds (indexed-get-position bounds i))])]
    (when-let [[bad] (first (filter (comp nil? second) candidates))]
      (report! ctx index "TSP330-02" (str "index " bad " cannot be represented as a JVM int")))
    (when-let [[i _ bounds] (and (nil? default-type) (first (filter #(= :absent (last %)) accesses)))]
      (report! ctx index "TSP330-02"
               (str "index " i
                    (if (and (= 1 (count values)) (every? #(= :absent (last %)) accesses)) " is" " may be")
                    " out of bounds for length " (length/describe (apply length/with-bounds {} bounds)))))
    (if (seq positions)
      (apply t/union
             (for [[i member _ presence] accesses]
               (cond
                 (= :never (:t member)) t/never
                 (= :nil (:t member)) (or default-type t/nil-t)
                 (and default-type (neg? i) (invalid-position-input? false member)) default-type
                 (= :absent presence) (or default-type t/never)
                 (:items member) (nth (:items member) i)
                 (and (:java-random-access-list? member) (:java-list-items member)) (nth (:java-list-items member) i)
                 (and (zero? i) (iterate-seed member)) (iterate-seed member)
                 (= :present presence) (member-element member)
                 :else (t/union (elem-type ctx member) (or default-type t/never)))))
      t/unknown)))

(defmethod special 'nth [ctx node _]
  (let [[c index default & extra :as args] (args-of node)
        ty (eff ctx (infer ctx c))
        it (eff ctx (infer ctx index))
        default-type (when default (infer ctx default))
        env (:env ctx)
        source-members (t/members env ty)
        members (mapv entry-positions source-members)
        indices (t/members env it)
        literal-indices (when (every? #(and (= :lit (:t %)) (number? (:val %))) indices)
                          (vec (distinct (map :val indices))))
        accesses-source? (or (nil? literal-indices)
                             (some #(or (nil? default) (not (neg? %)))
                                   (keep checked-int-index literal-indices)))
        bad-source (when accesses-source? (first (filter #(invalid-position-input? false %) members)))]
    (cond
      (or (nil? index) (seq extra))
      (do (run! #(infer ctx %) extra)
          (report! ctx node "TSP2554" (str "nth expects 2 or 3 arguments, got " (count args)))
          t/unknown)

      (= :mismatch (:status (t/sub-result env it (t/prim :number))))
      (do (assignable! ctx index it (t/prim :number))
          t/unknown)

      (some #{t/never} [ty it default-type]) t/never

      :else
      (do
        (when bad-source
          (report! ctx c "TSP2345" (str "nth does not accept " (t/show bad-source))))
        (if literal-indices
          (t/with-assumption
           (infer-nth-positions ctx index members literal-indices default-type)
           (or (t/assumption ty) (t/assumption it)))
          (or (when-let [proved (read-vector-position-ranges ctx 'clojure.core/nth c index it source-members default-type)]
                (t/with-assumption proved (or (t/assumption ty) (t/assumption it))))
              (apply t/union (or default-type t/never)
                     (map (fn [m]
                            (cond (= :nil (:t m)) (or default-type t/nil-t)
                                  (and (= :coll (:t m)) (= 0 (second (length/bounds m)))) t/never
                                  :else (elem-type ctx m)))
                          members))))))))

(defn- subvec-index-bounds [ctx index]
  (let [type (t/resolve-t (:env ctx) (eff ctx index))]
    (if (and (= :lit (:t type)) (number? (:val type)))
      (if-some [value (checked-int-index (:val type))]
        [value value]
        :overflow)
      (if-let [[lo hi] (fixed-integer-bounds ctx type)]
        (let [lower (max lo Integer/MIN_VALUE)
              upper (min hi Integer/MAX_VALUE)]
          (if (<= lower upper) [lower upper] :overflow))
        [0 nil]))))

(defn- subvec-member [ctx member [start-lo start-hi] end-bounds]
  (let [[size-lo size-hi] (length/bounds member)
        [end-lo end-hi] (or end-bounds [size-lo size-hi])
        [_ end-max] (length/intersect [[0 size-hi] [0 end-hi]])
        from (max 0 start-lo)]
    (when (and (or (nil? start-hi) (<= 0 start-hi))
               (or (nil? end-max) (<= (max from end-lo) end-max)))
      (let [items (:items member)
            lower (if start-hi (max 0 (-' end-lo start-hi)) 0)
            upper (when end-max (-' end-max from))]
        (cond
          (= 0 upper) (t/tuple [])
          (and items (= from start-hi) (= end-lo end-max))
          (t/tuple (subvec items from end-max))
          :else
          (let [element (if items
                          (apply t/union (subvec items from end-max))
                          (elem-type ctx member))]
            (length/with-bounds {:t :coll :kind :vector :of element} lower upper)))))))

(defn- subvec-result [ctx node [source start end :as inputs]]
  (let [fallback (t/prim :vector)]
    (if (and (#{2 3} (count inputs)) (not (:guards-disabled? ctx))
             (stable-proof-var? (:env ctx) 'clojure.core/subvec))
      (let [from (subvec-index-bounds ctx start)
            to (when end (subvec-index-bounds ctx end))
            result
            (if-let [overflow (cond (= :overflow from) 1 (= :overflow to) 2)]
              (let [at (if (= 'subvec (builtin-head ctx node)) (nth (args-of node) overflow node) node)]
                (report! ctx at "TSP330-02" "subvec index cannot be represented as a JVM int")
                t/never)
              (let [members (t/members (:env ctx) (eff ctx source))
                    vectors (if (every? vector-member? members) members [fallback])
                    slices (keep #(subvec-member ctx % from to) vectors)]
                (if (seq slices)
                  (apply t/union slices)
                  (do (report! ctx node "TSP330-02" "subvec range is out of bounds")
                      t/never))))]
        (t/with-assumption result (some t/assumption inputs)))
      fallback)))

(defmethod special 'subvec [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    ;; An unproved direct call can still provide facts about its normal return.
    (if (= (t/prim :vector) result)
      (subvec-result ctx node inputs)
      result)))

(defn- array-argument-status [ty]
  (case (:t ty)
    (:any :never) :proved
    (:unknown :var :rigid :ivar) :inconclusive
    :nil :nil
    :class (if-let [^Class cls (t/load-class (:name ty))]
             (cond
               (.isArray cls) :proved
               (.isAssignableFrom cls (t/load-class "[B")) :inconclusive
               :else :mismatch)
             :inconclusive)
    :mismatch))

(defn- checked-array-members [ctx node head source]
  (let [members (t/members (:env ctx) source)
        by-status (group-by array-argument-status members)]
    (cond
      (seq (:mismatch by-status))
      (report! ctx node "TSP2345"
               (str head " expects a JVM array, got " (t/show (first (:mismatch by-status)))))

      (seq (:nil by-status))
      (report! ctx node "TSP2531" (str head " argument may be nil"))

      (seq (:inconclusive by-status))
      (report! ctx node "TSP210-01" (str head " argument is not known to be a JVM array")
               :severity (if (:strict (:opts ctx)) :error :warning) :reasons #{:unknown}))
    members))

(defn- array-clone-type [ctx array head source]
  (let [members (checked-array-members ctx array head (eff ctx source))]
    (t/with-assumption
     (apply t/union (map #(dissoc % :platform)
                         (remove #(#{:nil :mismatch} (array-argument-status %)) members)))
     (t/assumption source))))

(defmethod special 'aclone [ctx node _]
  (let [[array :as args] (args-of node)
        [source] (mapv #(infer ctx %) args)]
    (if (= 1 (count args))
      (array-clone-type ctx array 'aclone source)
      (do (report! ctx node "TSP2554" "aclone expects one JVM array")
          t/unknown))))

(defn- known-array-lengths [members]
  (when (and (seq members) (every? :array-length members))
    (into #{} (map :array-length) members)))

(defn- array-length-result [ctx node head source]
  (let [members (checked-array-members ctx node head source)]
    (if-let [lengths (known-array-lengths members)]
      (t/with-assumption (apply t/union (map #(t/lit (int %)) (sort lengths)))
                         (t/assumption source))
      (jvm-value-type "int"))))

(defmethod special 'alength [ctx node _]
  (let [[arg :as args] (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "alength expects one argument") t/unknown)

      (= t/never source) t/never

      :else
      (array-length-result ctx arg 'alength source))))

(defn- array-component ^Class [member]
  (when (= :class (:t member))
    (some-> ^Class (t/load-class (:name member)) .getComponentType)))

(defn- array-read-type [member]
  (case (:t member)
    (:nil :never) t/never
    :any t/any
    :class (if-let [component (array-component member)]
             (let [name (.getName component)
                   elem (jvm-value-type (if (= "char" name) "java.lang.Character" name))]
               (if (.isPrimitive component) elem (t/union elem t/nil-t)))
             t/unknown)
    t/unknown))

(def ^:private array-index-cast-type
  (t/union (t/prim :number) (t/class-type "java.lang.Character")))

(defn- numeric-literals [env node ty]
  (if (and (= :char (:op node)) (= ty (t/class-type "java.lang.Character")))
    [(:val node)]
    (filter number? (map :val (t/members env ty)))))

(defn- checked-array-indices [ctx indices index-types inline?]
  (let [last-index (dec (count indices))]
    (mapv (fn [idx ty i]
            (let [char-allowed? (or inline? (< i last-index))
                  literals (numeric-literals (:env ctx) idx ty)
                  candidates (mapv (fn [v] [v (checked-int-index v)])
                                   (if char-allowed? literals (filter number? literals)))]
              (assignable! ctx idx ty (if char-allowed? array-index-cast-type (t/prim :number)))
              {:node idx :candidates candidates :library-cast? (not inline?)
               :complete? (= (count candidates) (count (t/members (:env ctx) ty)))}))
          indices index-types (range))))

(defn- array-index-out-of-bounds? [member i]
  (and (some? i) (array-component member)
       (or (neg? i) (some-> (:array-length member) (<= i)))))

(defn- checked-array-bounds [ctx members {:keys [node candidates library-cast? complete?]}]
  ;; The fixed arity inlines int at the call site, where unchecked math
  ;; can change overflow behavior. The library's own casts are checked.
  (let [overflow (when library-cast? (first (filter (comp nil? second) candidates)))
        outside (first (for [[value i] candidates, member members
                             :when (array-index-out-of-bounds? member i)]
                         [value i member]))
        always-fails? (and complete? (seq candidates)
                           (every? (fn [[_ i]]
                                     (if (nil? i)
                                       library-cast?
                                       (every? #(array-index-out-of-bounds? % i) members)))
                                   candidates))]
    (cond
      overflow
      (report! ctx node "TSP330-02" (str "array index " (pr-str (first overflow)) " cannot be represented as a JVM int"))

      outside
      (let [[value i member] outside]
        (report! ctx node "TSP330-02"
                 (str "array index " (pr-str value)
                      (when (not= value i) (str " (converted to " i ")"))
                      (if always-fails? " is" " may be") " out of bounds"
                      (when-let [n (:array-length member)] (str " for length " n))))))
    (if always-fails? [] members)))

(def ^:private primitive-array-stores
  {'boolean [boolean #{"boolean"}]
   'byte    [byte    #{"byte" "short" "int" "long" "float" "double"}]
   'char    [char    #{"char" "int" "long" "float" "double"}]
   'short   [short   #{"short" "int" "long" "float" "double"}]
   'int     [int     #{"int" "long" "float" "double"}]
   'long    [long    #{"long" "float" "double"}]
   'float   [float   #{"float" "double"}]
   'double  [double  #{"double"}]})

(defn- reflected-primitive-component? [from to]
  (contains? (second (primitive-array-stores (symbol from))) to))

(defn- checked-reflected-primitive-components [ctx array head setter? primitive members]
  (let [compatible? (fn [member]
                      (if-let [component (some-> (array-component member) .getName)]
                        (if setter?
                          (reflected-primitive-component? primitive component)
                          (reflected-primitive-component? component primitive))
                        true))
        {compatible true incompatible false} (group-by compatible? members)]
    (when-let [member (first incompatible)]
      (report! ctx array "TSP2345" (str head " cannot use array component " (.getTypeName (array-component member)))))
    compatible))

(defn- reflected-array-access [ctx {:keys [name ret params]} [array index value] [source index-type value-type]]
  (let [source (eff ctx source)
        head (str "Array." name)]
    (if (= "getLength" name)
      (array-length-result ctx array head source)
      (let [members (remove #(#{:nil :mismatch} (array-argument-status %))
                            (checked-array-members ctx array head source))
            [bounds] (checked-array-indices ctx [index] [(eff ctx index-type)] true)
            members (checked-array-bounds ctx members bounds)
            result (case name
                     "get"
                     (apply t/union
                            (for [member members :let [^Class component (array-component member)]]
                              (cond
                                (and component (.isPrimitive component))
                                (let [^Class boxed (get primitive-boxes (symbol (.getName component)))]
                                  (if (= Boolean boxed) (t/prim :boolean) {:t :class :name (.getName boxed)}))

                                (= Object component) (t/union t/some-t t/nil-t)
                                :else (array-read-type member))))

                     "set" (reflected-array-store ctx value value-type members)

                     (let [setter? (= "void" ret)
                           primitive (if setter? (peek params) ret)]
                       (if (seq (checked-reflected-primitive-components ctx array head setter? primitive members))
                         (jvm-value-type (if (= ret "char") "java.lang.Character" ret))
                         t/never)))]
        (t/with-assumption result (or (t/assumption source) (t/assumption index-type) (t/assumption value-type)))))))

(defmethod special 'aget [ctx node _]
  (let [[array & indices :as args] (args-of node)
        [source & index-types :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (< (count types) 2)
      (do (report! ctx node "TSP2554" "aget expects an array and at least one index") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [indices (checked-array-indices ctx indices index-types (= 2 (count args)))]
        (t/with-assumption
         (loop [current source, receiver array, [idx & more] indices]
           (let [members (checked-array-members ctx receiver 'aget current)
                 element (apply t/union (map array-read-type (checked-array-bounds ctx members idx)))]
             (if (and (seq more) (not (#{:unknown :any :never} (:t element))))
               (recur element (:node idx) more)
               element)))
         (t/assumption source))))))

(defn- fixed-array-component? [^Class component]
  (if (.isArray component)
    (recur (.getComponentType component))
    (Modifier/isFinal (.getModifiers component))))

(defn- unchecked-array-store [ctx message]
  ["TSP210-01" message {:severity (if (:strict (:opts ctx)) :error :warning)
                         :reasons #{:unsupported}}])

(defn- boxed-class-problems [ctx head value ty {:keys [name] :as boxed-type} nullable?]
  (let [env (:env ctx)
        component-type (t/class-type name)
        expected (if nullable? (t/union boxed-type t/nil-t) boxed-type)
        unchecked [(unchecked-array-store ctx (str head " cannot verify the boxed value class for " name))]]
    (mapcat (fn [actual]
              (let [literal (:val actual)
                    boxed (known-number-box actual)]
                (cond
                  boxed
                  (problems ctx value
                            {:t :class :name (.getName ^Class boxed) :as (t/show actual)}
                            expected)

                  (and (:ambiguous-number-box? actual) (t/sub? env (t/lit-prim literal) component-type))
                  unchecked

                  ;; Numeric predicates do not identify the boxed JVM class.
                  (and (= :prim (:t actual)) (t/sub? env component-type actual))
                  unchecked

                  :else (problems ctx value actual expected))))
            (t/members env ty))))

(def ^:private unboxed
  (into {} (map (fn [[name boxed]] [boxed name])) primitive-boxes))

(defn- reflected-aset-match? [component boxed]
  ;; Clojure 1.12's Reflector retries with widened boxed arguments.
  (let [widened (case (unboxed boxed)
                  (byte short int) Long
                  float Double
                  boxed)]
    (or (Reflector/paramArgTypeMatch component boxed)
        (Reflector/paramArgTypeMatch component widened))))

(defn- inline-aset-status [^Class component boxed compiler-class static-array? literal]
  (let [candidate (or compiler-class (some-> (unboxed boxed) str t/load-class))
        compiled? (and candidate (Reflector/paramArgTypeMatch component candidate))
        reflected? (reflected-aset-match? component boxed)
        overflow? (and compiled? (= Integer/TYPE component) (= Long boxed) (number? literal)
                       (not (<= Integer/MIN_VALUE literal Integer/MAX_VALUE)))]
    (cond
      overflow? :overflow-risk
      (or reflected? (and compiled? static-array? compiler-class)) :proved
      compiled? :inconclusive
      :else :mismatch)))

(defn- compiler-primitive-operand ^Class [ctx value]
  (let [head (builtin-head ctx value)
        args (args-of value)]
    (cond
      (and (= 1 (count args)) (primitive-boxes head))
      (t/load-class (str head))

      (and (= 'aget head) (= 2 (count args)))
      (when-let [^Class component (some-> ^Class (some-> (compiler-value-class ctx (first args)) t/load-class)
                                          .getComponentType)]
        (when (.isPrimitive component) component))

      (and (= :sym (:op value)) (empty? (:directives value)))
      (let [class-name (if-let [sym (plain-local ctx value)]
                         (get-in ctx [:compiler-local-classes sym])
                         (when-not (env/tag-node value)
                           (compiler-static-field-class ctx (:val value))))]
        (when (t/primitives class-name) (t/load-class class-name))))))

(defn- primitive-aset-problems [ctx value ty ^Class component inline? static-array?]
  (let [env (:env ctx)
        name (.getName component)
        primitive (compiler-primitive-operand ctx value)
        primitive-box (when primitive (primitive-boxes (symbol (.getName primitive))))
        expected (case name
                   "boolean" (t/prim :boolean)
                   "char" (t/class-type "java.lang.Character")
                   (if (and (not inline?) (contains? (second (primitive-array-stores 'char)) name))
                     array-index-cast-type
                     (t/prim :number)))]
    (mapcat (fn [member]
              (let [literal (:val member)
                    boxed (or primitive-box
                              (some-> (:java-boxed-class member) t/load-class)
                              (when (= :lit (:t member))
                                (if (number? literal) (t/literal-number-class member) (class literal)))
                              (when (= :class (:t member)) (t/load-class (:name member)))
                              (when (= :boolean (:name member)) Boolean))
                    compiler-class (cond
                                     primitive primitive
                                     (and (= :num (:op value)) (#{Long Double} boxed))
                                     (t/load-class (str (unboxed boxed)))
                                     (#{:num :bool :char} (:op value)) boxed)
                    status (cond
                             (#{:any :never} (:t member)) :proved
                             (= :nil (:t member)) :mismatch
                             (nil? boxed) (if (= :mismatch (:status (t/sub-result env member expected)))
                                            :mismatch :inconclusive)
                             inline? (inline-aset-status component boxed compiler-class static-array? literal)
                             (contains? (second (primitive-array-stores (unboxed boxed))) name) :proved
                             :else :mismatch)]
                (case status
                  :proved nil
                  :mismatch [["TSP2345" (str "aset cannot store " (if primitive-box (.getSimpleName ^Class primitive-box)
                                                                   (show-ref ctx member))
                                             " in " name "[]")]]
                  :overflow-risk [(unchecked-array-store ctx "aset int conversion may overflow with checked math")]
                  :inconclusive [(unchecked-array-store ctx (str "aset cannot verify the JVM value type for " name "[]"))])))
            (t/members env ty))))

(defn- reference-store-problems [ctx head value ty ^Class component]
  (let [name (.getName component)
        component-type (t/class-type name)]
    (if (#{:int :double} (:name component-type))
      (boxed-class-problems ctx head value ty {:t :class :name name} true)
      (problems ctx value ty (t/union component-type t/nil-t)))))

(defn- covariant-array-store-problems [ctx head value ty member ^Class component]
  (or (seq (reference-store-problems ctx head value ty component))
      (when (and (not (:exact-array? member))
                 (not (fixed-array-component? component))
                 (not (#{:nil :any} (:t (t/resolve-t (:env ctx) ty)))))
        [(unchecked-array-store ctx (str head " runtime array component may be narrower than " (.getName component)))])))

(defn- array-store-problems [ctx value ty member inline? compiler-array]
  (when-let [component (array-component member)]
    (if (.isPrimitive component)
      (primitive-aset-problems ctx value ty component inline? (= compiler-array (:name member)))
      (covariant-array-store-problems ctx 'aset value ty member component))))

(defn- array-store-target [ctx head array source indices]
  (loop [current source, receiver array, [idx & more] indices]
    (let [members (checked-array-bounds ctx (checked-array-members ctx receiver head current) idx)]
      (if (and (seq more) (seq members))
        (recur (apply t/union (map array-read-type members)) (:node idx) more)
        [receiver members]))))

(defn- aset-inline-result [receivers value-type]
  (if (some #(some-> (array-component %) .isPrimitive) receivers)
    (apply t/union
           (for [member receivers :when (not (#{:nil :never} (:t member)))]
             (if-let [component (array-component member)]
               (if (.isPrimitive component) (array-read-type member) value-type)
               t/unknown)))
    value-type))

(defn- report-store-problem! [ctx value issues]
  (when-let [[code message extra] (or (first (remove #(= "TSP210-01" (first %)) issues)) (first issues))]
    (apply report! ctx value code message (mapcat identity extra))))

(defn- check-array-store-value! [ctx value value-type receivers inline? compiler-array]
  (let [ty (eff ctx value-type)]
    (report-store-problem! ctx value (mapcat #(array-store-problems ctx value ty % inline? compiler-array) receivers))))

(defmethod special 'aset [ctx node _]
  (let [args (args-of node)
        types (mapv #(infer ctx %) args)
        source (eff ctx (first types))]
    (cond
      (< (count args) 3)
      (do (report! ctx node "TSP2554" "aset expects an array, at least one index and a value") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [indices (subvec args 1 (dec (count args)))
            index-types (mapv #(eff ctx %) (subvec types 1 (dec (count types))))
            inline? (= 1 (count indices))
            value (peek args)
            value-type (peek types)
            compiler-array (when inline? (compiler-value-class ctx (first args)))
            indices (checked-array-indices ctx indices index-types inline?)
            [_ receivers] (array-store-target ctx 'aset (first args) source indices)]
        (if (seq receivers)
          (do (check-array-store-value! ctx value value-type receivers inline? compiler-array)
              (t/with-assumption (if inline? (aset-inline-result receivers value-type) value-type)
                                 (or (t/assumption value-type) (t/assumption source))))
          t/never)))))

(defn- array-loop-binding-problem [index target]
  (if-let [malformed (some #(when-not (and (= :sym (:op %)) (simple-symbol? (:val %))) %)
                           [index target])]
    [malformed "expects a local symbol for this binding"]
    (when (= (:val index) (:val target))
      [index "requires distinct index and result bindings"])))

(defmethod special 'amap [ctx node _]
  (let [[array index target body :as args] (args-of node)
        source (when array (infer ctx array))
        [bad-binding message] (array-loop-binding-problem index target)]
    (cond
      (not= 4 (count args))
      (do (report! ctx node "TSP2554" "amap expects an array, an index name, a result name and an expression")
          t/unknown)

      bad-binding
      (do (report! ctx bad-binding "TSP2345" (str "amap " message))
          t/unknown)

      (= t/never source) t/never

      :else
      (let [clone-type (array-clone-type ctx array 'amap source)]
        (when-not (or (= t/never clone-type)
                      (= #{0} (known-array-lengths (t/members (:env ctx) clone-type))))
          (let [target-sym (:val target)
                index-sym (:val index)
                compiler-array (when-not (env/tag-node target)
                                 (clone-compiler-class (compiler-value-class ctx array)))
                target-ctx (cond-> (bind-pattern ctx target clone-type)
                             compiler-array (assoc-in [:compiler-local-classes target-sym] compiler-array)
                             compiler-array (update :hinted conj target-sym))
                body-ctx (-> (bind-pattern target-ctx index (t/prim :int))
                             (assoc-in [:compiler-local-classes index-sym] "long")
                             (dissoc :recur-target))
                target-type (record! target-ctx target (get-in target-ctx [:locals target-sym]))
                _ (record! body-ctx index (get-in body-ctx [:locals index-sym]))
                body-type (infer body-ctx body)]
            (check-array-store-value! body-ctx body body-type (t/members (:env ctx) (eff ctx target-type))
                                      true (get-in target-ctx [:compiler-local-classes target-sym]))))
        clone-type))))

(defn- numeric-coercion-error [coerce value]
  (try
    (coerce value)
    nil
    (catch IllegalArgumentException e (ex-message e))
    (catch ArithmeticException e (ex-message e))))

(defn- check-primitive-store-value! [ctx head value actual coerce]
  (when-not (= 'aset-boolean head)
    (let [expected (if (#{'aset-float 'aset-double} head) (t/prim :number) array-index-cast-type)]
      (assignable! ctx value actual expected)
      (when (t/sub? (:env ctx) actual expected)
        (when-let [message (some #(numeric-coercion-error coerce %)
                                 (numeric-literals (:env ctx) value actual))]
          (report! ctx value "TSP2345" (str head " cannot coerce the value (" message ")")))))))

;; Array.setX accepts the JVM widening conversions from X to the component.
(doseq [[cast [coerce components]] primitive-array-stores
        :let [head (symbol (str "aset-" cast))]]
  (defmethod special head [ctx node _]
    (let [[array :as args] (args-of node)
          [source :as types] (mapv #(infer ctx %) args)]
      (cond
        (< (count args) 3)
        (do (report! ctx node "TSP2554" (str head " expects an array, at least one index and a value"))
            t/unknown)

        (some #{t/never} types) t/never

        :else
        (let [indices (subvec args 1 (dec (count args)))
              index-types (mapv #(eff ctx %) (subvec types 1 (dec (count types))))
              value-type (peek types)
              indices (checked-array-indices ctx indices index-types false)
              [target receivers] (array-store-target ctx head array (eff ctx source) indices)]
          (if (seq receivers)
            (do (when-let [bad (some #(when-let [component (array-component %)]
                                      (when-not (components (.getName component)) %))
                                   receivers)]
                  (report! ctx target "TSP2345" (str head " cannot write to " (t/show bad))))
                (check-primitive-store-value! ctx head (peek args) (eff ctx value-type) coerce)
                (t/with-assumption value-type (or (t/assumption value-type) (t/assumption source))))
            t/never))))))

(defn- exact-sequence-length [member]
  (let [n (case (:t member)
            :nil 0
            (:coll :prim) (when (or (= :coll (:t member)) (= :string (:name member)))
                            (let [[lo hi] (length/bounds member)] (when (= lo hi) lo)))
            :class (:array-length member)
            :lit (literal-string-size member)
            nil)]
    (when (and (integer? n) (<= 0 n Integer/MAX_VALUE)) n)))

(defn- count-result-type [member]
  (when-not (or (:platform member) (= :sequential (:kind member)))
    (let [[lower upper] (if-let [map-shape (t/map-length member)]
                          (length/bounds map-shape)
                          (when (or (#{:coll :nil} (:t member))
                                    (and (= :class (:t member)) (length/constrained? member))
                                    (= :string (:name member))
                                    (some? (literal-string-size member))
                                    (some? (:array-length member)))
                            (sequence-member-bounds member)))]
      (when (and (integer? lower) (integer? upper) (<= 0 lower upper Integer/MAX_VALUE))
        (if (= lower upper)
          (t/lit (int lower))
          (t/fixed-int-range lower (inc upper)))))))

(defmethod special 'count [ctx node _]
  (let [head (first (:children node))
        args (args-of node)
        {:keys [type]} (read-var ctx (:val head) head :call)
        arg-types (mapv #(infer ctx %) args)
        result (call-fn ctx node (str (:val head)) type args arg-types)]
    (or (when (= 1 (count arg-types))
          (let [source (first arg-types)
                counts (mapv count-result-type (t/members (:env ctx) source))]
            (when (every? some? counts)
              (t/with-assumption (apply t/union counts) (t/assumption source)))))
        result)))

(doseq [[head class-name] array-constructors]
  (defmethod special head [ctx node _]
    (let [[size :as args] (args-of node)
          [source :as types] (mapv #(eff ctx (infer ctx %)) args)
          primitive? (not= 'object-array head)
          expected-size (t/prim :number)]
      (cond
        (not (or (= 1 (count types)) (and primitive? (= 2 (count types)))))
        (do (report! ctx node "TSP2554" (str head " expects " (if primitive? "one or two arguments" "one argument")))
            t/unknown)

        (some #{t/never} types) t/never

        :else
        (let [members (t/members (:env ctx) source)
              sized? (= 2 (count types))
              n (shared-length (map #(or (literal-array-size %)
                                         (when-not sized? (exact-sequence-length %)))
                                    members))]
          (if sized?
            (assignable! ctx size source expected-size)
            (when-let [bad (some #(when-not (t/sub? (:env ctx) % expected-size)
                                  (unsupported-sequence-member ctx %))
                                 members)]
              (report! ctx size "TSP2345" (str head " expects a size or a seqable value, got " (t/show bad)))))
          (cond-> (t/class-type class-name)
            (not primitive?) (assoc :exact-array? true)
            (some? n) (assoc :array-length n)
            (some? n) (t/with-assumption (t/assumption source))))))))

(defn- dimension-error [value]
  (or (numeric-coercion-error int value)
      (when (neg? (int value))
        (str "negative array dimension " (pr-str value)))))

(defmethod special 'make-array [ctx node _]
  (let [[component & dimensions :as args] (args-of node)
        [source & sizes :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (< (count args) 2)
      (do (report! ctx node "TSP2554" "make-array expects a class and at least one dimension")
          t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [cls (exact-class-object ctx source)
            remaining-rank (- 255 (array-rank cls))]
        (when (or (nil? cls) (t/nilable? (:env ctx) source))
          (assignable! ctx component source (t/class-type "java.lang.Class")))
        (doseq [[dim size] (map vector dimensions sizes)]
          (assignable! ctx dim size array-index-cast-type)
          (when-let [message (some dimension-error (numeric-literals (:env ctx) dim size))]
            (report! ctx dim "TSP2345" (str "make-array cannot use this dimension (" message ")"))))
        (cond
          (= Void/TYPE cls)
          (do (report! ctx component "TSP2345" "make-array cannot use void as its component")
              t/unknown)

          (> (count dimensions) remaining-rank)
          (do (report! ctx (nth dimensions remaining-rank) "TSP2345"
                       "make-array exceeds the JVM limit of 255 array dimensions")
              t/unknown)

          cls
          (let [n (shared-length (map literal-array-size (t/members (:env ctx) (first sizes))))]
            (cond-> (exact-array-type cls (count dimensions) n)
              (some? n) (t/with-assumption (t/assumption (first sizes)))))

          :else t/unknown)))))

(defn- known-object-class ^Class [ctx form member]
  (if-let [primitive (when form (compiler-primitive-operand ctx form))]
    (primitive-boxes (symbol (.getName primitive)))
    (case (:t member)
      :nil Object
      :lit (let [v (:val member)] (if (number? v) (t/literal-number-class member) (class v)))
      :class (when-let [^Class cls (t/load-class (:name member))]
               (cond
                 (.isPrimitive cls) (primitive-boxes (symbol (.getName cls)))
                 (or (:exact-array? member) (fixed-array-component? cls)) cls))
      :prim (or (some-> (:java-boxed-class member) t/load-class)
                (when-not (#{:int :double :number} (:name member))
                  (when-let [^Class cls (some-> (t/prim->class (:name member)) t/load-class)]
                    (when (Modifier/isFinal (.getModifiers cls)) cls))))
      nil)))

(defmethod special 'class [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (= 1 (count inputs))
      (let [form (first (args-of node))
            input (first inputs)
            members (t/read-members (:env ctx) input)
            class-types (for [member members
                              :when (not= :nil (:t member))]
                          (if-let [^Class cls (known-object-class ctx form member)]
                            (class-object-type (.getName cls))
                            (annotated-java-type "java.lang.Class" :non-null nil)))]
        (t/with-assumption (apply t/union (if (some t/may-be-nil-leaf? members) t/nil-t t/never) class-types)
                           (t/assumption input)))
      result)))

(defn- boxed-java-value-type [ctx form ty]
  (apply t/union
         (for [member (t/members (:env ctx) ty)]
           (if-let [^Class cls (when-not (= :nil (:t member)) (known-object-class ctx form member))]
             (cond-> {:t :class :name (.getName cls)}
               (= :lit (:t member)) (assoc :as (t/show member)))
             member))))

(defn- reflective-primitive-store-problems [ctx type component]
  (let [env (:env ctx)
        accepted (for [[primitive ^Class boxed] primitive-boxes
                       :when (reflected-primitive-component? (name primitive) component)]
                   {:t :class :name (.getName boxed)})]
    (for [member (t/members env type)
          :let [boxed (when (= :class (:t member)) (t/load-class (:name member)))]
          :when (not (#{:any :never} (:t member)))
          :when (not (some-> boxed unboxed name (reflected-primitive-component? component)))]
      (if (and (not (some-> ^Class boxed .getModifiers Modifier/isFinal))
               (some #(not= :mismatch (:status (t/sub-result env % member))) accepted))
        (unchecked-array-store ctx (str "Array.set cannot verify the JVM value type for " component "[]"))
        ["TSP2345" (str "Array.set cannot store " (show-ref ctx member) " in " component "[]")]))))

(defn- reflected-array-store [ctx value value-type members]
  (if (seq members)
    (let [value-type (boxed-java-value-type ctx value (eff ctx value-type))]
      (report-store-problem!
       ctx value
       (mapcat (fn [member]
                 (when-let [component (array-component member)]
                   (if (.isPrimitive component)
                     (reflective-primitive-store-problems ctx value-type (.getName component))
                     (covariant-array-store-problems ctx "Array.set" value value-type member component))))
               members))
      t/nil-t)
    t/never))

(defmethod special 'set! [ctx node _]
  (let [[target value :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "set! expects a target and a value")
          t/unknown)
      (let [{^Class field-type :type :keys [final? nullness generic argument-bounds] :as field} (field-assignment-target ctx target)
            nullness (or nullness (:nullness generic))
            value-type (infer ctx value)]
        (when field-type
          (record! ctx target (java-field-type field))
          (cond
            final? (report! ctx target "TSP2345" "Cannot assign to a final JVM field")

            (.isPrimitive field-type)
            (assignable! ctx value value-type
                         (case (.getName field-type)
                           "boolean" (t/prim :boolean)
                           "char" (t/class-type "java.lang.Character")
                           (t/prim :number)))

            (and (= :non-null nullness) (t/nilable? (:env ctx) (eff ctx value-type)))
            (report! ctx value "TSP2531"
                     (str "Cannot assign a value that may be nil to non-null JVM field " (:name field)))

            generic
            (let [argument (:argument generic)]
              (check-java-generic-argument! ctx value value-type (t/java-argument-class argument)
                                            (when (map? argument) argument)))

            argument-bounds
            (let [problems (reference-store-problems ctx 'set! value (boxed-java-value-type ctx value (eff ctx value-type))
                                                       field-type)]
              (if (seq problems)
                (report-store-problem! ctx value problems)
                (check-java-generic-argument! ctx value value-type (:class argument-bounds) argument-bounds)))

            :else
            (report-store-problem!
             ctx value
             (reference-store-problems ctx 'set! value (boxed-java-value-type ctx value (eff ctx value-type))
                                       field-type))))
        value-type))))

(defn- inferred-array-type [ctx node ^Class component n exact?]
  (try
    (cond-> (t/class-type (.getName (.arrayType component)))
      exact? (assoc :exact-array? true)
      (some? n) (assoc :array-length n))
    (catch IllegalArgumentException _
      (report! ctx node "TSP2345" "into-array exceeds the JVM limit of 255 array dimensions")
      t/never)))

(defn- array-input-vector-forms [arg]
  (when (and (= :vector (:op arg)) (empty? (:directives arg)) (not (env/tag-node arg)))
    (:children arg)))

(defn- array-input-length [member]
  (if (and (= :lit (:t member)) (string? (:val member)))
    (.length ^String (:val member))
    (exact-sequence-length member)))

(defn- array-input-element [ctx member]
  (if-let [component (array-component member)]
    (let [name (.getName component)
          exact-class {:t :class :name name}]
      (cond
        (.isPrimitive component) exact-class
        (#{:int :double} (t/class->prim name)) (t/union exact-class t/nil-t)
        :else (array-read-type member)))
    (elem-type ctx member)))

(defn- implicit-array-component [ctx form member]
  (if-let [exact (known-object-class ctx form member)]
    [exact true]
    [(or (when (= :class (:t member)) (t/load-class (:name member))) Object) false]))

(defn- implicit-into-array-member [ctx arg member]
  (let [env (:env ctx)
        items (:items member)
        forms (array-input-vector-forms arg)
        n (array-input-length member)]
    (if (= 0 n)
      (inferred-array-type ctx arg Object 0 true)
      (let [element (when-not items (array-input-element ctx member))
            first-type (if items (first items) element)
            components (distinct (cond-> (mapv #(implicit-array-component ctx (first forms) %) (t/members env first-type))
                                   (and (nil? n) (zero? (first (length/bounds member)))) (conj [Object true])))
            tail (cond
                   items (map-indexed (fn [i item] [(get forms (inc i)) item]) (rest items))
                   (= 1 n) []
                   :else [[nil element]])]
        (doseq [[form ty] tail]
          (let [actual (boxed-java-value-type ctx form (eff ctx ty))]
            (report-store-problem!
             ctx (or form arg)
             (mapcat #(reference-store-problems ctx 'into-array (or form arg) actual %)
                     (for [[component exact?] components :when (and exact? (not= Object component))] component)))))
        (apply t/union (map (fn [[component exact?]] (inferred-array-type ctx arg component n exact?)) components))))))

(defn- into-array-primitive-problems [ctx node form ty component]
  (let [env (:env ctx)
        expected (if (= "boolean" component) (t/prim :boolean) array-index-cast-type)]
    (mapcat (fn [member]
              (if-let [boxed (known-object-class ctx form member)]
                (when-not (contains? (second (primitive-array-stores (unboxed boxed))) component)
                  [["TSP2345" (str "into-array cannot store " (show-ref ctx member) " in " component "[]")]])
                (or (seq (problems ctx node member expected))
                    (when-not (#{:any :never} (:t member))
                      [(unchecked-array-store ctx (str "into-array cannot verify the JVM value type for " component "[]"))]))))
            (t/members env ty))))

(defn- explicit-into-array-elements [ctx arg members]
  (let [forms (array-input-vector-forms arg)]
    (mapcat (fn [member]
              (when (not= 0 (array-input-length member))
                (if-let [items (:items member)]
                  (map vector (concat forms (repeat nil)) items)
                  [[nil (array-input-element ctx member)]])))
            members)))

(defn- check-reference-into-array! [ctx arg members component]
  (doseq [[form ty] (explicit-into-array-elements ctx arg members)
          :let [node (or form arg)
                actual (boxed-java-value-type ctx form (eff ctx ty))]
          :when (not= :unknown (:t actual))]
    (report-store-problem! ctx node (reference-store-problems ctx 'into-array node actual component))))

(defn- check-primitive-into-array! [ctx arg members ^Class component]
  (let [name (.getName component)
        ;; RT.seqToTypedArray uses checked Clojure casts for these five components.
        coerce (when (#{"byte" "short" "int" "char" "float"} name)
                 (first (primitive-array-stores (symbol name))))
        expected (if (= "float" name) (t/prim :number) array-index-cast-type)]
    (doseq [[form ty] (explicit-into-array-elements ctx arg members)
            :let [node (or form arg)
                  actual (eff ctx ty)]]
      (if coerce
        (do (assignable! ctx node actual expected)
            (when (t/sub? (:env ctx) actual expected)
              (when-let [message (some #(numeric-coercion-error coerce %)
                                       (numeric-literals (:env ctx) form actual))]
                (report! ctx node "TSP2345" (str "into-array cannot coerce the value (" message ")")))))
        (report-store-problem! ctx node (into-array-primitive-problems ctx node form actual name))))))

(def ^:private into-array-input
  (t/union t/nil-t
           (t/class-type "clojure.lang.Seqable") (t/class-type "java.lang.Iterable")
           (t/class-type "java.lang.CharSequence") (t/class-type "java.util.Map")))

(defmethod special 'into-array [ctx node _]
  (let [[component :as args] (args-of node)
        types (mapv #(eff ctx (infer ctx %)) args)
        source (peek types)]
    (cond
      (not (#{1 2} (count args)))
      (do (report! ctx node "TSP2554" "into-array expects one or two arguments") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [env (:env ctx)
            arg (peek args)
            members (t/members env source)
            explicit? (= 2 (count args))
            cls (when explicit? (exact-class-object ctx (first types)))
            expected-class (t/class-type "java.lang.Class")
            bad (some #(when (and (not (array-component %))
                                  (= :mismatch (:status (t/sub-result env % into-array-input))))
                         %)
                      members)]
        (when (and explicit?
                   (= :mismatch (:status (t/sub-result env (first types) expected-class))))
          (assignable! ctx component (first types) expected-class))
        (cond
          bad
          (do (report! ctx arg "TSP2345" (str "into-array cannot sequence " (t/show bad)))
              t/unknown)

          (not explicit?)
          (t/with-assumption (apply t/union (map #(implicit-into-array-member ctx arg %) members))
                             (t/assumption source))

          (= Void/TYPE cls)
          (do (report! ctx component "TSP2345" "into-array cannot use void as its component")
              t/never)

          cls
          (let [n (shared-length (map array-input-length members))]
            (if (.isPrimitive cls)
              (check-primitive-into-array! ctx arg members cls)
              (check-reference-into-array! ctx arg members cls))
            (cond-> (inferred-array-type ctx component cls n true)
              (some? n) (t/with-assumption (t/assumption source))))

          :else t/unknown)))))

(def ^:private to-array-input
  (t/union t/nil-t (t/prim :string)
           (t/class-type "java.lang.Iterable") (t/class-type "java.util.Map")))

(defn- converted-object-array [n]
  (cond-> (assoc (t/class-type (array-constructors 'object-array)) :exact-array? true)
    (some? n) (assoc :array-length n)))

(defn- list-expression-length [ctx arg]
  (when (and (empty? (:directives arg)) (not (env/tag-node arg)))
    (let [head (builtin-head ctx arg)
          quoted (case (:op arg)
                   :quote (first (:children arg))
                   :list (when (= 'quote head) (second (:children arg)))
                   nil)]
      (cond
        (= 'list head) (count (args-of arg))
        (= :list (:op quoted)) (count (:children quoted))))))

(defn- to-array-member [ctx member]
  (if-let [component (array-component member)]
    ;; RT.toArray returns reference arrays directly and boxes primitive arrays.
    {:type (if (.isPrimitive component)
             (converted-object-array (:array-length member))
             (dissoc member :platform))}
    (let [object-array (t/class-type (array-constructors 'object-array))]
      (if (= :any (:t member))
        {:type object-array}
        (let [result (t/sub-result (:env ctx) member to-array-input)]
          (case (:status result)
            :proved {:type (converted-object-array
                            (if (and (= :lit (:t member)) (string? (:val member)))
                              (.length ^String (:val member))
                              (exact-sequence-length member)))}
            :inconclusive {:type object-array :reasons (:reasons result)}
            ;; list? names IPersistentList, which does not require Iterable.
            :mismatch (if (= "clojure.lang.IPersistentList" (:name member))
                        {:type (converted-object-array nil) :reasons #{:unsupported}}
                        {:bad member})))))))

(defn- array-conversion-results [ctx form source]
  (if-some [n (list-expression-length ctx form)]
    [{:type (converted-object-array n)}]
    (mapv #(to-array-member ctx %) (t/members (:env ctx) source))))

(defn- report-array-conversion! [ctx node label results]
  (let [bad (some :bad results)
        unchecked (into #{} (mapcat :reasons) results)]
    (cond
      bad (report! ctx node "TSP2345"
                   (str label " expects nil, a JVM array, an Iterable, a Map or a string, got " (t/show bad)))
      (seq unchecked) (report! ctx node "TSP210-01" (str label " input type is not checked")
                               :severity (if (:strict (:opts ctx)) :error :warning)
                               :reasons unchecked))))

(defmethod special 'to-array [ctx node _]
  (let [[arg :as args] (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "to-array expects one argument") t/unknown)

      (= t/never source) t/never

      :else
      (let [results (array-conversion-results ctx arg source)]
        (report-array-conversion! ctx arg "to-array" results)
        (t/with-assumption (apply t/union (keep :type results)) (t/assumption source))))))

(defn- array-rows-result [env member known-list?]
  (cond
    known-list? {:status :proved}
    (= "clojure.lang.IPersistentList" (:name member)) {:status :inconclusive :reasons #{:unsupported}}
    :else (t/sub-result env member (t/class-type "java.util.Collection"))))

(defn- check-array-rows! [ctx arg member forms n]
  (when (and (not= :any (:t member)) (not= 0 n) (not= 0 (second (length/bounds member))))
    (if-let [items (:items member)]
      (doseq [[i ty] (map-indexed vector items)
              :let [form (get forms i)]]
        (report-array-conversion! ctx (or form arg) "to-array-2d row"
                                  (array-conversion-results ctx form (eff ctx ty))))
      (report-array-conversion! ctx arg "to-array-2d row"
                                (array-conversion-results ctx nil (eff ctx (elem-type ctx member)))))))

(defmethod special 'to-array-2d [ctx node _]
  (let [[arg :as args] (args-of node)]
    (if (not= 1 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "to-array-2d expects one argument")
          t/unknown)
      (let [list? (= 'list (builtin-head ctx arg))
            forms (cond
                    list? (args-of arg)
                    (= :vector (:op arg)) (:children arg))
            source (eff ctx
                        (if list?
                          (let [items (mapv #(dissoc (infer ctx %) :fresh) forms)]
                            (record! ctx arg (if (some #{t/never} items) t/never
                                                (assoc (t/tuple items) :kind :seq))))
                          (infer ctx arg)))
            env (:env ctx)
            n (list-expression-length ctx arg)
            members (remove #(= :never (:t %)) (t/members env source))
            results (mapv #(vector % (array-rows-result env % (some? n))) members)
            rejected (keep (fn [[m r]] (when (= :mismatch (:status r)) m)) results)
            bad (first (remove #(= :nil (:t %)) rejected))
            unchecked (into #{} (comp (map second) (mapcat :reasons)) results)
            accepted (keep (fn [[m r]] (when (= :proved (:status r)) m)) results)]
        (cond
          bad
          (report! ctx arg "TSP2345" (str "to-array-2d expects a java.util.Collection, got " (t/show bad)))
          (seq rejected)
          (report! ctx arg "TSP2531" "to-array-2d collection may be nil")
          (seq unchecked)
          (report! ctx arg "TSP210-01" "to-array-2d collection type is not checked"
                   :severity (if (:strict (:opts ctx)) :error :warning) :reasons unchecked))
        (doseq [member accepted]
          (check-array-rows! ctx arg member forms n))
        (if (or (seq accepted) (seq unchecked))
          (let [row-count (or n (when-not (seq unchecked) (shared-length (map exact-sequence-length accepted))))]
            (t/with-assumption
             (cond-> (assoc (t/class-type "[[Ljava.lang.Object;") :exact-array? true)
               (some? row-count) (assoc :array-length row-count))
             (t/assumption source)))
          t/never)))))

(doseq [[h [offset nullable?]] {'seq [0 true] 'next [1 true] 'rest [1 false]}]
  (defmethod special h [ctx node _]
    (if-let [source (unary-sequence-source ctx node h)]
      (sequence-tail ctx source offset nullable?)
      t/unknown)))

(defmethod special 'not-empty [ctx node _]
  (let [[arg :as args] (args-of node)]
    (if (not= 1 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "not-empty expects one argument")
          t/unknown)
      (let [source (eff ctx (infer ctx arg))
            env (:env ctx)]
        (if (report-invalid-sequence-args! ctx 'not-empty [arg] [source])
          t/unknown
          (t/with-assumption
           (apply t/union
                  (for [member (t/members env source)
                        :let [[lo hi] (if-let [entries (map-entry-sequence member)]
                                        (length/bounds entries)
                                        (if (= :map (:t member))
                                          [(count (:req member)) nil]
                                          (sequence-member-bounds member)))]]
                    (cond
                      (= t/never member) t/never
                      (= 0 hi) t/nil-t
                      (pos? lo) member
                      (#{:coll :map-of} (:t member))
                      (t/union t/nil-t (length/with-bounds member 1 hi))
                      :else (t/union t/nil-t member))))
           (t/assumption source)))))))

(defmethod special 'list [ctx node _]
  (constructed-list ctx (mapv #(infer ctx %) (args-of node))))

(defn- distinct-positions [items]
  (when (and items (every? #(#{:lit :nil} (:t %)) items))
    (second
     (reduce (fn [[seen result] item]
               (let [value (:val item)]
                 (if (contains? seen value)
                   [seen result]
                   [(conj seen value) (conj result item)])))
             [#{} []] items))))

(defn- unique-sequence [ctx source kind]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) source)]
            (if (= t/never member)
              t/never
              (let [member (or (map-entry-sequence member) member)
                    items (distinct-positions (:items member))
                    [lo hi] (sequence-member-bounds member)
                    lower (cond items (count items) (= :set (:kind member)) lo :else (min 1 lo))
                    upper (if items (count items) hi)
                    element (cond (= 0 upper) t/never
                                  items (apply t/union items)
                                  :else (member-element member))]
                (cond-> (length/with-bounds (coll-of kind element) lower upper)
                  (and items (= :seq kind)) (assoc :items items))))))
   (t/assumption source)))

(defmethod special 'distinct [ctx node _]
  (if (empty? (args-of node))
    t/unknown
    (if-let [source (unary-sequence-source ctx node 'distinct)]
      (if-let [bad (some #(when (unordered-collection? %) %) (t/members (:env ctx) (eff ctx source)))]
        (do (report! ctx (first (args-of node)) "TSP2345"
                     (str "distinct cannot read the first position from " (t/show bad)))
            t/unknown)
        (unique-sequence ctx source :seq))
      t/unknown)))

(defmethod special 'distinct? [ctx node _]
  (let [types (mapv #(eff ctx (infer ctx %)) (args-of node))
        known (filter (fn [ty]
                        (let [value (:val ty)]
                          (and (#{:lit :nil} (:t ty))
                               (not (and (number? value) (Double/isNaN (double value)))))))
                      types)]
    (t/with-assumption
     (cond
       (empty? types) (do (report! ctx node "TSP2554" "distinct? expects at least one argument")
                          (t/prim :boolean))
       (some #{t/never} types) t/never
       (= 1 (count types)) (t/lit true)
       (and (next known) (not (apply distinct? (map :val known)))) (t/lit false)
       (= (count types) (count known)) (t/lit true)
       :else (t/prim :boolean))
     (some t/assumption types))))

(defmethod special 'dedupe [ctx node _]
  (if (empty? (args-of node))
    t/unknown
    (if-let [source (unary-sequence-source ctx node 'dedupe)]
      (t/with-assumption
       (apply t/union
              (for [member (t/members (:env ctx) (eff ctx source))
                    :let [member (or (map-entry-sequence member) member)
                          [lo hi] (sequence-member-bounds member)
                          items (:items member)
                          sentinel :clojure.core/none
                          selected (when (and items (every? #(#{:lit :nil} (:t %)) items))
                                     (second (reduce (fn [[prior result] item]
                                                       [(:val item) (cond-> result
                                                                      (not= prior (:val item)) (conj item))])
                                                     [sentinel []] items)))
                          element (member-element member)
                          excludes-sentinel? (= :mismatch (:status (t/sub-result (:env ctx) (t/lit sentinel) element)))]]
                (if (= t/never member)
                  t/never
                  (cond-> (length/with-bounds
                           (coll-of :seq (cond selected (apply t/union selected)
                                               (= 0 hi) t/never
                                               :else element))
                           (cond selected (count selected) excludes-sentinel? (min lo 1) :else 0)
                           (if selected (count selected) hi))
                    selected (assoc :items selected)))))
       (t/assumption source))
      t/unknown)))

(defmethod special 'set [ctx node _]
  (if-let [source (unary-sequence-source ctx node 'set)]
    (unique-sequence ctx source :set)
    t/unknown))

(defn- slice-limit [ctx amount]
  (let [value (:val (t/resolve-t (:env ctx) amount))]
    (when (number? value)
      (cond
        (not (pos? value)) 0
        (<= value 1) 1
        (integer? value) value))))

(defn- sequence-offset-bounds [ctx head amount]
  (when (and (not (:guards-disabled? ctx))
             (stable-proof-var? (:env ctx) (symbol "clojure.core" (name head))))
    (when-let [[lo hi] (fixed-integer-bounds ctx amount true)]
      ;; IDrop casts a positive offset to int, and splitv-at's transducer
      ;; decrements its offset even when it starts below zero.
      (when (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE)
        [(max 0 lo) (max 0 hi)]))))

(defn- bounded-sequence-cut [ctx source [lo hi] at-offset between-offsets]
  (let [members (t/members (:env ctx) source)
        alternatives (min 8 (quot map-path-budget (max 1 (count members))))]
    (apply t/union
           (for [member members
                 :let [maximum (second (sequence-member-bounds (or (map-entry-sequence member) member)))
                       lower (if maximum (min lo maximum) lo)
                       upper (if maximum (min hi maximum) hi)]]
             (cond
               (= lower upper) (at-offset member lower)
               (<= (inc' (-' upper lower)) alternatives)
               (apply t/union (map #(at-offset member %) (range lower (inc' upper))))
               :else (between-offsets member lower upper))))))

(defn- split-part-bounds [shortest longest]
  (length/with-bounds (cond-> (dissoc longest :items :entry-map)
                        (:items longest) (assoc :of (apply t/union (:items longest))))
                      (first (length/bounds shortest))
                      (second (length/bounds longest))))

(defn- check-sequence-slice [ctx node head transducer? transform]
  (let [[amount source :as args] (args-of node)
        [n ty :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (and transducer? (= 1 (count types))) t/unknown
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" (str head (if transducer? " expects 1 or 2 arguments" " expects 2 arguments")))
          t/unknown)
      (some #{t/never} types) t/never
      (= :mismatch (:status (t/sub-result (:env ctx) n (t/prim :number))))
      (do (assignable! ctx amount n (t/prim :number)) t/unknown)
      :else
      (let [limit (slice-limit ctx n)
            bounds (when (nil? limit) (sequence-offset-bounds ctx head n))]
        (if (and (= 'take head) (or (= 0 limit) (= [0 0] bounds)))
          (t/with-assumption (length/with-bounds (coll-of :seq t/never) 0 0)
                             (t/assumption n))
          (if-let [bad (unsupported-sequence-member ctx ty)]
            (do (report! ctx source "TSP2345" (str head " cannot sequence " (t/show bad))) t/unknown)
            (t/with-assumption (transform ty limit bounds) (or (t/assumption n) (t/assumption ty)))))))))

(defn- limited-sequence-member [from-end? source limit]
  (let [member (or (map-entry-sequence source) source)
        [lo hi] (sequence-member-bounds member)
        upper (if limit (if hi (min hi limit) limit) hi)
        items (when (and limit (:items member))
                (let [items (:items member)]
                  (if from-end?
                    (subvec items (- (count items) (int upper)))
                    (subvec items 0 (int upper)))))
        element (cond (= 0 upper) t/never
                      items (apply t/union items)
                      :else (member-element member))
        lower (if limit (min lo limit) 0)]
    (cond-> (length/with-bounds (coll-of :seq element) lower upper)
      items (assoc :items items))))

(defn- seq-or-nil [result]
  (let [[lower upper] (length/bounds result)]
    (cond
      (= 0 upper) t/nil-t
      (pos? lower) result
      :else (t/union (length/with-bounds result 1 upper) t/nil-t))))

(defn- limited-sequence [ctx from-end? source limit]
  (apply t/union
         (for [member (t/members (:env ctx) source)]
           (cond-> (limited-sequence-member from-end? member limit) from-end? seq-or-nil))))

(defn- bounded-limited-sequence [ctx from-end? source bounds]
  (let [at-offset (partial limited-sequence-member from-end?)]
    (bounded-sequence-cut ctx source bounds
                          (fn [member offset] (cond-> (at-offset member offset) from-end? seq-or-nil))
                          (fn [member lo hi]
                            (cond-> (split-part-bounds (at-offset member lo) (at-offset member hi))
                              from-end? seq-or-nil)))))

(defmethod special 'take [ctx node _]
  (lazy-seq-shape (check-sequence-slice ctx node 'take true
                                       (fn [source limit bounds]
                                         (if bounds
                                           (bounded-limited-sequence ctx false source bounds)
                                           (limited-sequence ctx false source limit))))))

(defn- skipped-sequence [ctx source limit nullable?]
  (if (some? limit)
    (sequence-tail ctx source limit nullable?)
    (apply t/union
           (for [member (t/members (:env ctx) source)
                 :let [member (or (map-entry-sequence member) member)
                       [_ hi] (sequence-member-bounds member)]]
             (cond
               (not nullable?) (length/with-bounds (coll-of :seq (if (= 0 hi) t/never (member-element member))) 0 hi)
               (= 0 hi) t/nil-t
               :else (t/union t/nil-t (length/with-bounds (coll-of :seq (member-element member)) 1 hi)))))))

(defn- bounded-sequence-tail [ctx source bounds nullable?]
  (bounded-sequence-cut ctx source bounds
                        (fn [member offset] (skipped-sequence ctx member offset nullable?))
                        (fn [member lo hi]
                          (cond-> (split-part-bounds (skipped-sequence ctx member hi false)
                                                     (skipped-sequence ctx member lo false))
                            nullable? seq-or-nil))))

(defmethod special 'drop [ctx node _]
  (check-sequence-slice ctx node 'drop true
                        (fn [source limit bounds]
                          (if bounds
                            (bounded-sequence-tail ctx source bounds false)
                            (skipped-sequence ctx source limit false)))))

(defmethod special 'nthrest [ctx node _]
  (let [[source amount :as args] (args-of node)
        [ty n :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "nthrest expects two arguments") t/unknown)

      (some #{t/never} types) t/never

      (= :mismatch (:status (t/sub-result (:env ctx) n (t/prim :number))))
      (do (assignable! ctx amount n (t/prim :number)) t/unknown)

      :else
      (let [limit (slice-limit ctx n)
            bounds (when (nil? limit) (sequence-offset-bounds ctx 'nthrest n))
            [lo hi] bounds
            raw (:val (t/resolve-t (:env ctx) n))
            positive? (if bounds (pos? lo) (and (number? raw) (pos? raw)))]
        (cond
          (or (= 0 limit) (= 0 hi)) (t/with-assumption ty (t/assumption n))
          (and (nil? bounds) (not positive?) (unsupported-sequence-member ctx ty)) ty
          (and (or (nil? bounds) positive?)
               (report-invalid-sequence-args! ctx 'nthrest [source] [ty])) t/unknown
          :else
          (let [tail (if bounds
                       (let [sequence-source (if positive?
                                               ty
                                               (apply t/union
                                                      (remove #(unsupported-sequence-member ctx %)
                                                              (t/members (:env ctx) ty))))]
                         (if (= t/never sequence-source)
                           t/never
                           (bounded-sequence-tail ctx sequence-source [(max 1 lo) hi] false)))
                       (skipped-sequence ctx ty limit false))]
            (t/with-assumption (cond->> tail (not positive?) (t/union ty))
                               (or (t/assumption n) (t/assumption ty)))))))))

(defmethod special 'nthnext [ctx node _]
  (let [[source amount :as args] (args-of node)
        [ty n :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "nthnext expects two arguments") t/unknown)

      (some #{t/never} types) t/never
      (report-invalid-sequence-args! ctx 'nthnext [source] [ty]) t/unknown

      :else
      (let [members (map #(or (map-entry-sequence %) %) (t/members (:env ctx) ty))]
        (if (and (every? #(or (= :vector (:kind %))
                              (pos? (first (sequence-member-bounds %)))) members)
                 (= :mismatch (:status (t/sub-result (:env ctx) n (t/prim :number)))))
          (do (assignable! ctx amount n (t/prim :number)) t/unknown)
          (let [limit (slice-limit ctx n)
                bounds (when (nil? limit) (sequence-offset-bounds ctx 'nthnext n))
                tail (if bounds
                       (bounded-sequence-tail ctx ty bounds true)
                       (skipped-sequence ctx ty limit true))]
            (t/with-assumption tail (or (t/assumption n) (t/assumption ty)))))))))

(defmethod special 'take-last [ctx node _]
  (check-sequence-slice ctx node 'take-last false
                        (fn [source limit bounds]
                          (if bounds
                            (bounded-limited-sequence ctx true source bounds)
                            (limited-sequence ctx true source limit)))))

(defn- split-sequence-at [ctx prefix-kind member limit]
  (t/tuple [(assoc (limited-sequence ctx false member limit) :kind prefix-kind)
            (skipped-sequence ctx member limit false)]))

(defn- check-split-sequence [ctx node head prefix-kind]
  (check-sequence-slice
   ctx node head false
   (fn [source limit bounds]
     (let [at-offset (partial split-sequence-at ctx prefix-kind)]
       (if bounds
         (bounded-sequence-cut ctx source bounds at-offset
                               (fn [member lo hi]
                                 (let [[short-prefix long-tail] (:items (at-offset member lo))
                                       [long-prefix short-tail] (:items (at-offset member hi))]
                                   (t/tuple [(split-part-bounds short-prefix long-prefix)
                                             (split-part-bounds short-tail long-tail)]))))
         (apply t/union (map #(at-offset % limit) (t/members (:env ctx) source))))))))

(defmethod special 'split-at [ctx node _]
  (check-split-sequence ctx node 'split-at :seq))

(defmethod special 'splitv-at [ctx node _]
  (check-split-sequence ctx node 'splitv-at :vector))

(defmethod special 'repeat [ctx node _]
  (let [[amount _ :as args] (args-of node)
        [n :as types] (mapv #(eff ctx (infer ctx %)) args)
        arity (count types)]
    (t/with-assumption
     (cond
       (not (#{1 2} arity))
       (do (report! ctx node "TSP2554" "repeat expects 1 or 2 arguments") t/unknown)

       (some #{t/never} types) t/never
       (= 1 arity) (length/with-bounds (coll-of :seq n) 1 nil)

       :else
       (let [env (:env ctx)
             value (:val (t/resolve-t env n))]
         (cond
           (= :mismatch (:status (t/sub-result env n (t/prim :number))))
           (do (assignable! ctx amount n (t/prim :number)) t/unknown)

           (number? value)
           (if-some [size (try (max 0 (long value)) (catch IllegalArgumentException _ nil))]
             (length/with-bounds (coll-of :seq (if (zero? size) t/never (peek types))) size size)
             (do (report! ctx amount "TSP2345" "repeat count cannot be converted to a Java long")
                 t/never))

           :else (coll-of :seq (peek types)))))
     (some t/assumption types))))

(defn- ceiling-sequence-limit [ctx amount]
  (or (slice-limit ctx amount)
      (let [value (:val (t/resolve-t (:env ctx) amount))]
        ;; A double below 2^52 still has room for fractional positions.
        (when (and (number? value) (< 0 value 4503599627370496))
          (let [whole (long value)]
            (if (< whole value) (inc whole) whole))))))

(defmethod special 'repeatedly [ctx node _]
  (let [[amount f :as args] (args-of node)]
    (if-not (#{1 2} (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "repeatedly expects 1 or 2 arguments")
          t/unknown)
      (let [callback (or f amount)
            n (when f (eff ctx (infer ctx amount)))
            env (:env ctx)]
        (cond
          (= t/never n) (do (infer ctx callback) t/never)
          (and n (= :mismatch (:status (t/sub-result env n (t/prim :number)))))
          (do (infer ctx callback) (assignable! ctx amount n (t/prim :number)) t/unknown)

          :else
          (let [value (when n (:val (t/resolve-t env n)))
                size (when n (ceiling-sequence-limit ctx n))
                result (cond
                         (= 0 size) (infer ctx callback)
                         (#{:kw :map :set :vector} (:op callback))
                         (do (infer ctx callback)
                             (report! ctx callback "TSP2554" "repeatedly calls its callback with no arguments")
                             t/unknown)
                         :else (apply-fn-node ctx callback []))
                nonempty? (or (not n) (and (number? value) (pos? value)))]
            (if (and (= 0 size) (= t/never result))
              t/never
              (t/with-assumption
               (length/with-bounds (coll-of :seq (if (= 0 size) t/never result))
                                   (or size (if nonempty? 1 0)) size)
               (or (t/assumption n) (t/assumption result))))))))))

(defn- counted-status [member]
  (let [kind (or (:kind member) (when (= :prim (:t member)) (:name member)))
        class-name (or (:jvm-class member) (when (= :class (:t member)) (:name member)))
        class (when class-name (t/load-class class-name))]
    (cond
      (or (#{:vector :set :map} kind) (#{:map :map-of} (:t member))
          (and class (.isAssignableFrom clojure.lang.Counted ^Class class))) :counted
      (or (array-component member) (= :string kind) (string? (:val member))) :uncounted
      :else :unknown)))

(defmethod special 'bounded-count [ctx node _]
  (let [[amount coll :as args] (args-of node)
        [n source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "bounded-count expects two arguments") t/unknown)

      (some #{t/never} types) t/never
      (report-invalid-sequence-args! ctx 'bounded-count [coll] [source]) t/unknown

      :else
      (let [env (:env ctx)
            limit (ceiling-sequence-limit ctx n)
            members (t/members env source)
            shapes (mapv (fn [member]
                           [(counted-status member)
                            (sequence-member-bounds (or (map-entry-sequence member) member))])
                         members)]
        (when (and (some (fn [[status [lo _]]] (and (= :uncounted status) (pos? lo))) shapes)
                   (= :mismatch (:status (t/sub-result env n (t/prim :number)))))
          (assignable! ctx amount n (t/prim :number)))
        (t/with-assumption
         (apply t/union
                (for [[status [lo hi]] shapes
                      :let [exact (when (= lo hi) hi)
                            clipped (cond
                                      (or (= 0 hi) (= 0 limit)) 0
                                      (and limit (>= lo limit)) limit
                                      (and exact limit) (min exact limit))]]
                  (case status
                    :counted (if (some? exact) (t/lit exact) (t/prim :int))
                    :uncounted (if (some? clipped) (t/lit clipped) (t/prim :int))
                    (if (and (some? exact) (some? clipped))
                      (t/union (t/lit exact) (t/lit clipped))
                      (t/prim :int)))))
         (or (t/assumption n) (t/assumption source)))))))

(defn- partition-count [size step]
  (when (some? size)
    (cond
      (zero? size) 0
      (and step (pos? step)) (inc (quot (dec size) step)))))

(defn- take-nth-member [member step positive?]
  (let [[lo hi] (sequence-member-bounds member)
        items (:items member)
        selected (when (and items step (pos? step))
                   (into [] (keep-indexed #(when (zero? (rem %1 step)) %2)) items))
        lower (or (partition-count lo step) (min 1 lo))
        upper (or (partition-count hi step) (when positive? hi))
        element (cond
                  (= 0 upper) t/never
                  selected (apply t/union selected)
                  (and (= 0 step) (seq items)) (first items)
                  :else (member-element member))]
    (cond-> (length/with-bounds (coll-of :seq element) lower upper)
      selected (assoc :items selected))))

(defn- take-nth-between [member minimum maximum]
  (let [[lo hi] (sequence-member-bounds member)
        lower (partition-count lo maximum)
        upper (partition-count hi (max 1 minimum))
        selected (length/with-bounds (coll-of :seq (if (= 0 upper) t/never (member-element member)))
                                     lower upper)]
    (if (zero? minimum)
      (t/union (take-nth-member member 0 false) selected)
      selected)))

(defmethod special 'take-nth [ctx node _]
  (let [[amount coll :as args] (args-of node)
        [n source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not (#{1 2} (count types)))
      (do (report! ctx node "TSP2554" "take-nth expects 1 or 2 arguments") t/unknown)

      (some #{t/never} types) t/never
      (= 1 (count types)) t/unknown
      (report-invalid-sequence-args! ctx 'take-nth [coll] [source]) t/unknown

      :else
      (let [env (:env ctx)
            raw (:val (t/resolve-t env n))
            step (slice-limit ctx n)
            bounds (when (nil? step) (sequence-offset-bounds ctx 'take-nth n))
            members (map #(or (map-entry-sequence %) %) (t/members env source))
            positive? (and (number? raw) (pos? raw))]
        (when (and (some #(not= 0 (second (sequence-member-bounds %))) members)
                   (= :mismatch (:status (t/sub-result env n (t/prim :number)))))
          (assignable! ctx amount n (t/prim :number)))
        (t/with-assumption
         (lazy-seq-shape
          (if bounds
            (bounded-sequence-cut
             ctx source bounds
             (fn [member stride]
               (take-nth-member (or (map-entry-sequence member) member) stride (pos? stride)))
             (fn [member lo hi] (take-nth-between (or (map-entry-sequence member) member) lo hi)))
            (apply t/union (map #(take-nth-member % step positive?) members))))
         (or (t/assumption n) (t/assumption source)))))))

(defn- fixed-vector-partitions [items size step]
  (when (and items (some? size) step (pos? step))
    (let [count-items (count items)
          width (min count-items (max 0 size))]
      (when (<= (* (max 1 width) (partition-count count-items step)) map-path-budget)
        (mapv #(subvec items (int %) (int (min count-items (+' % width)))) (range 0 count-items step))))))

(defn- partition-all-type [chunk-kind ctx source size step [[_ size-upper] [step-lower step-upper]]]
  (let [width (or size size-upper)]
    (t/with-assumption
     (apply t/union
            (for [type (t/members (:env ctx) source)
                  :let [entries (map-entry-sequence type)
                        member (or entries type)
                        bounds (sequence-member-bounds type)
                        [lo hi] (if entries (length/intersect [bounds (length/bounds entries)]) bounds)
                        minimum (or (partition-count lo (or step-upper step)) (min 1 lo))
                        maximum (partition-count hi (or step-lower step))
                        positions (when (= :vector chunk-kind)
                                    (some->> (fixed-vector-partitions (:items member) size step)
                                             (mapv t/tuple)))
                        chunk (cond
                                (= 0 hi) t/never
                                positions (apply t/union positions)
                                (and width (not (pos? width))) (length/with-bounds (coll-of chunk-kind t/never) 0 0)
                                :else (length/with-bounds (coll-of chunk-kind (elem-type ctx member))
                                                          (if width 1 0)
                                                          (cond (and width hi) (min width hi) width width :else hi)))]]
              (cond-> (length/with-bounds (coll-of :seq (if (= :seq chunk-kind) (lazy-seq-shape chunk) chunk))
                                         minimum maximum)
                positions (assoc :items positions))))
     (t/assumption source))))

(defn- full-partition-count [length size step]
  (cond
    (and size (neg? size)) 0
    (or (= 0 length) (and length size (< length size))) 0
    (and length size) (partition-count (inc' (-' length (max 1 size))) step)))

(defn- partition-vector-count [length size step padded?]
  (let [full (full-partition-count length size step)]
    (cond
      (not padded?) full
      (or (nil? length) (nil? full)) nil
      (zero? length) 0
      (or (zero? full) (< (*' full step) length)) (inc' full)
      :else full)))

(defn- padded-vector-chunk [ctx items size pad]
  (let [needed (max 0 (-' size (count items)))]
    (apply t/union
           (for [extra (t/members (:env ctx) (limited-sequence ctx false pad needed))
                 :let [[lo hi] (length/bounds extra)]]
             (cond
               (= 0 hi) (t/tuple items)
               (:items extra) (t/tuple (into items (:items extra)))
               :else (length/with-bounds (coll-of :vector (apply t/union (:of extra) items))
                                         (+' (count items) lo) (some-> hi (+' (count items)))))))))

(defn- partition-vector-type [ctx source size step padding]
  (let [{pad :type pad-node :node} padding
        bad-pad (when padding (unsupported-sequence-member ctx pad))]
    (t/with-assumption
     (apply t/union
            (for [type (t/members (:env ctx) source)]
              (let [member (or (map-entry-sequence type) type)
                    [lo hi] (sequence-member-bounds member)
                    minimum (or (partition-vector-count lo size step padding)
                                (if (and (pos? lo) (or padding (and size (<= 0 size lo)))) 1 0))
                    maximum (partition-vector-count hi size step padding)
                    full-count (full-partition-count hi size step)
                    exact-count? (and (= lo hi) maximum full-count)
                    pad-possible? (and padding (or (not exact-count?) (> maximum full-count)))
                    bad-padding? (and bad-pad exact-count? pad-possible? size (pos? size))
                    positions (when-let [groups (fixed-vector-partitions (:items member) size step)]
                                (let [[full partial] (split-with #(= size (count %)) groups)]
                                  (cond-> (mapv t/tuple full)
                                    (and padding (seq partial))
                                    (conj (if bad-padding?
                                            t/unknown
                                            (padded-vector-chunk ctx (first partial) size pad))))))
                    width (some-> size (max 0))
                    element (cond-> (member-element member)
                              pad-possible? (t/union (elem-type ctx pad)))
                    chunk (cond
                            (= 0 maximum) t/never
                            positions (apply t/union positions)
                            (= 0 width) (length/with-bounds (coll-of :vector t/never) 0 0)
                            width (length/with-bounds (coll-of :vector element)
                                                      (if pad-possible? 1 width) width)
                            :else (coll-of :vector element))]
                (when bad-padding?
                  (report! ctx pad-node "TSP2345" (str "partitionv cannot sequence padding " (t/show bad-pad))))
                (cond-> (length/with-bounds (coll-of :seq chunk) minimum maximum)
                  positions (assoc :items positions)))))
     (or (t/assumption source) (t/assumption pad)))))

(defn- positive-partition-bounds [ctx size-type step-type size step]
  (let [size-bounds (if size [size size] (fixed-integer-bounds ctx size-type true))
        step-bounds (if step-type
                      (if step [step step] (fixed-integer-bounds ctx step-type true))
                      size-bounds)
        positive? (fn [[lo hi]] (and lo (<= 1 lo hi Integer/MAX_VALUE)))]
    (when (and (positive? size-bounds) (positive? step-bounds))
      [size-bounds step-bounds])))

(defn- bounded-partition-type [ctx source partition-type shared-step?
                               [[size-lo size-hi] [step-lo step-hi] :as bounds]]
  (let [size-count (inc' (-' size-hi size-lo))
        choices (if shared-step? size-count (*' size-count (inc' (-' step-hi step-lo))))
        budget (min 8 (quot map-path-budget (max 1 (bounded-count map-path-budget (t/members (:env ctx) source)))))]
    (if (<= choices budget)
      (let [sizes (range size-lo (inc' size-hi))
            pairs (if shared-step?
                    (map #(vector % %) sizes)
                    (for [n sizes, stride (range step-lo (inc' step-hi))] [n stride]))]
        (apply t/union (map (fn [[n stride]] (partition-type ctx source n stride nil)) pairs)))
      (partition-type ctx source nil nil bounds))))

(defn- check-partitions [ctx node head transducer? partition-type]
  (let [[n step-or-coll & _ :as args] (args-of node)
        types (mapv #(infer ctx %) args)
        arity (count args)]
    (cond
      (not ((if transducer? #{1 2 3} #{2 3 4}) arity))
      (do (report! ctx node "TSP2554" (str head " expects " (if transducer? "1, 2 or 3" "2, 3 or 4") " arguments"))
          t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [env (:env ctx)
            value (fn [ty]
                    (let [v (:val (t/resolve-t env ty))]
                      (when (integer? v) v)))]
        (assignable! ctx n (first types) (t/prim :number))
        (when (<= 3 arity)
          (assignable! ctx step-or-coll (second types) (t/prim :number)))
        (if (= 1 arity)
          t/unknown
          (let [source (eff ctx (peek types))
                size (value (first types))
                step (if (<= 3 arity) (value (second types)) size)
                padding (when (= 4 arity) {:node (nth args 2) :type (nth types 2)})]
            (if-let [invalid (unsupported-sequence-member ctx source)]
              (do (report! ctx (last args) "TSP2345" (str head " cannot sequence " (t/show invalid)))
                  t/unknown)
              (t/with-assumption
               (if-let [bounds (when (and transducer? (or (nil? size) (nil? step))
                                          (not (:guards-disabled? ctx))
                                          (stable-proof-var? env (symbol "clojure.core" (name head))))
                                 (positive-partition-bounds ctx (first types)
                                                            (when (= 3 arity) (second types)) size step))]
                 (bounded-partition-type ctx source partition-type (= 2 arity) bounds)
                 (partition-type ctx source size step padding))
               (some t/assumption types)))))))))

(defmethod special 'partition-all [ctx node _]
  (lazy-seq-shape (check-partitions ctx node 'partition-all true (partial partition-all-type :seq))))

(defmethod special 'partitionv-all [ctx node _]
  (lazy-seq-shape (check-partitions ctx node 'partitionv-all true (partial partition-all-type :vector))))

(defmethod special 'partitionv [ctx node _]
  (check-partitions ctx node 'partitionv false partition-vector-type))

(defn- interposed-length [size]
  (when (some? size)
    (if (zero? size) 0 (dec' (*' 2 size)))))

(defn- interposed-element [element separator upper]
  (cond
    (or (= 0 upper) (= t/never separator)) t/never
    (= 1 upper) element
    :else (t/union element separator)))

(defmethod special 'interpose [ctx node _]
  (let [[_ coll :as args] (args-of node)
        [separator-type source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not (#{1 2} (count args)))
      (do (report! ctx node "TSP2554" "interpose expects 1 or 2 arguments") t/unknown)

      (some #{t/never} types) t/never
      (nil? coll) t/unknown

      :else
      (if-let [invalid (unsupported-sequence-member ctx source)]
        (do (report! ctx coll "TSP2345" (str "interpose cannot sequence " (t/show invalid))) t/unknown)
        (t/with-assumption
         (apply t/union
                (for [member (t/members (:env ctx) source)
                      :let [element (elem-type ctx member)
                            [lo hi] (if (= t/never element) [0 0] (sequence-member-bounds member))
                            items (when-let [positions (:items member)]
                                    (vec (interpose (dissoc separator-type :fresh) positions)))
                            output (interposed-element element separator-type hi)]]
                  (lazy-seq-shape
                   (cond-> (length/with-bounds (coll-of :seq output) (interposed-length lo) (interposed-length hi))
                     items (assoc :items items)))))
         (t/assumption source))))))

(defn- last-position-type [ctx member unbounded-result]
  (let [[lo hi] (sequence-member-bounds member)
        element (elem-type ctx member)
        items (or (:items member) (:java-list-items member))]
    (cond
      (or (= 0 hi) (= t/never element)) t/nil-t
      items (peek items)
      (pos? lo) element
      (nil? hi) (unbounded-result element)
      :else (t/union element t/nil-t))))

(defmethod special 'peek [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (if (not= 1 (count types))
      (do (report! ctx node "TSP2554" "peek expects 1 argument") t/unknown)
      (t/with-assumption
       (apply t/union
              (for [member (t/members (:env ctx) source)]
                (cond
                  (#{:nil :never} (:t member)) member
                  (vector-member? member) (last-position-type ctx member #(t/union % t/nil-t))
                  :else (indexed (elem-type ctx member)))))
       (t/assumption source)))))

(defmethod special 'last [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "last expects 1 argument") t/unknown)

      (report-invalid-sequence-args! ctx 'last args types) t/unknown

      :else
      (t/with-assumption
       (apply t/union
              (for [member (t/members (:env ctx) source)]
                (if (#{:nil :never} (:t member))
                  member
                  (last-position-type ctx member indexed))))
       (t/assumption source)))))

(defn- trim-tail-type [ctx kind member n]
  (let [element (elem-type ctx member)
        [lo hi] (if (= t/never element) [0 0] (sequence-member-bounds member))
        minimum (if n (max 0 (-' lo n)) 0)
        maximum (if (and n hi) (max 0 (-' hi n)) hi)
        items (when (and n (:items member)) (subvec (:items member) 0 (int maximum)))
        output (cond (= 0 maximum) t/never
                     items (apply t/union items)
                     :else element)]
    (cond-> (length/with-bounds (coll-of kind output) minimum maximum)
      items (assoc :items items))))

(defmethod special 'butlast [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "butlast expects 1 argument") t/unknown)

      (report-invalid-sequence-args! ctx 'butlast args types) t/unknown

      :else
      (t/with-assumption
       (apply t/union
              (for [member (t/members (:env ctx) source)]
                (if (= :never (:t member))
                  t/never
                  (let [prefix (trim-tail-type ctx :seq member 1)
                        [lo hi] (length/bounds prefix)]
                    (cond
                      (= 0 hi) t/nil-t
                      (pos? lo) prefix
                      :else (t/union (length/with-bounds prefix 1 hi) t/nil-t))))))
       (t/assumption source)))))

(defmethod special 'pop [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (if (not= 1 (count types))
      (do (report! ctx node "TSP2554" "pop expects 1 argument") t/unknown)
      (let [members (t/members (:env ctx) source)
            empty-vector? #(and (vector-member? %) (= 0 (second (length/bounds %))))]
        (when (some empty-vector? members)
          (report! ctx (first args) "TSP330-02"
                   (if (every? empty-vector? members) "pop cannot remove from an empty vector"
                       "pop may receive an empty vector")))
        (t/with-assumption
         (apply t/union
                (for [member members]
                  (cond
                    (#{:nil :never} (:t member)) member
                    (empty-vector? member) t/never
                    (vector-member? member) (trim-tail-type ctx :vector member 1)
                    :else t/unknown)))
         (t/assumption source))))))

(defmethod special 'drop-last [ctx node _]
  (let [[n-node coll :as args] (args-of node)
        types (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not (#{1 2} (count args)))
      (do (report! ctx node "TSP2554" "drop-last expects 1 or 2 arguments") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [source (peek types)
            amount (if coll (:val (t/resolve-t (:env ctx) (first types))) 1)
            n (when (integer? amount) (max 0 amount))
            bounds (when (and coll (nil? n))
                     (sequence-offset-bounds ctx 'drop-last (first types)))]
        (when coll
          (assignable! ctx n-node (first types) (t/prim :number)))
        (if-let [invalid (unsupported-sequence-member ctx source)]
          (do (report! ctx (peek args) "TSP2345" (str "drop-last cannot sequence " (t/show invalid))) t/unknown)
          (t/with-assumption
           (if bounds
             (bounded-sequence-cut ctx source bounds
                                   #(trim-tail-type ctx :seq %1 %2)
                                   (fn [member lo hi]
                                     (split-part-bounds (trim-tail-type ctx :seq member hi)
                                                        (trim-tail-type ctx :seq member lo))))
             (apply t/union
                    (map #(trim-tail-type ctx :seq % n) (t/members (:env ctx) source))))
           (or (t/assumption source) (when bounds (t/assumption (first types))))))))))

(defn- check-map-relation [ctx node head result]
  (let [[coll selector :as args] (args-of node)
        [source keys :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 2 (count args))
      (do (report! ctx node "TSP2554" (str head " expects two arguments")) t/unknown)

      (some #{t/never} types) t/never
      (report-invalid-sequence-args! ctx head [coll] [source]) t/unknown
      :else
      (let [{:keys [upper] :as shape} (sequence-summary ctx source)]
        (if (and (not= 0 upper)
                 (report-invalid-sequence-args! ctx head [selector] [keys]))
          t/unknown
          (t/with-assumption (result shape selector keys) (some t/assumption types)))))))

(defn- projected-relation-rows [ctx rows selector keys]
  (if-let [paths (fixed-map-key-sequences ctx selector keys literal-map-key-type?)]
    (apply t/union
           (for [row (t/members (:env ctx) rows)
                 path paths]
             (project-map-keys ctx row path)))
    t/unknown))

(defmethod special 'clojure.set/project [ctx node _]
  (check-map-relation
   ctx node 'project
   (fn [{:keys [element lower upper]} selector keys]
     (length/with-bounds
      (coll-of :set (if (= 0 upper) t/never (projected-relation-rows ctx element selector keys)))
      (min 1 lower) upper))))

(defmethod special 'clojure.set/rename [ctx node _]
  (check-map-relation
   ctx node 'rename
   (fn [{:keys [element lower upper]} _ mapping]
     (let [env (:env ctx)
           renames (known-renames env (t/resolve-t env mapping))
           rows (cond
                  (= 0 upper) t/never
                  renames (apply t/union
                                 (map #(rename-map-fields ctx % renames) (t/members env element)))
                  :else t/unknown)]
       (length/with-bounds (coll-of :set rows) (min 1 lower) upper)))))

(defmethod special 'clojure.set/index [ctx node _]
  (check-map-relation
   ctx node 'index
   (fn [{:keys [element lower upper]} selector keys]
     (if (= 0 upper)
       empty-map-shape
       (length/with-bounds
        {:t :map-of :k (projected-relation-rows ctx element selector keys)
         :v (length/with-bounds (coll-of :set element) 1 upper)}
        (min 1 lower) upper)))))

(defmethod special 'clojure.set/union [ctx node _]
  (let [args (args-of node)
        types (mapv #(eff ctx (infer ctx %)) args)
        env (:env ctx)]
    (cond
      (empty? types) (length/with-bounds (coll-of :set t/never) 0 0)
      (some #{t/never} types) t/never
      (= 1 (count types)) (first types)
      (report-invalid-sequence-args! ctx 'union args types) t/unknown
      :else
      (let [members (mapcat #(t/members env %) types)]
        (if (every? #(or (= t/nil-t %) (spread-set-target? [%])) members)
          (let [parts (mapv #(sequence-summary ctx %) types)
                lo (apply max (map :lower parts))
                bounds (map :upper parts)
                hi (when (every? some? bounds) (apply +' bounds))
                element (apply t/union (map :element parts))
                set-type (length/with-bounds (coll-of :set element) lo hi)]
            (t/with-assumption
             (cond
               (= 0 hi) (if (= 2 (count types)) (first types) (peek types))
               (and (zero? lo) (some #{t/nil-t} members)) (t/union set-type t/nil-t)
               :else set-type)
             (some t/assumption types)))
          t/unknown)))))

(defn- random-sample-mode [ctx ty]
  (let [probability (:val (t/resolve-t (:env ctx) ty))]
    (when (number? probability)
      (cond
        (not (pos? probability)) :none
        (>= probability 1) :all))))

(defmethod special 'random-sample [ctx node _]
  (let [[probability coll :as args] (args-of node)
        [p source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not (#{1 2} (count types)))
      (do (report! ctx node "TSP2554" "random-sample expects 1 or 2 arguments") t/unknown)

      (some #{t/never} types) t/never
      (= 1 (count types)) t/unknown
      (report-invalid-sequence-args! ctx 'random-sample [coll] [source]) t/unknown

      :else
      (let [normalized (apply t/union (map #(or (map-entry-sequence %) %) (t/members (:env ctx) source)))
            {:keys [element upper]} (sequence-summary ctx normalized)
            mode (random-sample-mode ctx p)]
        (when (and (not= 0 upper)
                   (= :mismatch (:status (t/sub-result (:env ctx) p (t/prim :number)))))
          (assignable! ctx probability p (t/prim :number)))
        (t/with-assumption
         (cond
           (or (= 0 upper) (= :none mode)) (length/with-bounds (coll-of :seq t/never) 0 0)
           (= :all mode) (sequence-tail ctx source 0 false)
           :else (length/with-bounds (coll-of :seq element) 0 upper))
         (or (t/assumption p) (t/assumption source)))))))

(defn- direct-repeat-element [ctx node source]
  (let [[head value] (:children node)]
    (when (and (= 'repeat (builtin-head ctx node))
               (= 'clojure.core/repeat (guard-symbol ctx head))
               (= 2 (count (:children node)))
               (empty? (:directives head)) (not (env/raw-tag-node head))
               (not (env/raw-tag-node node))
               (= :coll (:t source)) (not (:platform source)))
      (or (equality-literal-type value) (:of source)))))

(defmethod special 'interleave [ctx node _]
  (let [args (args-of node)
        sources (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (empty? sources) (length/with-bounds (coll-of :seq t/never) 0 0)
      (some #{t/never} sources) t/never
      (report-invalid-sequence-args! ctx 'interleave args sources) t/unknown

      :else
      (let [normalized (mapv #(apply t/union (map (fn [m] (or (map-entry-sequence m) m))
                                                (t/members (:env ctx) %)))
                             sources)
            parts (mapv #(sequence-summary ctx %) normalized)
            repeat-elements (when (and (not (:guards-disabled? ctx))
                                       (stable-proof-var? (:env ctx) 'clojure.core/repeat)
                                       (stable-proof-var? (:env ctx) 'clojure.core/interleave))
                              (mapv #(direct-repeat-element ctx %1 %2) args sources))
            non-repeats (keep-indexed #(when-not (get repeat-elements %1) %2) parts)
            row-parts (or (seq non-repeats) parts)
            row-lower (apply min (map :lower row-parts))
            width (count sources)
            lo (*' width row-lower)
            hi (when-let [limits (seq (keep :upper row-parts))] (*' width (apply min limits)))
            positions (mapv :items normalized)
            items (cond
                    (every? some? positions) (vec (apply interleave positions))
                    (and (some some? repeat-elements) (= lo hi) (<= lo map-path-budget))
                    (vec (apply interleave
                                (map (fn [known repeated {:keys [element]}]
                                       (or (some->> known (take row-lower))
                                           (repeat row-lower (or repeated element))))
                                     positions repeat-elements parts))))
            element (cond
                      (= 0 hi) t/never
                      items (apply t/union items)
                      :else (apply t/union (map :element parts)))]
        (t/with-assumption
         (lazy-seq-shape
          (cond-> (length/with-bounds (coll-of :seq element) lo hi)
            items (assoc :items items)))
         (some t/assumption sources))))))

(defmethod special 'cycle [ctx node _]
  (if-let [source (unary-sequence-source ctx node 'cycle)]
    (t/with-assumption
     (apply t/union
            (for [member (t/members (:env ctx) (eff ctx source))
                  :let [member (or (map-entry-sequence member) member)
                        [lo hi] (sequence-member-bounds member)]]
              (cond
                (= t/never member) t/never
                (= 0 hi) (length/with-bounds (coll-of :seq t/never) 0 0)
                :else (length/with-bounds (coll-of :seq (member-element member)) lo nil))))
     (t/assumption source))
    t/unknown))

(defmethod special 'partition-by [ctx node _]
  (let [[f coll :as args] (args-of node)]
    (case (count args)
      1 (do (infer ctx f) t/unknown)
      2 (let [source (eff ctx (infer ctx coll))]
          (cond
            (= t/never source) (do (infer ctx f) t/never)
            (report-invalid-sequence-args! ctx 'partition-by [coll] [source])
            (do (infer ctx f) t/unknown)

            :else
            (let [{:keys [lower upper element]} (sequence-summary ctx source)
                  group (if (= 0 upper)
                          (do (infer ctx f) t/never)
                          (do (apply-fn-node ctx f [element])
                              (length/with-bounds (coll-of :seq element) 1 upper)))]
              (t/with-assumption
               (length/with-bounds (coll-of :seq group) (min 1 lower) upper)
               (t/assumption source)))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "partition-by expects 1 or 2 arguments")
          t/unknown))))

(defmethod special 'doall [ctx node _]
  (let [args (args-of node)
        types (mapv #(eff ctx (infer ctx %)) args)
        source (peek types)]
    (cond
      (not (#{1 2} (count args)))
      (do (report! ctx node "TSP2554" "doall expects one or two arguments") t/unknown)

      (some #{t/never} types) t/never

      (report-invalid-sequence-args! ctx 'doall [(peek args)] [source]) t/unknown

      :else
      (do (when (and (= 2 (count args)) (not= 0 (:upper (sequence-summary ctx source))))
            (assignable! ctx (first args) (first types) (t/prim :number)))
          source))))

(defn- concatenated-sequences [ctx sources]
  (let [element-type (fn [ctx member]
                       (or (when-let [items (not-empty (:items member))]
                             (when (<= (count items) 16)
                               (let [domain (apply t/union items)]
                                 (when (finite-literal-type? domain keyword?) domain))))
                           (elem-type ctx member)))
        parts (mapv #(sequence-summary ctx % element-type) sources)
        element (apply t/union (map :element parts))
        output (cond-> (coll-of :seq element)
                 (finite-literal-type? element keyword?) (assoc :of (dissoc element :fresh)))]
    (t/with-assumption
     (lazy-seq-shape
      (length/with-bounds output
                          (reduce +' 0 (map :lower parts))
                          (when (every? :upper parts) (reduce +' 0 (map :upper parts)))))
     (some t/assumption sources))))

(defn- checked-concat [ctx nodes types]
  (let [sources (mapv #(eff ctx %) types)]
    (cond
      (some #{t/never} sources) t/never
      (report-invalid-sequence-args! ctx 'concat nodes sources) t/unknown
      :else (concatenated-sequences ctx sources))))

(defn- concatenated-spread [ctx nodes inputs tail tail-type members]
  (let [prefix (checked-concat ctx nodes inputs)]
    (if (#{:unknown :never} (:t prefix))
      prefix
      (t/with-assumption
       (apply t/union
              (for [outer members
                    :let [{source :element lo :lower hi :upper} (sequence-summary ctx outer)]]
                (cond
                  (= 0 hi) prefix
                  (report-invalid-sequence-args! ctx 'concat [tail] [source]) t/unknown
                  (not-every? spread-seqable? (t/members (:env ctx) source)) t/unknown
                  :else
                  (let [{:keys [element lower upper]} (sequence-summary ctx source)
                        maximum (cond (= 0 upper) 0 (and hi upper) (*' hi upper))
                        suffix (length/with-bounds (coll-of :seq element) (*' lo lower) maximum)]
                    (concatenated-sequences ctx [prefix suffix])))))
       (t/assumption tail-type)))))

(defmethod special 'concat [ctx node _]
  (let [args (args-of node)]
    (checked-concat ctx args (mapv #(infer ctx %) args))))

(defn- flatten-kind [member]
  (case (:t member)
    :coll (case (:kind member)
            :vector :sequence
            :set :leaf
            (if-let [cls (some-> (:jvm-class member) t/load-class)]
              (if (.isAssignableFrom clojure.lang.Sequential cls) :sequence :maybe-sequence)
              :maybe-sequence))
    :prim (case (:name member)
            :vector :sequence
            (:seq :coll) :maybe-sequence
            :leaf)
    :class (if-let [^Class cls (t/load-class (:name member))]
             (cond
               (.isAssignableFrom clojure.lang.Sequential cls) :sequence
               (or (.isArray cls) (Modifier/isFinal (.getModifiers cls))) :leaf
               :else :unknown)
             :unknown)
    (:nil :lit :map :map-of :atom) :leaf
    :unknown))

(defn- flattened-sequence [ctx source]
  (let [env (:env ctx)
        budget (volatile! 256)
        empty-result (length/with-bounds (coll-of :seq t/never) 0 0)
        unknown-result (coll-of :seq t/unknown)]
    (letfn [(children [member depth]
              (if-let [items (:items member)]
                (concatenated-sequences ctx (mapv #(walk % false depth) items))
                (let [[lo hi] (length/bounds member)]
                  (if (= 0 hi)
                    empty-result
                    (let [{:keys [element lower upper]} (sequence-summary ctx (walk (or (:of member) t/unknown) false depth))
                          maximum (cond
                                    (= 0 upper) 0
                                    (and hi upper) (*' hi upper))]
                      (length/with-bounds (coll-of :seq element) (*' lo lower) maximum))))))
            (walk [ty root? depth]
              (let [members (vec (take (inc @budget) (t/members env (eff ctx ty))))]
                (if (or (> depth 32) (neg? (vswap! budget - (count members))))
                  unknown-result
                  (t/with-assumption
                   (apply t/union
                          (for [member members
                                :let [leaf (if root? empty-result
                                               (length/with-bounds (coll-of :seq member) 1 1))]]
                            (case (flatten-kind member)
                              :sequence (children member (inc depth))
                              :maybe-sequence (if root?
                                                (t/union empty-result (children member (inc depth)))
                                                unknown-result)
                              :leaf leaf
                              unknown-result)))
                   (t/assumption ty)))))]
      (walk source true 0))))

(defmethod special 'flatten [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "flatten expects one argument") t/unknown)

      (= t/never source) t/never

      :else (flattened-sequence ctx source))))

(def ^:private comp-identity
  (t/parse-type {:fail #(throw (ex-info "Invalid comp identity signature" {:form %}))}
                '(t/all [a] [a :-> a])))

(defn- checked-call-target [ctx head function inferred-type]
  (let [type (t/resolve-t (:env ctx) (eff ctx inferred-type))
        index (positional-callback-index ctx function)
        entry-index (when-not (:guards-disabled? ctx) (entry-callback-index ctx function))]
    (when (noncallable-scalar? type)
      (report! ctx function "TSP2345" (str head " expects a callable value, got " (t/show type))))
    (cond-> {:type type :label (parse/unparse function)}
      (some? index) (assoc :projection [:sequence index])
      (some? entry-index) (assoc :projection [:entry entry-index]))))

(defn- inferred-call-target [ctx head function]
  (checked-call-target ctx head function (infer ctx function)))

(defn- juxt-type
  ([stages] (juxt-type stages nil))
  ([stages spread]
   (if (some #(= t/never (:type %)) stages)
     t/never
     (t/with-assumption
      {:t :fn :arities [{:params [] :rest t/any :ret t/unknown
                        :deferred-call (cond-> {:op :juxt :stages stages} spread (assoc :spread spread))}]}
      (or (some (comp t/assumption :type) stages) (t/assumption (get-in spread [:callback :type])))))))

(defn- spread-juxt-type [ctx prefix inputs tail source]
  (let [{:keys [element lower upper]} (sequence-summary ctx (eff ctx source))]
    (if (or (seq prefix) (pos? lower))
      (let [stages (mapv #(checked-call-target ctx 'juxt %1 %2) prefix inputs)
            spread (when-not (= 0 upper)
                     {:callback (checked-call-target ctx 'juxt tail element) :lower lower :upper upper})]
        (t/with-assumption (juxt-type stages spread) (t/assumption source)))
      t/unknown)))

(defmethod special 'juxt [ctx node head]
  (if-let [functions (seq (args-of node))]
    (juxt-type (mapv #(inferred-call-target ctx head %) functions))
    (do (report! ctx node "TSP2554" "juxt expects at least one function") t/unknown)))

(defmethod special 'some-fn [ctx node head]
  (if-let [functions (seq (args-of node))]
    (let [stages (mapv #(inferred-call-target ctx head %) functions)]
      (if (some #(= t/never (:type %)) stages)
        t/never
        (t/with-assumption
         {:t :fn :arities [{:params [] :rest t/any :ret t/unknown
                           :deferred-call {:op :some-fn :stages stages}}]}
         (some (comp t/assumption :type) stages))))
    (do (report! ctx node "TSP2554" "some-fn expects at least one function")
        t/unknown)))

(defmethod special 'fnil [ctx node head]
  (let [[function & defaults :as args] (args-of node)]
    (if (<= 1 (count defaults) 3)
      (let [target (inferred-call-target ctx head function)
            values (mapv #(infer ctx %) defaults)
            inputs (conj values (:type target))]
        (if (some #{t/never} inputs)
          t/never
          (t/with-assumption
           {:t :fn :arities [{:params (vec (repeat (min 2 (count values)) t/any))
                             :rest t/any :ret t/unknown
                             :deferred-call {:op :fnil :target target :defaults values}}]}
           (some t/assumption inputs))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "fnil expects a function and one to three defaults")
          t/unknown))))

(defmethod special 'comp [ctx node _]
  (let [stages (args-of node)]
    (if (seq stages)
      (or (compose-functions ctx stages) t/unknown)
      comp-identity)))

(defmethod special 'partial [ctx node _]
  (let [[f & args] (args-of node)]
    (cond
      (nil? f) (do (report! ctx node "TSP2554" "partial expects at least one argument") t/unknown)
      (empty? args) (infer ctx f)
      :else (or (partial-function ctx node f args) t/unknown))))

(defn- mapping-source-summary [ctx source]
  (let [members (t/members (:env ctx) source)
        normalized (apply t/union (map #(or (map-entry-sequence %) %) members))]
    (sequence-summary ctx (t/with-assumption normalized (t/assumption source)))))

(defmethod special 'mapcat [ctx node _]
  (let [[f & colls] (args-of node)
        sources (mapv #(eff ctx (infer ctx %)) colls)]
    (cond
      (nil? f) (apply-arity! ctx node "mapcat" ["1+"] 0)
      (empty? colls) (do (infer ctx f) t/unknown)
      (some #{t/never} sources) (do (infer ctx f) t/never)
      (report-invalid-sequence-args! ctx 'mapcat colls sources) (do (infer ctx f) t/unknown)
      :else
      (let [parts (mapv #(mapping-source-summary ctx %) sources)]
        (if (some #(= 0 (:upper %)) parts)
          (do (infer ctx f) (lazy-seq-shape (length/with-bounds (coll-of :seq t/never) 0 0)))
          (let [arguments (mapv :element parts)
                ret (eff ctx (if (core-callback-head ctx f #{'vector})
                               (do (infer ctx f) (constructed-vector ctx arguments))
                               (apply-fn-node ctx f arguments)))
                invalid (unsupported-sequence-member ctx ret)]
            (when invalid
              (report! ctx f "TSP2345" (str "mapcat cannot sequence callback result " (t/show invalid))))
            (lazy-seq-shape (coll-of :seq (if invalid t/unknown (:element (mapping-source-summary ctx ret)))))))))))

(defn- map-lookup-positions [ctx callback sources maximum]
  (when (and maximum (<= 1 maximum 64) (not (callback-node? ctx callback)))
    (let [positions (mapv #(:items (single-member ctx %)) sources)]
      (when (every? some? positions)
        (let [env (:env ctx)
              members (t/members env (quietly ctx callback))]
          (when (or (spread-map-target? members) (every? vector-member? members))
            (let [lookup (infer ctx callback)
                  label (parse/unparse callback)]
              (apply mapv (fn [& inputs]
                            (callable-data-result ctx callback callback label lookup
                                                  (repeat (count inputs) callback) inputs))
                     positions))))))))

(defn- shortest-sequence-bounds [parts]
  [(apply min (map :lower parts))
   (when-let [maxima (seq (keep :upper parts))] (apply min maxima))])

(defn- apply-map-sequences [ctx node label [f & colls] [callback & inputs] contextual?]
  (let [sources (mapv #(eff ctx %) inputs)
        uninvoked (fn [type]
                    (when contextual? (infer ctx f))
                    type)]
    (cond
      (nil? callback) (apply-arity! ctx node label ["1+"] 0)
      (empty? sources) (uninvoked t/unknown)
      (some #{t/never} sources) (uninvoked t/never)
      (report-invalid-sequence-args! ctx 'map colls sources) (uninvoked t/unknown)
      :else
      (let [parts (mapv #(mapping-source-summary ctx %) sources)
            [minimum maximum] (shortest-sequence-bounds parts)
            arguments (mapv :element parts)
            element (cond
                      (= 0 maximum) (uninvoked t/never)
                      (core-callback-head ctx f #{'vector}) (constructed-vector ctx arguments)
                      contextual? (apply-fn-node ctx f arguments)
                      :else (invoke-spread-callback ctx f callback arguments))]
        (t/with-assumption
         (assoc (length/with-bounds (coll-of :seq element) minimum maximum) :jvm-class "clojure.lang.LazySeq")
         (or (some t/assumption sources) (t/assumption element)))))))

(doseq [[head kind] {'map :seq 'mapv :vector 'pmap :seq}]
  (defmethod special head [ctx node _]
    (let [[f & colls] (args-of node)
          sources (mapv #(eff ctx (infer ctx %)) colls)]
      (cond
        (and f (= 'map head) (empty? colls))
        (do (infer ctx f) t/unknown)

        (empty? colls)
        (do (when f (infer ctx f))
            (report! ctx node "TSP2554" (if (= 'map head)
                                         "map expects at least one argument"
                                         (str (name head) " expects a function and at least one collection")))
            t/unknown)

        (some #{t/never} sources)
        (do (infer ctx f) t/never)

        (report-invalid-sequence-args! ctx head colls sources)
        (do (infer ctx f) t/unknown)

        :else
        (let [parts (mapv #(mapping-source-summary ctx %) sources)
              [minimum maximum] (shortest-sequence-bounds parts)
              positions (map-lookup-positions ctx f sources maximum)
              element (cond
                        (= 0 maximum) (do (infer ctx f) t/never)
                        positions (apply t/union positions)
                        :else (apply-fn-node ctx f (mapv :element parts)))]
          (if (and (= :vector kind) (some #{t/never} positions))
            t/never
            (t/with-assumption
             (cond-> (length/with-bounds (coll-of kind element) minimum maximum)
               positions (assoc :items positions)
               (= :vector kind) (assoc :jvm-class "clojure.lang.PersistentVector")
               (= :seq kind) (assoc :jvm-class "clojure.lang.LazySeq"))
             (or (some t/assumption sources) (t/assumption element)))))))))

(defn- apply-indexed-callback
  ([ctx callback element] (apply-indexed-callback ctx callback (t/prim :int) element))
  ([ctx callback index element]
   (case (:op callback)
     ;; A keyword lookup on the integer index returns its default argument.
     :kw (do (infer ctx callback) element)
     (:set :vector) (do (infer ctx callback)
                         (report! ctx callback "TSP2554" (str (parse/unparse callback) " is called with 2 argument(s)"))
                         t/unknown)
     (apply-fn-node ctx callback [index element]))))

(defmethod special 'map-indexed [ctx node _]
  (let [[f coll :as args] (args-of node)]
    (case (count args)
      1 (do (infer ctx f) t/unknown)
      2 (let [source (eff ctx (infer ctx coll))
              invalid (unsupported-sequence-member ctx source)]
          (cond
            (= t/never source) (do (infer ctx f) t/never)
            invalid (do (infer ctx f)
                        (report! ctx coll "TSP2345" (str "map-indexed cannot sequence " (t/show invalid)))
                        t/unknown)
            :else (let [{:keys [lower upper element]} (mapping-source-summary ctx source)
                        result (if (= 0 upper)
                                 (do (infer ctx f) t/never)
                                 (apply-indexed-callback ctx f element))]
                    (t/with-assumption
                     (lazy-seq-shape (length/with-bounds (coll-of :seq result) lower upper))
                     (t/assumption source)))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "map-indexed expects 1 or 2 arguments")
          t/unknown))))

(defmethod special 'medley.core/distinct-by [ctx node head]
  (if (or (get-in ctx [:env :vars head])
          (contains? (get-in ctx [:env :ns-defs 'medley.core]) 'distinct-by))
    ::none
    (let [[key-fn coll :as args] (args-of node)]
      (case (count args)
        1 (do (infer ctx key-fn) t/unknown)
        2 (let [source (eff ctx (infer ctx coll))]
            (cond
              (= t/never source) (do (infer ctx key-fn) t/never)
              (report-invalid-sequence-args! ctx head [coll] [source])
              (do (infer ctx key-fn) t/unknown)
              :else
              (let [members (t/members (:env ctx) source)
                    sequence-type (apply t/union (map #(or (map-entry-sequence %) %) members))
                    {:keys [element lower upper]} (sequence-summary ctx sequence-type)]
                (if (= 0 upper) (infer ctx key-fn) (apply-fn-node ctx key-fn [element]))
                (t/with-assumption
                 (assoc (length/with-bounds (coll-of :seq element) (min 1 lower) upper)
                        :jvm-class "clojure.lang.LazySeq")
                 (t/assumption source)))))
        (do (run! #(infer ctx %) args)
            (report! ctx node "TSP2554" "medley.core/distinct-by expects 1 or 2 arguments")
            t/unknown)))))

(defn- keep-always-emits? [ctx result]
  (let [env (assoc (:env ctx) :strict-nil true)
        result (t/resolve-t env result)]
    (and (not (#{:any :never} (:t result)))
         (= :proved (:status (t/sub-result env result t/some-t))))))

(defn- keep-first-element? [ctx callback element]
  (and (callback-node? ctx callback)
       (probe ctx #(keep-always-emits? % (apply-indexed-callback % callback (t/lit 0) element)))))

(defn- keep-result-type [ctx {:keys [lower upper]} result items]
  (let [env (:env ctx)
        element (t/remove-nil env result)
        nonnil? #(keep-always-emits? ctx %)
        selected (when (and items (every? #(or (= t/nil-t %) (nonnil? %)) items))
                   (into [] (remove #{t/nil-t}) items))
        lo (cond selected (count selected) (= t/never element) 0 (nonnil? result) lower :else 0)
        hi (cond selected (count selected) (= t/never element) 0 :else upper)]
    (cond-> (lazy-seq-shape (length/with-bounds (coll-of :seq element) lo hi))
      selected (assoc :items selected))))

(defn- check-keep [ctx node head indexed?]
  (let [[f coll :as args] (args-of node)]
    (case (count args)
      1 (do (infer ctx f) t/unknown)
      2 (let [source (eff ctx (infer ctx coll))]
          (cond
            (= t/never source) (do (infer ctx f) t/never)
            (report-invalid-sequence-args! ctx head [coll] [source]) (do (infer ctx f) t/unknown)

            :else
            (let [normalized (apply t/union (map #(or (map-entry-sequence %) %) (t/members (:env ctx) source)))
                  {:keys [element upper] :as shape} (sequence-summary ctx normalized)
                  identity? (and (not indexed?) (= 'clojure.core/identity (guard-symbol ctx f))
                                 (empty? (:directives f)) (not (env/tag-node f)))
                  result (cond
                           (= 0 upper) (infer ctx f)
                           identity? (do (infer ctx f) element)
                           indexed? (apply-indexed-callback ctx f element)
                           :else (apply-fn-node ctx f [element]))]
              (if (and (= 0 upper) (= t/never result))
                t/never
                (t/with-assumption (keep-result-type ctx shape (if (= 0 upper) t/nil-t (eff ctx result))
                                                     (when identity? (:items normalized)))
                                   (or (t/assumption source) (t/assumption result)))))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head " expects 1 or 2 arguments"))
          t/unknown))))

(defmethod special 'keep [ctx node _]
  (check-keep ctx node 'keep false))

(defmethod special 'keep-indexed [ctx node _]
  (check-keep ctx node 'keep-indexed true))

(defn- filter-splitter [ctx f]
  (let [env (:env ctx)]
    (if-let [summary (get-in env [:guards (guard-symbol ctx f)])]
      (when (and (empty? (:directives f)) (not (:projections summary)))
        #(guards/apply-summary env summary %))
      (let [descriptor (deferred-callback ctx f)
            node (or (:node descriptor) f)
            captured (if descriptor (callback-scope descriptor) ctx)
            plan (cond
                   (seq (:directives node)) nil
                   (= :sym (:op node))
                   (let [parameter (gensym "guard-value")]
                     (guards/compile-body (guard-compiler ctx) [parameter]
                                          [{:op :list :children [node {:op :sym :val parameter}]}]))
                   (and (inline-callback? captured node)
                        (or (= :fn-lit (:op node)) (not= :sym (:op (second (:children node))))))
                   (let [[branch :as bodies] (fn-bodies node)]
                     (when (and (= 1 (count bodies) (count (:fixed branch))) (not (:rest branch))
                                (= :sym (:op (first (:fixed branch)))))
                       (let [parameter (:val (first (:fixed branch)))]
                         (guards/compile-body (guard-compiler captured)
                                              (cond-> [parameter] (:reader? branch) (conj '%))
                                              (:body branch))))))]
        (when (guards/useful? plan) #(guards/split env plan %))))))

(defn- apply-predicate [ctx f el narrow?]
  (let [before (when *diags* (count @*diags*))
        ret (apply-fn-node ctx f [el])
        split (when (and narrow? (not (:guards-disabled? ctx))
                         (or (nil? before) (= before (count @*diags*))))
                (filter-splitter ctx f))
        [yes no] (if split (split el) [el el])]
    [ret yes no split]))

(doseq [[head kind] {'filter :seq 'remove :seq 'filterv :vector}]
  (defmethod special head [ctx node _]
    (let [[f coll :as args] (args-of node)
          arity (count args)]
      (cond
        (and (= arity 1) (= kind :seq))
        (do (infer ctx f) t/unknown)

        (not= arity 2)
        (do (run! #(infer ctx %) args)
            (report! ctx node "TSP2554" (str head (if (= kind :seq) " expects 1 or 2 arguments" " expects 2 arguments")))
            t/unknown)

        :else
        (let [source (eff ctx (infer ctx coll))]
          (if (= t/never source)
            (do (infer ctx f) t/never)
            (if-let [invalid (unsupported-sequence-member ctx source)]
              (do (infer ctx f)
                  (report! ctx coll "TSP2345" (str head " cannot sequence " (t/show invalid)))
                  t/unknown)
              (let [{:keys [element upper]} (sequence-summary ctx source)
                    selected (if (= 0 upper)
                               (do (infer ctx f) t/never)
                               (let [[_ yes no] (apply-predicate ctx f element true)]
                                 (if (= 'remove head) no yes)))
                    maximum (if (= t/never selected) 0 upper)]
                (t/with-assumption
                 (assoc (length/with-bounds {:t :coll :kind kind :of (dissoc selected :fresh)} 0 maximum)
                        :jvm-class (if (= :vector kind)
                                     "clojure.lang.PersistentVector"
                                     "clojure.lang.LazySeq"))
                 (t/assumption source))))))))))

(defmethod special 'clojure.set/select [ctx node _]
  (let [[f coll :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "select expects two arguments")
          t/unknown)
      (let [source (eff ctx (infer ctx coll))
            env (:env ctx)
            {:keys [element upper]} (sequence-summary ctx source)]
        (cond
          (= t/never source) (do (infer ctx f) t/never)
          (report-invalid-sequence-args! ctx 'select [coll] [source]) (do (infer ctx f) t/unknown)
          (= 0 upper) (if (= t/never (infer ctx f)) t/never source)
          :else
          (let [[ret yes no] (apply-predicate ctx f element true)
                ret (eff ctx ret)
                all? (or (= t/never no) (= t/never (truth-part env ret false)))
                none? (or (= t/never yes) (= t/never (truth-part env ret true)))]
            (t/with-assumption
             (apply t/union
                    (for [member (t/members env source)
                          :let [[lo hi] (sequence-member-bounds member)]]
                      (cond
                        (or (= 0 hi) (= t/never member)) member
                        (= t/never ret) (cond
                                          (pos? lo) t/never
                                          (spread-set-target? [member]) (length/with-bounds (coll-of :set t/never) 0 0)
                                          :else t/unknown)
                        all? member
                        (spread-set-target? [member])
                        (length/with-bounds (coll-of :set (if none? t/never yes)) 0 (if none? 0 hi))
                        :else t/unknown)))
             (or (t/assumption source) (t/assumption ret)))))))))

(defn- sequence-with-kind [ctx source kind reorder-items]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) source)
                :let [element (elem-type ctx member)
                      [lo hi] (if (= t/never element) [0 0] (sequence-member-bounds member))
                      result (length/with-bounds (coll-of kind (if (= 0 hi) t/never element)) lo hi)]]
            (if-let [items (and reorder-items (:items member))]
              (assoc result :items (reorder-items items))
              result)))
   (t/assumption source)))

(defmethod special 'shuffle [ctx node _]
  (let [[arg :as args] (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "shuffle expects one argument") t/unknown)

      (= t/never source) t/never

      :else
      (let [env (:env ctx)
            expected (t/class-type "java.util.Collection")
            bad (some (fn [member]
                        (when (and (not (and (= :prim (:t member)) (= :coll (:name member))))
                                   (not (and (= :coll (:t member)) (nil? (:kind member))))
                                   (= :mismatch (:status (t/sub-result env member expected))))
                          member))
                      (t/members env source))]
        (if bad
          (do (report! ctx arg "TSP2345" (str "shuffle needs a java.util.Collection, got " (t/show bad)))
              t/unknown)
          (sequence-with-kind ctx source :vector nil))))))

(defmethod special 'vec [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "vec expects 1 argument") t/unknown)

      (= t/never source) t/never

      (report-invalid-sequence-args! ctx 'vec args types) t/unknown

      :else (sequence-with-kind ctx source :vector identity))))

(defmethod special 'reverse [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "reverse expects 1 argument") t/unknown)

      (= t/never source) t/never

      :else
      (if-let [invalid (unsupported-sequence-member ctx source)]
        (do (report! ctx (first args) "TSP2345" (str "reverse cannot sequence " (t/show invalid))) t/unknown)
        (sequence-with-kind ctx source :seq (comp vec rseq))))))

(defn- rseq-member [ctx member]
  (let [vector? (vector-member? member)
        tree-map? (= "clojure.lang.PersistentTreeMap" (:jvm-class member))
        tree-set? (= "clojure.lang.PersistentTreeSet" (:jvm-class member))]
    (if (or vector? tree-map? tree-set?)
      (let [source (if tree-map? (or (map-entry-sequence member) member) member)
            sequence (sequence-with-kind ctx source :seq (when vector? (comp vec rseq)))
            [lo hi] (length/bounds sequence)]
        (if (= 0 hi)
          t/nil-t
          (let [nonempty (length/with-bounds sequence (max 1 lo) hi)]
            (cond-> nonempty (zero? lo) (t/union t/nil-t)))))
      (t/union (t/prim :seq) t/nil-t))))

(defmethod special 'rseq [ctx node _]
  (let [[arg :as args] (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "rseq expects one argument") t/unknown)

      (= t/never source) t/never

      :else
      (let [env (:env ctx)
            expected (t/class-type "clojure.lang.Reversible")]
        (assignable! ctx arg source expected)
        (if (= :mismatch (:status (t/sub-result env source expected)))
          t/unknown
          (t/with-assumption (apply t/union (map #(rseq-member ctx %) (t/members env source)))
                             (t/assumption source)))))))

(doseq [[head minimum] {'sort 1 'sort-by 2}]
  (defmethod special head [ctx node _]
    (let [args (args-of node)
          arity (count args)]
      (if-not (<= minimum arity (inc minimum))
        (do (run! #(infer ctx %) args)
            (report! ctx node "TSP2554" (str head " expects " minimum " or " (inc minimum) " arguments"))
            t/unknown)
        (let [key-fn (when (= 'sort-by head) (first args))
              comparator (when (= arity (inc minimum)) (infer ctx (nth args (dec minimum))))
              source-node (peek args)
              source (eff ctx (infer ctx source-node))
              invalid (unsupported-sequence-member ctx source)]
          (cond
            (or (= t/never source) (= t/never comparator))
            (do (when key-fn (infer ctx key-fn)) t/never)

            invalid
            (do (when key-fn (infer ctx key-fn))
                (report! ctx source-node "TSP2345" (str head " cannot sequence " (t/show invalid)))
                t/unknown)

            :else
            (do (when key-fn (apply-fn-node ctx key-fn [(elem-type ctx source)]))
                (sequence-with-kind ctx source :seq nil))))))))

(defn- leading-run-bounds [member {:keys [can-pass? can-fail? split]}]
  (let [[lo hi] (sequence-member-bounds member)]
    (cond
      (not can-pass?) [0 0]
      (not can-fail?) [lo hi]
      (and split (:items member))
      (let [splits (map split (:items member))]
        [(count (take-while #(= t/never (second %)) splits))
         (count (take-while #(not= t/never (first %)) splits))])
      (and split (iterate-seed member))
      (let [[accepted rejected] (split (t/allow-platform-nil (iterate-seed member)))]
        (cond
          (= t/never accepted) [0 0]
          (= t/never rejected) [1 hi]
          :else [0 hi]))
      :else [0 hi])))

(defn- check-while-sequence [ctx node head transducer? transform]
  (let [[f source :as args] (args-of node)]
    (cond
      (and transducer? (= 1 (count args))) (do (infer ctx f) t/unknown)
      (= 2 (count args))
      (let [ty (eff ctx (infer ctx source))]
        (cond
          (= t/never ty) (do (infer ctx f) t/never)
          (report-invalid-sequence-args! ctx head [source] [ty]) (do (infer ctx f) t/unknown)
          :else
          (let [members (map #(or (map-entry-sequence %) %) (t/members (:env ctx) ty))
                normalized (apply t/union members)
                {:keys [element upper]} (sequence-summary ctx normalized)]
            (if (= 0 upper)
              (if (= t/never (infer ctx f)) t/never
                  (t/with-assumption (transform normalized {:can-pass? false :can-fail? false})
                                     (t/assumption ty)))
              (let [[ret yes no split] (apply-predicate ctx f element true)
                    ret (eff ctx ret)
                    can-pass? (and (not= t/never yes) (not= t/never (truth-part (:env ctx) ret true)))
                    can-fail? (and (not= t/never no) (not= t/never (truth-part (:env ctx) ret false)))
                    predicate {:can-pass? can-pass? :can-fail? can-fail? :split split :yes yes}]
                (t/with-assumption (apply t/union (map #(transform % predicate) members))
                                   (or (t/assumption ty) (t/assumption ret))))))))
      :else
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head (if transducer? " expects 1 or 2 arguments" " expects two arguments")))
          t/unknown))))

(defn- take-while-type [member {:keys [yes] :as predicate}]
  (if (= t/never member)
    t/never
    (let [[lo hi] (leading-run-bounds member predicate)
          items (when (and (:items member) (= lo hi) (pos? hi)) (subvec (:items member) 0 (int lo)))
          element (cond (= 0 hi) t/never
                        items (apply t/union items)
                        :else yes)]
      (cond-> (length/with-bounds (coll-of :seq element) lo hi)
        items (assoc :items items)))))

(defn- drop-while-type [ctx member {:keys [can-fail?] :as predicate}]
  (cond
    (= t/never member) t/never
    (not can-fail?) (length/with-bounds (coll-of :seq t/never) 0 0)
    :else
    (let [[skip-min skip-max] (leading-run-bounds member predicate)]
      (if (= skip-min skip-max)
        (sequence-tail ctx member skip-min false)
        (let [[lo hi] (sequence-member-bounds member)
              lower (if skip-max (max 0 (-' lo skip-max)) 0)
              upper (when hi (max 0 (-' hi skip-min)))]
          (length/with-bounds (coll-of :seq (if (= 0 upper) t/never (member-element member)))
                              lower upper))))))

(defmethod special 'take-while [ctx node _]
  (lazy-seq-shape (check-while-sequence ctx node 'take-while true take-while-type)))

(defmethod special 'drop-while [ctx node _]
  (lazy-seq-shape (check-while-sequence ctx node 'drop-while true (partial drop-while-type ctx))))

(defmethod special 'split-with [ctx node _]
  (check-while-sequence
   ctx node 'split-with false
   (fn [member predicate]
     (t/tuple [(lazy-seq-shape (take-while-type member predicate))
               (lazy-seq-shape (drop-while-type ctx member predicate))]))))

(defn- check-collection-callback [ctx node head narrow? finish]
  (let [[f source :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head " expects two arguments"))
          t/unknown)
      (let [ty (eff ctx (infer ctx source))]
        (cond
          (= t/never ty) (do (infer ctx f) t/never)
          (report-invalid-sequence-args! ctx head [source] [ty]) (do (infer ctx f) t/unknown)
          :else
          (let [normalized (apply t/union
                                  (map #(or (map-entry-sequence %) %) (t/members (:env ctx) ty)))
                {:keys [upper element] :as shape} (sequence-summary ctx normalized)]
            (if (= 0 upper)
              (if (= t/never (infer ctx f)) t/never
                  (t/with-assumption (finish (assoc shape :ret t/never)) (t/assumption ty)))
              (let [[ret yes no] (apply-predicate ctx f element narrow?)
                    result (finish (assoc shape :ret (eff ctx ret) :yes yes :no no))]
                (t/with-assumption result (or (t/assumption ty) (t/assumption ret)))))))))))

(defn- some-result [env {:keys [lower ret yes no]}]
  (let [value (if (= t/never yes) t/never (truth-part env ret true))]
    (if (and (pos? lower)
             (or (= t/never no) (= t/never (truth-part env ret false))))
      value
      (t/union value t/nil-t))))

(defmethod special 'some [ctx node _]
  (check-collection-callback ctx node 'some true (partial some-result (:env ctx))))

(defn- every-result [env {:keys [lower ret yes no]}]
  (cond
    (= t/never ret) (if (pos? lower) t/never (t/lit true))
    (or (= t/never no) (= t/never (truth-part env ret false))) (t/lit true)
    (and (pos? lower) (or (= t/never yes) (= t/never (truth-part env ret true)))) (t/lit false)
    :else (t/prim :boolean)))

(defmethod special 'every? [ctx node _]
  (check-collection-callback ctx node 'every? true (partial every-result (:env ctx))))

(defmethod special 'not-every? [ctx node _]
  (check-collection-callback
   ctx node 'not-every? true
   (fn [shape]
     (let [result (every-result (:env ctx) shape)]
       (if (= :lit (:t result)) (t/lit (not (:val result))) result)))))

(defmethod special 'not-any? [ctx node _]
  (let [env (:env ctx)]
    (check-collection-callback
     ctx node 'not-any? true
     (fn [shape]
       (let [found (some-result env shape)]
         (cond
           (= t/never found) t/never
           (= t/nil-t found) (t/lit true)
           (or (#{:unknown :any} (:t found)) (t/nilable? env found)) (t/prim :boolean)
           :else (t/lit false)))))))

(defmethod special 'run! [ctx node _]
  (check-collection-callback
   ctx node 'run! false
   (fn [{:keys [lower ret]}]
     (if (and (pos? lower) (= t/never ret)) t/never t/nil-t))))

(defmethod special 'group-by [ctx node _]
  (check-collection-callback
   ctx node 'group-by false
   (fn [{:keys [element lower upper ret]}]
     (if (= t/never ret)
       (if (pos? lower) t/never empty-map-shape)
       {:t :map-of :k (widen ret)
        :v (length/with-bounds (coll-of :vector element) 1 upper)}))))

(defmethod special 'frequencies [ctx node _]
  (let [[coll :as args] (args-of node)]
    (if (not= 1 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "frequencies expects one argument")
          t/unknown)
      (let [source (eff ctx (infer ctx coll))]
        (if (report-invalid-sequence-args! ctx 'frequencies [coll] [source])
          t/unknown
          (t/with-assumption
           (apply t/union
                  (for [member (t/members (:env ctx) source)
                        :let [member (or (map-entry-sequence member) member)
                              [lo hi] (sequence-member-bounds member)
                              items (:items member)]]
                    (cond
                      (= t/never member) t/never
                      (= 0 hi) empty-map-shape
                      (and items (every? literal-map-key-type? items))
                      (reduce-kv (fn [shape k n] (t/assoc-map-field shape k (t/lit n)))
                                 empty-map-shape (frequencies (map :val items)))
                      :else (length/with-bounds {:t :map-of :k (member-element member) :v (t/prim :int)}
                                               (min 1 lo) hi))))
           (t/assumption source)))))))

(defmethod special 'zipmap [ctx node _]
  (let [args (args-of node)
        [keys values :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "zipmap expects two arguments") t/unknown)

      (some #{t/never} types) t/never
      (report-invalid-sequence-args! ctx 'zipmap args types) t/unknown

      :else
      (let [[key-source value-source] (mapv (fn [source]
                                             (apply t/union
                                                    (map #(or (map-entry-sequence %) %)
                                                         (t/members (:env ctx) source))))
                                           [keys values])
            key-shape (sequence-summary ctx key-source)
            value-shape (sequence-summary ctx value-source)
            key-items (:items key-source)
            value-items (:items value-source)
            limits (keep :upper [key-shape value-shape])
            upper (when (seq limits) (apply min limits))
            lower (min 1 (:lower key-shape) (:lower value-shape))]
        (t/with-assumption
         (cond
           (= 0 upper) empty-map-shape
           (and key-items (every? literal-map-key-type? key-items)
                (or value-items (>= (:lower value-shape) (count key-items))))
           (reduce (fn [shape [key value]] (t/assoc-map-field shape (:val key) (dissoc value :fresh)))
                   empty-map-shape (map vector key-items (or value-items (repeat (:element value-shape)))))
           :else (length/with-bounds {:t :map-of :k (:element key-shape) :v (:element value-shape)}
                                     lower upper))
         (or (t/assumption keys) (t/assumption values)))))))

(defn- literal-collection-count [node]
  (cond
    (#{:vector :set} (:op node)) (count (:children node))
    (and (= :quote (:op node)) (= :list (:op (first (:children node)))))
    (count (:children (first (:children node))))))

(defn- reduced-type? [ty]
  (and (= :class (:t ty)) (= "clojure.lang.Reduced" (:name ty))))

(defn- reduced-payload [ty]
  (get ty :reduced-value t/unknown))

(defmethod special 'reduced [ctx node _]
  (let [types (mapv #(infer ctx %) (args-of node))]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "reduced expects one argument") t/unknown)

      (= t/never (first types)) t/never

      :else (assoc (t/class-type "clojure.lang.Reduced") :reduced-value (dissoc (first types) :fresh)))))

(defn- reducer-var [ctx f]
  (when (and (empty? (:directives f)) (not (env/tag-node f)))
    (guard-symbol ctx f)))

(def ^:private collection-reducer-type
  {:t :fn :arities [{:params [] :rest t/unknown :ret t/unknown}]})

(declare completing-type)

(defn- reduction-function [ctx f calls]
  (let [expected {:t :fn :arities (mapv #(hash-map :params % :ret t/unknown) calls)}
        ty (cond
             (callback-node? ctx f) (infer ctx f expected)
             (= 'completing (builtin-head ctx f)) (record! ctx f (completing-type ctx f calls))
             :else (infer ctx f))
        reducer (when (= :unknown (:t ty))
                  (get '{clojure.core/conj conj clojure.core/into into
                         clojure.core/assoc assoc clojure.core/assoc-in assoc-in
                         clojure.core/concat concat clojure.core/dissoc dissoc}
                       (reducer-var ctx f)))]
    (cond
      (= :ref (:t ty)) (t/resolve-t (:env ctx) ty)
      reducer (with-meta collection-reducer-type {::collection-reducer reducer})
      :else ty)))

(defn- completion-arity [n type node]
  (let [arities (matching-arities type n)
        known (when (and (= 1 (count arities)) (not (:kwargs (first arities)))) (first arities))]
    {:params (if known (vec (take n (concat (:params known) (repeat (:rest known)))))
                       (vec (repeat n t/unknown)))
     :ret (get known :ret t/unknown)
     :deferred-call (if node
                      {:op :completion-stage
                       :target {:type type :label (parse/unparse node)
                                :collection-reducer (::collection-reducer (meta type))}}
                      {:op :unary-identity :operator 'clojure.core/identity})}))

(defn- completing-type [ctx node calls]
  (let [[step finish :as args] (args-of node)]
    (if-not (<= 1 (count args) 2)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "completing expects 1 or 2 arguments")
          t/unknown)
      (let [{completion true reduction false} (group-by #(= 1 (count %)) calls)
            step-type (reduction-function ctx step (vec reduction))
            finish-type (when finish (reduction-function ctx finish (vec completion)))]
        (if (some #{t/never} [step-type finish-type])
          t/never
          (t/with-assumption
           {:t :fn :arities [(completion-arity 0 step-type step)
                             (completion-arity 1 finish-type finish)
                             (completion-arity 2 step-type step)]}
           (or (t/assumption step-type) (t/assumption finish-type))))))))

(defmethod special 'completing [ctx node _]
  (completing-type ctx node []))

(defn- map-conj-domain [ty]
  (case (:t ty)
    :map-of (select-keys ty [:t :k :v])
    :map (or (map-index-domain ty)
             (if (:complete-keys? ty)
               (let [entries (remove (comp #{t/never} val) (concat (:req ty) (:opt ty)))]
                 {:t :map-of :k (apply t/union (map (comp t/lit key) entries))
                  :v (apply t/union (map val entries))})
               {:t :map-of :k t/unknown :v t/unknown}))
    :prim (when (= :map (:name ty)) {:t :map-of :k t/unknown :v t/unknown})
    nil))

(defn- conj-map-input [ctx f operation ty]
  (let [[lo hi] (length/bounds ty)
        vector? (vector-member? ty)]
    (or (map-conj-domain ty)
        (cond
          (or (= :nil (:t ty)) (= (t/lit "") ty))
          {:t :map-of :k t/never :v t/never}
          (and vector? (= lo hi 2))
          (let [[k v] (or (:items ty) (repeat 2 (:of ty)))] {:t :map-of :k k :v v})
          (or (= :lit (:t ty)) (contains? scalar-primitives (:name ty))
              (and vector? (or (> lo 2) (and hi (< hi 2)))))
          (do (report! ctx f "TSP2345" (str operation " cannot add " (t/show ty) " to a map")) t/never)
          :else nil))))

(defn- conj-map-step [ctx f target items & [operation]]
  (let [branches (mapv #(mapv (partial conj-map-input ctx f (or operation "conj")) (t/members (:env ctx) %)) items)
        domains (cons target (remove #{t/never} (mapcat identity branches)))]
    (cond
      (some #(every? #{t/never} %) branches) t/never
      (some nil? domains) t/unknown
      :else {:t :map-of :k (apply t/union (map :k domains)) :v (apply t/union (map :v domains))})))

(defn- conj-reducer-member [ctx f target items]
  (let [kind (or (:kind target) (:name target))
        domain (map-conj-domain target)]
    (cond
      (= t/never target) t/never
      (vector-member? target) (append-to-vectors ctx target [target] (t/tuple items))
      (= :nil (:t target)) (length/with-bounds (coll-of :seq (apply t/union items)) 1 nil)
      (#{:set :seq} kind)
      (length/with-bounds (coll-of kind (apply t/union (elem-type ctx target) items)) 1 nil)
      domain (conj-map-step ctx f domain items)
      (or (= :lit (:t target)) (contains? scalar-primitives (:name target)))
      (do (report! ctx f "TSP2345" (str "conj cannot add elements to " (t/show target))) t/never)
      :else t/unknown)))

(defn- conj-reducer-step [ctx f [target & items]]
  (cond
    (nil? target) (t/tuple [])
    (empty? items) target
    :else (let [items (mapv #(dissoc % :fresh) items)]
            (t/with-assumption
             (apply t/union (map #(conj-reducer-member ctx f % items)
                                 (t/members (:env ctx) (eff ctx target))))
             (or (t/assumption target) (some t/assumption items))))))

(defn- reduction-start [ctx f seed]
  (if (= 'clojure.core/conj (reducer-var ctx f))
    (t/with-assumption (or (map-conj-domain seed) seed) (t/assumption seed))
    seed))

(defn- into-reducer-step [ctx f args]
  (case (count args)
    0 (coll-of :vector t/never)
    1 (first args)
    2 (let [[target source] (mapv #(eff ctx %) args)
            members (t/members (:env ctx) target)]
        (if (every? vector-member? members)
          (checked-vector-into ctx f target members source)
          t/unknown))
    t/unknown))

(defn- assoc-reducer-step [ctx f [target key value :as args]]
  (if (not= 3 (count args))
    (apply-arity! ctx f "assoc" [3] (count args))
    (let [env (:env ctx)
          base (if (seq (finite-map-keys env key))
                 target
                 (t/with-assumption
                  (apply t/union
                         (for [member (t/members env target)]
                           (case (:t member)
                             :nil {:t :map-of :k t/never :v t/never}
                             (:map :prim) (or (map-conj-domain member) member)
                             member)))
                  (t/assumption target)))]
      (assoc-entries ctx base [[[f f] [key value]]]))))

(defn- assoc-in-reducer-step [ctx f [target path value :as args]]
  (if (not= 3 (count args))
    (apply-arity! ctx f "assoc-in" [3] (count args))
    (if-let [invalid (unsupported-sequence-member ctx path)]
      (do (report! ctx f "TSP2345" (str "assoc-in cannot read a path from " (t/show invalid)))
          t/never)
      (if-let [paths (seq (fixed-write-paths ctx f (eff ctx path)))]
        (store-map-path-writes ctx target path f value (prepare-map-path-writes ctx target paths))
        t/unknown))))

(defn- reduction-result [ctx f ty args]
  (case (::collection-reducer (meta ty))
    conj (conj-reducer-step ctx f args)
    into (into-reducer-step ctx f args)
    assoc (assoc-reducer-step ctx f args)
    assoc-in (assoc-in-reducer-step ctx f args)
    concat (let [type (checked-concat ctx (repeat f) args)]
             ;; The lazy sequence exists even if realizing one of its inputs fails.
             (if (= :unknown (:t type)) (lazy-seq-shape (coll-of :seq t/unknown)) type))
    dissoc (dissoc-call ctx f "dissoc" (vec (repeat (count args) f)) args)
    (if (or (= :all (:t ty)) (seq (:arities ty)))
      (eff ctx (apply-type ctx ty args f (parse/unparse f)))
      t/unknown)))

(defn- split-reduced [ctx ret]
  (let [members (t/members (:env ctx) ret)]
    (if (some reduced-type? members)
      (let [{stopped true continuing false} (group-by reduced-type? members)
            assumed (t/assumption ret)]
        [(t/with-assumption (apply t/union continuing) assumed)
         (t/with-assumption (apply t/union (map reduced-payload stopped)) assumed)])
      [ret t/never])))

(defn- reduction-step [ctx f ty args]
  (split-reduced ctx (reduction-result ctx f ty args)))

(defn- join-indexed-map-growth [env type]
  (when (= :union (:t type))
    (let [members (t/members env type)
          indexed (filter #(= :map-of (:t %)) members)
          first-map (first indexed)
          domain (dissoc first-map :v)]
      (when (and (next indexed) (not (:java-map-classes first-map))
                 (not-any? t/assumption indexed)
                 (every? #(= domain (dissoc % :v)) indexed))
        (let [values (vec (take (inc map-path-budget) (mapcat #(t/members env (:v %)) indexed)))]
          (when (and (seq values) (<= (count values) map-path-budget)
                     (every? #(and (= :map (:t %)) (:complete-keys? %)
                                   (not (or (:map-index %) (:record %) (:jvm-class %) (t/assumption %))))
                             values))
            (let [possible (apply merge-with t/union (map #(merge (:req %) (:opt %)) values))
                  ;; A key is required after the join only if every alternative requires it.
                  {required true optional false}
                  (group-by (fn [[k]] (every? #(contains? (:req %) k) values)) possible)
                  entry-shape (assoc empty-map-shape :req (into {} required) :opt (into {} optional))]
              (t/with-assumption
               (apply t/union (assoc first-map :v entry-shape) (remove (set indexed) members))
               (t/assumption type)))))))))

(defn- join-accumulator
  ([ctx acc step] (join-accumulator ctx acc step true))
  ([ctx acc step align-positions?]
   (cond
     (and align-positions? (= :coll (:t acc) (:t step)) (= :vector (:kind acc) (:kind step))
          (:items acc) (:items step) (= (count (:items acc)) (count (:items step)))
          (<= (count (:items acc)) map-path-budget))
     (t/with-assumption
      (t/tuple (mapv (fn [before after]
                       (if (= before after) before
                           (join-accumulator ctx (widen before) (widen after) false)))
                     (:items acc) (:items step)))
      (or (t/assumption acc) (t/assumption step)))

     (and (= :coll (:t acc) (:t step)) (= (:kind acc) (:kind step))
          (= (:list-kind? acc) (:list-kind? step)))
     (update (dissoc acc :items :min-count :max-count :entry-map :iterate-seed) :of t/union (:of step))

     :else
     (let [joined (t/union acc step)]
       (or (widen-vector-growth (:env ctx) joined)
           (join-indexed-map-growth (:env ctx) joined)
           joined)))))

(defn- array-reduction-invariant [ctx seed infer-step]
  (loop [acc seed, iterations 0]
    (let [step (probe ctx #(infer-step % acc))]
      (when-not (= :unknown (:t step))
        ;; Join even nominally equal classes. A later value can lose the
        ;; exact runtime component of a covariant JVM array accumulator.
        (let [joined (join-accumulator ctx acc (widen (dissoc step :fresh)))]
          (cond
            (= acc joined) acc
            (< iterations 7) (recur joined (inc iterations))))))))

(defn- array-reduction-result [ctx index target init body lengths]
  (let [index-sym (:val index)
        target-sym (:val target)
        index-ctx (-> (bind-pattern ctx index (t/lit 0))
                      (assoc-in [:compiler-local-classes index-sym] "long"))
        initial (infer index-ctx init)
        infer-step (fn [c acc]
                     (let [c (bind-pattern c target (dissoc acc :fresh))]
                       (record! c index (get-in c [:locals index-sym]))
                       (record! c target (get-in c [:locals target-sym]))
                       (infer c body)))]
    (cond
      (or (= t/never initial) (= #{0} lengths)) initial

      (and lengths (every? #{0 1} lengths))
      (let [step (infer-step (dissoc index-ctx :recur-target) initial)]
        (when (= :unknown (:t step))
          (unchecked-hof! ctx body "areduce accumulator is not checked" :accumulator))
        (if (contains? lengths 0) (t/union initial step) step))

      :else
      (let [body-ctx (-> index-ctx
                         (update-in [:locals index-sym] widen)
                         (dissoc :recur-target))
            seed (widen (dissoc initial :fresh))
            stable (array-reduction-invariant body-ctx seed infer-step)
            step (infer-step body-ctx (or stable seed))]
        (when (or (nil? stable) (= :unknown (:t step)))
          (unchecked-hof! ctx body "areduce accumulator is not checked" :accumulator))
        (if stable (widen (t/union seed (dissoc step :fresh))) t/unknown)))))

(defmethod special 'areduce [ctx node _]
  (let [[array index target init body :as args] (args-of node)
        source (when array (infer ctx array))
        [bad-binding message] (array-loop-binding-problem index target)]
    (cond
      (not= 5 (count args))
      (do (report! ctx node "TSP2554"
                   "areduce expects an array, an index name, an accumulator name, an initial value and an expression")
          t/unknown)

      bad-binding
      (do (report! ctx bad-binding "TSP2345" (str "areduce " message))
          t/unknown)

      (= t/never source) t/never

      :else
      (let [members (checked-array-members ctx array 'areduce (eff ctx source))
            receivers (remove #(#{:nil :mismatch} (array-argument-status %)) members)]
        (if (seq receivers)
          (t/with-assumption
           (array-reduction-result ctx index target init body (known-array-lengths receivers))
           (t/assumption source))
          t/never)))))

(defn- reduction-accumulator [ctx f seed inputs empty-call?]
  (loop [acc seed iterations 0]
    (let [args (into [acc] inputs)
          calls (cond-> [] empty-call? (conj []) true (conj args))
          step (probe ctx #(first (reduction-step % f (reduction-function % f calls) args)))]
      (cond
        (t/sub-preserving-map-keys? (:env ctx) step acc) acc
        (= :unknown (:t step)) nil
        (= iterations 7) nil
        :else (recur (join-accumulator ctx acc (widen (dissoc step :fresh))) (inc iterations))))))

(defn- iteration-element [ctx seed next-elements step-shape]
  (let [env (:env ctx)]
    (loop [element seed attempts 0]
      (let [step (probe ctx #(next-elements % element))]
        (cond
          (t/sub? env step element) [element true]
          (or (= :unknown (:t step)) (= attempts 7)) [element false]
          :else (recur (t/union element (step-shape (dissoc step :fresh))) (inc attempts)))))))

(defmethod special 'iterate [ctx node _]
  (let [[f seed :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "iterate expects two arguments")
          t/unknown)
      (let [initial (infer ctx seed)]
        (if (= t/never initial)
          (do (infer ctx f) t/never)
          (let [start (widen (dissoc initial :fresh))
                [element stable?] (iteration-element ctx start #(apply-fn-node %1 f [%2] true) widen)
                step (apply-fn-node ctx f [element])]
            (t/with-assumption
             (assoc (length/with-bounds (coll-of :seq (if stable? element t/unknown)) 1 nil)
                    :iterate-seed (dissoc initial :fresh)
                    :jvm-class "clojure.lang.Iterate")
             (or (t/assumption initial) (t/assumption step)))))))))

(defn- tree-callback-result [ctx callback element]
  (if (= :kw (:op callback))
    (let [key (:val callback)]
      (apply-key-lookup ctx callback (str key) key [element]))
    (apply-fn-node ctx callback [element])))

(defn- tree-branches [ctx branch element]
  (let [env (:env ctx)
        truthy? #(not= t/never (truth-part env % true))]
    (if (= :kw (:op branch))
      (let [members (vec (t/members env element))
            branches (filterv #(truthy? (tree-callback-result ctx branch %)) members)]
        (t/with-assumption (if (= members branches) element (apply t/union branches))
                           (t/assumption element)))
      (let [[decision branches] (apply-predicate ctx branch element true)]
        (t/with-assumption (if (truthy? decision) branches t/never)
                           (or (t/assumption element) (t/assumption decision)))))))

(defn- tree-child-elements [ctx branch children element]
  (let [env (:env ctx)
        branches (tree-branches ctx branch element)]
    (if (= t/never branches)
      (do (infer ctx children) branches)
      (let [source (eff ctx (tree-callback-result ctx children branches))]
        (assignable! ctx children source t/seqable-type)
        (t/with-assumption
         (apply t/union
                (for [member (t/members env source)
                      :when (not= :never (:t member))
                      :let [member (or (map-entry-sequence member) member)]
                      :when (not= 0 (second (sequence-member-bounds member)))]
                  (if-let [items (:items member)]
                    (apply t/union items)
                    (spread-element-type ctx member))))
         (or (t/assumption branches) (t/assumption source)))))))

(defmethod special 'tree-seq [ctx node _]
  (let [[branch children root :as args] (args-of node)]
    (if (not= 3 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "tree-seq expects three arguments")
          t/unknown)
      (let [initial (dissoc (infer ctx root) :fresh)]
        (if (= t/never initial)
          (do (infer ctx branch) (infer ctx children) t/never)
          (let [step #(tree-child-elements %1 branch children %2)
                [element stable?] (iteration-element ctx initial step identity)
                child-elements (step ctx element)
                result (if (and stable? (= t/never child-elements))
                         (assoc (t/tuple [initial]) :kind :seq)
                         {:t :coll :kind :seq :of (if stable? element t/unknown) :min-count 1})]
            (t/with-assumption (assoc result :jvm-class "clojure.lang.LazySeq")
                               (or (t/assumption initial) (t/assumption child-elements)))))))))

(defn- map-entry-sequence [member]
  (let [source (or (:entry-map member) member)
        content-entry (java-map-content-entry source)
        java-fields (java-map-entry-fields source)
        row? (= :map (:t source))
        index (:map-index source)]
    (cond
      content-entry
      (apply length/with-bounds {:t :coll :kind :seq :of content-entry} (length/bounds source))

      java-fields
      {:t :coll :kind :seq
       :of (assoc (t/class-type "java.util.Map$Entry") :java-entry-fields java-fields)}

      (or (and row? (or (:complete-keys? source) index)) (= :map-of (:t source)))
      (let [[lo hi] (length/bounds (if (= :map (:t member)) (t/map-length source) member))
            element (if row?
                      (apply t/union
                             (concat (for [[key value] (concat (:req source) (:opt source))
                                           :when (not= t/never value)]
                                       (found-map-entry (t/lit key) value false))
                                     (when (and index (not= 0 (:max-count index)) (not= t/never (:v index)))
                                       [(found-map-entry (:k index) (:v index) false)])))
                      (found-map-entry (:k source) (:v source) false))]
        (length/with-bounds {:t :coll :kind :seq :of element} lo hi)))))

(defn- reduce-over-sequence [ctx f initial collection source]
  (let [members (t/members (:env ctx) source)
        seq-source (t/with-assumption (apply t/union (map #(or (map-entry-sequence %) %) members))
                                      (t/assumption source))
        {:keys [lower upper element]} (sequence-summary ctx seq-source)
        [lower upper] (if-some [n (literal-collection-count collection)] [n n] [lower upper])
        maximum-steps (when upper (- upper (if initial 0 1)))
        may-be-empty? (zero? lower)
        may-be-singleton? (and (<= lower 1) (not= 0 upper))
        step? (or (nil? maximum-steps) (pos? maximum-steps))
        repeat? (or (nil? maximum-steps) (> maximum-steps 1))
        start (reduction-start ctx f (if initial (widen (dissoc initial :fresh)) element))
        empty-call? (and (not initial) may-be-empty?)
        invariant (if repeat? (reduction-accumulator ctx f start [element] empty-call?) start)
        step-args [(or invariant start) element]
        calls (cond-> [] empty-call? (conj []) step? (conj step-args))
        ty (if (seq calls) (reduction-function ctx f calls) (infer ctx f))
        [step stopped] (when step? (reduction-step ctx f ty step-args))
        base (if initial
               (if may-be-empty? initial t/never)
               (t/union (if empty-call? (reduction-result ctx f ty []) t/never)
                        (if may-be-singleton? element t/never)))]
    (when (or (and step? (or (nil? invariant) (= :unknown (:t step)))
                   (or (empty? (:arities ty)) (seq (matching-arities ty 2))))
              (and empty-call? (not (or (= :all (:t ty)) (seq (:arities ty))))))
      (report! ctx f "TSP210-01" "reduce accumulator is not checked"
               :severity (if (:strict (:opts ctx)) :error :warning)
               :reasons #{:accumulator}))
    (t/with-assumption
     (cond
       (not step?) base
       (nil? invariant) t/unknown
       :else (t/union base step stopped))
     (t/assumption source))))

(defmethod special 'reduce [ctx node _]
  (let [[f a b & more :as args] (args-of node)]
    (if (or (< (count args) 2) (seq more))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "reduce expects 2 or 3 arguments")
          t/unknown)
      (let [[init c] (if b [a b] [nil a])
            initial (when init (infer ctx init))
            source (eff ctx (infer ctx c))]
        (cond
          (some #{t/never} [initial source]) (do (infer ctx f) t/never)
          (report-invalid-sequence-args! ctx 'reduce [c] [source]) (do (infer ctx f) t/unknown)
          :else (reduce-over-sequence ctx f initial c source))))))

(defn- reductions-sequence [ctx f initial source]
  (let [env (:env ctx)
        source (apply t/union (map #(or (map-entry-sequence %) %) (t/members env source)))
        {:keys [element lower upper]} (sequence-summary ctx source)
        [seed initial-stop] (split-reduced ctx (or initial element))
        start (reduction-start ctx f (widen (dissoc seed :fresh)))
        max-steps (when upper (max 0 (- upper (if initial 0 1))))
        step? (and (not= t/never seed) (not= 0 max-steps))
        empty-call? (and (not initial) (zero? lower))
        invariant (when step?
                    (if (and max-steps (<= max-steps 1)) start
                        (reduction-accumulator ctx f start [element] empty-call?)))
        step-args [(or invariant start) element]
        calls (cond-> [] empty-call? (conj []) step? (conj step-args))
        ty (if (seq calls) (reduction-function ctx f calls) (infer ctx f))
        empty-value (if empty-call? (reduction-result ctx f ty []) t/never)
        [next-value stopped] (if step? (reduction-step ctx f ty step-args) [t/never t/never])
        complete? (and (= t/never initial-stop) (= t/never stopped)
                       (not= :unknown (:t seed))
                       (or (not step?) (and invariant (not (#{:unknown :any :never} (:t next-value))))))
        value (if (and step? (nil? invariant)) t/unknown
                  (t/union seed initial-stop empty-value next-value stopped))
        lo (if complete? (max 1 (if initial (inc' lower) lower)) 1)
        hi (cond
             (not step?) 1
             (and (= t/never next-value) (not= t/never stopped)) 2
             upper (max 1 (if initial (inc' upper) upper)))]
    (when (and (seq calls) (noncallable-scalar? ty))
      (report! ctx f "TSP2345" (str "reductions expects a callable value, got " (t/show ty))))
    (length/with-bounds (coll-of :seq value) lo hi)))

(defmethod special 'reductions [ctx node _]
  (let [[f a b :as args] (args-of node)]
    (if-not (#{2 3} (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "reductions expects 2 or 3 arguments")
          t/unknown)
      (let [initial (when b (eff ctx (infer ctx a)))
            coll (or b a)
            source (eff ctx (infer ctx coll))]
        (cond
          (some #{t/never} [initial source]) (do (infer ctx f) t/never)
          (and initial (every? reduced-type? (t/members (:env ctx) initial)))
          (do (infer ctx f)
              (length/with-bounds (coll-of :seq (second (split-reduced ctx initial))) 1 1))
          (report-invalid-sequence-args! ctx 'reductions [coll] [source])
          (do (infer ctx f) t/unknown)
          :else
          (t/with-assumption (reductions-sequence ctx f initial source)
                             (or (t/assumption initial) (t/assumption source))))))))

(defn- kv-reduction-input [member]
  (let [opaque {:bounds [0 nil] :key t/unknown :value t/unknown}]
    (case (:t member)
      (:nil :never) {:bounds [0 0]}
      :map-of {:bounds (length/bounds member) :key (:k member) :value (:v member)}
      :map (if (:complete-keys? member)
             (let [entries (concat (:req member) (:opt member))]
               {:bounds [(count (:req member)) (count entries)]
                :key (apply t/union (map (comp t/lit key) entries))
                :value (apply t/union (map val entries))})
             (let [domain (map-index-domain member)]
               {:bounds [(count (:req member)) nil]
                :key (get domain :k t/unknown)
                :value (get domain :v t/unknown)}))
      :coll (if (= :vector (:kind member))
              {:bounds (length/bounds member) :key (t/prim :int) :value (:of member)}
              opaque)
      :class (let [key (java-map-entry-type member 0)
                   value (java-map-value-type member)]
               (cond-> opaque
                 (:java-map-content member) (assoc :bounds (length/bounds member))
                 key (assoc :key key)
                 value (assoc :value value)))
      :prim (cond-> opaque (= :vector (:name member)) (assoc :key (t/prim :int)))
      opaque)))

(defn- kv-rewrite-input [member]
  (let [{:keys [bounds key value]} (kv-reduction-input member)]
    {:source member :bounds bounds
     :key (if (= :map (:t member))
            (let [known (concat (map t/lit (concat (keys (:req member)) (keys (:opt member))))
                                (when-let [index (:map-index member)] [(:k index)]))]
              (if (seq known) (apply t/union known) key))
            key)
     :value (if (= :map (:t member))
              (let [known (concat (vals (:req member)) (vals (:opt member))
                                  (when-let [index (:map-index member)] [(:v index)]))]
                (if (seq known) (apply t/union known) value))
              value)}))

(defn- invalid-kv-source [ctx source]
  (or (unsupported-sequence-member ctx source)
      (some #(when (or (= :string (:name %)) (string? (:val %)) (array-component %)
                       (#{:set :seq} (or (:kind %) (:name %)))) %)
            (t/members (:env ctx) source))))

(defn- check-kv-rewrite [ctx node head axis transform]
  (let [[coll f :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head " expects two arguments"))
          t/unknown)
      (let [source (eff ctx (infer ctx coll))
            bad (invalid-kv-source ctx source)]
        (cond
          (= t/never source) (do (infer ctx f) t/never)
          bad (do (infer ctx f)
                  (report! ctx coll "TSP2345" (str head " cannot reduce keys and values of " (t/show bad)))
                  t/unknown)
          :else
          (let [members (mapv kv-rewrite-input (t/members (:env ctx) source))
                active (remove #(= 0 (second (:bounds %))) members)
                input (apply t/union (map axis active))
                result (if (seq active) (apply-fn-node ctx f [input]) (infer ctx f))]
            (if (and (empty? active) (= t/never result))
              t/never
              (t/with-assumption
               (apply t/union
                      (for [{[lo _] :bounds :as member} members]
                        (cond
                          (not= t/never result) (transform member (dissoc result :fresh))
                          (pos? lo) t/never
                          :else (transform (assoc member :bounds [0 0]) result))))
               (or (t/assumption source) (t/assumption result))))))))))

(defn- rewritten-map-values [{member :source [lo hi] :bounds} result]
  (cond
    (vector-member? member)
    (cond-> (length/with-bounds (coll-of :vector (if (= 0 hi) t/never result)) lo hi)
      (:items member) (assoc :items (mapv (constantly result) (:items member))))
    (= 0 hi) empty-map-shape
    (= :map-of (:t member)) (assoc member :v result)
    (= :map (:t member))
    (cond-> (-> (dissoc member :fresh :record)
                (update :req update-vals (constantly result))
                (update :opt update-vals #(if (= t/never %) % result)))
      (:map-index member) (assoc-in [:map-index :v] result))
    (= (t/prim :map) (t/strip member)) {:t :map-of :k t/unknown :v result}
    :else t/unknown))

(defmethod special 'update-vals [ctx node _]
  (check-kv-rewrite ctx node 'update-vals :value rewritten-map-values))

(defn- rewritten-map-keys [{member :source [lo hi] :bounds value :value} result]
  (let [open? (and (= :map (:t member)) (not (:complete-keys? member)) (not (:map-index member)))]
    (cond
      (= 0 hi) empty-map-shape
      (and (not open?) (literal-map-key-type? result))
      (assoc-in empty-map-shape [(if (pos? lo) :req :opt) (:val result)] value)
      :else (length/with-bounds {:t :map-of :k (if open? t/unknown result) :v (if open? t/unknown value)} (min 1 lo) hi))))

(defmethod special 'update-keys [ctx node _]
  (check-kv-rewrite ctx node 'update-keys :key rewritten-map-keys))

(defn- inversion-key [env type]
  (let [member (t/resolve-t env type)
        key (map-lookup-key member)]
    (when (or (= t/nil-t member) (some? key)) [key])))

(defn- invert-vector-positions [ctx source]
  (when-let [items (when (vector-member? source) (:items source))]
    (when (<= (count items) map-path-budget)
      (let [keys (mapv #(inversion-key (:env ctx) %) items)
            ordered? (= "clojure.lang.PersistentVector" (:jvm-class source))]
        (when (every? some? keys)
          (t/with-assumption
           (reduce-kv (fn [shape index [key]]
                        (let [position (cond-> (t/lit (int index))
                                         (not ordered?) (assoc :fixed-int? true :ambiguous-number-box? true))
                              prior (when-not ordered? (get-in shape [:req key]))]
                          (assoc-in shape [:req key] (if prior (t/union prior position) position))))
                      empty-map-shape keys)
           (some t/assumption items)))))))

(defn- invert-map-fields [ctx source]
  (let [{[lo hi] :bounds key :key value :value} (kv-rewrite-input source)
        open? (and (= :map (:t source)) (not (:complete-keys? source)) (not (:map-index source)))
        vector? (vector-member? source)
        positions (when vector? (invert-vector-positions ctx source))
        fields (concat (:req source) (remove (comp #{t/never} val) (:opt source)))
        pairs (mapv (fn [[k v]] [k (inversion-key (:env ctx) v)]) fields)]
    (cond
      (= :never (:t source)) t/never
      (= 0 hi) empty-map-shape
      positions positions
      (and (:complete-keys? source) (every? (comp some? second) pairs))
      (reduce-kv (fn [shape [v] entries]
                   (let [keys (map first entries)
                         slot (if (some #(contains? (:req source) %) keys) :req :opt)]
                     (assoc-in shape [slot v] (apply t/union (map literal-type keys)))))
                 empty-map-shape (group-by second pairs))
      :else (let [value-type (cond open? t/unknown
                                  vector? (t/fixed-int-range 0 (or hi Integer/MAX_VALUE))
                                  :else key)]
              (length/with-bounds {:t :map-of :k (if open? t/unknown value) :v value-type} (min 1 lo) hi)))))

(defmethod special 'clojure.set/map-invert [ctx node _]
  (let [[coll :as args] (args-of node)]
    (if (not= 1 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "map-invert expects one argument")
          t/unknown)
      (let [source (eff ctx (infer ctx coll))]
        (if-let [bad (invalid-kv-source ctx source)]
          (do (report! ctx coll "TSP2345" (str "map-invert cannot reduce keys and values of " (t/show bad)))
              t/unknown)
          (t/with-assumption
           (apply t/union (map #(invert-map-fields ctx %) (t/members (:env ctx) source)))
           (t/assumption source)))))))

(doseq [[head part] {'keys :key 'vals :value}]
  (defmethod special head [ctx node _]
    (let [args (args-of node)
          [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
      (if (not= 1 (count types))
        (do (report! ctx node "TSP2554" (str head " expects 1 argument")) t/unknown)
        (t/with-assumption
         (apply t/union
                (for [member (t/members (:env ctx) source)]
                  (case (:t member)
                    (:nil :never) member
                    (let [map-shape? (or (= :map-of (:t member)) (:complete-keys? member) (:map-index member))
                          java-map? (and (= :class (:t member))
                                         (t/sub? (:env ctx) member (t/class-type "java.util.Map")))
                          {[lo hi] :bounds :as entries} (when (or (#{:map :map-of} (:t member)) java-map?)
                                                         (kv-reduction-input member))
                          element (if (or map-shape?
                                          (and java-map? (or (:java-map-classes member)
                                                             (some #(not= t/unknown (% entries)) [:key :value]))))
                                    (part entries) t/any)
                          minimum (or lo 0)]
                      (if (= 0 hi)
                        t/nil-t
                        (let [items (length/with-bounds {:t :coll :kind :seq :of element} (max 1 minimum) hi)]
                          (if (zero? minimum) (t/union items t/nil-t) items)))))))
         (t/assumption source))))))

(defn- kv-entry-sequence-input [ctx source]
  (when (and (= :coll (:t source)) (#{:seq :sequential :set} (:kind source)))
    (let [bounds (length/bounds source)
          element (or (:of (map-entry-sequence source)) (:of source))
          members (when element (t/members (:env ctx) element))]
      (cond
        (= 0 (second bounds)) {:bounds bounds}
        (and (seq members) (every? :map-entry? members))
        {:bounds bounds :key (positional-type ctx element 0) :value (positional-type ctx element 1)}))))

(defmethod special 'reduce-kv [ctx node _]
  (let [[f init c :as args] (args-of node)]
    (if (not= 3 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "reduce-kv expects 3 arguments")
          t/unknown)
      (let [initial (infer ctx init)
            ct (eff ctx (infer ctx c))
            members (t/members (:env ctx) ct)
            empty-string? #(and (= :lit (:t %)) (= "" (:val %)))
            invalid (or (unsupported-sequence-member ctx ct)
                        (some #(when (and (not (empty-string? %))
                                          (or (= :string (:name %)) (string? (:val %))))
                                 %)
                              members))
            entries (mapv #(or (kv-entry-sequence-input ctx %)
                               (kv-reduction-input (if (empty-string? %) t/nil-t %)))
                          members)
            active (remove #(= 0 (second (:bounds %))) entries)]
        (cond
          (or (= :never (:t initial)) (= :never (:t ct)))
          (do (infer ctx f) t/never)

          invalid
          (if (= t/never (infer ctx f))
            t/never
            (do (report! ctx c "TSP2345" (str "reduce-kv cannot read key/value entries from " (t/show invalid)))
                t/unknown))

          (empty? active)
          (do (infer ctx f) initial)

          :else
          (let [may-be-empty? (some #(zero? (first (:bounds %))) entries)
                repeat? (some #(let [maximum (second (:bounds %))] (or (nil? maximum) (> maximum 1))) active)
                inputs (mapv (fn [part]
                               (t/with-assumption (apply t/union (map part active)) (t/assumption ct)))
                             [:key :value])
                start (reduction-start ctx f (widen (dissoc initial :fresh)))
                invariant (if repeat? (reduction-accumulator ctx f start inputs false) start)
                step-args (into [(or invariant start)] inputs)
                ty (reduction-function ctx f [step-args])
                [step stopped] (reduction-step ctx f ty step-args)
                result (t/union step stopped)]
            (when (and (or (nil? invariant) (= :unknown (:t step)))
                       (or (empty? (:arities ty)) (seq (matching-arities ty 3))))
              (unchecked-hof! ctx f "reduce-kv accumulator is not checked" :accumulator))
            (cond
              (nil? invariant) t/unknown
              may-be-empty? (t/union initial result)
              :else result)))))))

(defn- append-to-vectors [ctx target vectors source]
  (let [{:keys [lower upper element]} (sequence-summary ctx source)]
    (t/with-assumption
     (if (= 0 upper)
       (dissoc target :fresh)
       (apply t/union
              (for [vector-type vectors
                    :let [[target-min target-max] (length/bounds vector-type)
                          elements (t/union (elem-type ctx vector-type) element)
                          result (length/with-bounds (coll-of :vector elements)
                                                     (+' target-min lower)
                                                     (when (and target-max upper) (+' target-max upper)))]]
                (cond-> result
                  (and (:items vector-type) (:items source))
                  (assoc :items (into (:items vector-type) (:items source)))))))
     (or (t/assumption target) (t/assumption source)))))

(defn- checked-vector-into [ctx at target vectors source]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) source)]
            (cond
              (= t/never member) t/never
              (unsupported-sequence-member ctx member)
              (do (report! ctx at "TSP2345" (str "into cannot sequence " (t/show member))) t/never)
              :else (append-to-vectors ctx target vectors (or (map-entry-sequence member) member)))))
   (or (t/assumption target) (t/assumption source))))

(defn- conj-map-value [ctx node target entry]
  (let [env (:env ctx)
        target (source-record-shape env target)
        [key value] (:items entry)
        key-choice (when (and (= :vector (:kind entry)) (= 2 (count (:items entry))))
                     (lookup-key-choice (t/resolve-t env key)))
        key (first key-choice)]
    (cond
      (some #{t/never} [target entry]) t/never
      (or (= t/nil-t entry) (= (t/lit "") entry)) target
      (and (= :map-of (:t entry)) (= 0 (:max-count entry))) target
      key-choice
      (let [value-node (or (when (= :vector (:op node)) (second (:children node))) node)
            written (if (:record target) (written-key-type ctx key value-node value) value)]
        (assoc-key-type ctx target key written value-node value))
      (and (= :map (:t entry)) (:complete-keys? entry) (empty? (:opt entry)))
      (reduce-kv (fn [shape key value]
                   (let [value-node (field-value-node node key)]
                     (assoc-key-type ctx shape key value value-node value)))
                 target (:req entry))
      (:record target)
      (let [domain (conj-map-input ctx node "conj" entry)]
        (if (= t/never domain)
          t/never
          (assoc-unresolved-key ctx target (get domain :k t/unknown) (get domain :v t/unknown))))
      :else (if-let [domain (map-conj-domain target)]
              (conj-map-step ctx node domain [entry])
              t/unknown))))

(defn- conj-map-values [ctx target nodes types]
  (let [env (:env ctx)]
    (reduce (fn [target [node entry]]
              (if-let [pairs (bounded-combinations [[(t/members env target) (t/members env entry)]])]
                (t/with-assumption
                 (apply t/union (map (fn [[target entry]] (conj-map-value ctx node target entry)) pairs))
                 (or (t/assumption target) (t/assumption entry)))
                t/unknown))
            target (map vector nodes types))))

(defn- into-record-elements [ctx node target element lower]
  (let [env (:env ctx)
        members (t/members env (eff ctx element))
        result (if (next members)
                 (let [domains (remove #{t/never} (map #(conj-map-input ctx node "into" %) members))]
                   (if (seq domains)
                     (do
                       (doseq [domain domains
                               :let [key (some-> (:k domain) lookup-key-choice first)]
                               :when (some? key)]
                         (record-write-value ctx target key (:v domain) node (:v domain)))
                       (assoc-unresolved-key ctx target
                                             (apply t/union (map #(get % :k t/unknown) domains))
                                             (apply t/union (map #(get % :v t/unknown) domains))))
                     t/never))
                 (conj-map-value ctx node target (first members)))]
    (if (zero? lower) (t/union target result) result)))

(defn- conj-present [ctx target members nodes types]
  (let [member (first members)]
    (cond
      (empty? members) t/never
      (every? #(or (#{:map :map-of} (:t %)) (source-record-member? (:env ctx) %)) members)
      (conj-map-values ctx target nodes types)
      (some :map-index members) (t/prim :map)
      (every? vector-member? members)
      (let [items (vec types)]
        (if (some #{t/never} items)
          t/never
          (append-to-vectors ctx target members (t/tuple items))))
      (= :coll (:t member)) (assoc (dissoc (forget-list-kind member) :items :min-count :max-count :entry-map :iterate-seed)
                                   :of (apply t/union (:of member) (map widen types)))
      :else target)))

(defn- conj-input-types [ctx target nodes inputs]
  (cond
    (nil? target) (length/with-bounds (t/tuple []) 0 0)
    (= t/never target) t/never
    (empty? nodes) target
    :else
    (let [env (:env ctx)
          types (map #(dissoc % :fresh) inputs)
          members (t/members env target)
          nil-target? (some #(= :nil (:t %)) members)
          present (remove #(= :nil (:t %)) members)
          result (conj-present ctx (if nil-target? (t/remove-nil env target) target) present nodes types)]
      (if nil-target?
        (t/with-assumption (t/union result (constructed-list ctx (reverse types))) (t/assumption target))
        result))))

(defmethod special 'conj [ctx node _]
  (let [[collection & nodes] (args-of node)
        target (when collection (infer ctx collection))]
    (conj-input-types ctx target nodes (map #(infer ctx %) nodes))))

(defmethod special 'record? [ctx node _]
  (let [[value :as args] (args-of node)
        types (mapv #(infer ctx %) args)]
    (if (= 1 (count args))
      (let [type (first types)
            env (assoc (:env ctx) :strict-nil true)
            strict (assoc ctx :env env)
            outcomes (map #(instance-parts strict "clojure.lang.IRecord" %) (t/members env type))]
        (cond
          (= t/never type) t/never
          (every? (comp nil? second) outcomes) (t/lit true)
          (every? (comp nil? first) outcomes) (t/lit false)
          :else (t/prim :boolean)))
      (do (report! ctx (or value node) "TSP2554" "record? expects one argument")
          t/unknown))))

(defmethod special 'empty [ctx node _]
  (let [[value :as args] (args-of node)
        types (mapv #(infer ctx %) args)]
    (if (= 1 (count args))
      (let [type (first types)
            env (assoc (:env ctx) :strict-nil true)
            members (t/members env type)]
        (if (and (seq members) (every? #(record-member? env %) members))
          (do
            (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP350-04]))
              (report! ctx value "TSP350-04" "empty cannot create a value of this record class"
                       :severity :warning :reasons #{:record-empty}))
            t/never)
          (if (= t/never type) t/never t/unknown)))
      (do (report! ctx node "TSP2554" "empty expects one argument") t/unknown))))

(defn- transducer-element [ctx ty]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) ty)]
            (or (:of (map-entry-sequence member))
                (if (= :map (:t member)) (t/prim :vector) (member-element member)))))
   (t/assumption ty)))

(defn- transducer-output
  ([element upper] (transducer-output element 0 upper))
  ([element lower upper]
   (if (or (= t/never element) (= 0 upper))
     {:element t/never :lower 0 :upper 0}
     {:element element :lower lower :upper upper})))

(defn- transducer-bounds [ctx source]
  (let [bounds (for [member (t/members (:env ctx) source)
                     :let [[lower upper] (case (:t member)
                                           :never [0 0]
                                           :map (length/bounds (t/map-length member))
                                           (sequence-member-bounds member))]]
                 [(if (:platform member) 0 lower) upper])
        upper (when (every? (comp some? second) bounds) (apply max 0 (map second bounds)))]
    [(if (:platform source) 0 (apply min (map first bounds))) upper]))

(defn- transducer-source [ctx node source]
  (let [[lower upper] (transducer-bounds ctx source)]
    (transducer-output (transducer-element ctx source)
                       lower
                       (or upper (list-expression-length ctx node)))))

(defn- literal-transducer-limit [node]
  (let [n (:val node)]
    (when (and (literal-node? node) (number? n))
      (cond
        (not (pos? n)) 0
        (<= n 1) 1
        (integer? n) n))))

(defn- flatten-transducer-output [ctx node message {:keys [lower upper] :or {lower 0}} group]
  (let [group (eff ctx group)]
    (if-let [bad (unsupported-sequence-member ctx group)]
      (do (report! ctx node "TSP2345" (str message (t/show bad)))
          (transducer-output t/unknown nil))
      (let [[group-lower group-upper] (transducer-bounds ctx group)]
        (transducer-output (transducer-element ctx group)
                           (*' lower group-lower)
                           (when (and upper group-upper) (*' upper group-upper)))))))

(defn- predicate-transducer-element [ctx head f input]
  (let [[ret yes no] (apply-predicate ctx f input true)
        truthy? (contains? #{'filter 'take-while} head)]
    (if (= t/never (truth-part (:env ctx) (eff ctx ret) truthy?))
      t/never
      (case head
        (filter take-while) yes
        remove no
        ;; Once dropping ends, later inputs pass without a predicate call.
        drop-while (if (= t/never no) t/never input)))))

(defn- partition-all-transducer-output [ctx head size {:keys [element upper]}]
  (let [amount (infer ctx size)
        value (:val (t/resolve-t (:env ctx) (eff ctx amount)))
        capacity (when (number? value)
                   (try
                     (Math/toIntExact (long value))
                     (catch ArithmeticException _ nil)
                     (catch IllegalArgumentException _ nil)))]
    (assignable! ctx size amount (t/prim :number))
    (cond
      (and (number? value) (or (nil? capacity) (neg? capacity)))
      (do (report! ctx size "TSP2345" (str head " size must convert to a nonnegative Java int"))
          (transducer-output t/never 0))

      (or (= t/never amount) (= t/never element)) (transducer-output t/never 0)

      :else
      (let [positive-capacity (when (and capacity (pos? capacity)) capacity)
            group-upper (if (and positive-capacity upper)
                          (min positive-capacity upper)
                          (or positive-capacity upper))
            groups-upper (cond
                           (nil? capacity) upper
                           (zero? capacity) 1
                           :else (partition-count upper capacity))]
        (transducer-output (length/with-bounds (coll-of :vector element) 1 group-upper)
                           groups-upper)))))

(defn- transducer-head [ctx node]
  (when (empty? (:directives (first (:children node))))
    (when-let [head (builtin-head ctx node)]
      (let [core-var (when (simple-symbol? head) (symbol "clojure.core" (name head)))]
        (when (or (not (env/sequence-shape-vars core-var)) (stable-proof-var? (:env ctx) core-var))
          head)))))

(defn- known-transducer-form? [ctx node]
  (or (local-transducer ctx node)
      (when (and (not (:guards-disabled? ctx)) (empty? (:directives node)) (not (env/tag-node node)))
        (let [head (transducer-head ctx node)
              sym (if (and head (not (namespace head))) (symbol "clojure.core" (name head)) head)
              args (args-of node)]
          (when-not (get-in ctx [:env :var-declarations sym :root-may-change?])
            (case head
              comp (and (seq args) (every? #(known-transducer-form? ctx %) args))
              (distinct dedupe) (empty? args)
              (map map-indexed filter remove take-while drop-while keep keep-indexed mapcat partition-by
                   partition-all partitionv-all interpose random-sample take-nth take drop) (= 1 (count args))
              false))))))

(defn- transducer-construction [ctx node]
  (if (local-transducer ctx node)
    (infer ctx node)
    (let [head (transducer-head ctx node)
          args (args-of node)
          infer-arg (if (= 'comp head) transducer-construction infer)
          types (mapv #(infer-arg ctx %) args)]
      (when (#{'partition-all 'partitionv-all} head)
        (assignable! ctx (first args) (first types) (t/prim :number)))
      (record! ctx node (if (some #{t/never} types) t/never (t/prim :fn))))))

(defn- apply-transducer
  "Infer the emitted element type and its count bounds. Nil denotes an opaque stage."
  [ctx xf {:keys [element lower upper] :or {lower 0} :as input}]
  (let [budget (or (:transducer-alias-budget ctx) (volatile! map-path-budget))
        ctx (assoc ctx :transducer-alias-budget budget)
        [f & more :as args] (args-of xf)
        head (transducer-head ctx xf)
        captured (local-transducer ctx xf)]
    (cond
      captured
      (do (infer ctx xf)
          (if (neg? (vswap! budget dec))
            (do (unchecked-hof! ctx xf "transducer alias expansion budget exhausted" :analysis-budget) nil)
            (let [capture (cond-> (assoc (:ctx captured) :transducer-alias-budget budget
                                        :transducer-consumer (get ctx :transducer-consumer 'into))
                            (:quiet ctx) (assoc :quiet true)
                            (:guards-disabled? ctx) (assoc :guards-disabled? true))]
              (when-not (:quiet ctx) (vreset! (:used? captured) true))
              (apply-transducer capture (:node captured) input))))

      (and (= 'clojure.core/identity (guard-symbol ctx xf))
           (empty? (:directives xf)) (not (env/tag-node xf))
           (not (:guards-disabled? ctx))
           (not (get-in ctx [:env :var-declarations 'clojure.core/identity :root-may-change?])))
      (do (infer ctx xf) input)

      (and (= 'clojure.core/cat (guard-symbol ctx xf))
           (= 'cat (t/core-name (:file ctx) (:val xf)))
           (empty? (:directives xf)) (not (env/tag-node xf)))
      (do (record! ctx xf (t/prim :fn))
          (flatten-transducer-output ctx xf "cat cannot reduce input " input element))

      (= 'comp head)
      (let [out (reduce (fn [current stage]
                          ;; An opaque stage can also change completion. Keep the
                          ;; chain incomplete while still checking following forms.
                          (let [output (apply-transducer ctx stage (or current {:element t/unknown}))]
                            (when current output)))
                        input args)]
        (record! ctx xf (t/prim :fn))
        out)

      (and (#{'distinct 'dedupe} head) (empty? args))
      (do (record! ctx xf (t/prim :fn))
          (assoc input :lower (min 1 lower)))

      (and (= 'medley.core/distinct-by head) f (empty? more)
           (not (contains? (get-in ctx [:env :ns-defs 'medley.core]) 'distinct-by)))
      (do (record! ctx xf (t/prim :fn))
          (if (= t/never element) (infer ctx f) (apply-fn-node ctx f [element]))
          (assoc input :lower (min 1 lower)))

      (and (#{'partition-all 'partitionv-all} head) f (empty? more))
      (let [output (partition-all-transducer-output ctx head f input)]
        (record! ctx xf (t/prim :fn))
        output)

      (and (= 'interpose head) f (empty? more))
      (let [separator (eff ctx (infer ctx f))]
        (record! ctx xf (t/prim :fn))
        (transducer-output (interposed-element element separator upper)
                           (interposed-length upper)))

      (and (= 'random-sample head) f (empty? more))
      (let [p (eff ctx (infer ctx f))]
        (record! ctx xf (t/prim :fn))
        (when (and (not= t/never element)
                   (= :mismatch (:status (t/sub-result (:env ctx) p (t/prim :number)))))
          (assignable! ctx f p (t/prim :number)))
        (case (random-sample-mode ctx p)
          :none (transducer-output t/never 0)
          :all input
          (assoc input :lower 0)))

      (and (= 'take-nth head) f (empty? more))
      (let [amount (eff ctx (infer ctx f))
            raw (:val (t/resolve-t (:env ctx) amount))
            step (when (and (integer? raw) (not (zero? raw))) (abs (bigint raw)))]
        (record! ctx xf (t/prim :fn))
        (when-not (= t/never element)
          (cond
            (and (number? raw) (zero? raw))
            (report! ctx f "TSP2345" "take-nth transducer step cannot be zero")
            (= :mismatch (:status (t/sub-result (:env ctx) amount (t/prim :number))))
            (assignable! ctx f amount (t/prim :number))))
        (transducer-output element (or (partition-count upper step) upper)))

      (and (#{'take 'drop} head) f (empty? more))
      (let [amount (infer ctx f)
            limit (literal-transducer-limit f)
            take? (= 'take head)
            minimum (cond
                      (nil? limit) 0
                      take? (min lower limit)
                      :else (max 0 (-' lower limit)))
            maximum (cond
                      (nil? limit) upper
                      take? (if upper (min upper limit) limit)
                      upper (max 0 (-' upper limit)))]
        (record! ctx xf (t/prim :fn))
        (when-not (= t/never element)
          (assignable! ctx f amount (t/prim :number)))
        (transducer-output element minimum maximum))

      (and (#{'map 'map-indexed 'filter 'remove 'take-while 'drop-while
              'keep 'keep-indexed 'mapcat 'partition-by} head) f (empty? more))
      (let [indexed? (#{'map-indexed 'keep-indexed} head)]
        (record! ctx xf (t/prim :fn))
        (if (= t/never element)
          (let [params (if indexed? [(t/prim :int) element] [element])]
            (if (callback-node? ctx f)
              (infer ctx f {:t :fn :arities [{:params params :ret t/unknown}]})
              (infer ctx f))
            input)
          (let [out (case head
                      (map keep mapcat partition-by) (apply-fn-node ctx f [element])
                      (map-indexed keep-indexed) (apply-indexed-callback ctx f element)
                      (filter remove take-while drop-while)
                      (predicate-transducer-element ctx head f element))
                output (case head
                         (keep keep-indexed) (t/remove-nil (:env ctx) (eff ctx out))
                         partition-by (length/with-bounds (coll-of :vector element) 1 nil)
                         out)
                minimum (case head
                          (map map-indexed) lower
                          keep (if (keep-always-emits? ctx out) lower 0)
                          keep-indexed (cond (keep-always-emits? ctx out) lower
                                             (and (pos? lower) (keep-first-element? ctx f element)) 1
                                             :else 0)
                          0)]
            (if (= 'mapcat head)
              (flatten-transducer-output ctx f "mapcat cannot reduce callback result " input out)
              (transducer-output output minimum upper)))))

      :else
      (do (infer ctx xf)
          (unchecked-hof! ctx xf (str (get ctx :transducer-consumer 'into)
                                     ": transducer input and output types not checked")
                          :unsupported-function)
          nil))))

(defn- transduce-step-plan [ctx f seed {:keys [element lower upper]} init-calls]
  (let [start (reduction-start ctx f (widen (dissoc seed :fresh)))
        repeat? (or (nil? upper) (> upper 1))
        invariant (if repeat? (reduction-accumulator ctx f start [element] (seq init-calls)) start)
        args [(or invariant start) element]
        [step stopped] (probe ctx #(reduction-step % f (reduction-function % f (conj init-calls args)) args))]
    {:args args
     :completion (if invariant (t/union (if (zero? lower) seed t/never) step stopped) t/unknown)}))

(defn- missing-reduction-initializer? [type]
  (let [arities (:arities (call-shape type))
        zero (first (matching-arities type 0))
        deferred (:deferred-call zero)]
    (cond
      (= :completion-stage (:op deferred)) (recur (get-in deferred [:target :type]))
      (seq arities) (nil? zero)
      :else false)))

(defn- transducing-result [ctx f initial output]
  (let [init-calls (if initial [] [[]])
        init-type (when-not initial (probe ctx #(reduction-function % f init-calls)))
        output (when-not (missing-reduction-initializer? init-type) output)
        seed (or initial (probe ctx #(reduction-result % f init-type [])))
        step-plan (when (and output (not= t/never seed) (not= 0 (:upper output)))
                    (transduce-step-plan ctx f seed output init-calls))
        completion (when output (or (:completion step-plan) seed))
        call-completion? (and completion (not= t/never completion))
        calls (cond-> init-calls
                step-plan (conj (:args step-plan))
                call-completion? (conj [completion]))
        reducer (reduction-function ctx f calls)]
    (cond
      (= t/never reducer) t/never
      (noncallable-scalar? reducer)
      (do (report! ctx f "TSP2345" (str "transduce expects a reducing function, got " (t/show reducer)))
          t/unknown)
      :else
      (let [seed (or initial (reduction-result ctx f reducer []))]
        (when (and step-plan (not= t/never seed))
          (reduction-step ctx f reducer (:args step-plan)))
        (cond
          (= t/never seed) t/never
          (nil? completion) t/unknown
          call-completion? (reduction-result ctx f reducer [completion])
          :else t/never)))))

(defmethod special 'transduce [ctx node _]
  (let [[xf f a b :as args] (args-of node)]
    (if-not (<= 3 (count args) 4)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "transduce expects 3 or 4 arguments")
          t/unknown)
      (let [initial (when b (infer ctx a))
            source-node (or b a)
            source (eff ctx (infer ctx source-node))]
        (cond
          (some #{t/never} [initial source]) (do (infer ctx xf) (infer ctx f) t/never)
          (report-invalid-sequence-args! ctx 'transduce [source-node] [source])
          (do (infer ctx xf) (infer ctx f) t/unknown)
          :else (let [input (transducer-source ctx source-node source)
                      output (apply-transducer (assoc ctx :transducer-consumer 'transduce) xf input)]
                  (t/with-assumption (transducing-result ctx f initial output)
                                     (or (t/assumption source) (t/assumption (:element output))))))))))

(defn- into-transformed-map [ctx target {:keys [node element lower]}]
  (if (:record target)
    (into-record-elements ctx node target element lower)
    (let [domain (map-conj-domain target)
          result (conj-map-step ctx node domain [(eff ctx element)] "into")]
      (cond
        (= t/never result) (if (pos? lower) t/never (dissoc target :fresh))
        (and (= :map-of (:t result)) (or (= :map-of (:t target)) (= t/never (:k domain))))
        (t/with-assumption result (or (t/assumption target) (t/assumption element)))
        :else (t/prim :map)))))

(defn- into-transformed [ctx target out & [{:keys [node lower upper] :or {lower 0} :as output}]]
  (if (= t/never out)
    (dissoc target :fresh)
    (let [out (widen (dissoc out :fresh))]
      (apply t/union
             (for [member (t/members (:env ctx) target)
                   :let [m (source-record-shape (:env ctx) member)]]
               (case (:t m)
                 :coll (let [result (update (dissoc (forget-list-kind m) :fresh :items :min-count :max-count :entry-map :iterate-seed)
                                            :of t/union out)]
                         (if output
                           (let [[target-min target-max] (length/bounds m)
                                 minimum (case (:kind m)
                                           :vector (+' target-min lower)
                                           :set (max target-min (min 1 lower))
                                           target-min)]
                             (length/with-bounds result minimum
                                                 (when (and target-max upper) (+' target-max upper))))
                           result))
                 (:map :map-of) (if node (into-transformed-map ctx m output) (t/prim :map))
                 :nil (t/union t/nil-t
                               (cond-> (coll-of :seq out)
                                 output (length/with-bounds 1 upper)))
                 :prim (cond
                         (and node (= :map (:name m))) (into-transformed-map ctx m output)
                         (#{:vector :set :seq :map :coll} (:name m)) m
                         :else t/unknown)
                 :never t/never
                 :any t/any
                 t/unknown))))))

(defn- map-into-member [ctx node target source]
  (cond
    (= t/never source) t/never
    (or (= t/nil-t source) (= (t/lit "") source) (= 0 (:max-count source))) target
    (#{:map :map-of} (:t source)) (conj-map-value ctx node target source)
    (and (#{:seq :vector} (:kind source)) (:items source))
    (let [items (:items source)
          nodes (if (and (= :vector (:op node)) (= (count items) (count (:children node))))
                  (:children node)
                  (repeat node))]
      (conj-map-values ctx target nodes items))
    (= :coll (:t source))
    (let [lower (first (length/bounds source))]
      (if (record-member? (:env ctx) target)
        (into-record-elements ctx node (source-record-shape (:env ctx) target) (:of source) lower)
        (let [result (conj-map-step ctx node (map-conj-domain target) [(:of source)])]
          (if (and (= t/never result) (zero? lower)) target result))))
    (or (and (= :lit (:t source)) (string? (:val source)))
        (unsupported-sequence-member ctx source))
    (do (report! ctx node "TSP2345" (str "into cannot add entries from " (t/show source) " to a map")) t/never)
    :else t/unknown))

(defn- checked-map-into [ctx node target targets source]
  (if-let [pairs (bounded-combinations [[targets (t/members (:env ctx) source)]])]
    (t/with-assumption (apply t/union (map (fn [[to from]] (map-into-member ctx node to from)) pairs))
                       (or (t/assumption target) (t/assumption source)))
    t/unknown))

(defmethod special 'into [ctx node _]
  (let [[to second-arg from :as args] (args-of node)]
    (case (count args)
      0 (coll-of :vector t/never)
      1 (infer ctx to)
      2 (let [target (infer ctx to)
              source (eff ctx (infer ctx second-arg))
              members (t/members (:env ctx) target)]
          (cond (some #{t/never} [target source]) t/never
                (every? vector-member? members) (checked-vector-into ctx second-arg target members source)
                (every? #(or (#{:map :map-of} (:t %)) (source-record-member? (:env ctx) %)) members)
                (checked-map-into ctx second-arg target members source)
                (and (= :vector (:op to)) (empty? (:children to))) (coll-of :vector (elem-type ctx source))
                (and (= :set (:op to)) (empty? (:children to))) (coll-of :set (elem-type ctx source))
                (some #(or (:items %) (length/constrained? %) (:map-index %)) members)
                (into-transformed ctx target (elem-type ctx source))
                :else (dissoc target :fresh)))
      3 (let [target (infer ctx to)
              source (infer ctx from)
              output (some-> (apply-transducer ctx second-arg (transducer-source ctx from (eff ctx source)))
                             (assoc :node second-arg))
              out (get output :element t/unknown)]
          (when-let [bad (unsupported-sequence-member ctx source)]
            (report! ctx from "TSP2345" (str "into cannot reduce " (t/show bad))))
          (if (= t/never source) t/never (into-transformed ctx target out output)))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "into expects zero to three arguments")
          t/unknown))))

(defn- initial-cell-content [ty]
  ;; IObj is an implicit interface of reify, independent of its protocols.
  (if (and (= "clojure.lang.IObj" (:name ty)) (seq (:protocols ty)))
    t/unknown
    (case (:t ty)
      :map (t/prim :map)
      :map-of (dissoc ty :min-count :max-count :fresh)
      :coll (if (and (= :never (:t (:of ty))) (:kind ty))
              (t/prim (:kind ty))
              (dissoc ty :items :min-count :max-count :fresh :entry-map :iterate-seed))
      :union (apply t/union (map initial-cell-content (:types ty)))
      (widen (dissoc ty :fresh :min-count :max-count :array-length :exact-array? :java-boxed-class
                     :java-element-class :java-element-nullness :java-element-upper-bound :java-element-value :java-x509-factory?
                     :java-list-elements :java-list-items :java-empty-collection? :java-random-access-list? :java-factory-list? :java-optional
                     :java-write-non-null-args :java-write-argument-types :java-class-target :java-exception
                     :java-map-classes :java-map-nullness :java-map-covariant-slots :java-map-content
                     :java-entry-fields :java-entry-items :java-element-entry-fields
                     :java-known-args :java-generic-receiver :java-argument-bounds)))))

(defn- cell-contents [ctx node ty kind]
  (let [members (t/members (:env ctx) (eff ctx ty))
        allowed? (if kind #{kind} t/cell-classes)
        cells (filter #(allowed? (:t %)) members)]
    (when (and (seq cells) (every? #(or (= :nil (:t %)) (allowed? (:t %))) members))
      (when (some #(= :nil (:t %)) members)
        (let [[class-name & other-classes] (distinct (map (comp t/cell-classes :t) cells))
              expected (t/class-type (if (seq other-classes) "clojure.lang.IDeref" class-name))]
          (assignable! ctx node ty expected)))
      (vec (distinct (map :of cells))))))

(defn- cell-write! [ctx node actual content kind]
  (binding [t/*strict-shapes* true]
    (let [resolved (t/resolve-t (:env ctx) content)]
      (if (= :unknown (:t resolved))
        (unchecked-hof! ctx node (str (name kind) " content type is not checked")
                        (if (= :volatile kind) :volatile-content :atom-content))
        (assignable! ctx node actual content)))))

(defn- typed-cell [kind actual expected]
  (if (= t/never actual)
    t/never
    (let [nil-seed? (= t/nil-t actual)
          content (or expected (if nil-seed? t/unknown (initial-cell-content actual)))]
      (cond-> {:t kind :of content}
        nil-seed? (vary-meta assoc ::cell-initial-nil true)))))

(defmethod special 'atom [ctx node _]
  (let [[init & options] (args-of node)
        content (:cell-content ctx)
        ctx (dissoc ctx :cell-content)]
    (if init
      (let [ty (infer-with-expected ctx init content)]
        (run! #(infer ctx %) options)
        (when content (cell-write! ctx init ty content :atom))
        (when (odd? (count options))
          (report! ctx node "TSP2554" "atom expects key/value options after its initializer"))
        (typed-cell :atom ty content))
      (do (report! ctx node "TSP2554" "atom expects an initializer") t/unknown))))

(defmethod special 'volatile! [ctx node _]
  (let [[init & extra] (args-of node)
        content (:cell-content ctx)
        ctx (dissoc ctx :cell-content)]
    (if (and init (empty? extra))
      (let [type (infer-with-expected ctx init content)]
        (cond
          (= t/never type) t/never
          content (do (cell-write! ctx init type content :volatile)
                      (typed-cell :volatile type content))
          :else (t/class-type (t/cell-classes :volatile))))
      (second (core-call-result ctx node)))))

(defmethod special 'var-set [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (= 2 (count inputs)) (not= t/never result))
      (peek inputs)
      result)))

(defmethod special 'vreset! [ctx node _]
  (let [[[reference value :as inputs] result] (core-call-result ctx node)
        [target update-node] (args-of node)]
    (if (and (= 2 (count inputs)) (not= t/never result))
      (do (doseq [content (cell-contents (assoc ctx :quiet true) target reference :volatile)]
            (cell-write! ctx update-node value content :volatile))
          value)
      result)))

(defmethod special 'remove-watch [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (= 2 (count inputs)) (not= t/never result))
      (first inputs)
      result)))

(defn- check-deref-target! [ctx target type members timed?]
  (let [^Class reference (if timed? clojure.lang.IBlockingDeref clojure.lang.IDeref)
        future java.util.concurrent.Future
        literal-collection? (and (#{:vector :map :set} (:op target))
                                 (empty? (:directives target))
                                 (not (env/tag-node target)))
        invalid (some (fn [member]
                        (when (or literal-collection?
                                  (and timed? (t/cell-classes (:t member)))
                                  (when-let [^Class cls (known-object-class ctx nil member)]
                                    (and (not (.isAssignableFrom reference cls))
                                         (not (.isAssignableFrom future cls)))))
                          member))
                      members)
        expected (t/union (t/class-type (.getName reference)) (t/class-type (.getName future)))]
    (when invalid
      (assignable! ctx target (if (= :nil (:t invalid)) type invalid) expected))))

(defmethod special 'deref [ctx node _]
  (let [[target & options :as args] (args-of node)
        ty (when target (infer ctx target))
        contents (when ty (cell-contents ctx target ty nil))
        members (when (and ty (not (seq contents))) (t/members (:env ctx) (eff ctx ty)))
        reduced? (and (seq members) (every? reduced-type? members))
        delayed-results (map #(or (:future-result %) (:delay-result %)) members)
        delay? (some #(= "clojure.lang.Delay" (:name %)) members)
        option-types (mapv #(infer ctx %) options)]
    (cond
      (some #{t/never} (cons ty option-types)) t/never
      (and (seq contents) (empty? options))
      (if (and (cell-constructors (builtin-head ctx target)) (::cell-initial-nil (meta ty)))
        t/nil-t
        (apply t/union contents))
      (and reduced? (empty? options))
      (t/with-assumption (apply t/union (map reduced-payload members)) (t/assumption ty))
      (or (not (#{1 3} (count args))) (seq contents) reduced? (and delay? (seq options)))
      (do (report! ctx node "TSP2554" (cond (seq contents) (if (= :atom (:t ty))
                                                           "deref of an atom expects one argument"
                                                           "deref of a mutable cell expects one argument")
                                           reduced? "deref of Reduced expects one argument"
                                           delay? "deref of Delay expects one argument"
                                           :else "deref expects 1 or 3 arguments"))
          t/unknown)
      :else
      (do
        (check-deref-target! ctx target ty members (boolean (seq options)))
        (when-let [timeout (first options)]
          (let [actual (eff ctx (first option-types))
                expected (t/prim :number)]
            (when (= :mismatch (:status (t/sub-result (:env ctx) actual expected)))
              (assignable! ctx timeout actual expected))))
        (if (seq options)
          (if (and (seq delayed-results) (every? some? delayed-results))
            (t/with-assumption (apply t/union (concat delayed-results (rest option-types))) (t/assumption ty))
            t/unknown)
          (refine-unary-result ctx ty t/unknown
                               #(or (:future-result %) (:delay-result %)
                                    (referenced-var-value ctx node %))))))))

(defn- atom-write-contents [ctx target ty values?]
  (or (cell-contents ctx target ty :atom)
      (let [expected (t/class-type (if values? "clojure.lang.IAtom2" "clojure.lang.IAtom"))]
        (when (= :mismatch (:status (t/sub-result (:env ctx) (eff ctx ty) expected)))
          (assignable! ctx target ty expected))
        nil)))

(defn- atom-value-pairs [contents after]
  (apply t/union (for [before (or (seq contents) [t/unknown])]
                   (t/tuple [before (or after before)]))))

(doseq [op '[reset! reset-vals! compare-and-set!]]
  (defmethod special op [ctx node _]
    (let [args (args-of node)
          compare? (= 'compare-and-set! op)
          values? (= 'reset-vals! op)
          arity (if compare? 3 2)
          types (mapv #(infer ctx %) args)]
      (cond
        (not= arity (count args))
        (do (report! ctx node "TSP2554" (str op " expects " arity " arguments")) t/unknown)

        (some #{t/never} types) t/never

        :else
        (let [contents (atom-write-contents ctx (first args) (first types) values?)
              actual (peek types)]
          ;; The old value in compare-and-set! is an identity test. Only the new value is written.
          (doseq [content contents] (cell-write! ctx (last args) actual content :atom))
          (cond compare? (t/prim :boolean)
                values? (atom-value-pairs contents (dissoc actual :fresh))
                (and (seq contents)
                     (every? #(= :unknown (:t (t/resolve-t (:env ctx) %))) contents))
                (dissoc actual :fresh)
                (seq contents) (apply t/union contents)
                :else t/unknown))))))

(doseq [op '[swap! swap-vals!]]
  (defmethod special op [ctx node _]
    (let [[target f & args :as all] (args-of node)
          values? (= 'swap-vals! op)]
      (if-not f
        (do (run! #(infer ctx %) all)
            (report! ctx node "TSP2554" (str op " expects an atom and an update function"))
            t/unknown)
        (let [ty (infer ctx target)
              contents (atom-write-contents ctx target ty values?)
              arg-types (mapv #(infer ctx %) args)]
          (if (seq contents)
            (let [current (apply t/union contents)
                  before (count @*diags*)
                  assoc? (= 'assoc (builtin-head ctx {:op :list :children [f]}))
                  result (if assoc?
                           (if (and (seq args) (even? (count args)))
                             (let [accepted (t/union (t/prim :map) (t/prim :vector) t/nil-t)]
                               (assignable! ctx f current accepted)
                               (assoc-entries ctx current (map vector (partition 2 args) (partition 2 arg-types))))
                             (do (report! ctx f "TSP2554" (str "assoc in " op " expects key/value arguments")) t/never))
                           (apply-fn-node ctx f (into [current] arg-types) true))]
              (if (or (= t/never result) (some #{t/never} arg-types))
                t/never
                (do (when (or (not= :unknown (:t result)) (= before (count @*diags*)))
                      (doseq [content contents] (cell-write! ctx f result content :atom)))
                    (if values? (atom-value-pairs contents nil) current))))
            (do (infer ctx f)
                (cond (or (= t/never ty) (some #{t/never} arg-types)) t/never
                      values? (atom-value-pairs nil nil)
                      :else t/unknown))))))))

(defmethod special 'new [ctx node _]
  (let [[cls & args] (args-of node)]
    (constructor-call ctx node
                      (when (= :sym (:op cls)) (t/resolve-class (:imports (:file ctx)) (:val cls)))
                      args)))

;; ---- defn ----

(defn- check-return! [ctx node actual expected & [implementation]]
  (when-not (or (:generic-failure actual) (#{:unknown :any} (:t expected)))
    (let [env (:env ctx) actual (eff ctx actual)
          result (t/sub-result env actual expected)
          nested-error (when (= :mismatch (:status result))
                         (or (nested-platform-problem ctx "TSP2322" actual expected result)
                             (nested-type-problem ctx "TSP2322" (or (exact-map-mismatch env actual expected result) result))))
          collection-error (when (= :mismatch (:status result)) (collection-problem ctx actual expected))
          emit (fn [problem]
                 (let [[c m extra] (annotate-schema-problem ctx expected problem)
                       message (if implementation (str m " (" implementation ")") m)
                       extra (cond-> extra
                               (and (seq (::return-origins ctx)) (not (:related extra)))
                               (assoc :related (::return-origins ctx)))
                       arguments (mapcat identity extra)]
                   (if-let [owner (when coverage/*state* (coverage/source-key ctx node))]
                     (binding [coverage/*owner* owner] (apply report! ctx node c message arguments))
                     (apply report! ctx node c message arguments))))]
      (when (and coverage/*state* (= :proved (:status result)))
        (coverage/checked! ctx node :return))
      (cond
        (= :proved (:status result)) (run! emit (raw-problems ctx node actual expected))
        nested-error (emit nested-error)
        (seq (fresh-problems ctx actual expected)) (run! emit (fresh-problems ctx actual expected))
        (= :inconclusive (:status result)) (emit (incomplete-problem ctx actual expected result))
        collection-error (let [[code message] collection-error]
                      (emit [(if (= "TSP330-01" code) code "TSP2322") message]))
        (and (t/nilable? env actual) (not (t/nilable? env expected)) (t/sub? env (t/remove-nil env actual) expected))
        (emit ["TSP2322" (str "may return nil, but the signature says " (show-ref ctx expected)
                             (when-let [w (and (= :sym (:op node)) (get-in ctx [:why (:val node)]))]
                               (str ": " w)))])
        :else (if-let [[k opt?] (missing-req ctx actual expected)]
                (emit ["TSP2741" (str "the returned map has no required key " k " of " (t/show expected)
                                     (when opt? " (it is optional in the returned map)"))])
                (emit ["TSP2322" (str "returns " (show-ref ctx actual) ", but the signature says "
                                     (show-ref ctx expected))]))))))

(defn- implementation-plans [ctx bodies contracts coverage]
  (let [runtime (mapv (fn [{:keys [params]}]
                        (let [{:keys [fixed rest]} (env/split-params params)]
                          {:node params :params (vec (repeat (count fixed) t/unknown))
                           :rest (when rest t/unknown)}))
                      bodies)]
    (mapv #(if (:keyword-regex? %)
             (t/keyword-regex-plan (:env ctx) runtime % coverage)
             (t/dispatch-plan runtime % coverage))
          contracts)))

(defn- merge-implementation-contracts [n contracts]
  (when (seq contracts)
    {:params (mapv (fn [i] (apply t/union (map #(nth (:params %) i) contracts))) (range n))
     :kwargs (when (every? :kwargs contracts) (apply t/union (map :kwargs contracts)))
     :tail (apply t/union
                  (for [{:keys [params rest] :as contract} contracts]
                    (if rest
                      (let [tail {:t :coll :kind :seq :of (apply t/union rest (drop n params))
                                  :min-count (max 1 (- (t/arity-minimum contract) n))}]
                        (if (= n (t/arity-minimum contract)) (t/union tail t/nil-t) tail))
                      (if (= n (count params))
                        t/nil-t
                        (assoc (t/tuple (subvec params n)) :kind :seq)))))
     :ret (apply t/union (map :ret contracts))}))

(defn- apply-preconditions [ctx facts]
  (let [env (:env ctx)]
    (reduce (fn [ctx [param type test key]]
              (let [ctx (or (when (or key (seq (get-in ctx [:projections param :path])))
                              (first (narrow ctx test)))
                            ctx)]
                (cond-> ctx
                  (and type (nil? key) (contains? (:locals ctx) param))
                  (update-in [:locals param]
                             (fn [current]
                               (cond
                                 (#{:unknown :any} (:t current)) type
                                 (= t/some-t type) (let [present (t/remove-nil env current)]
                                                     (if (= t/never present) current present))
                                 (t/sub? env current type) current
                                 (t/sub? env type current) type
                                 (and (:int-range current) (:int-range type))
                                 (let [overlap (t/intersect-int-ranges [(:int-range current) (:int-range type)])]
                                   (if (= t/never overlap) current overlap))
                                 :else current))))))
            ctx facts)))

(defn- apply-body-preconditions [ctx facts tests]
  (reduce (fn [ctx test]
            (or (first (narrow ctx test)) ctx))
          (apply-preconditions ctx facts) tests))

(defn- check-body-preconditions [ctx params pre facts tests]
  (when (env/malformed-precondition? pre)
    (report! ctx pre "TSP114-04" ":pre must be a sequence of assertions or nil"))
  (let [level (get-in ctx [:opts :levels 'TSP114-03])]
    (when (and pre (not (:quiet ctx)) (or coverage/*state* (#{:warning :error} level)))
      (let [file (assoc (:file ctx) :locals (set (keys (:locals ctx))))]
        (doseq [test (env/unchecked-preconditions (:env ctx) file params pre tests facts)]
          (coverage/uncovered! ctx test :unchecked-precondition)
          (when (#{:warning :error} level)
            (report! ctx test "TSP114-03" "precondition has no complete static type contract" :severity level))))))
  (loop [condition-ctx ctx, [test & more] tests]
    (when test
      (infer condition-ctx test)
      (recur (or (first (narrow condition-ctx test)) condition-ctx) more)))
  (apply-body-preconditions ctx facts tests))

(defn- declared-precondition-type [env root path]
  (reduce (fn [type key]
            (let [fields (map #(when (= :map (:t %)) (get (:req %) key)) (t/members env type))]
              (if (and (seq fields) (every? some? fields))
                (apply t/union fields)
                (reduced nil))))
          root path))

(defn- contract-origin [{:keys [file pos]} label]
  (when (and file pos) [{:file file :pos pos :message label}]))

(defn- check-declared-preconditions! [ctx v facts]
  (when (and (not (:return-only? v)) (or (#{:sig :fdef} (:source v)) (:sidecar? v)))
    (let [env (assoc (:env ctx) :strict-nil true)
          origin (contract-origin (or (:argument-contract v) (:contract v)) "parameter contract")
          warn-partial? (#{:warning :error} (get-in ctx [:opts :levels 'TSP110-02]))]
      (doseq [[param fact test path] facts
              :let [declared (declared-precondition-type env (get-in ctx [:locals param]) path)
                    subject (str "precondition on " param (when path (str " at " (pr-str path))))]
              :when (and declared fact)]
        (cond
          (env/precondition-conflict? env declared fact)
          (report! ctx test "TSP114-02"
                   (str subject " requires " (t/show fact) ", which cannot accept the declared " (t/show declared))
                   :related origin)

          (and warn-partial? (not= :any (:t (t/resolve-t env declared)))
               (= :equal (:status (contracts/compare-types env fact fact)))
               (= :mismatch (:status (t/contract-sub-result env declared fact))))
          (report! ctx test "TSP110-02"
                   (str subject " may reject inputs admitted by " (t/show declared) ", because it requires " (t/show fact))
                   :severity :warning :related origin))))))

(defn- check-defn-body! [ctx v name params body declared implementation]
  (let [{:keys [env file]} ctx
        {:keys [fixed rest]} (env/split-params params)
        input-origin (contract-origin (when-not (:return-only? v) (or (:argument-contract v) (:contract v)))
                                      "parameter contract")
        body-ctx (reduce (fn [c [i p ty]]
                           (let [sites (or input-origin (get (::env/precondition-origins (meta declared)) i))
                                 bound (dissoc (bind-pattern (assoc c ::expected-origins sites ::declared-hint? (empty? sites)) p ty)
                                               ::expected-origins ::declared-hint?)]
                             (record! ctx p ty)
                             (if (= :sym (:op p)) (update bound :params (fnil conj #{}) (:val p)) bound)))
                         (dissoc ctx :recur-target :load-time? ::binding-stop)
                         (map vector (range) fixed (:params declared)))
        rest-type (when rest
                    (cond
                      (and (:kwargs declared) (= :map (:op rest))) (:kwargs declared)
                      (:tail declared) (:tail declared)
                      (:rest declared) (t/union {:t :coll :kind :seq :of (:rest declared)} t/nil-t)
                      :else t/unknown))
        body-ctx (if rest (bind-pattern body-ctx rest rest-type) body-ctx)
        {ret-tag :tag ret-hint :type} (env/return-hint file name params)
        expected (:ret declared)]
    (when ret-hint
      (check-resolved-hint! (assoc ctx ::expected-origins (contract-origin (:contract v) "result contract")
                                  ::declared-hint? (and (= :hints (:source v)) (not (:sidecar? v))))
                            ret-tag ret-hint expected "signature" :return))
    (let [{:keys [forms pre tests]} (env/function-conditions params body)
          facts (when (seq tests)
                  (seq (env/pre-facts env (assoc file :locals (set (keys (:locals ctx)))) params body)))
          _ (check-declared-preconditions! body-ctx v facts)
          body-ctx (assoc (check-body-preconditions body-ctx params pre facts tests)
                          :recur-target {:arity (+ (count fixed) (if rest 1 0))})
          actual (infer-bound-body body-ctx forms expected)]
      (when-let [result (last forms)]
        (if (and (= :hints (:source v)) ret-hint (possible-java-downcast? body-ctx actual expected))
          (let [[code message details] (incomplete-problem body-ctx actual expected {:reasons #{:java-downcast}})]
            (apply report! body-ctx result code message (mapcat identity details)))
          (check-return! body-ctx result actual expected implementation))))))

(defn- check-overloaded-body! [ctx v name params body contracts]
  (let [all-types *types*
        observations (when all-types (atom []))
        fixed (count (:fixed (env/split-params params)))]
    (binding [*types* observations]
      (doseq [contract contracts]
        (check-defn-body! ctx v name params body (merge-implementation-contracts fixed [contract])
                          (str "overload " (t/show {:t :fn :arities [contract]})))))
    (when all-types
      (let [site (juxt :file :pos)
            grouped (group-by site @observations)]
        (swap! all-types into
               (for [id (distinct (map site @observations))
                     :let [entries (get grouped id)
                           contexts (distinct (map :context entries))]]
                 (cond-> (assoc (first entries) :type (apply t/union (map :type entries)))
                   (next contexts) (dissoc :context))))))))

(defn- check-defn [ctx node]
  (let [file (:file ctx) env (:env ctx)
        parts (env/defn-parts node)
        nm (:name parts)
        sym (symbol (str (:ns file)) (str (:val nm)))
        conditional (conditional-function ctx node)
        ctx (cond-> ctx conditional (update :initialized-vars (fnil conj #{}) sym))
        v (or conditional (get-in env [:vars sym]))
        v (or (:prior-defn v) v)
        ftype (if (= :all (:t (:type v))) (solver/open-rigid (:type v)) (:type v))
        bodies (:arities parts)
        plans (when (and (or (#{:fdef :sig} (:source v)) (:sidecar? v) (:extern-implementation? v))
                         (not (:return-only? v))
                         (or (some :keyword-regex? (:arities ftype))
                             (not-any? #(= :map (:op (:rest (env/split-params (:params %))))) bodies)))
                (implementation-plans ctx bodies (:arities ftype) :total))
        body-contracts (group-by (comp :node first) (mapcat identity plans))]
    (check-tag-resolution! ctx nm :return)
    (when-let [tn (env/tag-node nm)]
      (when (env/primitive-tag? tn)
        (report! ctx tn "TSP7021"
                 (str "a hint on the name is not a return type: write (defn " (:val nm) " ^" (:val tn) " [...] ...)"))))
    (when (and (:strict (:opts ctx)) (not (:private? parts))
               (or (= :hints (:source v)) (:return-only? v))
               (some (fn [a] (or (= :unknown (:t (:ret a))) (some #(= :unknown (:t %)) (:params a))
                                 (and (::strict-scope (:opts ctx)) (= :unknown (:t (:rest a)))))) (:arities ftype)))
      (report! ctx nm "TSP7010" (str "public function " (:val nm) " has no signature: add s/fdef, {:t/sig '[...]} or type hints")))
    (when (some nil? plans)
      (report! ctx nm "TSP2790" (str "implementation of " (:val nm) " does not accept every arity in " (t/show ftype))))
    (doseq [{:keys [params body]} bodies
            :let [{:keys [fixed rest]} (env/split-params params)
                  contracts (distinct (map second (get body-contracts params)))
                  _ (binding-syntax! ctx params true)
                  declared (if plans
                             (merge-implementation-contracts (count fixed) contracts)
                             (or (first (filter #(and (= (count fixed) (count (:params %)))
                                                    (= (boolean rest) (boolean (or (:rest %) (:kwargs %)))))
                                              (:arities ftype)))
                                 (first (filter #(= (count fixed) (count (:params %))) (:arities ftype)))))]]
      (check-primitive-arity! ctx params fixed rest)
      (check-tag-resolution! ctx params :return)
      (cond
        (nil? declared)
        (report! ctx params "TSP2790" (str "the signature of " (:val nm) " has no arity with " (count fixed) " parameter(s)"))
        (<= 2 (count contracts) 8)
        (check-overloaded-body! ctx v nm params body contracts)
        :else
        (do (when (> (count contracts) 8)
              (overload-gap! ctx params :overload-budget "the implementation has more than eight overloads to check"))
            (check-defn-body! ctx v nm params body declared nil))))
    t/unknown))

(defmethod special 'defn [ctx node _] (check-defn ctx node))
(defmethod special 'defn- [ctx node _] (check-defn ctx node))

(defn- qualified-var [file sym]
  (let [resolved (env/resolve-sym file sym)]
    (if (qualified-symbol? resolved) resolved (symbol (str (:ns file)) (name resolved)))))

(defn- dispatch-leaf-class [leaf]
  (let [primitive (if (= :lit (:t leaf)) (:name (t/lit-prim (:val leaf))) (:name leaf))]
    (cond
      (= :class (:t leaf)) (t/load-class (:name leaf))
      (and (#{:prim :lit} (:t leaf)) (#{:string :boolean :keyword :symbol :uuid} primitive))
      (t/load-class (t/prim->class primitive)))))

(defn- disjoint-dispatch-classes? [^Class a ^Class b]
  (and (not (.isAssignableFrom a b)) (not (.isAssignableFrom b a))
       ;; Arrays of different interface types can have a common subtype.
       (not (or (.isArray a) (.isArray b)))
       (or (and (not (.isInterface a)) (not (.isInterface b)))
           (java.lang.reflect.Modifier/isFinal (.getModifiers a))
           (java.lang.reflect.Modifier/isFinal (.getModifiers b)))))

(defn- class-dispatch-filter [ctx dispatch]
  (if (and (= :nil (:op dispatch)) (literal-node? dispatch))
    (fn [leaf]
      (let [nil-type (nil-part (:env ctx) leaf)]
        (when-not (= t/never nil-type) nil-type)))
    (when-let [class-name (class-symbol-name ctx dispatch)]
      (when-let [^Class target (t/load-class class-name)]
        (when-not (.isPrimitive target)
          (fn [leaf]
            (let [receiver (dispatch-leaf-class leaf)]
              (when-not (and receiver (disjoint-dispatch-classes? target receiver))
                (first (instance-parts ctx class-name leaf))))))))))

(defn- dispatch-argument-types [ctx types {:keys [arity index path default kind]} dispatch]
  (let [class? (= :class kind)
        literal-kind (case (:op dispatch)
                       :str string?
                       :kw (when (simple-keyword? (:val dispatch)) keyword?)
                       nil)
        narrow (when (and (= arity (count types)) (not= default (:val dispatch)))
                 (if class?
                   (class-dispatch-filter ctx dispatch)
                   (when (and literal-kind (literal-node? dispatch))
                     #(when (= (:val dispatch) (:val %)) %))))]
    (if narrow
      (let [original (nth types index)
            alternatives (path-alternatives ctx original path class?)
            exact-leaf? (fn [[leaf]] (and (= :lit (:t leaf)) (literal-kind (:val leaf))))]
        (if (and (seq alternatives) (or class? (every? exact-leaf? alternatives)))
          (when-let [matches (seq (keep (fn [[leaf rebuild]] (some-> (narrow leaf) rebuild)) alternatives))]
            (assoc types index (t/with-assumption (apply t/union matches) (t/assumption original))))
          types))
      types)))

(defn- finite-multimethod-inputs [env signature {:keys [arity index path kind]}]
  (when (and (not= :class kind) (seq (:arities signature)))
    (let [ctx {:env (assoc env :strict-nil true)}
          choices (map (fn [{:keys [params rest kwargs]}]
                         (when (and (nil? rest) (nil? kwargs) (= arity (count params)) (< index arity))
                           (when-let [paths (seq (path-alternatives ctx (nth params index) path))]
                             (let [leaves (map first paths)]
                               (when (every? #(and (= :lit (:t %))
                                                   (or (string? (:val %)) (simple-keyword? (:val %))))
                                             leaves)
                                 (map :val leaves))))))
                       (:arities signature))]
      (when (every? some? choices)
        (let [keys (into #{} cat choices)]
          (when (<= 1 (count keys) 64) keys))))))

(defn- multimethod-snapshot-issue! [opts site code reason message related]
  (let [ctx {:opts opts :file {:file (:file site)}}]
    (coverage/uncovered! ctx site reason)
    (when (#{:warning :error} (get-in opts [:levels (symbol code)]))
      (report! ctx site code message :severity :warning :reasons #{reason} :related related))))

(defn- check-multimethod-snapshots! [env opts]
  (when (or coverage/*state*
            (some #(#{:warning :error} (get-in opts [:levels %])) '[TSP440-01 TSP440-02 TSP440-04]))
    (let [position (juxt :file (comp :row :pos) (comp :col :pos))
          registrations (:multimethod-registrations env)]
      (doseq [[sym declarations] (sort-by key (:multimethod-declarations env))
              :let [[declaration & others] (sort-by position declarations)
                    selector (get-in env [:multimethod-dispatches sym])
                    methods (sort-by position (get registrations sym))
                    [literal computed] ((juxt filter remove) #(contains? % :dispatch) methods)
                    by-value (group-by :dispatch literal)
                    contract (get-in env [:vars sym])]]
        (doseq [method computed]
          (multimethod-snapshot-issue! opts method "TSP440-04" :computed-multimethod-key
                                     (str "the dispatch value of a method of " sym " is computed") []))
        (doseq [[k entries] (sort-by (comp pr-str key) by-value)
                :let [per-file (map last (partition-by :file entries))
                      [first-entry & conflicts] per-file]
                conflict conflicts]
          (multimethod-snapshot-issue! opts conflict "TSP440-02" :duplicate-multimethod-key
                                     (str "multiple files register " (pr-str k) " for " sym)
                                     (contract-origin first-entry "other method registration")))
        (if-not selector
          (multimethod-snapshot-issue! opts declaration "TSP440-04"
                                     (cond (seq others) :redeclared-multimethod
                                           (:reason declaration) (:reason declaration)
                                           :else :changed-multimethod-root)
                                     (str "the selected sources do not establish a dispatch projection for " sym)
                                     (vec (mapcat #(contract-origin % "other multimethod declaration") others)))
          (when (and (empty? computed) (not (contains? by-value (:default selector))))
            (if-let [keys (finite-multimethod-inputs env (:type contract) selector)]
              (let [missing (sort-by pr-str (remove #(contains? by-value %) keys))]
                (when (seq missing)
                  (multimethod-snapshot-issue! opts declaration "TSP440-01" :missing-multimethod-keys
                                             (str "the selected sources have no exact method or default for "
                                                  (str/join ", " (map pr-str missing)) " in " sym)
                                             (contract-origin (or (:contract contract) contract) "input contract"))))
              (multimethod-snapshot-issue! opts declaration "TSP440-04" :unproved-multimethod-domain
                                         (str "the dispatch domain of " sym " is not a supported finite set") []))))))))

(defmethod special 'defmethod [ctx node _]
  (let [{:keys [target dispatch local-name arities]} (env/defmethod-parts node)
        {:keys [env file]} ctx
        sym (when (and (= :sym (:op target)) (not (contains? (:locals ctx) (:val target))))
              (qualified-var file (:val target)))
        shared (get-in env [:vars sym])
        {contracts :arities return-only :ret} (when (or (#{:fdef :extern} (:source shared)) (:sidecar? shared))
                                               (:type shared))
        selector (get-in env [:multimethod-dispatches sym])
        plans (implementation-plans ctx arities contracts :partial)
        by-params (group-by (comp :node first) (mapcat identity plans))
        description (when (or contracts return-only)
                      (str "defmethod " sym " " (parse/unparse dispatch) ", "
                           (cond (:sidecar? shared) "sidecar" (= :extern (:source shared)) "extern" :else "s/fdef")))
        malli-return (::macros/malli-method-return-type node)
        ctx (cond-> (dissoc ctx :recur-target :load-time?)
              local-name (bind (:val local-name) t/unknown))]
    (when sym (record-var-use! ctx sym target :implementation))
    (doseq [{:keys [params body]} arities
            :let [{:keys [fixed rest]} (env/split-params params)
                  choices (map second (get by-params params))
                  choices (if (and selector (not= :class (:kind selector)) (nil? rest) (next choices))
                            (or (seq (filter #(dispatch-argument-types ctx (:params %) selector dispatch) choices))
                                choices)
                            choices)
                  expected (or (when return-only {:ret return-only})
                               (merge-implementation-contracts (count fixed) choices))
                  types (mapv (fn [param shared-type]
                                (if (and shared-type (not (#{:unknown :any} (:t shared-type))))
                                  shared-type
                                  (or (:declared-parameter-type param) shared-type (env/pattern-type env file param))))
                              fixed (concat (:params expected) (repeat nil)))
                  types (if (and selector (nil? rest)
                                 (or (:params expected) (= :class (:kind selector))))
                          (or (dispatch-argument-types ctx types selector dispatch) types)
                          types)
                  method-ctx (reduce (fn [c [param type]]
                                       (when (or expected (:declared-parameter-type param)) (record! c param type))
                                       (bind-pattern c param type))
                                     ctx (map vector fixed types))
                  method-ctx (if rest
                               (bind-pattern method-ctx rest
                                             (if (= :map (:op rest))
                                               (or (:kwargs expected) (env/pattern-type env file rest))
                                               (or (:tail expected)
                                                   (t/union t/nil-t (assoc (coll-of :seq t/unknown) :min-count 1)))))
                               method-ctx)
                  actual (infer-body method-ctx body)
                  position (or (last body) params)]]
      (when expected
        (check-return! (assoc method-ctx ::return-origins
                              (contract-origin (or (:contract shared) shared) "multimethod contract"))
                       position actual (:ret expected) description))
      (when (and malli-return
                 (or (nil? (:ret expected))
                     (not= (t/resolve-t env (:ret expected)) (t/resolve-t env malli-return))))
        (check-return! method-ctx position actual malli-return
                       (str "defmethod " sym " " (parse/unparse dispatch) ", Malli"))))
    t/unknown))

(defn- method-groups [forms target-ops]
  (reduce (fn [groups form]
            (cond
              (target-ops (:op form)) (conj groups [form []])
              (and (= :list (:op form)) (seq groups)) (update-in groups [(dec (count groups)) 1] conj form)
              :else groups))
          [] forms))

(defn- protocol-diagnostic! [ctx at code message & [extra]]
  (apply report! ctx at code message :severity (if (:strict (:opts ctx)) :error :warning) (mapcat identity extra)))

(defn- unchecked-protocol! [ctx node reason message]
  (coverage/uncovered! ctx node reason)
  (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP430-03]))
    (protocol-diagnostic! ctx node "TSP430-03" message {:reasons #{reason}})))

(defn- implementation-parts [form]
  (env/defn-parts (update form :children #(into [{:op :sym :val 'defn}] %))))

(defn- incompatible-java-primitive-result [ctx node expected]
  (when (and (t/primitives expected) (empty? (:directives node)) (not (env/tag-node node)))
    (let [literal (:val node)
          actual (cond
                   (and (= :num (:op node)) (instance? Long literal)) "long"
                   (and (= :num (:op node)) (instance? Double literal)) "double"
                   :else (some-> (compiler-primitive-operand ctx node) .getName))]
      ;; Clojure's method compiler permits conversion within these two pairs.
      (when (and actual (not= expected actual)
                 (not (contains? #{#{"int" "long"} #{"double" "float"}} (hash-set expected actual))))
        actual))))

(defn- check-protocol-body [ctx method fixed body params expected receiver]
  (let [types (or (:params expected) (mapv #(env/pattern-type (:env ctx) (:file ctx) %) fixed))
        types (if receiver (assoc types 0 receiver) types)
        compiler-classes (concat (:compiler-params expected) (repeat nil))
        method-ctx (reduce (fn [c [p ty class-name]]
                             (record! c p ty)
                             (cond
                               (and (= ::generated-class class-name) (= :sym (:op p)))
                               (bind c (:val p) ty :hinted true)
                               (and class-name (= :sym (:op p)) (not= "java.lang.Object" class-name))
                               (bind c (:val p) ty :compiler-class class-name :hinted (not (t/primitives class-name)))
                               :else (bind-pattern c p ty)))
                           (dissoc ctx :recur-target :load-time? ::return-origins) (map vector fixed types compiler-classes))
        actual (infer-body method-ctx body)
        result-node (or (last body) params method)]
    (when expected
      (if-let [primitive (incompatible-java-primitive-result method-ctx result-node (:java-return expected))]
        (report! method-ctx result-node "TSP2322"
                 (str "primitive result " primitive " cannot implement return type " (:java-return expected)
                      " (" (:implementation expected) ")"))
        (check-return! (assoc method-ctx ::return-origins (::return-origins ctx))
                       result-node actual (:ret expected) (:implementation expected))))))

(defn- associated-method-arity [ctx entry arity form-kind]
  (when (and (:associated-method? entry) (#{:record :deftype} form-kind))
    (let [env (:env ctx)
          type (:type entry)
          class (:enclosing-source-class ctx)
          receiver (when class (t/class-type class))
          {:keys [id bound]} (first (:binders type))]
      (when (and receiver (= :proved (:status (t/contract-sub-result env receiver bound))))
        (when-let [clause (t/dispatch-arity (get-in type [:body :arities]) arity)]
          (t/resolve-dependent-types env (-> clause
                                             (update :params #(mapv (fn [type] (solver/substitute type {id receiver})) %))
                                             (update :ret solver/substitute {id receiver}))))))))

(defn- check-protocol-group [ctx protocol methods receiver form-kind]
  (let [full (qualified-var (:file ctx) (:val protocol))
        declared (get-in ctx [:env :protocols full])]
    (when declared
      (let [covered (volatile! #{})]
        (doseq [form methods
                :let [{method :name arities :arities} (implementation-parts form)
                      method-name (when (= :sym (:op method))
                                    ;; extend-type and extend-protocol key the method by its name.
                                    (if (#{:reify :record :deftype} form-kind) (:val method) (symbol (name (:val method)))))
                      {:keys [var] allowed :arities :as declaration} (get declared method-name)
                      origin (contract-origin declaration "protocol method declaration")]]
          (if-not (and var (seq arities))
            (report! ctx (or method form) "TSP430-01"
                     (str "invalid method " (parse/unparse method) " for protocol " full))
            (do
              (record-var-use! ctx var method :implementation)
              (doseq [{:keys [params body]} arities
                      :let [{:keys [fixed rest]} (env/split-params params)
                            n (count fixed)
                            method-arity [method-name n]
                            entry (get-in ctx [:env :vars var])
                            contracts (:contract-arities entry)
                            contract (or (associated-method-arity ctx entry n form-kind)
                                         (merge-implementation-contracts n (filter #(= n (count (:params %))) contracts)))]]
                (cond
                  (or rest (not (contains? allowed n)))
                  (report! ctx params "TSP430-01" (str var " has no fixed arity " n " in " full) :related origin)

                  (contains? @covered method-arity)
                  (report! ctx params "TSP430-01" (str "duplicate implementation of " var " with arity " n) :related origin)

                  :else
                  (do (vswap! covered conj method-arity)
                      (when-not contract
                        (let [associated? (:associated-method? entry)]
                          (coverage/uncovered! ctx method (if associated? :missing-associated-contract :missing-protocol-contract))
                          (protocol-diagnostic! ctx method "TSP430-03"
                                                (str var (if associated? " has no associated contract for this receiver at arity "
                                                             " has no s/fdef for arity ") n)
                                                {:related origin})))
                      (check-protocol-body
                       (assoc ctx ::return-origins (contract-origin (get-in ctx [:env :vars var :contract]) "method contract"))
                       method fixed body params contract receiver)))))))
        (when-not (#{:extend-protocol :extend} form-kind)
          (doseq [[method {:keys [var arities] :as declaration}] (sort-by key declared)
                  n arities :when (not (contains? @covered [method n]))]
            (coverage/uncovered! ctx protocol :missing-protocol-method)
            (protocol-diagnostic! ctx protocol "TSP430-02" (str "missing implementation of " var " with arity " n)
                                  {:related (contract-origin declaration "protocol method declaration")})))))))

(defmethod special 'proxy [ctx node _]
  (let [[_ arguments] (args-of node)
        [parent & interfaces] (proxy-parents ctx node)
        ^Class class (some-> parent t/load-class)
        final-parent? (and class (Modifier/isFinal (.getModifiers class)))
        constructors (when (and class (not final-parent?))
                       (java/constructors (if (.isInterface class) Object class) true))
        arg-nodes (when (= :vector (:op arguments)) (:children arguments))
        inputs (infer-java-arguments ctx arg-nodes constructors)]
    (cond
      final-parent?
      (do (report! ctx node "TSP2345" (str "proxy cannot extend final class " parent))
          t/never)
      (some #{t/never} inputs) t/never
      :else
      (do
        (when (some? constructors)
          (let [label (str "the " (java/short-name parent) " proxy constructor")]
            (if (seq constructors)
              (checked-java-overloads (assoc ctx :java-direct? true) node label arg-nodes inputs constructors)
              (report! ctx node "TSP2339" (str label " has no available superclass constructor")))))
        (if parent
          {:t :class :name parent :interfaces (into ["clojure.lang.IProxy"] interfaces)}
          t/unknown)))))

(defn- java-implementation-input [class-name]
  (let [type (t/class-type (if (= "char" class-name) "java.lang.Character" class-name))]
    (cond
      (= t/any type) t/unknown
      (contains? #{"byte" "short" "int" "long"} class-name) t/fixed-integer-type
      (t/primitives class-name) type
      :else (t/platform type (java/short-name class-name)))))

(defn- java-implementation-return [class-name]
  (case class-name
    "void" t/unknown
    "boolean" (t/prim :boolean)
    "char" (t/class-type "java.lang.Character")
    (if (t/primitives class-name)
      (t/prim :number)
      (t/union (t/class-type class-name) t/nil-t))))

(defn- java-implementation-overload [file method fixed overloads]
  (let [args (rest fixed)
        candidates (filter #(= (count args) (count (:params %))) overloads)
        tags (mapv env/tag-node (cons method args))]
    (if (some some? tags)
      (let [[result & parameters] (mapv #(if % (env/hint-class file %) "java.lang.Object") tags)]
        (some #(when (and (= result (:ret %)) (= parameters (:params %))) %) candidates))
      (when (= 1 (count candidates)) (first candidates)))))

(defn- java-implementation-class [ctx interface]
  (when-let [class-name (class-symbol-name ctx interface)]
    (when (or (= "java.lang.Object" class-name)
              (some-> ^Class (t/load-class class-name) .isInterface))
      class-name)))

(defn- declared-protocol-methods [methods]
  (into #{}
        (for [form methods
              :let [{method :name arities :arities} (implementation-parts form)]
              :when (and (= :sym (:op method)) (simple-symbol? (:val method)))
              {:keys [params]} arities
              :let [{:keys [fixed rest]} (env/split-params params)]
              :when (nil? rest)]
          [(:val method) (count fixed)])))

(defn- reify-result-type [ctx node]
  (let [declared (get-in ctx [:env :protocols])
        implementations (mapv (fn [[target methods]]
                                (let [name (qualified-var (:file ctx) (:val target))]
                                  {:protocol (when (contains? declared name) name)
                                   :methods (declared-protocol-methods methods)
                                   :class (java-implementation-class ctx target)}))
                              (method-groups (args-of node) #{:sym}))
        interfaces (distinct (remove #{"java.lang.Object" "clojure.lang.IObj"} (keep :class implementations)))
        protocol-methods (reduce (fn [result {:keys [protocol methods]}]
                                  (cond-> result protocol (update protocol (fnil into #{}) methods)))
                                {} implementations)]
    (when (and (seq implementations) (every? #(or (:class %) (:protocol %)) implementations))
      (let [[primary & additional] interfaces
            type (if primary
                   (assoc (t/class-type primary) :interfaces (into ["clojure.lang.IObj"] additional))
                   (t/class-type "clojure.lang.IObj"))]
        (cond-> type (seq protocol-methods)
          (assoc :protocols (set (keys protocol-methods)) :protocol-methods protocol-methods))))))

(defn- check-java-method-group [ctx interface methods receiver callback]
  (when-let [class-name (java-implementation-class ctx interface)]
    (doseq [form methods
            :let [{method :name arities :arities} (implementation-parts form)]
            :when (= :sym (:op method))
            :let [overloads (java/methods-named class-name (name (:val method)) false)]
            {:keys [params body]} arities
            :let [{:keys [fixed rest]} (env/split-params params)]
            :when (and (seq fixed) (nil? rest))
            :let [candidate (java-implementation-overload (:file ctx) method fixed overloads)]
            :when candidate]
      (let [{:keys [ret] parameter-classes :params} candidate
            callback (when (and (= class-name (:name receiver)) (= (:name callback) (name (:val method)))
                                (= (:params callback) parameter-classes))
                       callback)
            output (:generic-output callback)
            expected-return (if output
                              (let [base (cond-> (t/class-type (:class output))
                                           (:argument output) (assoc :java-type-args (get-in output [:argument :args])))]
                                (if (= :non-null (:nullness output)) base (t/union base t/nil-t)))
                              (java-implementation-return ret))
            ;; The compiler knows the generated receiver class even without a source-level name.
            receiver-class (if (anonymous-java-parents? (:env ctx) receiver)
                             ::generated-class
                             (:name receiver))
            expected {:params (into [t/unknown] (map (fn [i class-name]
                                                      (or (get (:generic-input-types callback) i)
                                                          (java-implementation-input class-name)))
                                                    (range) parameter-classes))
                      :compiler-params (into [receiver-class] parameter-classes)
                      :ret expected-return
                      :java-return ret
                      :implementation (str (java/short-name class-name) "." (:val method))}]
        (check-protocol-body ctx method fixed body params expected receiver)
        (when callback (vreset! (:checked? callback) true))))))

(defn- check-instance-methods [ctx declarations receiver form-kind & [callback]]
  (doseq [[interface methods] (method-groups declarations #{:sym})]
    (cond
      (get-in ctx [:env :protocols (qualified-var (:file ctx) (:val interface))])
      (check-protocol-group ctx interface methods receiver form-kind)
      (java-implementation-class ctx interface)
      (check-java-method-group ctx interface methods receiver callback)
      :else (unchecked-protocol! ctx interface :unresolved-protocol-target
                                 (str "implementation target " (:val interface) " could not be resolved")))))

(defmethod special 'reify [ctx node _]
  (let [[target {:keys [argument callback]}] (::java-reify-context ctx)
        ctx (dissoc ctx ::java-reify-context)
        receiver (reify-result-type ctx node)
        class-name (:name receiver)
        contextual? (and receiver (identical? node target) (= class-name (:class argument)))
        checked? (when contextual? (volatile! false))]
    (check-instance-methods ctx (args-of node) receiver :reify (when checked? (assoc callback :checked? checked?)))
    (if (and checked? @checked? (every? some? (get-in callback [:receiver :args])))
      (assoc receiver :java-generic-receiver (:receiver callback))
      (or receiver t/unknown))))

(defn- directly-implements-protocol? [env protocol member]
  (or (and (= :direct-protocol (:t member)) (= protocol (:name member)))
      (and (= :associated-source (:t member)) (= protocol (:protocol member)))
      (contains? (:protocols member) protocol)
      (when-let [class (source-member-class env member)]
        (contains? (get-in env [:source-class-imports :protocol-references class]) protocol))))

(defn- stable-protocol-name [ctx node]
  (when (and (= :sym (:op node)) (empty? (:directives node))
             (not (env/tag-node node)) (not (contains? (:locals ctx) (:val node))))
    (let [name (qualified-var (:file ctx) (:val node))
          env (:env ctx)]
      (when (and (contains? (:protocols env) name)
                 (not (get-in env [:var-declarations name :root-may-change?])))
        name))))

(defn- check-protocol-call! [ctx at protocol method arity receiver]
  (when (and receiver (not (:quiet ctx)))
    (let [env (:env ctx)
          members (t/read-members (assoc env :strict-nil true) receiver)
          member-method [(symbol (name method)) arity]
          direct-status (fn [member]
                          (if-let [methods (get-in member [:protocol-methods protocol])]
                            (if (contains? methods member-method) :implemented :missing)
                            (when (or (directly-implements-protocol? env protocol member)
                                      (contains? (:metadata-protocol-methods member) (into [protocol] member-method)))
                              :implemented)))
          statuses (mapv direct-status members)]
      (cond
        (and (seq statuses) (every? #{:missing} statuses))
        (let [declaration (get-in env [:protocols protocol (first member-method)])]
          (coverage/uncovered! ctx at :missing-protocol-method)
          (protocol-diagnostic! ctx at "TSP430-02" (str "the receiver has no implementation of " method " with arity " arity)
                                {:related (contract-origin declaration "protocol method declaration")}))
        (not-every? #{:implemented} statuses)
        (unchecked-protocol! ctx at :protocol-dispatch
                             (str "dispatch to " method " with arity " arity " could not be proved for this receiver"))
        :else true))))

(defmethod special 'satisfies? [ctx node _]
  (let [[protocol _ :as args] (args-of node)
        [_ receiver :as types] (mapv #(infer ctx %) args)
        env (:env ctx)
        name (stable-protocol-name ctx protocol)]
    (cond
      (not= 2 (count types)) (do (report! ctx node "TSP2554" "satisfies? expects 2 arguments") t/unknown)
      (some #{t/never} types) t/never
      (and name
           (every? #(directly-implements-protocol? env name %) (t/read-members (assoc env :strict-nil true) receiver)))
      (t/with-assumption (t/lit true) (t/assumption receiver))
      :else (t/prim :boolean))))

(defn- bind-type-fields [ctx fields]
  (reduce (fn [c field]
            (let [class-name (env/hint-class (:file c) (env/tag-node field))
                  primitive? (t/primitives class-name)]
              (bind c (:val field)
                    (if primitive? (java-implementation-input class-name) t/unknown)
                    :compiler-class class-name
                    :hinted (and class-name (not primitive?)))))
          ctx (:children fields)))

(doseq [[head kind] {'defrecord :record 'deftype :deftype}]
  (defmethod special head [ctx node _]
    (let [[target fields & declarations] (args-of node)]
      (when (env/factory-shape? target fields)
        (let [class-name (get-in ctx [:env :source-class-imports :local (get-in ctx [:file :ns]) (:val target)])
              body-ctx (assoc (bind-type-fields ctx fields) :enclosing-source-class class-name)]
          (check-instance-methods body-ctx declarations nil kind))))
    t/unknown))

(defn- extension-receiver [ctx target]
  (case (:op target)
    :nil t/nil-t
    :sym (some-> (t/resolve-class (get-in ctx [:file :imports]) (:val target)) t/class-type)
    nil))

(defmethod special 'extend-type [ctx node _]
  (let [[target & groups] (args-of node)
        receiver (extension-receiver ctx target)]
    (when (and target (nil? receiver))
      (unchecked-protocol! ctx target :unknown-extension-target "the extend-type receiver class could not be resolved"))
    (doseq [[protocol methods] (method-groups groups #{:sym})]
      (if (get-in ctx [:env :protocols (qualified-var (:file ctx) (:val protocol))])
        (check-protocol-group ctx protocol methods receiver :extend-type)
        (unchecked-protocol! ctx protocol :unresolved-protocol-target
                             (str "protocol " (:val protocol) " could not be resolved")))))
  t/nil-t)

(defmethod special 'extend-protocol [ctx node _]
  (let [[protocol & groups] (args-of node)]
    (when (= :sym (:op protocol))
      (if (get-in ctx [:env :protocols (qualified-var (:file ctx) (:val protocol))])
        (doseq [[target methods] (method-groups groups #{:sym :nil})
                :let [receiver (extension-receiver ctx target)]]
          (when (nil? receiver)
            (unchecked-protocol! ctx target :unknown-extension-target "the extend-protocol receiver class could not be resolved"))
          (check-protocol-group ctx protocol methods receiver :extend-protocol))
        (unchecked-protocol! ctx protocol :unresolved-protocol-target
                             (str "protocol " (:val protocol) " could not be resolved")))))
  t/nil-t)

(defn- direct-extension-receiver [ctx target]
  (when (and (empty? (:directives target)) (not (env/tag-node target)))
    (case (:op target)
      :nil t/nil-t
      :sym (some-> (class-symbol-name ctx target) t/class-type)
      :list (when-let [^Class cls (literal-for-name-class ctx target)]
              (t/class-type (.getName cls)))
      nil)))

(defn- literal-extension-methods [method-map]
  (when (and (= :map (:op method-map)) (empty? (:directives method-map)) (not (env/tag-node method-map)))
    (let [entries (partition 2 (:children method-map))]
      (when (every? (fn [[k]] (and (= :kw (:op k)) (literal-node? k) (simple-keyword? (:val k)))) entries)
        entries))))

(defn- inline-extension-method [ctx key f]
  (let [[_ & parts] (:children f)]
    (when (and (#{'fn 'fn*} (builtin-head ctx f)) (#{:vector :list} (:op (first parts))))
      (assoc f :children (into [(assoc key :op :sym :val (symbol (name (:val key))))] parts)))))

(defn- check-extension-method-value [ctx protocol receiver key f]
  (let [env (:env ctx)
        full (qualified-var (:file ctx) (:val protocol))
        method (symbol (name (:val key)))
        {:keys [var arities]} (get-in env [:protocols full method])
        contracts (get-in env [:vars var :contract-arities])
        expected (vec (for [n arities
                            :let [contract (merge-implementation-contracts n (filter #(= n (count (:params %))) contracts))]
                            :when contract]
                        {:params (assoc (:params contract) 0 receiver) :ret (:ret contract)}))
        context (when (and (seq expected) (callback-node? ctx f))
                  {:t :fn :arities expected})
        actual (t/resolve-t env (infer ctx f context))]
    (if-not var
      (report! ctx key "TSP430-01" (str "invalid method " (:val key) " for protocol " full))
      (do
        (record-var-use! ctx var key :implementation)
        (if (and (= :fn (:t actual)) (seq (:arities actual)))
          (let [accepted (into #{} (filter #(t/dispatch-arity (:arities actual) %)) arities)
                expected (filterv #(contains? accepted (count (:params %))) expected)]
            (cond
              (empty? accepted)
              (report! ctx f "TSP430-01" (str var " requires an implementation accepting " (str/join " or " (sort arities)) " argument(s)"))
              (seq expected)
              (assignable! ctx f actual {:t :fn :arities expected})))
          (assignable! ctx f actual (t/class-type "clojure.lang.IFn")))))
    actual))

(defmethod special 'extend [ctx node _]
  (let [[target & groups] (args-of node)
        receiver (direct-extension-receiver ctx target)]
    (if-not target
      (do (report! ctx node "TSP2554" "extend expects a class or nil") t/unknown)
      (let [target-type (infer ctx target)]
        (if (and receiver (even? (count groups)))
          (doseq [[protocol method-map] (partition 2 groups)]
            (if-let [methods (when (and (= :sym (:op protocol)) (empty? (:directives protocol))
                                        (not (env/tag-node protocol)) (not (contains? (:locals ctx) (:val protocol)))
                                        (get-in ctx [:env :protocols (qualified-var (:file ctx) (:val protocol))]))
                               (literal-extension-methods method-map))]
              (let [entries (mapv (fn [[key f]] [key f (inline-extension-method ctx key f)]) methods)]
                (check-protocol-group ctx protocol (keep #(nth % 2) entries) receiver :extend)
                (doseq [[key f form] entries :when (nil? form)]
                  (check-extension-method-value ctx protocol receiver key f)))
              (do (infer ctx protocol)
                  (infer ctx method-map)
                  (unchecked-protocol! ctx method-map :computed-protocol-extension
                                       "extend needs a resolved protocol and literal method keys for body checking"))))
          (do (run! #(infer ctx %) groups)
              (if (odd? (count groups))
                (report! ctx node "TSP2554" "extend expects protocol and method map pairs")
                (unchecked-protocol! ctx target :unknown-extension-target "the extend receiver class could not be resolved"))))
        (if (= t/never target-type) t/never t/nil-t)))))

(defn- metadata-method [ctx key]
  (when (and (empty? (:directives key)) (not (env/tag-node key)))
    (let [syntax-symbol (:syntax-symbol key)
          method (if syntax-symbol
                   (when-not (str/ends-with? (name syntax-symbol) "#")
                     (qualified-var (:file ctx) syntax-symbol))
                   (parse/quoted-symbol key))
          protocol (get-in ctx [:env :vars method :protocol])
          declaration (when protocol (get-in ctx [:env :protocols protocol (symbol (name method))]))]
      (when (:metadata-dispatch? declaration)
        [(assoc key :op :sym :val protocol) (assoc key :op :kw :val (keyword (name method)))]))))

(defmethod special 'with-meta [ctx node _]
  (let [[value metadata & more] (args-of node)
        plain? #(and (empty? (:directives %)) (not (env/tag-node %)))
        entries (when (and (empty? more) (#{:map :vector :set} (:op value)) (= :map (:op metadata))
                           (plain? value) (plain? metadata))
                  (mapv (fn [[key f]] [key f (metadata-method ctx key)]) (partition 2 (:children metadata))))]
    (if (some #(nth % 2) entries)
      (let [receiver (infer ctx value)
            method-shapes (volatile! #{})
            values (mapv (fn [[key f [protocol method]]]
                           (if protocol
                             (if-let [inline (inline-extension-method ctx method f)]
                               (do (check-protocol-group ctx protocol [inline] receiver :extend)
                                   (vswap! method-shapes into (map #(into [(:val protocol)] %))
                                           (declared-protocol-methods [inline]))
                                   t/unknown)
                               (let [actual (check-extension-method-value ctx protocol receiver method f)
                                     method-name (symbol (name (:val method)))
                                     arities (get-in ctx [:env :protocols (:val protocol) method-name :arities])]
                                 (vswap! method-shapes into
                                         (for [n arities :when (t/dispatch-arity (:arities actual) n)]
                                           [(:val protocol) method-name n]))
                                 actual))
                             (let [key-type (infer ctx key)
                                   value-type (infer ctx f)]
                               (if (= t/never key-type) t/never value-type))))
                         entries)]
        (if (or (= t/never receiver) (some #{t/never} values))
          t/never
          (assoc receiver :metadata-protocol-methods @method-shapes)))
      ::none)))

(defn- guard-claim [env entry]
  (when-let [node (env/attr-get (get-in entry [:parts :attr]) :t/guard)]
    (let [raw (parse/node->data node)
          data (if (and (seq? raw) (= 'quote (first raw))) (second raw) raw)
          {:keys [type mode two-sided] :as contract}
          (if (map? data) data {:type data :mode :trusted})
          invalid (volatile! false)
          fail! (fn [& _] (vreset! invalid true))
          type-ctx (assoc (env/type-ctx (:pfile entry) fail!) :operator-error fail!)
          target (operators/normalize env (t/parse-type type-ctx type) fail!)
          valid? (and (#{:checked :trusted} mode) (contains? contract :type) (not @invalid)
                      (every? #{:type :mode :two-sided} (keys contract))
                      (or (nil? two-sided) (boolean? two-sided))
                      (not (and two-sided (= :trusted mode))))]
      {:node node :target target :mode mode :two-sided two-sided :valid? valid?})))

(defn- dynamic-definition? [entry]
  (or (some-> (env/attr-get (get-in entry [:parts :attr]) :dynamic) parse/node->data)
      (some (fn [node]
              (let [form (parse/node->data node)]
                (or (= :dynamic form) (and (map? form) (:dynamic form)))))
            (get-in entry [:parts :name :meta]))))

(defn- stable-proof-head [ctx node]
  (let [operator (first (:children node))]
    (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node))
               (empty? (:directives operator)) (not (env/tag-node operator)))
      (when-let [head (guard-symbol ctx operator)]
        (when (stable-proof-var? (:env ctx) head)
          head)))))

(defn- explicit-exit-test [ctx form]
  (let [head (stable-proof-head ctx form)
        conditional? (#{'clojure.core/if 'clojure.core/if-not} head)
        inverted? (#{'clojure.core/if-not 'clojure.core/when-not} head)]
    (when (or conditional? (#{'clojure.core/when 'clojure.core/when-not} head))
      (let [[_ test then else & extra] (:children form)
            throws? #(and (= 'clojure.core/throw (stable-proof-head ctx %))
                          (= 2 (count (:children %))))]
        (when (and test then (empty? extra) (or conditional? (nil? else)))
          (cond
            (throws? then) [test (if inverted? 0 1)]
            (and conditional? (throws? else)) [test (if inverted? 1 0)]))))))

(defn- normal-argument-projection [ctx argument-paths node]
  (when-let [{:keys [local path]} (stable-path ctx node)]
    (when (and (every? keyword? path)
               (every? #(stable-proof-var? (:env ctx) %) ['clojure.core/get 'clojure.core/get-in]))
      (when-let [source (get argument-paths local)]
        (update source :path into path)))))

(defn- normal-guard-check [ctx argument-paths form]
  (when-let [[test branch] (explicit-exit-test ctx form)]
    (let [[_ subject & extra] (:children test)
          plan (guards/unary-type-test (stable-proof-head ctx test))]
      (when (and plan subject (empty? extra))
        (when-let [source (normal-argument-projection ctx argument-paths subject)]
          (assoc source :plan plan :branch branch))))))

(defn- normal-parameter-paths [pattern]
  (case (:op pattern)
    :sym [[(:val pattern) []]]
    :map (let [pairs (partition 2 (:children pattern))]
           (when (and (even? (count (:children pattern)))
                      (every? (fn [[k v]]
                                (and (= :kw (:op k))
                                     (if (= :as (:val k))
                                       (= :sym (:op v))
                                       (and (= "keys" (name (:val k))) (= :vector (:op v))
                                            (every? #(= :sym (:op %)) (:children v))))))
                              pairs)
                      (= (count (env/parameter-bindings pattern))
                         (count (set (env/parameter-bindings pattern)))))
             (cond-> (mapv (fn [[binding _ key]] [(symbol (name (:val binding))) [key]])
                           (map-binding-order pairs))
               (env/attr-get pattern :as) (conj [(:val (env/attr-get pattern :as)) []]))))
    nil))

(defn- normal-guard-let-scope [ctx argument-paths bindings]
  (when (and (= :vector (:op bindings)) (even? (count (:children bindings))))
    (reduce (fn [[scope paths] [pattern init]]
              (if-let [source (when (= :sym (:op pattern))
                                (normal-argument-projection scope paths init))]
                [(assoc-in scope [:locals (:val pattern)] t/unknown)
                 (assoc paths (:val pattern) source)]
                (reduced nil)))
            [ctx argument-paths] (partition 2 (:children bindings)))))

(defn- normal-guard-checks [ctx argument-paths body]
  (loop [ctx ctx paths argument-paths forms body remaining 8]
    (when (pos? remaining)
      (let [leading (first forms)]
        (if (= 'clojure.core/let (stable-proof-head ctx leading))
          (let [[_ bindings & inner] (:children leading)]
            (when-let [[scope aliases] (normal-guard-let-scope ctx paths bindings)]
              (recur scope aliases inner (dec remaining))))
          (into [] (comp (take remaining) (map #(normal-guard-check ctx paths %)) (take-while some?))
                forms))))))

(defn- compile-normal-guards [env]
  (into {}
        (keep (fn [[sym {:keys [pfile parts definition] :as entry}]]
                (when (and definition (not (:synthetic definition)) (empty? (:locals pfile))
                           (= 1 (count (:arities parts)) (get-in env [:root-definitions sym]))
                           (not (dynamic-definition? entry)) (stable-proof-var? env sym))
                  (let [{:keys [params body]} (first (:arities parts))
                        {:keys [fixed rest]} (env/split-params params)
                        projections (mapv normal-parameter-paths fixed)
                        names (into [] (mapcat #(map first %)) projections)]
                    (when (and (nil? rest) (seq names) (every? some? projections) (apply distinct? names)
                               (not (:pre (env/function-conditions params body))))
                      (let [ctx {:env env :file pfile :locals (zipmap names (repeat t/unknown))}
                            paths (into {}
                                        (mapcat (fn [index entries]
                                                  (map (fn [[name path]] [name {:index index :path path}]) entries))
                                                (range) projections))
                            checks (normal-guard-checks ctx paths body)]
                        (when (seq checks)
                          [sym {:arity (count fixed) :checks checks}])))))))
        (:vars env)))

(defn- guard-domain [env type]
  (let [domain (guards/input-type type)]
    (if (#{:any :unknown} (:t (t/resolve-t env domain))) t/unknown domain)))

(defn- positional-guard-plan [compiler pattern body]
  (let [positions (:children pattern)
        names (mapv :val positions)]
    (when (and (= :vector (:op pattern)) (<= 1 (count positions) 8)
               (every? #(and (= :sym (:op %)) (not= '& (:val %))
                             (empty? (:directives %)) (not (env/tag-node %))) positions)
               (apply distinct? names))
      (let [plans (keep-indexed (fn [index name]
                                  (let [plan (guards/compile-body compiler names body name)]
                                    (when (guards/useful? plan) [:position index plan])))
                                names)]
        (when (seq plans) [:and (vec plans)])))))

(defn- guard-candidate [env [sym entry]]
  (when-let [definition (:definition entry)]
    (let [claim (guard-claim env entry)
          parts (get-in entry [:parts :arities])
          body (:body (first parts))
          {:keys [fixed rest]} (env/split-params (:params (first parts)))
          arities (get-in entry [:type :arities])
          inputs (:params (first arities))
          fixed? (and (= 1 (count parts) (count arities)) (= (count fixed) (count inputs))
                      (nil? rest)
                      (not (:rest (first arities))) (not (:kwargs (first arities))))
          simple? (every? #(= :sym (:op %)) fixed)
          unary? (and fixed? (= 1 (count fixed)))
          stable? (and (= 1 (get-in env [:root-definitions sym]))
                       (not (dynamic-definition? entry)))
          domain (when unary? (guard-domain env (first inputs)))
          ctx {:env env :file (:pfile entry) :locals {}}
          compiler (guard-compiler ctx)
          params (mapv :val fixed)
          plan (when (and unary? stable?)
                 (if simple?
                   (guards/compile-body compiler params body)
                   (when-not claim (positional-guard-plan compiler (first fixed) body))))
          projections (when (and (not claim) fixed? simple? stable? (<= 2 (count fixed) 4))
                        (into (sorted-map)
                              (keep-indexed (fn [i param]
                                              (let [plan (guards/compile-body compiler params body param)]
                                                (when (guards/useful? plan)
                                                  [i {:mode :checked :plan plan
                                                      :domain (guard-domain env (nth inputs i))}]))))
                              params))]
      (when (or claim (guards/useful? plan) (seq projections))
        [sym {:claim claim :entry entry :definition definition :ctx ctx
              :unary? (and unary? (or simple? (some? plan))) :stable? stable? :domain domain :plan plan
              :arity (count inputs) :projections (not-empty projections)}]))))

(defn- compile-guards [env opts]
  (let [candidates (into {} (keep #(guard-candidate env %)) (:vars env))
        solved (atom {})
        summaries (atom {})
        diagnostics (atom [])]
    (letfn [(finish [sym result]
              (swap! solved assoc sym result)
              result)
            (record-projections [sym arity projections]
              (swap! summaries assoc sym {:mode :checked :arity arity :projections projections})
              (finish sym :checked))
            (reject! [candidate code message reason]
              (when-let [node (get-in candidate [:claim :node])]
                (swap! diagnostics conj {:code code :severity :error :file (get-in candidate [:entry :file])
                                         :pos (:pos node) :message message :reasons #{reason}})))
            (body-valid? [{:keys [ctx definition]}]
              (binding [*diags* (atom []) *types* nil *ignores* (atom []) *rets* (atom {})
                        *trust* (atom {:cast 0 :any 0 :ignore 0})]
                (let [checked (into {} (filter #(= :checked (:mode (val %)))) @summaries)]
                  (check-defn (-> ctx (assoc :opts (assoc opts :strict false)) (assoc-in [:env :guards] checked)) definition)
                  (not-any? #(= :error (:severity %)) @*diags*))))
            (visit [sym path]
              (cond
                (path sym) :recursive
                (>= (count path) 64) :limit
                (contains? @solved sym) (get @solved sym)
                :else
                (when-let [{:keys [claim unary? stable? domain plan arity projections] :as candidate} (get candidates sym)]
                  (let [{:keys [valid? mode target two-sided]} claim
                        deps (when (not= :trusted mode)
                               (into (guards/dependencies plan) (mapcat (comp guards/dependencies :plan)) (vals projections)))
                        dependency-error (some #{:recursive :limit} (map #(visit % (conj path sym)) (sort deps)))
                        proof-env (assoc env :guards @summaries)]
                    (cond
                      (or (and claim (not valid?)) (not (or unary? projections)))
                      (do (reject! candidate "TSP250-03" "invalid guard declaration or unsupported parameter list" :invalid-guard)
                          (finish sym :invalid))

                      (not stable?)
                      (do (reject! candidate "TSP250-03" "guard Var can have a different definition" :unstable-var)
                          (finish sym :invalid))

                      (= :trusted mode)
                      (do (swap! summaries assoc sym {:mode :trusted :domain domain :target target})
                          (finish sym :trusted))

                      (or dependency-error (not (or projections (guards/useful? plan))))
                      (do (reject! candidate "TSP250-03" "guard body cannot provide checked facts"
                                   (or dependency-error :unsupported-body))
                          (finish sym (or dependency-error :unsupported)))

                      (not (body-valid? candidate))
                      (let [leading (into (sorted-map)
                                          (keep (fn [[i projection]]
                                                  (when-let [prefix (guards/leading-truth-projection projection)]
                                                    [i prefix])))
                                          projections)]
                        (if (seq leading)
                          (record-projections sym arity leading)
                          (do (reject! candidate "TSP250-03" "guard body has type errors" :body-errors)
                              (finish sym :invalid))))

                      projections
                      (record-projections sym arity projections)

                      :else
                      (let [[yes no] (guards/split proof-env plan domain)]
                        (cond
                          (and claim (or (= t/never yes) (not (guards/proves? proof-env yes target))))
                          (do (reject! candidate "TSP250-01" (str "truthy result does not prove " (t/show target)) :truthy)
                              (finish sym :invalid))

                          (and two-sided (not= t/never no)
                               (not= t/never (second (guards/split proof-env plan target))))
                          (do (reject! candidate "TSP250-02" (str "falsy result does not exclude " (t/show target)) :falsy)
                              (finish sym :invalid))

                          :else
                          (do (swap! summaries assoc sym (cond-> {:mode :checked :domain domain :plan plan
                                                                 :truthy yes :falsy no}
                                                          claim (assoc :target target)))
                              (finish sym :checked)))))))))]
      (run! #(visit % #{}) (sort (keys candidates)))
      {:guards @summaries :diagnostics @diagnostics})))

;; ---- infer ----

(defn- parse-directive-type [ctx d]
  (let [form (parse/node->data (second (:children d)))]
    (t/parse-type (env/type-ctx (:file ctx) (fn [f] (report! ctx d "TSP9001" (str "not a type: " (pr-str f))))) form)))

(defn- directive-head [directive]
  (:val (first (:children directive))))

(def ^:private literal-directive? (comp '#{t/const t/satisfies} directive-head))

(defn- literal-directives [ctx node]
  (when-let [directives (seq (filter literal-directive? (:directives node)))]
    (let [groups (group-by directive-head directives)
          conflict (or (some #(#{'t/cast 't/any} (directive-head %)) (:directives node))
                       (env/tag-node node))]
      (into {}
            (keep (fn [d]
                    (let [h (directive-head d)]
                      (if-let [message (cond
                                         (:missing-directive-target node) "missing expression"
                                         (next (groups h)) "duplicate directive on one expression"
                                         conflict "cannot combine with t/cast, t/any or a type hint on the same expression"
                                         (not= (count (:children d)) (if (= h 't/const) 1 2))
                                         (if (= h 't/const) "expects no arguments" "expects exactly one type"))]
                        (do (report! ctx d "TSP280-02" (str h ": " message)) nil)
                        [h d]))))
            directives))))

(defn- record-escape! [ctx directive kind]
  ;; t/satisfies tracks visits within the expression. The trust summary counts source directives.
  (let [site [(:file (:file ctx)) (:pos directive)]]
    (swap! *trust* (fn [trust]
                    (cond-> (update trust kind inc)
                      (not (:quiet ctx)) (update-in [::escape-sites kind] (fnil conj #{}) site))))))

(defn- check-satisfies! [ctx node directive actual before-trust]
  (let [annotation (second (:children directive))
        env (:env ctx)
        {:keys [type reason]} (literals/parse-contract env (:file ctx) (parse/node->data annotation true))
        escape (some #(when (> (get @*trust* % 0) (get before-trust % 0)) %) [:cast :any])]
    (if reason
      (report! ctx annotation "TSP280-01" (str "t/satisfies cannot check " (parse/unparse annotation)
                                             " (" (name reason) ")")
               :reasons #{reason})
      (if-let [issue (or escape (literals/evidence-issue env actual))]
        (report! ctx node "TSP280-01" (str "t/satisfies cannot establish " (show-ref ctx type)
                                         " (" (name issue) ")")
                 :reasons #{issue})
        (let [fields (when (= :map (:op node))
                       (into {} (map (fn [[k v]] [(:val k) {:key k :value v}]))
                             (partition 2 (:children node))))]
          (binding [t/*strict-shapes* true]
            (doseq [[code message details [role field]] (problems ctx node actual type)]
              (apply report! ctx (or (get-in fields [field role]) node) code message
                     (mapcat identity (cond-> details (= "TSP210-01" code) (assoc :severity :error)))))))))))

(defn- check-macro-body [ctx node contract]
  (if-not (macros/valid-bindings? node contract)
    (report! ctx node "TSP7032"
             "macro contract requires a first-argument vector of distinct simple symbols matching :bindings; body not checked")
    (let [[_ bindings & body] (:children node)
          body-ctx (reduce (fn [c [p ty]]
                             (record! ctx p ty)
                             (bind-pattern c p ty))
                           ctx (map vector (:children bindings) (:bindings contract)))
          actual (infer-body body-ctx body)]
      (check-return! body-ctx (or (last body) node) actual (:ret contract))))
  ;; A trusted body contract says nothing about the expansion's expression type.
  t/unknown)

(defn- check-macro-expressions [ctx node sym args {:keys [sig ret evaluation]}]
  (when coverage/*state* (coverage/trusted! ctx :macro-contract))
  (let [ctx (dissoc ctx :load-time? :recur-target)
        active (cond
                 sig (call-fn ctx node (str sym) sig args)
                 evaluation (let [types (mapv #(infer ctx %) args)]
                              (if (some #(= :never (:t %)) types) t/never (or ret t/unknown)))
                 :else (do (run! #(infer ctx %) args) (or ret t/unknown)))]
    (if (= :conditional evaluation)
      (t/union active t/nil-t)
      active)))

(defn- check-vector-comprehension [ctx node sym [bindings & body]]
  (if (macros/vector-comprehension-bindings? bindings)
    (do
      (when coverage/*state* (coverage/trusted! ctx :macro-contract))
      (let [{body-ctx :ctx :keys [lower upper assumption no-normal-exit?] :or {lower 0 upper 0}}
            (bind-seq-pairs (dissoc ctx :load-time? :recur-target) sym bindings true)
            item (if body-ctx (widen (dissoc (infer-body body-ctx body) :fresh)) t/never)]
        (if (or no-normal-exit? (and (= t/never item) (pos? lower)))
          t/never
          (let [empty? (or (= t/never item) (= 0 upper))]
            (t/with-assumption
             (length/with-bounds {:t :coll :kind :vector :of (if empty? t/never item)
                                  :jvm-class "clojure.lang.IPersistentVector"}
                                 (if empty? 0 lower) (if empty? 0 upper))
             assumption)))))
    (do (report! ctx (or bindings node) "TSP7032"
                 "macro contract requires a vector of comprehension bindings with :let, :when, or :while modifiers")
        t/unknown)))

(defn- check-endpoint-body [ctx head args contract]
  (let [file (:file ctx)
        context (macros/malli-type-context (assoc file :defined-symbols (get-in ctx [:env :ns-defs (:ns file)])
                                                      :locals (set (keys (:locals ctx)))))
        registry (get-in ctx [:env :malli-registries (:registry-def contract)])]
    (if-let [{:keys [params body return-type]} (macros/endpoint-body context contract registry args)]
      (let [body-ctx (reduce (fn [c {:keys [binding type]}]
                              (record! c binding type)
                              (bind-pattern c binding type))
                            (dissoc ctx :load-time? :recur-target) params)
            actual (infer-body body-ctx body return-type)]
        (when return-type
          (check-return! body-ctx (or (last body) head) actual return-type "Malli endpoint response")))
      (report! ctx head "TSP7031"
               (str "macro " (:val head) " does not match the supported Malli endpoint")
               :severity :warning)))
  t/unknown)

(defn- forwarded-expression-contract [env target]
  (loop [sym target, seen #{}]
    (when (and sym (not (contains? seen sym)))
      (let [origin (get-in env [:var-imports sym])
            contract (or (get-in env [:macro-contracts sym]) (get-in env [:macro-contracts origin]))]
        (if contract
          (when (and (= :expression-args (:shape contract)) (not (:sig contract))) contract)
          (recur (get-in env [:expression-argument-forwarders (or origin sym)]) (conj seen sym)))))))

(defn- check-spec-macro [ctx node sym {:keys [spec index arity]} args]
  (if (= arity (count args))
    (doseq [[i arg] (map-indexed vector args)]
      (let [actual (infer ctx arg)]
        (when (= i index)
          (assignable! ctx arg actual (t/ref-t spec)))))
    (report! ctx node "TSP2554" (str sym " expects " arity " argument(s), got " (count args))))
  t/unknown)

(defn- check-let-result-macro [ctx node binder [initial & body]]
  (if initial
    (let [binding {:op :sym :val binder :synthetic true}
          expansion {:op :list
                     :children (into [{:op :sym :val 'clojure.core/let :synthetic true}
                                      {:op :vector :children [binding initial] :synthetic true}]
                                     (concat body [binding]))}]
      (special (dissoc ctx :recur-target) expansion 'let))
    (do (report! ctx node "TSP2554" (str (parse/unparse (first (:children node))) " expects at least one argument"))
        t/unknown)))

(defn- check-constructor-macro [ctx node {:keys [arity variadic? arguments class]} args]
  (let [arity-ok? (if variadic? (<= arity (count args)) (= arity (count args)))]
    (if arity-ok?
      (let [synthetic (assoc (select-keys node [:pos]) :synthetic true)
            forwarded (mapv (fn [[kind value]]
                              (case kind
                                :parameter (nth args value)
                                :rest-vector (assoc synthetic :op :vector :children (subvec args arity))
                                :literal (merge value synthetic)))
                            arguments)]
        (constructor-call ctx node class forwarded))
      (do (report! ctx node "TSP2554"
                   (str (parse/unparse (first (:children node))) " expects " (when variadic? "at least ")
                        arity " argument(s), got " (count args)))
          t/unknown))))

(defn- macro-argument-node [args [index position]]
  (let [source (nth args index)]
    (if (some? position)
      (when (#{:vector :list} (:op source))
        (or (get (:children source) position)
            {:op :nil :pos (:pos source) :synthetic true}))
      source)))

(defn- macro-callback-binding? [node]
  (or (#{:vector :map} (:op node))
      (and (= :sym (:op node)) (simple-symbol? (:val node)) (not= '& (:val node)))))

(defn- check-body-function-macro [ctx node {:keys [target arity argument-paths binding-paths]} args]
  (if (<= arity (count args))
    (let [argument-nodes (mapv (partial macro-argument-node args) argument-paths)
          bindings (mapv (partial macro-argument-node args) binding-paths)
          synthetic {:op :list :synthetic true :pos (:pos node)}
          callback (assoc synthetic :children (into [{:op :sym :val 'clojure.core/fn}
                                                      {:op :vector :children bindings}]
                                                     (drop arity args)))
          callee {:op :sym :val target :pos (:pos (first (:children node))) :synthetic true}]
      (if (and (every? some? argument-nodes) (every? macro-callback-binding? bindings))
        (infer ctx (assoc synthetic :children (conj (into [callee] argument-nodes) callback)))
        (do (report! ctx node "TSP7032" "macro arguments do not supply the expected callback bindings")
            t/unknown)))
    (do (report! ctx node "TSP2554"
                 (str (parse/unparse (first (:children node))) " expects at least " arity " argument(s)"))
        t/unknown)))

(defn- check-unknown-call [ctx args reason]
  (let [binding-vector (first args)
        bindings (:children binding-vector)
        possible? (and (= :vector (:op binding-vector)) (seq bindings)
                       (every? #(and (= :sym (:op %)) (simple-symbol? (:val %))) bindings))
        ;; An unresolved call may be a macro that introduces locals or a loop.
        ctx (cond-> (dissoc ctx :recur-target)
              possible? (update :possible-bindings (fnil into #{}) (map :val bindings)))]
    (run! #(infer ctx %) args)
    (t/unknown-from reason)))

(defn- call-typed-value [ctx node target type args arg-types]
  (let [env (:env ctx)
        type (if (= :ref (:t type)) (t/resolve-t env type) type)
        value (referenced-var-value ctx target type)
        type (or value type)
        label (parse/unparse target)]
    (if (or (#{:fn :all} (:t type)) (seq (:arities type)))
      (call-fn ctx node label type args arg-types)
      (let [inputs (or arg-types (mapv #(infer ctx %) args))]
        (if (some #(= :never (:t %)) (cons type inputs))
          t/never
          (or (callable-data-result ctx node target label type args inputs)
              (do
                (when value
                  (let [expected (t/class-type "clojure.lang.IFn")]
                    (when (= :mismatch (:status (t/sub-result env value expected)))
                      (assignable! ctx target value expected))))
                (when (contains? (t/unknown-origins type) :explicit-unknown)
                  (assignable! ctx target type (t/class-type "clojure.lang.IFn")))
                (t/unknown-result type))))))))

(defmethod special 'deliver [ctx node _]
  (let [[target value :as args] (args-of node)]
    (if (not= 2 (count args))
      (second (core-call-result ctx node))
      (let [head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            value-type (infer ctx value)
            expected (when (callback-node? ctx target) (direct-callback-context [value-type] false))
            reference (eff ctx (infer ctx target expected))
            result (call-fn ctx node (str (:val head)) type args [reference value-type])]
        (if (or (= t/never result) (::callback-arity-error (meta reference)))
          result
          (t/with-assumption
           (apply t/union
                  (for [member (t/members (:env ctx) reference)]
                    (if (= (:name promise-type) (:name member))
                      (if (= 'promise (builtin-head ctx target)) member (t/union member t/nil-t))
                      (call-typed-value ctx target target member [value] [value-type]))))
           (t/assumption reference)))))))

(defmethod special 'add-watch [ctx node _]
  (let [[target key callback :as args] (args-of node)]
    (if (not= 3 (count args))
      (second (core-call-result ctx node))
      (let [env (:env ctx)
            head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            reference (infer ctx target)
            key-type (infer ctx key)
            members (t/members env (eff ctx reference))
            content (if (every? #(= :atom (:t %)) members)
                      (apply t/union (map :of members))
                      t/unknown)
            inputs [key-type reference content content]
            expected (when (callback-node? ctx callback) (direct-callback-context inputs false))
            callable (infer ctx callback expected)
            result (call-fn ctx node (str (:val head)) type args [reference key-type callable])]
        (if (= t/never result)
          t/never
          (do
            (doseq [member (t/members env (eff ctx callable))
                    :when (and (not= :nil (:t member))
                               (not (::callback-arity-error (meta member)))
                               (not (and expected (seq (matching-arities member (count inputs))))))]
              (call-typed-value ctx callback callback member [key target callback callback] inputs))
            reference))))))

(defmethod special 'vswap! [ctx node _]
  (let [[target callback & arguments :as args] (args-of node)]
    (if (nil? callback)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "vswap! expects a volatile and a callback")
          t/unknown)
      (let [reference (infer ctx target)
            contents (cell-contents ctx target reference :volatile)
            current (if (seq contents) (apply t/union contents) t/unknown)
            inputs (into [current] (map #(infer ctx %) arguments))
            expected (when (callback-node? ctx callback) (direct-callback-context inputs false))
            callable (infer ctx callback expected)
            env (:env ctx)]
        (if (some #{t/never} (into [reference callable] inputs))
          t/never
          (do
            (doseq [[at actual contract] (cond-> [[callback callable (t/class-type "clojure.lang.IFn")]]
                                          (empty? contents) (conj [target reference (t/class-type (t/cell-classes :volatile))]))
                    :when (= :mismatch (:status (t/sub-result env (eff ctx actual) contract)))]
              (assignable! ctx at actual contract))
            (let [result (call-typed-value ctx callback callback (eff ctx callable) (cons target arguments) inputs)]
              (doseq [content contents] (cell-write! ctx callback result content :volatile))
              result)))))))

(defmethod special 'alter-var-root [ctx node _]
  (let [[variable callback & arguments :as args] (args-of node)]
    (if (nil? callback)
      (second (core-call-result ctx node))
      (let [head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            reference (infer ctx variable)
            explicit-inputs (mapv #(infer ctx %) arguments)
            inputs (into [t/unknown] explicit-inputs)
            expected (when (callback-node? ctx callback) (direct-callback-context inputs false))
            callable (eff ctx (infer ctx callback expected))
            result (call-fn ctx node (str (:val head)) type args (into [reference callable] explicit-inputs))]
        (if (or (= t/never result) (::callback-arity-error (meta callable)))
          result
          (call-typed-value ctx callback callback callable (cons variable arguments) inputs))))))

(defmethod special 'with-bindings* [ctx node _]
  (let [[bindings callback & arguments :as args] (args-of node)]
    (if (nil? callback)
      (second (core-call-result ctx node))
      (let [head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            bindings-type (eff ctx (infer ctx bindings))
            inputs (mapv #(infer ctx %) arguments)
            expected (when (callback-node? ctx callback) (direct-callback-context inputs false))
            callable (eff ctx (infer ctx callback expected))
            result (call-fn ctx node (str (:val head)) type args (into [bindings-type callable] inputs))]
        (if (= t/never result)
          t/never
          (do
            (check-thread-binding-keys! ctx bindings bindings-type)
            (call-typed-value ctx callback callback callable arguments inputs)))))))

(defmethod special 'future-call [ctx node _]
  (let [[callback :as args] (args-of node)]
    (if (not= 1 (count args))
      (second (core-call-result ctx node))
      (let [head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            expected (when (callback-node? ctx callback) (direct-callback-context [] false))
            callable (eff ctx (infer ctx callback expected))
            future-type (call-fn ctx node (str (:val head)) type args [callable])]
        (if (= t/never future-type)
          t/never
          (let [value (apply t/union
                             (map #(call-typed-value ctx callback callback % [] [])
                                  (t/members (:env ctx) callable)))]
            (assoc future-type :future-result (dissoc value :fresh))))))))

(defmethod special 'clojure.string/split [ctx node _]
  (let [[inputs result] (core-call-result ctx node)
        {:keys [t val]} (when (= 3 (count inputs)) (single-member ctx (peek inputs)))]
    (if (and (= :lit t) (number? val))
      (if-some [limit (checked-int-index val)]
        (if (or (zero? limit) (not= :coll (:t result)))
          result
          (t/with-assumption (length/with-bounds result 1 (when (pos? limit) limit))
                             (or (t/assumption result) (t/assumption (peek inputs)))))
        (do (report! ctx (peek (args-of node)) "TSP2345"
                     (str "split limit cannot be represented as a JVM int: " (pr-str val)))
            t/never))
      result)))

(defmethod special 'clojure.string/escape [ctx node _]
  (let [[text mapper :as args] (args-of node)]
    (if (not= 2 (count args))
      (second (core-call-result ctx node))
      (let [env (:env ctx)
            head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            {[text-contract mapper-contract] :params result :ret} (first (:arities type))
            source (eff ctx (infer ctx text))
            characters? (and (not= t/never source)
                             (not (every? #{(t/lit "")} (t/members env source)))
                             (not= :mismatch (:status (t/sub-result env source text-contract))))
            inputs [(t/class-type "java.lang.Character")]
            callback-context (when (and characters? (callback-node? ctx mapper))
                               (direct-callback-context inputs false))
            callback (infer ctx mapper callback-context)]
        (assignable! ctx text source text-contract)
        (when characters?
          (assignable! ctx mapper callback mapper-contract)
          (call-typed-value ctx mapper mapper callback [mapper] inputs))
        (if (some #{t/never} [source callback]) t/never result)))))

(defn- infer-list [ctx node]
  (let [h (first (:children node))
        args (args-of node)
        file (:file ctx)]
    (when (and (#{:sym :kw} (:op h))
               (some literal-directive? (:directives h)))
      (infer ctx h))
    (cond
      (::macros/malli-schema-declaration node) t/unknown
      (nil? h) {:t :coll :kind :seq :of t/never :jvm-class "clojure.lang.IPersistentList"}
      (= :kw (:op h))
      (let [[source default :as inputs] (mapv #(infer ctx %) args)]
        (cond
          (not (#{1 2} (count inputs))) (apply-arity! ctx node (parse/unparse h) [1 2] (count inputs))
          (some #(= :never (:t %)) inputs) t/never
          default (read-key ctx source (:val h) h default t/unknown)
          (= node (::tag-read ctx))
          (let [{:keys [type optional?]} (literal-path-step ctx (eff ctx source) h (:val h))]
            (t/with-assumption (if optional? (t/union type t/nil-t) type) (t/assumption source)))
          :else (read-key ctx source (:val h) h)))
      (not= :sym (:op h))
      (let [types (when (inline-callback? ctx h) (mapv #(infer ctx %) args))
            ft (t/resolve-t (:env ctx) (eff ctx (infer ctx h (some-> types direct-callback-context))))]
        (call-typed-value ctx node h ft args types))
      (contains? (:locals ctx) (:val h))
      (if-let [callback (deferred-callback ctx h)]
        (let [types (mapv #(infer ctx %) args)]
          (if (some #{t/never} types)
            t/never
            (let [ft (force-callback ctx callback (direct-callback-context types))]
              (apply-type ctx ft types node (str (:val h))))))
        (call-typed-value ctx node h (get-in ctx [:locals (:val h)]) args nil))
      :else
      (let [sym (:val h) n (name sym) source-head (env/head file node)
            resolved (env/resolve-sym file sym)
            own? (and (nil? (namespace resolved))
                      (contains? (get-in (:env ctx) [:ns-defs (:ns file)]) source-head))
            head (or (when-not own? (t/core-name file sym)) source-head)
            core-sym (if (namespace head) head (symbol "clojure.core" (name head)))
            extern? (= :extern (get-in ctx [:env :vars core-sym :source]))
            has-rule? (and (not own?) (not extern?) (not= (get-method special head) (get-method special ::none)))
            ;; An unqualified, unreferred head names a contract only when this
            ;; namespace itself defines that macro: never a function or core form.
            local-sym (symbol (str (:ns file)) (name source-head))
            contract-sym (cond (namespace resolved) resolved
                               (contains? (:macros (:env ctx)) local-sym) local-sym)
            origin (when contract-sym (get-in ctx [:env :var-imports contract-sym]))
            contract (or (get-in ctx [:env :macro-contracts contract-sym])
                         (when origin
                           (let [original (get-in ctx [:env :macro-contracts origin])]
                             (when (#{:binding-body :expression-args} (:shape original)) original)))
                         (when-let [target (get-in ctx [:env :expression-argument-forwarders (or origin contract-sym)])]
                           (forwarded-expression-contract (:env ctx) target)))
            spec-contract (when-not (:guards-disabled? ctx)
                            (or (get-in ctx [:env :spec-macro-contracts contract-sym])
                                (when origin (get-in ctx [:env :spec-macro-contracts origin]))))
            let-result-binding (or (get-in ctx [:env :let-result-macros contract-sym])
                                   (when origin (get-in ctx [:env :let-result-macros origin])))
            constructor (source-constructor (:env ctx) contract-sym)
            body-function (or (get-in ctx [:env :body-function-macros contract-sym])
                              (when origin (get-in ctx [:env :body-function-macros origin])))
            import-forwarder? (contains? (get-in ctx [:env :import-vars-forwarders]) contract-sym)
            _ (when (and (::transitive-strict (:opts ctx)) (not own?)
                         (#{'eval 'load 'load-file 'load-string 'require 'requiring-resolve 'resolve 'ns-resolve}
                          (t/core-name file sym)))
                (report! ctx h "TSP730-03" (str "strict scope cannot resolve the dependencies of " sym)))
            r (cond (#{:malli-defn :malli-defmethod} (:shape contract))
                    (do (report! ctx h "TSP7031"
                                 (str "macro " sym " does not match the supported top-level Malli declaration")
                                 :severity :warning)
                        t/unknown)
                    (= :setting-accessors (:shape contract))
                    (do (report! ctx h "TSP7031"
                                 (str "macro " sym " does not match the supported top-level setting declaration")
                                 :severity :warning)
                        t/unknown)
                    (= :arglists-defn (:shape contract))
                    (do (report! ctx h "TSP610-02"
                                 (str "macro " sym " expects a top-level function name and compatible parameter vectors"))
                        t/unknown)
                    (= :expression-args (:shape contract)) (check-macro-expressions ctx node sym args contract)
                    (= :vector-comprehension (:shape contract)) (check-vector-comprehension ctx node sym args)
                    (= :lint-as (:shape contract))
                    (if (macros/lint-as-shape? (:target contract) args)
                      (do (when coverage/*state* (coverage/trusted! ctx :lint-as))
                          (special ctx node (:target contract)))
                      (do (coverage/uncovered! ctx node :unsupported-macro-shape)
                          (report! ctx h "TSP610-02"
                                   (str "macro " sym " does not match the shape of " (:target contract))
                                   :reasons #{:unsupported-macro-shape}
                                   :related [{:file (:origin contract)
                                              :pos {:row 1 :col 1 :end-row 1 :end-col 1}
                                              :message "lint-as declaration"}])
                          (t/unknown-from :unsupported-macro)))
                    (= :malli-defendpoint (:shape contract)) (check-endpoint-body ctx h args contract)
                    contract (check-macro-body ctx node contract)
                    (and has-rule? (env/sequence-shape-vars core-sym)
                         (not (stable-proof-var? (:env ctx) core-sym)))
                    (if (some #{t/never} (mapv #(infer ctx %) args)) t/never t/unknown)
                    has-rule? (special ctx node head)
                    import-forwarder? (special ctx node 'potemkin/import-vars)
                    spec-contract (check-spec-macro ctx node contract-sym spec-contract args)
                    let-result-binding (check-let-result-macro ctx node let-result-binding args)
                    constructor (check-constructor-macro ctx node constructor args)
                    body-function (check-body-function-macro ctx node body-function args)
                    ;; a macro of Clojure itself without a rule yet: its body is not checked
                    (and (not own?) (not extern?) (core/stdlib-macro? core-sym))
                    (do (coverage/uncovered! ctx node :skipped-macro) (t/unknown-from :unsupported-macro))
                    :else ::none)
            cname (when (= ::none r) (java-static? ctx sym))
            constructor-sym (when (= ::none r) (dotted-constructor-symbol sym))]
        (cond
          (not= ::none r) r
          (and (nil? (namespace sym)) (str/starts-with? n ".-")) (instance-field-call ctx node (subs n 2))
          (and (nil? (namespace sym)) (str/starts-with? n ".") (> (count n) 1) (not= ".." n))
          (let [[target & arg-nodes] args]
            (method-call ctx node target h (subs n 1) arg-nodes :no-zero-arg-method))
          constructor-sym
          (constructor-call ctx node (t/resolve-class (:imports file) constructor-sym) args)
          cname (if (and (> (count n) 1) (str/starts-with? n "."))
                  (qualified-instance-call ctx node h cname args)
                  (java-call ctx node h cname n true args :no-methods
                             {:tags (java-parameter-tags h)}))
          (contains? (:macros (:env ctx)) (:sym (resolve-var (assoc ctx :quiet true) sym h)))
          (do (report! ctx h "TSP7031" (str "macro " sym " is not described: its body is not checked") :severity :warning)
              (coverage/uncovered! ctx node :skipped-macro)
              (t/unknown-from :unsupported-macro))
          :else
          (let [{full :sym :keys [type known-ns?]} (read-var ctx sym h :call)]
            (if type
              (call-typed-value ctx node h type args nil)
              (let [reason (cond known-ns? :missing-contract
                                 (qualified-symbol? resolved) :missing-extern
                                 (= (namespace full) (str (:ns file))) :unresolved-call
                                 :else :missing-contract)]
                (when (and (= :missing-extern reason)
                           (#{:warning :error} (get-in ctx [:opts :levels 'TSP711-02])))
                  (report! ctx h "TSP711-02" (str "no external declaration for " full)
                           :severity :warning :reasons #{reason}))
                (check-unknown-call ctx args reason)))))))))

(defn- literal-element-type [ctx types]
  (apply t/union (if (:preserve-literals? ctx) types (map widen types))))

(defn- computed-map-literal [ctx pairs static-keys types]
  (let [env (:env ctx)
        entries (mapv (fn [[_ vnode] literal-key [key-type value-type]]
                        (let [key-type (t/resolve-t env (eff ctx key-type))
                              key (if (some? literal-key) literal-key (map-lookup-key key-type))]
                          {:key key
                           :known? (or (some? key) (= :nil (:t key-type)))
                           :key-type key-type
                           :value-type (dissoc (check-key-value! ctx key vnode value-type) :fresh)}))
                      pairs static-keys (partition 2 types))
        known (filterv :known? entries)
        dynamic (remove :known? entries)
        shape (assoc empty-map-shape :fresh true
                     :req (into (array-map) (map (juxt :key :value-type)) known))
        index (when (and (seq dynamic) (every? #(not (#{:unknown :any} (get-in % [:key-type :t]))) dynamic))
                {:t :map-of :k (apply t/union (map :key-type dynamic))
                 :v (apply t/union (map :value-type dynamic))})
        result (cond
                 (or (some #{t/never} types)
                     (and (next known) (not (apply distinct? (map :key known))))) t/never
                 (empty? dynamic) shape
                 (and index (seq known)) (assoc shape :complete-keys? false :map-index index)
                 index (length/with-bounds index (count entries) (count entries))
                 :else (t/prim :map))]
    (t/with-assumption result (some t/assumption types))))

(defn- infer* [ctx node]
  (case (:op node)
    :str (t/lit (:val node))
    :char (t/class-type "java.lang.Character")
    :num (t/lit (:val node))
    :kw (t/lit (:val node))
    :bool (t/lit (:val node))
    :nil t/nil-t
    :opaque (t/unknown-from :unsupported-reader-form)
    :var (var-reference ctx (:children node))
    :regex (regex-literal-type node)
    :sym (let [s (:val node)
               cname (java-static? ctx s)
               class-name (class-symbol-name ctx node)]
           (cond (contains? (:locals ctx) s) (get-in ctx [:locals s])
                 class-name (class-object-type class-name)
                 cname (let [{:keys [field reason]} (java/field-contract cname (name s) true)]
                         (when reason (unavailable-java-contract! ctx node cname reason))
                         (cond field (java-field-type field)
                               reason (t/unknown-from :unresolved-java)
                               :else t/unknown))
                 :else (let [{:keys [sym type]} (read-var ctx s node :value)
                             entry (get-in ctx [:env :vars sym])]
                         (cond-> (or type t/unknown)
                           (and (= :fn (:t type)) (:parts entry)
                                (= 1 (get-in ctx [:env :root-definitions sym]))
                                (not (dynamic-definition? entry)))
                           (vary-meta assoc ::t/native-closure true)))))
    :vector (let [items (mapv #(dissoc (infer ctx %) :fresh) (:children node))]
              (if (some #{t/never} items)
                t/never
                (cond-> (t/tuple items (literal-element-type ctx items))
                  (compiler-vector-class ctx node) (assoc :jvm-class "clojure.lang.PersistentVector"))))
    :set (let [items (:children node)
               types (mapv #(infer ctx %) items)
               elements (if (every? finite-value? types)
                          (apply t/union types)
                          (literal-element-type ctx types))
               size (count items)
               minimum (if (every? literal-node? items)
                         (count (set (map :val items)))
                         (if (zero? size) 0 1))]
           (if (some #{t/never} types)
             t/never
             (length/with-bounds {:t :coll :kind :set :of elements} minimum size)))
    :map (let [children (:children node)
               pairs (partition 2 children)
               static-keys (map map-literal-key (map first pairs))]
           (when (:missing-directive-target (peek children))
             (literal-directives ctx (peek children)))
           (if (every? some? static-keys)
             (let [fields (mapv (fn [[k v] kk]
                                  (let [_ (when (some literal-directive? (:directives k)) (infer ctx k))
                                        vty (check-key-value! ctx kk v (infer ctx v))]
                                    (when (and (qualified-keyword? kk) (not (get-in (:env ctx) [:specs kk]))
                                               (contains? (:key-nss (:env ctx)) (namespace kk))
                                               (or (:strict (:opts ctx)) (similar kk (keys (:specs (:env ctx))))))
                                      (report! ctx k "TSP2304" (str "no spec for " kk (hint-suffix kk (keys (:specs (:env ctx)))))))
                                    [kk (dissoc vty :fresh)]))
                                pairs static-keys)]
               (if (some #{t/never} (map second fields))
                 t/never
                 {:t :map :fresh true :inferred true :complete-keys? true :opt {}
                  :req (into (array-map) fields)}))
             (computed-map-literal ctx pairs static-keys (mapv #(infer ctx %) children))))
    :quote (quoted-data-type ctx (first (:children node)))
    :fn-lit (infer-callback ctx node nil)
    :list (infer-list ctx node)
    t/unknown))

(defn- infer-expression [ctx node callback-arity]
  (let [dirs (:directives node)
        find-d (fn [h] (first (filter #(= h (directive-head %)) dirs)))
        literal-dirs (literal-directives ctx node)
        satisfies (get literal-dirs 't/satisfies)
        before-trust (when satisfies @*trust*)
        ctx (if (and (#{:map :vector :set} (:op node))
                     (or (:preserve-literals? ctx) (get literal-dirs 't/const)))
              (assoc ctx :preserve-literals? true)
              (dissoc ctx :preserve-literals?))
        ty (if-let [callback (deferred-callback ctx node)]
             (force-callback ctx callback callback-arity)
             (if callback-arity (infer-callback ctx node callback-arity) (infer* ctx node)))
        ty (if (seq (:meta node))
             (if-let [h (check-hint! ctx node ty "type of the expression" :expression)]
               (if (= :sym (:op node)) ty (hinted-expression-type (:env ctx) ty h))
               ty)
             ty)
        ty (if-let [cast (find-d 't/cast)]
             (do (when coverage/*state* (coverage/original-type! ctx node ty))
                 (record-escape! ctx cast :cast)
                 (let [requested (parse-directive-type ctx cast)]
                   (cond
                     (= :never (:t ty)) ty
                     (never-type? (:env ctx) requested)
                     (do (report! ctx cast "TSP2322" "a cast cannot establish that this expression never returns")
                         ty)
                     :else (t/with-assumption requested :cast))))
             (if-let [any (find-d 't/any)]
               (do (when coverage/*state* (coverage/original-type! ctx node ty))
                   (record-escape! ctx any :any)
                   (if (= :never (:t ty)) ty (t/with-assumption t/any :any)))
               ty))]
    (when satisfies (check-satisfies! ctx node satisfies ty before-trust))
    (record! ctx node ty)))

(defn infer
  ([ctx node] (infer ctx node nil))
  ([ctx node callback-arity]
   (let [owner (when coverage/*state* (coverage/source-key ctx node))]
     (if owner
       (binding [coverage/*owner* owner] (infer-expression ctx node callback-arity))
       (infer-expression ctx node callback-arity)))))

;; ---- entry points ----

(def ^:private known-diagnostic-codes
  #{"TSP110-01" "TSP110-02" "TSP111-01" "TSP111-02" "TSP111-03" "TSP112-01" "TSP112-03"
    "TSP113-01" "TSP113-02" "TSP114-01" "TSP114-02" "TSP114-03" "TSP114-04" "TSP120-01" "TSP120-02"
    "TSP150-01" "TSP150-02" "TSP150-03"
    "TSP250-01" "TSP250-02" "TSP250-03"
    "TSP270-01" "TSP270-02" "TSP270-03"
    "TSP271-01" "TSP271-02" "TSP271-03" "TSP272-01" "TSP272-02" "TSP272-03"
    "TSP273-01" "TSP273-02" "TSP273-03"
    "TSP280-01" "TSP280-02" "TSP290-01"
    "TSP295-01" "TSP295-02" "TSP311-01" "TSP330-01" "TSP330-02" "TSP350-04" "TSP410-01" "TSP410-02" "TSP420-02" "TSP420-03" "TSP420-04"
    "TSP430-01" "TSP430-02" "TSP430-03" "TSP440-01" "TSP440-02" "TSP440-04"
    "TSP450-01" "TSP450-02" "TSP450-03" "TSP510-01" "TSP510-02"
    "TSP610-01" "TSP610-02"
    "TSP710-01" "TSP710-03" "TSP710-04" "TSP711-01" "TSP711-02"
    "TSP2304" "TSP2305" "TSP231-01" "TSP232-01" "TSP2322" "TSP2339" "TSP2345" "TSP2353"
    "TSP2531" "TSP2554" "TSP2578" "TSP2678" "TSP2741" "TSP2790" "TSP2791"
    "TSP7010" "TSP7020" "TSP7021" "TSP7022" "TSP7023" "TSP7025" "TSP7031" "TSP7032" "TSP721-01" "TSP722-01"
    "TSP730-01" "TSP730-02" "TSP730-03"
    "TSP8001" "TSP820-01" "TSP830-01" "TSP830-02" "TSP9001" "TSP9002" "TSP9003" "TSP9004" "TSP210-01" "TSP260-02"})

(defn- directive-children
  "Directive scope follows source code, not quoted data or opaque declarations.
  Keep directives on the boundary form itself, but do not inspect its contents.
  Ordinary collection expressions and function binding forms remain traversable."
  [file node]
  (when-not (or (#{:quote :var} (:op node))
                (and (= :list (:op node))
                     (let [head (env/head file node)]
                       (or (opaque-declarations head) (#{'quote 'set! 'var} head)))))
    (:children node)))

(defn- collect-ignores
  "Collect once from source AST, excluding data and opaque declaration contents.
  Invalid directives never enter matching and cannot themselves be ignored."
  [files forbidden]
  (reduce
    (fn [acc [file node d]]
      (let [args (rest (:children d))
            broad? (and (= 1 (count args)) (= :str (:op (first args))))
            code-node (when-not broad? (first args))
            code (when (= :sym (:op code-node)) (str (:val code-node)))
            reason (if broad? (first args) (second args))
            problem (cond
                      (:missing-directive-target node) "t/ignore has no following form"
                      (not (or broad? (= 2 (count args)))) "t/ignore requires [CODE] and a nonblank string reason"
                      (or (not= :str (:op reason)) (str/blank? (:val reason))) "t/ignore requires a nonblank string reason"
                      (and (not broad?) (not (known-diagnostic-codes code))) (str "unknown t/ignore code: " (parse/unparse code-node)))
            blocked? (contains? forbidden code)
            entry {:file file :pos (:pos node) :at (:pos d) :code code :reason (:val reason)}
            diagnostic {:severity :error :file file :pos (:pos d)}]
        (-> acc
            (update :count inc)
            (cond->
              problem (update :invalid conj (assoc diagnostic :code "TSP830-01" :message problem))
              (and (not problem) blocked?)
              (update :invalid conj (assoc diagnostic :code "TSP830-02"
                                           :message (str code " cannot be suppressed with t/ignore")))
              (not (or problem blocked?)) (update :valid conj entry)))))
    {:count 0 :valid [] :invalid []}
    (for [f files form (:forms f)
          node (tree-seq #(seq (directive-children f %)) #(directive-children f %) form)
          d (:directives node)
          :when (= 't/ignore (:val (first (:children d))))]
      [(:file f) node d])))

(defn- inside? [pos outer]
  (let [start (juxt :row :col) end (juxt :end-row :end-col)]
    (and (every? number? (concat (start pos) (end pos) (start outer) (end outer)))
         (not (neg? (compare (start pos) (start outer))))
         (neg? (compare (start pos) (end outer)))
         (not (pos? (compare (end pos) (end outer)))))))

(defn- diag-id [d]
  (let [identity [(:code d) (str (:file d))
                  (mapv #(get (:pos d) %) [:row :col :end-row :end-col])
                  (:message d)]
        digest (.digest (java.security.MessageDigest/getInstance "SHA-256")
                        (.getBytes (pr-str identity) java.nio.charset.StandardCharsets/UTF_8))]
    ;; 128 bits of SHA-256: stable across runs, with practical collision resistance.
    (.formatHex (java.util.HexFormat/of) digest 0 16)))

(defn- ignore-audit [total used matches]
  {:directives total
   :used (count used)
   :suppressed (->> matches
                    (keep (fn [[diagnostic {:keys [file at code reason] :as directive}]]
                            (when directive
                              (let [origin {:file file :pos at :code code :reason reason}]
                                {:diagnostic (assoc diagnostic :id (diag-id diagnostic))
                                 :directive (assoc origin :id (diag-id (assoc origin :message reason)))}))))
                    (sort-by (juxt (comp :file :diagnostic) (comp :row :pos :diagnostic)
                                   (comp :col :pos :diagnostic) (comp :code :diagnostic)))
                    vec)})

(defn- trust-sites [env escape-sites valid-ignores invalid-ignores]
  (concat (for [[kind sites] escape-sites [file pos] sites]
            {:kind kind :file file :pos pos})
          (for [{:keys [file at]} valid-ignores] {:kind :ignore :file file :pos at})
          (for [{:keys [file pos]} invalid-ignores] {:kind :ignore :file file :pos pos})
          (for [[sym guard] (:guards env) :when (= :trusted (:mode guard))
                :let [{:keys [file pos]} (get-in env [:vars sym])]]
            {:kind :guard :file file :pos pos :subject (str sym)})))

(defn- filter-warnings [diagnostics rules]
  (if (and (map? rules) (seq rules))
    (reduce (fn [[visible suppressed] {:keys [code severity reasons] :as diagnostic}]
              (let [rule (when (= :warning severity) (get rules (symbol code)))]
                (if (or (= :all rule)
                        (and (set? rule) (seq reasons) (every? rule reasons)))
                  [visible (inc suppressed)]
                  [(conj visible diagnostic) suppressed])))
            [[] 0] diagnostics)
    [diagnostics 0]))

(defn- check-source-file! [file env opts]
  (binding [t/*cur-ns* (:ns file)]
    (let [ctx {:env env :file (env/with-source-class-imports file (:source-class-imports env))
               :opts opts :locals {} :load-time? true}]
      (doseq [form (:forms file)] (infer ctx form)))))

(defn- check-with-cache! [file env opts key previous cache]
  (if (and (= key (:key previous)) (vector? (:diagnostics previous)) (map? (:escapes previous)))
    (do (swap! *diags* into (:diagnostics previous))
        (swap! *trust* update ::escape-sites #(merge-with into % (:escapes previous)))
        (vswap! cache update :reused inc)
        (vswap! cache assoc-in [:entries (:file file)] previous))
    (let [start (count @*diags*)
          prior (::escape-sites @*trust*)]
      (check-source-file! file env opts)
      (let [escapes (into {}
                          (keep (fn [[kind sites]]
                                  (let [added (set/difference sites (get prior kind #{}))]
                                    (when (seq added) [kind added]))))
                          (::escape-sites @*trust*))]
        (vswap! cache assoc-in [:entries (:file file)]
                {:key key :diagnostics (subvec @*diags* start) :escapes escapes})))))

(defn- check-files-with-class-resolutions
  [files opts]
  (let [source-files files
        validations (when (set? (:validated-specs opts)) (:validated-specs opts))
        files (cond->> files
                (true? (:brands opts)) (mapv #(assoc % :brands true))
                (seq validations) (mapv #(assoc % :validated-specs validations)))
        instance-selectors (get opts :malli-instance-selectors #{})
        valid-selectors? (and (set? instance-selectors) (every? qualified-symbol? instance-selectors))
        {:keys [files malli-registries]} (macros/prepare-files files (:macro-contracts opts)
                                                             (when valid-selectors? instance-selectors))
        [env0 env-diags] (env/build files (:extern-contracts opts) opts)
        built-in? #(or (contains? (:import-vars-forwarders env0) %)
                       (not= (get-method special %) (get-method special ::none)))
        compiled (macros/compile-contracts (get opts :macro-contracts {}) env0 built-in?)
        lint-as (macros/compile-lint-as (:lint-as opts) (::imported-lint-as opts)
                                        env0 (:contracts compiled) built-in?)
        env-diags (concat env-diags (:diagnostics compiled) (::lint-as-diagnostics opts) (:diagnostics lint-as)
                          (when-not valid-selectors?
                            [{:code "TSP9004" :file "typespec.edn" :pos externs/position
                              :message ":malli-instance-selectors must be a set of qualified symbols"}]))
        guard-env (assoc (merge env0 (macros/infer-source-contracts env0))
                         :macro-contracts (merge (:contracts compiled) (:contracts lint-as))
                         :malli-registries malli-registries
                         :assert-mode (:assert-mode opts)
                         :strict-nil (boolean (:strict-nil opts))
                         :nss (set (map :ns files)))
        guard-env (assoc guard-env :normal-guards (compile-normal-guards guard-env))
        guard-result (compile-guards guard-env opts)
        env (assoc guard-env :guards (:guards guard-result))
        scope (strict-namespaces/scopes files env)
        effects? (effects/active? files opts)
        cache (when-not effects? (::body-cache opts))
        cache-result (when cache (volatile! {:reused 0 :entries (sorted-map)}))
        catalog (when cache
                  (baseline/fingerprint
                   [(sort (keys (:specs env)))
                    (mapv (fn [[namespace names]] [namespace (sort names)]) (sort-by key (:ns-defs env)))]))
        guard-trust (count (filter #(= :trusted (:mode %)) (vals (:guards env))))]
    (binding [*diags* (atom (vec (map #(merge {:severity :error} %)
                                      (concat env-diags (:diagnostics guard-result) (:issues scope)))))
              *types* (when (or effects? (not (::diagnostics-only opts))) (atom []))
              *var-uses* (when (:track-uses opts) (atom #{}))
              *spec-uses* (when (:track-uses opts) (atom #{}))
              *ignores* (atom [])
              *trust* (atom (cond-> {:cast 0 :any 0 :ignore 0} (pos? guard-trust) (assoc :guard guard-trust)))
              coverage/*state* (when (::coverage opts)
                                 (atom (-> (coverage/inventory source-files env #(not= (get-method special %) (get-method special ::none)))
                                           (update :gaps into (::coverage-gaps opts)))))
              coverage/*owner* nil
              *rets* (atom {})]
      (check-multimethod-snapshots! env opts)
      (doseq [f files]
        (let [file-opts (cond-> opts
                          (contains? (:strict-ns scope) (:ns f)) (assoc :strict true ::strict-scope true)
                          (contains? (:transitive-ns scope) (:ns f)) (assoc ::transitive-strict true))]
          (if-let [dependency-key (get-in cache [:keys (:file f)])]
            (let [key [dependency-key catalog (select-keys file-opts [:strict ::strict-scope ::transitive-strict])]]
              (check-with-cache! f env file-opts key (get-in cache [:previous (:file f)]) cache-result))
            (check-source-file! f env file-opts))))
      (let [effect-result (when effects? (effects/check-project env opts @*types*))
            _ (when effect-result (swap! *diags* into (:diagnostics effect-result)))
            forbidden (into #{} (map str) (:forbid-ignore opts))
            {:keys [valid invalid] ignore-count :count} (collect-ignores files forbidden)
            {::keys [escape-sites] :as trust} @*trust*
            sites (when (or scope (::capture-trust-sites opts))
                    (vec (trust-sites env escape-sites valid invalid)))
            {:keys [scopes diagnostics]} (when scope
                                         (strict-namespaces/outcomes scope (concat @*diags* invalid)
                                                                     (into #{} (map :file) sites)))
            ;; Inner ranges win; equal ranges retain source directive order.
            ignores (sort-by (fn [i] [(- (or (:row (:pos i)) 0)) (- (or (:col (:pos i)) 0))
                                     (:end-row (:pos i)) (:end-col (:pos i))]) valid)
            hit (fn [d] (when-not (contains? forbidden (:code d))
                          (first (filter #(and (= (:file %) (:file d))
                                               (or (nil? (:code %)) (= (:code %) (:code d)))
                                               (inside? (:pos d) (:pos %))) ignores))))
            matches (mapv (juxt identity hit) (distinct (concat @*diags* diagnostics)))
            used (into #{} (keep second) matches)
            unmatched (keep (fn [[diagnostic directive]] (when-not directive diagnostic)) matches)
            unused (for [i ignores :when (not (used i))]
                     {:code "TSP2578" :severity :warning :file (:file i) :pos (:at i) :message "unused t/ignore: nothing to ignore here"})
            levels (:levels opts)
            report (->> (concat unmatched invalid unused)
                        (map #(if-let [l (get levels (symbol (:code %)))] (assoc % :severity l) %))
                        (remove #(= :off (:severity %))))
            [visible suppressed] (filter-warnings report (:suppress-warnings opts))
            trust (assoc (dissoc trust ::escape-sites)
                         :cast (count (:cast escape-sites))
                         :any (count (:any escape-sites))
                         :ignore ignore-count)
            ds (->> visible
                    (map #(assoc % :id (diag-id %)))
                    (sort-by (juxt :file #(:row (:pos %)) #(:col (:pos %)) :code)))]
        (cond-> {:diagnostics (vec ds) :types (if (::diagnostics-only opts) [] @*types*) :trust trust :env env
                 :uses (vec (sort-by (juxt :file (comp :row :pos) (comp :col :pos) :var :kind) (when *var-uses* @*var-uses*)))
                 :spec-uses (vec (sort-by (juxt :file (comp :row :pos) (comp :col :pos) :spec) (when *spec-uses* @*spec-uses*)))
                 :sigs (if (::diagnostics-only opts)
                         {}
                         (into {} (for [sym (keys (:vars env))]
                                    [sym (var-type {:env env :opts opts} sym)])))}
          (pos? suppressed) (assoc :suppressed-warnings suppressed)
          effect-result (assoc :effects (:report effect-result))
          (seq scopes) (assoc :strict-namespaces scopes)
          cache-result (assoc ::body-cache @cache-result)
          coverage/*state* (assoc :coverage
                                  (coverage/report @coverage/*state* env
                                                   (cond-> {:strict (boolean (:strict opts)) :strict-nil (boolean (:strict-nil opts))
                                                            :strict-namespaces (mapv #(select-keys % [:namespace :mode]) scopes)}
                                                     (#{:enabled :disabled} (:assert-mode opts)) (assoc :assert-mode (:assert-mode opts))
                                                     (destructuring/dialect (:clojure opts)) (assoc :clojure (:clojure opts)))
                                                   trust (map (fn [d] (assoc d :id (diag-id d)))
                                                              (concat (map first matches) invalid unused))))
          (::capture-trust-sites opts) (assoc ::trust-sites sites)
          (:audit-ignores opts) (assoc :ignore-audit (ignore-audit ignore-count used matches)))))))

(defn check-files
  "Checks parsed files. With ::diagnostics-only, omit expression types and the signature index."
  [files opts]
  (binding [t/*class-resolutions* (atom {})]
    (check-files-with-class-resolutions files opts)))
