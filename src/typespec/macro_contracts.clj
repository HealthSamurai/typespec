(ns typespec.macro-contracts
  "Source-derived Spec checks and opt-in, trusted binding-body assumptions.
  No macros are loaded, expanded or executed. Contracts describe argument expressions,
  body bindings, or the shape of function declarations.
  :macro-contracts {qualified/macro {:shape :binding-body
                                   :bindings [type-at-index-0 ...] :ret type}}.
  By default a vector of distinct simple symbols precedes the body. Contracts
  can also describe leading expressions and optional expressions in that vector."
  (:require [clojure.core.specs.alpha]
            [clojure.spec.alpha :as s]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [typespec.env :as env]
            [typespec.length :as length]
            [typespec.parse :as parse]
            [typespec.parallel :as parallel]
            [typespec.timings :as timings]
            [typespec.types :as t]))

(defn- malli-schema-options? [contract]
  (and (boolean? (get contract :read-schemas? false))
       (or (not (contains? contract :registry-def))
           (let [registry-def (:registry-def contract)]
             (and (qualified-symbol? registry-def) (not= "clojure.core" (namespace registry-def)))))))

(defn- malli-definition? [contract]
  (and (map? contract)
       (= :malli-defn (:shape contract))
       (every? #{:shape :private? :read-schemas? :registry-def} (keys contract))
       (boolean? (get contract :private? false))
       (malli-schema-options? contract)))

(defn- setting-definition? [contract]
  (and (map? contract)
       (= :setting-accessors (:shape contract))
       (every? #{:shape :read-types?} (keys contract))
       (boolean? (get contract :read-types? false))))

(defn- arglists-definition? [contract]
  (and (map? contract) (= :arglists-defn (:shape contract))
       (every? #{:shape :read-schemas? :registry-def :return-schema-ns} (keys contract))
       (malli-schema-options? contract)
       (let [schema-ns (:return-schema-ns contract)]
         (if (:read-schemas? contract)
           (and (string? schema-ns) (not (str/blank? schema-ns)) (not (str/includes? schema-ns "/")))
           (nil? schema-ns)))))

(defn- malli-function-definition? [contract]
  (and (map? contract) (= :malli-fn (:shape contract))
       (every? #{:shape :read-schemas? :registry-def} (keys contract))
       (malli-schema-options? contract)))

(defn- malli-method-definition? [contract]
  (and (map? contract)
       (= :malli-defmethod (:shape contract))
       (every? #{:shape :read-schemas? :registry-def} (keys contract))
       (malli-schema-options? contract)))

(defn- deferred-body-definition? [contract]
  (and (map? contract)
       (= :deferred-body (:shape contract))
       (every? #{:shape :ret :loop?} (keys contract))
       (boolean? (:loop? contract false))))

(defn- int-case-label? [value]
  (and (integer? value) (<= Integer/MIN_VALUE value Integer/MAX_VALUE)))

(defn- codepoint-case-definition? [contract]
  (and (map? contract) (= :codepoint-case (:shape contract))
       (every? #{:shape :label-groups} (keys contract))
       (map? (get contract :label-groups {}))
       (every? (fn [[key values]]
                 (and (keyword? key) (vector? values) (seq values) (every? int-case-label? values)))
               (:label-groups contract))))

(defn- named-function-body-definition? [contract]
  (and (map? contract) (= :named-function-body (:shape contract))
       (every? #{:shape :namespace-prefix? :option-keys :malli? :read-schemas? :registry-def} (keys contract))
       (boolean? (get contract :namespace-prefix? false))
       (boolean? (get contract :malli? false))
       (if (:malli? contract)
         (malli-schema-options? contract)
         (not-any? #(contains? contract %) [:read-schemas? :registry-def]))
       (set? (get contract :option-keys #{}))
       (every? keyword? (:option-keys contract))))

(defn- expression-args-definition? [contract]
  (and (map? contract) (= :expression-args (:shape contract))
       (every? #{:shape :ret :sig :evaluation :format} (keys contract))
       (or (not (contains? contract :format))
           (let [options (:format contract)]
             (and (not (contains? contract :sig)) (map? options)
                  (every? #{:index :literal-message? :throwable-first?} (keys options))
                  (nat-int? (:index options))
                  (boolean? (:literal-message? options false))
                  (boolean? (:throwable-first? options false)))))
       (#{:eager :conditional} (get contract :evaluation :eager))
       (not (and (contains? contract :ret) (contains? contract :sig)))))

(defn- endpoint-definition? [contract]
  (and (map? contract)
       (= :malli-defendpoint (:shape contract))
       (every? #{:shape :read-schemas? :registry-def :coerce-nil-maps?} (keys contract))
       (boolean? (:coerce-nil-maps? contract false))
       (malli-schema-options? contract)))

(defn- keyword-options [nodes]
  (loop [remaining (seq nodes) options {}]
    (if remaining
      (let [key (first remaining)
            values (next remaining)]
        (when (and values (= :kw (:op key)))
          (recur (next values) (assoc options (:val key) (first values)))))
      options)))

(defn- schema-options [node]
  (when (and (= :map (:op node)) (empty? (:directives node))
             (every? (comp empty? :directives) (:children node)))
    (keyword-options (:children node))))

(defn- schema-metadata-key? [key]
  (or (#{:description :title :error/message :error/fn :default :json-schema :api/regex} key)
      (#{"decode" "encode" "json-schema"} (namespace key))))

(defn- malli-schema-children [args]
  (if (= :map (:op (first args)))
    (when-let [options (schema-options (first args))]
      (when (every? schema-metadata-key? (keys options)) (rest args)))
    (or args [])))

(defn- malli-arguments [args]
  (if (and (= :nil (:op (first args))) (empty? (:directives (first args))))
    (rest args)
    args))

(def ^:private malli-open-map
  (with-meta {:t :map :req {} :opt {} :inferred true} {::plain-map true}))

(def ^:private malli-regex-contract
  (with-meta (t/class-type "java.lang.CharSequence") {::t/unchecked-contract true}))

(def ^:private malli-builtin-types
  {:any t/any
   :string (t/prim :string)
   :int t/fixed-integer-type
   :boolean (t/prim :boolean)
   :keyword (t/prim :keyword)
   :symbol (t/prim :symbol)
   :qualified-keyword (t/qualification-target 'qualified-keyword?)
   :qualified-symbol (t/qualification-target 'qualified-symbol?)
   :uuid (t/prim :uuid)
   :map (with-meta (t/prim :map) {::plain-map true})
   :some t/some-t
   :nil t/nil-t})

(defn- malli-optional-field [node]
  (when-let [options (schema-options node)]
    (let [optional (:optional options)]
      (when (and (every? #(or (= :optional %) (schema-metadata-key? %)) (keys options))
                 (contains? #{nil :nil :bool} (:op optional)))
        (true? (:val optional))))))

(defn- malli-input-type [context read-schema schema]
  ;; Only annotate existing unknown leaves. A failed read elsewhere can
  ;; invalidate a whole schema or cause a different interpretation to win.
  (or (when read-schema (read-schema schema))
      (when (and (::source-file context) (:pos schema) (not (:synthetic schema)))
        (t/with-unknown-source
         t/unknown
         (cond-> {:reason (if read-schema :unresolved-malli-schema :malli-schema-reading-disabled)
                  :file (::source-file context) :pos (:pos schema)}
           (= :sym (:op schema)) (assoc :symbol (str (:val schema))))))
      t/unknown))

(defn- malli-map-entry [context read-schema entry]
  (let [[key & args] (:children entry)
        [properties schema] (case (count args) 1 [nil (first args)] 2 args nil)
        optional? (when properties (malli-optional-field properties))]
    (when (and (= :vector (:op entry)) (empty? (:directives entry)) (= :kw (:op key))
               (not= :malli.core/default (:val key)) schema
               (or (nil? properties) (some? optional?)))
      [(if optional? :opt :req) (:val key) (malli-input-type context read-schema schema)])))

(defn- malli-map-closure [shape closed]
  (cond-> (vary-meta shape assoc ::closed closed)
    (true? closed) (assoc :complete-keys? true :exact-keys? true)))

(defn- malli-map-type [context read-schema args]
  (let [[options entries] (if (= :map (:op (first args)))
                            [(schema-options (first args)) (rest args)]
                            [{} args])
        closed (:closed options)]
    (when (and options (every? #(or (= :closed %) (schema-metadata-key? %)) (keys options))
               (contains? #{nil :nil :bool} (:op closed)))
      (when-let [shape (reduce (fn [shape entry]
                                 ;; Visit siblings even in an invalid map to preserve the schema reader budget.
                                 (let [[section key type] (malli-map-entry context read-schema entry)]
                                   (when (and shape section
                                              (not (contains? (:req shape) key))
                                              (not (contains? (:opt shape) key)))
                                     (cond-> (update shape section assoc key type)
                                       (and (= :opt section) (::source-file context) (:pos entry)
                                            (not (:synthetic entry)))
                                       (t/with-map-key-presence-source
                                        key {:file (::source-file context) :pos (:pos entry)
                                             ::optional-key key})))))
                               malli-open-map entries)]
        (cond-> shape
          closed (malli-map-closure (:val closed))
          (and (true? (:val closed)) (::source-file context) (:pos closed) (not (:synthetic closed)))
          (vary-meta assoc ::t/closed-map-site {:file (::source-file context) :pos (:pos closed)}))))))

(defn- malli-map-prefix [type]
  (or (-> type meta ::map-prefix)
      (when (-> type meta ::plain-map) type)))

(defn- conjoin-interfaces [left right]
  (when (and (= :class (:t left) (:t right))
             (not (:java-type-args left)) (not (:java-type-args right))
             (every? #(some-> ^Class (t/load-class (:name %)) .isInterface) [left right]))
    (let [names (into (sorted-set (:name left) (:name right))
                      (concat (:interfaces left) (:interfaces right)))]
      (when (next names)
        (assoc (if (::t/class-origin (meta left)) left right)
               :name (first names) :interfaces (vec (rest names))
               :as (str "(s/and " (str/join " " names) ")"))))))

(defn- malli-and-types [first-type more]
  (-> (reduce (fn [left right]
                (or (t/conjoin-open-map-rows left right)
                    (conjoin-interfaces left right)
                    (t/predicate-intersection [left right])))
              first-type more)
      (vary-meta dissoc ::plain-map ::map-prefix ::and-constraints)
      (vary-meta assoc ::t/unchecked-contract true)))

(defn- malli-map-and [prefix constraints]
  (-> (malli-and-types prefix constraints)
      (vary-meta assoc ::map-prefix prefix ::and-constraints constraints)))

(declare merge-malli-maps)

(defn- merge-malli-map-prefixes [left right]
  (let [fields (for [section [:req :opt]
                     [key type] (get right section)]
                 [section key type])
        left-sites (::t/map-key-presence-sources (meta left))
        sites (merge (when (seq left-sites)
                       (reduce dissoc left-sites (concat (keys (:req right)) (keys (:opt right)))))
                     (::t/map-key-presence-sources (meta right)))
        owner (if (contains? (meta right) ::closed) right left)
        closure (find (meta owner) ::closed)
        site (::t/closed-map-site (meta owner))]
    (cond-> (reduce (fn [shape [section key right-type]]
                      (let [left-type (or (get-in shape [:req key]) (get-in shape [:opt key]))
                            type (if (and (malli-map-prefix left-type) (malli-map-prefix right-type))
                                   (merge-malli-maps left-type right-type)
                                   right-type)
                            other (if (= :req section) :opt :req)]
                        (-> shape (update other dissoc key) (assoc-in [section key] type))))
                    (assoc malli-open-map :req (get left :req {}) :opt (get left :opt {}))
                    fields)
      (seq sites) (vary-meta assoc ::t/map-key-presence-sources sites)
      site (vary-meta assoc ::t/closed-map-site site)
      closure (malli-map-closure (val closure)))))

(defn- merge-malli-maps [left right]
  (let [prefix (merge-malli-map-prefixes (malli-map-prefix left) (malli-map-prefix right))]
    (if (or (-> left meta ::map-prefix) (-> right meta ::map-prefix))
      (malli-map-and prefix (into (vec (-> left meta ::and-constraints))
                                 (-> right meta ::and-constraints)))
      prefix)))

(defn- malli-merge-type [read-schema children]
  (let [types (mapv read-schema children)]
    (when (and (seq types) (every? malli-map-prefix types))
      (reduce merge-malli-maps types))))

(defn- malli-and-type [[first-type & more :as types]]
  (if-let [prefix (malli-map-prefix first-type)]
    (malli-map-and prefix (into (vec (-> first-type meta ::and-constraints)) (keep identity) more))
    (when-let [[known & more] (seq (keep identity types))]
      (malli-and-types known more))))

(defn- malli-literal-type [node]
  (when (empty? (:directives node))
    (case (:op node)
      :nil t/nil-t
      (:str :kw :bool) (t/lit (:val node))
      :num (let [value (:val node)]
             (when-not (Double/isNaN (double value))
               (assoc (t/lit value) :ambiguous-number-box? true)))
      (:quote :list) (some-> (parse/quoted-symbol node) t/lit)
      nil)))

(defn- malli-enum-type [children]
  (let [members (mapv malli-literal-type children)]
    (when (and (seq members) (every? some? members))
      (apply t/union members))))

(defn- malli-multi-branch [read-schema entry]
  (let [[tag & data] (:children entry)
        [schema & extra] (malli-schema-children data)]
    (when (and (= :vector (:op entry)) (empty? (:directives entry)) schema (empty? extra))
      (when-let [key (malli-literal-type tag)]
        (when-let [type (read-schema schema)]
          [(:val key) type])))))

(defn- malli-dispatch-branch [dispatch tags [tag branch]]
  (cond
    (not (keyword? dispatch)) branch
    (= :malli.core/default tag)
    ;; A default branch cannot accept an explicit dispatch value, even
    ;; when its schema would otherwise accept every string or keyword.
    (let [field (get-in branch [:req dispatch])
          excluded (get tags (:name field))]
      (if (and (seq excluded) (= :map (:t branch)) (= (t/prim (:name field)) field))
        (assoc-in branch [:req dispatch ::t/excluded-tags] excluded)
        branch))

    (or (keyword? tag) (string? tag))
    (let [tag-type (t/lit tag)]
      (apply t/union
             (for [member (t/members {} branch)]
               (cond
                 (= (t/prim :map) member)
                 {:t :map :req {dispatch tag-type} :opt {} :inferred true}

                 (= :map (:t member))
                 (let [declared (or (get-in member [:req dispatch]) (get-in member [:opt dispatch]))]
                   (if (or (and (:exact-keys? member) (nil? declared))
                           (and declared (= :mismatch (:status (t/sub-result {} tag-type declared)))))
                     t/never
                     (-> member (assoc-in [:req dispatch] tag-type) (update :opt dissoc dispatch))))

                 :else member))))
    :else branch))

(defn- malli-multi-options [properties]
  (when-let [options (schema-options properties)]
    (when (and (#{:sym :kw :list :set :map :var :fn-lit :vector} (:op (:dispatch options)))
               (every? #(or (= :dispatch %) (schema-metadata-key? %)) (keys options)))
      options)))

(defn- malli-multi-type [read-schema [properties & entries]]
  (when-let [options (malli-multi-options properties)]
    (let [branches (mapv (partial malli-multi-branch read-schema) entries)]
      (when (and (seq branches) (every? some? branches) (apply distinct? (map first branches)))
        (let [dispatch (when (= :kw (:op (:dispatch options))) (:val (:dispatch options)))
              tags (map first branches)
              explicit {:string (into #{} (filter string?) tags)
                        :keyword (disj (into #{} (filter keyword?) tags) :malli.core/default)}]
          (-> (apply t/union (map (partial malli-dispatch-branch dispatch explicit) branches))
              (vary-meta dissoc ::plain-map)
              (vary-meta assoc ::t/unchecked-contract true)))))))

(defn- source-schema-symbol [context sym]
  (when-not (contains? (:locals context) sym)
    (let [target (env/resolve-sym context sym)]
      (if (simple-symbol? target) (symbol (str (:ns context)) (name target)) target))))

(defn- source-schema-initializer [context sym]
  (get-in context [::literal-schema-vars (source-schema-symbol context sym) :schema]))

(defn- malli-integer-bound [context node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (let [initializer (if (= :sym (:op node))
                        (source-schema-initializer context (:val node))
                        node)]
      (when (= :num (:op initializer))
        (:val initializer)))))

(defn- malli-length-bounds [context properties]
  (if-not properties
    [0 nil]
    (when-let [options (schema-options properties)]
      (let [bounds (update-vals (select-keys options [:min :max]) (partial malli-integer-bound context))]
        (when (and (every? #(or (contains? bounds %) (schema-metadata-key? %)) (keys options))
                   (every? #(and (integer? %) (<= 0 % Integer/MAX_VALUE)) (vals bounds)))
          (let [lower (get bounds :min 0)
                upper (:max bounds)]
            (when (or (nil? upper) (<= lower upper)) [lower upper])))))))

(defn- malli-int-type [context properties]
  (when-let [options (if properties (schema-options properties) {})]
    (let [bounds (update-vals (select-keys options [:min :max]) (partial malli-integer-bound context))]
      (when (and (every? #(or (contains? bounds %) (schema-metadata-key? %)) (keys options))
                 (every? integer? (vals bounds)))
        (if (seq bounds)
          (let [lower (max Long/MIN_VALUE (get bounds :min Long/MIN_VALUE))
                upper (min Long/MAX_VALUE (get bounds :max Long/MAX_VALUE))]
            (t/fixed-int-range lower (inc' upper)))
          t/fixed-integer-type)))))

(defn- malli-collection-type [context kind read-schema map-schema? args]
  (let [[properties schemas] (if (= :map (:op (first args))) [(first args) (rest args)] [nil args])
        [lower upper] (malli-length-bounds context properties)
        map-of? (= kind :map-of)]
    (when (and (some? lower) (= (if map-of? 2 1) (count schemas)))
      (let [type (if map-of?
                   (let [[key value] (map #(malli-input-type context read-schema %) schemas)]
                     {:t :map-of :k key :v value})
                   (let [schema (first schemas)
                         element (malli-input-type context read-schema schema)]
                     ;; A shallow proof can inform reads without replacing the opaque contract.
                     (cond-> {:t :coll :kind kind :of element}
                       (and (= :unknown (:t element)) (not (:non-nil? element)) (map-schema? schema))
                       (assoc :seqable-element (t/non-nil-leaf element)))))]
        (let [bounded (length/with-bounds type lower upper)]
          (cond-> bounded
            (and (length/constrained? bounded) (::source-file context)
                 (:pos properties) (not (:synthetic properties)))
            (vary-meta assoc ::t/length-origin
                       {:file (::source-file context) :pos (:pos properties)
                        :message (str "Malli collection length " (length/describe bounded))})))))))

(defn- malli-positional-arrow [alternatives ret]
  (when (and (seq alternatives) ret)
    (with-meta {:t :fn :arities (mapv #(hash-map :params % :ret ret) alternatives)}
      {::t/unchecked-contract true})))

(defn- malli-named-entry [entry]
  (when (and (= :vector (:op entry)) (empty? (:directives entry)))
    (let [[tag & args] (:children entry)
          [schema & extra] (malli-schema-children (malli-arguments args))]
      (when (and schema (empty? extra))
        (when-let [literal (malli-literal-type tag)]
          [(:val literal) schema])))))

(defn- malli-named-children [elements]
  (when (some? elements)
    (let [entries (mapv malli-named-entry elements)]
      (when (and (every? some? entries) (apply distinct? (map first entries)))
        (mapv second entries)))))

(def ^:private malli-positional-tags #{:cat :catn})

(defn- malli-sequence-expression? [node]
  (case (:op node)
    :kw (malli-positional-tags (:val node))
    :vector (malli-positional-tags (:val (first (:children node))))
    false))

(defn- malli-position-types [read-schema elements]
  (when (some? elements)
    (let [groups (mapv (fn [node]
                         (when-let [type (read-schema node)]
                           (if (::sequence-expression (meta type))
                             (when (malli-sequence-expression? node) (:items type))
                             [type])))
                       elements)]
      (when (every? some? groups) (into [] cat groups)))))

(defn- malli-positional-shape [alternatives]
  (vary-meta (apply t/union (map #(assoc (t/tuple %) :kind :sequential) alternatives))
             assoc ::sequence-expression true ::position-alternatives alternatives))

(defn- malli-optional-position? [node]
  (let [head (first (:children node))]
    (and (= :vector (:op node)) (= :kw (:op head)) (= :? (:val head))
         (empty? (:directives node)) (empty? (:directives head)))))

(defn- malli-positional-alternatives [read-schema elements]
  (let [tail (last elements)]
    (if (malli-optional-position? tail)
      (let [[schema & more] (malli-schema-children (malli-arguments (rest (:children tail))))]
        (when (and schema (empty? more))
          (let [prefix (malli-position-types read-schema (or (butlast elements) []))
                suffix (malli-position-types read-schema [schema])]
            (when (and prefix suffix)
              (cond-> [prefix] (seq suffix) (conj (into prefix suffix)))))))
      (when-let [positions (malli-position-types read-schema elements)]
        [positions]))))

(defn- malli-positional-type [read-schema elements]
  (when-let [alternatives (malli-positional-alternatives read-schema elements)]
    (malli-positional-shape alternatives)))

(defn- malli-arrow-type [read-schema children]
  (let [[input output] children]
    (when (and (<= 2 (count children) 3) (malli-sequence-expression? input))
      (malli-positional-arrow (::position-alternatives (meta (read-schema input))) (read-schema output)))))

(defn- malli-function-type [read-schema children]
  (when (and (seq children)
             (every? #(and (= :vector (:op %)) (#{:=> :->} (:val (first (:children %))))) children))
    (let [signatures (mapv (comp :arities read-schema) children)
          arities (into [] cat signatures)]
      (when (and (every? seq signatures) (<= (count (filter next signatures)) 1)
                 (apply distinct? (map (comp count :params) arities)))
        (with-meta {:t :fn :arities arities} {::t/unchecked-contract true})))))

(defn- malli-predicate-schema [context children]
  (let [[predicate & more] children]
    (when (and predicate (empty? more))
      (let [nodes (take 65 (tree-seq :children :children predicate))]
        (when (and (<= (count nodes) 64) (every? (comp empty? :directives) nodes))
          (let [type (t/callable-predicate-type context (parse/node->data predicate))]
            ;; A non-nil predicate alone says nothing about the result's shape.
            (if (= t/some-t type)
              (with-meta (t/non-nil-leaf t/unknown) (meta type))
              type)))))))

(defn- malli-alternatives [read-schema children]
  (let [branches (mapv read-schema children)]
    (when (and (seq branches) (every? some? branches))
      (vary-meta (apply t/union branches) dissoc ::plain-map))))

(defn- core-form-head [file node]
  (let [head (first (:children node))]
    (when (and (= :list (:op node)) (= :sym (:op head))
               (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [node head]))
      (t/core-name file (:val head)))))

(defn- literal-map-keys [node]
  ;; Values need not be constants. Never evaluate them to obtain an enum.
  (when (and (= :map (:op node)) (empty? (:directives node)) (not (env/tag-node node))
             (even? (count (:children node))) (<= (count (:children node)) 512))
    (let [nodes (take-nth 2 (:children node))]
      (when (every? #(and (#{:kw :str :num :bool} (:op %)) (empty? (:directives %))
                          (not (env/tag-node %))) nodes)
        nodes))))

(defn- enum-source [context node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (if (= :sym (:op node))
      (source-schema-initializer context (:val node))
      node)))

(defn- malli-literal-enum [context node]
  (let [unstable (::unstable-enum-operators context)]
    (when (and (not (contains? unstable 'clojure.core/into)) (= 'into (core-form-head context node)))
      (let [[_ prefix collection & extra] (:children node)
            [kind & args] (:children prefix)
            values (enum-source context collection)
            members (cond
                      (#{:vector :set} (:op values)) (:children values)
                      (and (not (contains? unstable 'clojure.core/keys))
                           (= 'keys (core-form-head context collection))
                           (= 2 (count (:children collection))))
                      (literal-map-keys (enum-source context (second (:children collection)))))]
        (when (and members (empty? extra) (= :vector (:op prefix)) (= :kw (:op kind)) (= :enum (:val kind))
                   (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [prefix kind]))
          (malli-enum-type (malli-schema-children (malli-arguments (into (vec args) members)))))))))

(def ^:private malli-map-utilities '#{malli.util/dissoc malli.util/select-keys})

(defn- literal-schema-key? [node]
  (and (= :kw (:op node)) (empty? (:directives node)) (not (env/tag-node node))))

(defn- malli-map-utility [context read-schema node]
  (let [[head source keys-node & extra] (:children node)]
    (when (and source keys-node (empty? extra) (= :sym (:op head))
               (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [node head keys-node]))
      (let [operator (source-schema-symbol context (:val head))]
        (when (and (malli-map-utilities operator) (not (contains? (::unstable-map-utilities context) operator)))
          (let [transform
                (case operator
                  malli.util/dissoc (when (literal-schema-key? keys-node)
                                     #(dissoc % (:val keys-node)))
                  malli.util/select-keys
                  (let [keys-node (if (= :sym (:op keys-node))
                                    (source-schema-initializer context (:val keys-node))
                                    keys-node)
                        members (:children keys-node)]
                    (when (and (#{:vector :set} (:op keys-node)) (empty? (:directives keys-node))
                               (not (env/tag-node keys-node)) (<= (bounded-count 257 members) 256)
                               (every? literal-schema-key? members))
                      (let [keys (mapv :val members)]
                        #(select-keys % keys)))))]
            (when transform
              (let [shape (read-schema source)]
                (when (-> shape meta ::plain-map)
                  (cond-> (-> shape (update :req transform) (update :opt transform))
                    (::t/map-key-presence-sources (meta shape))
                    (vary-meta update ::t/map-key-presence-sources transform)))))))))))

(defn- malli-regex-type [context node]
  (cond-> malli-regex-contract
    (and (::source-file context) (:pos node))
    (vary-meta assoc ::t/class-origin
               ^{::argument-reason :malli-regex}
               {:file (::source-file context) :pos (:pos node)
                :message "Malli regex schema accepts java.lang.CharSequence values"})))

(defn- malli-regex-pattern? [context pattern]
  (when (empty? (:directives pattern))
    (case (:op pattern)
      (:regex :str) true
      :sym (= :regex (:op (source-schema-initializer context (:val pattern))))
      :list (and (= 're-pattern (core-form-head context pattern))
                 (= 2 (count (:children pattern))))
      false)))

(defn- callback-declaration [context node type]
  (when type
    (cond-> type
      (and (::source-file context) (:pos node) (not (:synthetic node)))
      (vary-meta assoc ::t/callback-declaration
                 {:file (::source-file context) :pos (:pos node)
                  :message "Malli callback arity declared here"}))))

(defn- malli-vector-type [context read-schema read-conjuncts map-schema? node]
  (let [[head & args] (:children node)
        kind (:val head)
        args (malli-arguments args)
        children (malli-schema-children args)]
    (when (and (= :kw (:op head)) (empty? (:directives head)))
      (case kind
        :string (when (<= (count args) 1)
                  (when-let [[lower upper] (malli-length-bounds context (first args))]
                    (length/with-bounds (t/prim :string) lower upper)))
        :int (when (<= (count args) 1) (malli-int-type context (first args)))
        (:schema :ref) (let [[child & more] children]
                         (when (and child (empty? more)
                                    (or (= :schema kind)
                                        (and (= :kw (:op child)) (qualified-keyword? (:val child)))))
                           (let [type (read-schema child)]
                             (if (and type (= :schema kind))
                               (vary-meta type dissoc ::sequence-expression ::position-alternatives)
                               type))))
        :and (malli-and-type (read-conjuncts children))
        :merge (malli-merge-type read-schema children)
        :multi (malli-multi-type read-schema args)
        :re (let [[pattern & more] children]
              (when (and (empty? more) (malli-regex-pattern? context pattern))
                (malli-regex-type context node)))
        :cat (malli-positional-type read-schema children)
        :catn (malli-positional-type read-schema (malli-named-children children))
        (:=> :-> :function)
        (callback-declaration
         context node
         (case kind
           :=> (malli-arrow-type read-schema children)
           :-> (when (seq children)
                 (malli-positional-arrow (malli-positional-alternatives read-schema (or (butlast children) []))
                                         (read-schema (last children))))
           :function (malli-function-type read-schema children)))
        :fn (malli-predicate-schema context children)
        :maybe (when (= 1 (count children))
                 (when-let [type (read-schema (first children))]
                   (t/union type t/nil-t)))
        :or (malli-alternatives read-schema children)
        :orn (malli-alternatives read-schema (malli-named-children children))
        := (when (= 1 (count children)) (malli-literal-type (first children)))
        :enum (malli-enum-type children)
        :map (malli-map-type context read-schema args)
        :tuple (when children
                 (t/tuple-contract (mapv #(malli-input-type context read-schema %) children)))
        (:map-of :sequential :vector :set)
        (malli-collection-type context kind read-schema map-schema? args)
        (when (and children (empty? children)) (malli-builtin-types kind))))))

(defn- malli-predicate-type [context sym]
  (let [predicate (t/core-name context sym)]
    (case predicate
      (any? some? nil? true? false? string? keyword? symbol? boolean? uuid? int? integer? number? decimal? ratio? rational?
        pos-int? nat-int? neg-int? char? bytes? map? vector? set? sequential? seq? coll? list? ifn? fn?)
      (t/builtin-predicate-type predicate)
      (t/qualification-target predicate))))

(defn malli-type-context
  "Namespace context for reading a Malli schema without evaluating source."
  [file]
  (assoc (env/type-ctx file nil)
         ::source-file (:file file)
         ::schema-wrappers (::schema-wrappers file)
         :locals (:locals file)
         ::unstable-enum-operators (::unstable-enum-operators file)
         ::unstable-map-utilities (::unstable-map-utilities file)
         ::instance-schema-builders (::instance-schema-builders file)
         ::literal-schema-vars (::literal-schema-vars file)))

(defn- wrapped-schema [context node]
  ;; These are explicit project contracts. Only read the first argument,
  ;; never evaluate the wrapper or its other arguments.
  (when (and (seq (::schema-wrappers context)) (= :list (:op node))
             (empty? (:directives node)) (not (env/tag-node node)))
    (let [[head schema] (:children node)]
      (when (and (= :sym (:op head)) (empty? (:directives head)) (not (env/tag-node head))
                 (contains? (get (::schema-wrappers context) (source-schema-symbol context (:val head)))
                            (dec (count (:children node)))))
        schema))))

(defn- instance-schema-call [context node]
  (when (seq (::instance-schema-builders context))
    (let [[head & classes] (:children node)
          mode (when (= :sym (:op head))
                 (get (::instance-schema-builders context) (source-schema-symbol context (:val head))))]
      (when (and mode (seq classes) (or (= :variadic mode) (= 1 (count classes)))
                 (every? #(= :sym (:op %)) classes)
                 (every? #(and (empty? (:directives %)) (not (env/tag-node %))) (list* node head classes)))
        (let [types (mapv (fn [form]
                            (let [type (t/instance-predicate-type context (:val form))]
                              (cond-> type
                                (and (= :class (:t type)) (::source-file context) (:pos form))
                                (vary-meta assoc ::t/class-origin
                                           ^{::argument-reason :malli-instance}
                                           {:file (::source-file context) :pos (:pos form)
                                            :message (str "Malli instance schema for " (:name type))}))))
                          classes)]
          (when (every? some? types) (apply t/union types)))))))

(defn- shallow-map-schema? [registry literals context node seen budget]
  (letfn [(named-map? [entries key seen]
            (when (and key (not (contains? seen key)))
              (when-let [{:keys [context schema]} (get entries key)]
                (map-schema? context schema (conj seen key)))))
          (map-schema? [context node seen]
            (when (and node (empty? (:directives node)) (pos? (vswap! budget dec)))
              (case (:op node)
                :kw (or (= :map (:val node)) (named-map? registry (:val node) seen))
                :sym (or (= :map (:name (malli-predicate-type context (:val node))))
                         (named-map? literals (source-schema-symbol context (:val node)) seen))
                :vector (let [[head & args] (:children node)
                              args (malli-arguments args)
                              children (case (:val head)
                                         :multi (when (malli-multi-options (first args)) (rest args))
                                         :map (if (= :map (:op (first args)))
                                                (when-let [properties (schema-options (first args))]
                                                  (when (every? schema-metadata-key? (keys (dissoc properties :closed)))
                                                    (rest args)))
                                                args)
                                         (malli-schema-children args))
                              map-child? #(map-schema? context % seen)]
                          (when (and (= :kw (:op head)) (empty? (:directives head)) (some? children))
                            (case (:val head)
                              :map true
                              :and (boolean (some map-child? children))
                              (:merge :or) (and (seq children) (every? map-child? children))
                              (:ref :schema) (let [[schema & more] children]
                                               (and schema (empty? more)
                                                    (or (= :schema (:val head))
                                                        (and (= :kw (:op schema)) (qualified-keyword? (:val schema))))
                                                    (map-child? schema)))
                              :multi (let [branches (mapv (partial malli-multi-branch map-child?) children)]
                                       (and (seq branches) (every? second branches)
                                            (apply distinct? (map first branches))))
                              false)))
                false)))]
    (map-schema? context node seen)))

(defn- malli-leaf-type [context node]
  ;; Resolve only built-ins. Never follow a source Var, a registered schema
  ;; or a nested form once the expansion budget has been spent.
  (case (:op node)
    :kw (malli-builtin-types (:val node))
    :sym (malli-predicate-type context (:val node))
    :regex (malli-regex-type context node)
    nil))

(defn- malli-schema-type* [registry context root]
  (let [budget (volatile! 512)
        conjunct-budget (volatile! 64)
        shallow-budget (volatile! 64)
        cutoffs (volatile! 0)
        named-types (volatile! {})
        literals (::literal-schema-vars context)]
    (letfn [(stop! [] (vswap! cutoffs inc) nil)
            (read-with-conjunct-budget [read-child child reserved]
              (let [extra (min 32 @reserved)]
                (vswap! budget + extra)
                (try
                  (read-child child)
                  (finally
                    (let [unused (min extra @budget)]
                      (vswap! budget - unused)
                      (vswap! reserved - (- extra unused)))))))
            (read-conjuncts [read-child children]
              (when-let [[first-child & following] (seq children)]
                ;; Nested conjunctions can use only the recovery budget left by their parents.
                (let [reserved (volatile! (min @conjunct-budget (* 32 (count following))))]
                  (vswap! conjunct-budget - @reserved)
                  (try
                    (into [(read-child first-child)]
                          (map #(read-with-conjunct-budget read-child % reserved))
                          following)
                    (finally (vswap! conjunct-budget + @reserved))))))
            (read-named [key seen depth]
              (if (seen key)
                (stop!)
                (if-let [cached (find @named-types key)]
                  (val cached)
                  (when-let [{source-context :context schema :schema}
                             (get (if (symbol? key) literals registry) key)]
                    (let [before @cutoffs
                          result (read-schema (assoc source-context ::literal-schema-vars literals)
                                              schema (conj seen key) (inc depth))]
                      ;; A truncated expansion depends on the active references and budget.
                      (when (= before @cutoffs) (vswap! named-types assoc key result))
                      result)))))
            (read-schema [context node seen depth]
              (when (and node (empty? (:directives node)))
                (cond
                  (>= depth 64) (stop!)
                  (zero? @budget) (or (malli-leaf-type context node) (stop!))
                  :else
                  (do
                    (vswap! budget dec)
                    (case (:op node)
                      :kw (let [key (:val node)]
                            (or (malli-builtin-types key)
                                (when (malli-positional-tags key) (malli-positional-shape [[]]))
                                (read-named key seen depth)))
                      :sym (or (malli-predicate-type context (:val node))
                               (when-let [key (source-schema-symbol context (:val node))]
                                 (read-named key seen depth)))
                      :regex (malli-regex-type context node)
                      :list (or (when-let [schema (wrapped-schema context node)]
                                  (read-schema context schema seen (inc depth)))
                                (malli-literal-enum context node) (instance-schema-call context node)
                                (malli-map-utility context #(read-schema context % seen (inc depth)) node))
                      :vector (let [read-child #(read-schema context % seen (inc depth))
                                    map-schema? #(when (pos? @shallow-budget)
                                                   (shallow-map-schema? registry literals context % seen shallow-budget))]
                                (malli-vector-type context read-child (partial read-conjuncts read-child) map-schema? node))
                      nil)))))]
      (read-schema context root #{} 0))))

(defn- malli-schema-type [registry context root]
  (timings/measured :malli-schema (malli-schema-type* registry context root)))

(defn- prepared-schema-type
  [registry context [cached-registry literals ^java.util.concurrent.ConcurrentHashMap types] node]
  (let [key (:val node)]
    (if (and types (= :kw (:op node)) (qualified-keyword? key) (empty? (:directives node))
             (identical? registry cached-registry) (identical? literals (::literal-schema-vars context))
             (contains? registry key))
      ;; A root reference starts with fresh budgets and resolves from the
      ;; registry entry's namespace. Nested reads keep their own active path.
      (or (.get types key)
          (when-let [type (malli-schema-type registry context node)]
            (or (.putIfAbsent types key type) type)))
      (malli-schema-type registry context node))))

(declare ^:private strip-malli-bindings)

(defn- strip-malli-pattern [node]
  (case (:op node)
    :sym (when (simple-symbol? (:val node)) node)
    :vector (strip-malli-bindings node nil)
    :map (let [pairs (for [[key value] (partition 2 (:children node))]
                       [(if (#{:vector :map} (:op key)) (strip-malli-pattern key) key) value])]
           (when (every? first pairs)
             (assoc node :children (vec (mapcat identity pairs)))))
    :kw (when (= :as (:val node)) node)
    nil))

(defn- scalar-malli-repetition? [type]
  (let [members (remove #(= :nil (:t %)) (t/members {} type))
        kinds (into #{} (map (fn [member]
                             (case (:t member)
                               :lit (:name (t/lit-prim (:val member)))
                               :prim (when-not (#{:coll :vector :map :set :seq :fn} (:name member)) (:name member))
                               :any :any
                               nil))) members)]
    (and (<= (count kinds) 1) (not (contains? kinds nil)))))

(defn- malli-rest-arity [read-schema node]
  (when (and (= :vector (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
    (let [[head & args] (:children node)
          kind (:val head)
          args (malli-arguments args)
          [properties schemas] (if (= :map (:op (first args))) [(first args) (rest args)] [nil args])
          [child & extra] schemas
          options (if properties (schema-options properties) {})
          [lower upper] (case kind
                          :* [0 nil]
                          :+ [1 nil]
                          :repeat (malli-length-bounds {} properties)
                          nil)]
      (when (and (= :kw (:op head)) (empty? (:directives head)) (some? lower) (nil? upper)
                 child (empty? extra) options
                 (every? #(or (#{:min :max} %) (schema-metadata-key? %)) (keys options))
                 (not (and (= :vector (:op child))
                           (#{:cat :catn :alt :altn :* :+ :? :repeat :&} (get-in child [:children 0 :val])))))
        (when-let [type (read-schema child)]
          (when (and (not (::sequence-expression (meta type))) (scalar-malli-repetition? type))
            (cond-> {:rest type}
              (pos? lower) (assoc :rest-min lower))))))))

(defn- strip-malli-bindings [params read-schema]
  (loop [[binding & more] (:children params) result []]
    (if binding
      (let [[separator schema & tail] more
            annotated? (= :- (:val separator))
            pattern (strip-malli-pattern binding)
            previous (:val (peek result))
            type (when (and annotated? read-schema (not (#{'& :as} previous)))
                   (read-schema schema))
            rest-arity (when (and annotated? read-schema (= '& previous) (not= :map (:op pattern)))
                         (malli-rest-arity read-schema schema))]
        (when (and pattern (or (not annotated?) (and schema (not (#{'& :as} (:val pattern))))))
          (recur (if annotated? tail more)
                 (conj result (cond-> pattern
                                type (assoc :declared-parameter-type type :parameter-schema-pos (:pos schema))
                                rest-arity (assoc :declared-rest-arity rest-arity))))))
      (assoc params :children result))))

(defn- malli-arity [read-schema [params & body]]
  (when (= :vector (:op params))
    (when-let [params (strip-malli-bindings params read-schema)]
      (into [params] body))))

(defn- malli-arities [read-schema forms]
  (if (= :vector (:op (first forms)))
    (malli-arity read-schema forms)
    (let [trailing (when (= :map (:op (last forms))) (last forms))
          arities (if trailing (butlast forms) forms)
          bodies (mapv (fn [arity]
                         (when (= :list (:op arity))
                           (when-let [body (malli-arity read-schema (:children arity))]
                             (assoc arity :children body))))
                       arities)]
      (when (and (seq arities) (every? some? bodies))
        (cond-> bodies trailing (conj trailing))))))

(defn malli-function-body [context {:keys [read-schemas?]} registry tail]
  (let [tail (if (= :sym (:op (first tail))) (next tail) tail)
        annotated? (= :- (:val (first tail)))
        schema (when annotated? (second tail))
        forms (if annotated? (drop 2 tail) tail)
        read-schema (when read-schemas? (partial malli-schema-type registry context))
        result (when (and read-schema schema) (read-schema schema))
        arities (when (or (not annotated?) schema) (malli-arities read-schema forms))
        attach (fn [params] (cond-> params result (assoc :declared-return-type result)))]
    (when (seq arities)
      (let [children (if (= :vector (:op (first arities)))
                       (update (vec arities) 0 attach)
                       (when (every? #(= :list (:op %)) arities)
                         (mapv #(update-in % [:children 0] attach) arities)))]
        (when (seq children) (into [{:op :sym :val 'clojure.core/fn}] children))))))

(defn- unary-any-input [schema]
  ;; Only edit the literal input vector of an inline arrow. A reference
  ;; can be shared by unrelated callbacks or point outside this file.
  (let [[head args] (:children schema)
        {:keys [row col end-row end-col]} (:pos args)]
    (when (and (= :vector (:op schema)) (= :=> (:val head))
               (= :vector (:op args)) (= [:cat :any] (mapv :val (:children args)))
               (every? #(and (= :kw (:op %)) (empty? (:directives %))) (:children args))
               (not (:synthetic schema)) (not (:synthetic args)) (empty? (:directives args))
               (every? pos-int? [row col end-row end-col]) (= row end-row)
               (= (- end-col col) (count "[:cat :any]")))
      {:start [row col] :end [end-row end-col]})))

(defn- parameter-schema-reader [file read-schema]
  (when read-schema
    (fn [schema]
      ;; A registry entry can be shared across files. Attach the use site
      ;; only after reading the cached type.
      (let [type (read-schema schema)
            input (when (= :fn (:t type)) (unary-any-input schema))]
        (cond-> type
          input (vary-meta assoc ::unary-any-input input)
          (and (= :fn (:t type)) (:pos schema))
          (vary-meta assoc ::callback-origin {:file (:file file) :pos (:pos schema)
                                              :message "Malli callback schema"}))))))

(defn- malli-declaration [file form {:keys [private? read-schemas?]} registry root-types]
  (let [[head name & tail] (:children form)
        read-schema (when read-schemas? (partial prepared-schema-type registry (malli-type-context file) root-types))
        result-schema (when (= :- (:val (first tail))) (second tail))
        return-type (when (and read-schema result-schema) (read-schema result-schema))
        tail (if (= :- (:val (first tail))) (drop 2 tail) tail)
        [doc tail] (if (= :str (:op (first tail))) [(first tail) (rest tail)] [nil tail])
        [attr tail] (if (= :map (:op (first tail))) [(first tail) (rest tail)] [nil tail])
        arities (malli-arities (parameter-schema-reader file read-schema) tail)]
    (when (and (= :sym (:op name)) (simple-symbol? (:val name)) arities)
      (let [head (assoc head :val (if private? 'clojure.core/defn- 'clojure.core/defn))
            name (cond-> name
                   return-type (assoc :declared-return-type return-type
                                      :return-schema-pos (:pos result-schema)))
            prefix (cond-> [head name] doc (conj doc) attr (conj attr))]
        (assoc form :children (into prefix arities))))))

(defn- malli-method-declaration [file form {:keys [read-schemas?]} registry root-types]
  (let [[head target dispatch & tail] (:children form)
        read-schema (when read-schemas? (partial prepared-schema-type registry (malli-type-context file) root-types))
        return-type (when (and read-schema (= :- (:val (first tail))))
                      (read-schema (second tail)))
        tail (if (= :- (:val (first tail))) (drop 2 tail) tail)
        tail (if (= :str (:op (first tail))) (rest tail) tail)
        tail (if (= :map (:op (first tail))) (rest tail) tail)]
    (when (and (= :sym (:op target)) dispatch)
      (when-let [arities (malli-arities read-schema tail)]
        (cond-> (assoc form :children (into [(assoc head :val 'clojure.core/defmethod) target dispatch] arities))
          return-type (assoc ::malli-method-return-type return-type))))))

(defn- arglists-declaration [file form {:keys [return-schema-ns]} registry root-types]
  (let [[head target & arglists] (:children form)]
    (when (and (= :sym (:op target)) (simple-symbol? (:val target)) (seq arglists)
               (every? (fn [params]
                         (and (= :vector (:op params))
                              (every? #(and (= :sym (:op %)) (simple-symbol? (:val %))) (:children params))
                              (s/valid? :clojure.core.specs.alpha/param-list (parse/node->data params))))
                       arglists))
      (let [{fixed false variadic true} (group-by (comp boolean :rest) (map env/split-params arglists))
            fixed-arities (map (comp count :fixed) fixed)
            variadic-arity (some-> variadic first :fixed count)]
        (when (and (= (count fixed-arities) (count (distinct fixed-arities)))
                   (<= (count variadic) 1)
                   (every? #(<= % (or variadic-arity 20)) fixed-arities)
                   (<= (or variadic-arity 0) 20))
          (let [result (when return-schema-ns
                         (prepared-schema-type registry (malli-type-context file) root-types
                                               {:op :kw :val (keyword return-schema-ns (name (:val target))) :pos (:pos target)}))
                head (assoc head :val 'clojure.core/defn)
                target (cond-> target result (assoc :declared-return-type result))
                parameters (if (next arglists)
                             (map (fn [params] {:op :list :pos (:pos params) :children [params] :synthetic true}) arglists)
                             arglists)]
            (assoc form :generated-declaration? true :synthetic true :children (into [head target] parameters))))))))

(defn- setting-options [nodes]
  (if (and (odd? (count nodes)) (= :map (:op (last nodes))))
    (when-let [prefix (keyword-options (butlast nodes))]
      (when-let [tail (schema-options (last nodes))]
        (merge prefix tail)))
    (keyword-options nodes)))

(defn- known-setter? [file options]
  (let [base (:base options)
        base-options (when (= :map (:op base)) (keyword-options (:children base)))
        setter (if (contains? options :setter) (:setter options) (:setter base-options))]
    (cond
      setter (or (and (= :kw (:op setter)) (not= :none (:val setter)))
                 (#{:fn-lit :var} (:op setter))
                 (and (= :list (:op setter)) (= 'fn (t/core-name file (:val (first (:children setter)))))))
      :else (or (nil? base) (= :nil (:op base)) (some? base-options)))))

(defn- generated-accessor [file target position setter? {:keys [parameter result]} settings read-types?]
  (let [sym (if setter? (symbol (str (:val target) "!")) (:val target))
        site (or (when read-types?
                   (or (get settings (if setter? :setter :getter)) (:base settings) (:type settings)))
                 target)
        fallback (when (and (not result) (:file file) (:pos site) (not (:synthetic site)))
                   (t/with-unknown-source
                    t/unknown
                    {:reason (cond (not read-types?) :setting-type-reading-disabled
                                   setter? :unresolved-setting-setter
                                   :else :unresolved-setting-getter)
                     :symbol (str (:ns file) "/" sym) :file (:file file) :pos (:pos site)}))
        name (cond-> (assoc target :val sym :synthetic true)
               result (assoc :declared-return-type result)
               fallback (assoc :fallback-return-type fallback))
        parameters (if setter?
                     [(cond-> {:op :sym :val 'new-value :pos position :synthetic true}
                        parameter (assoc :declared-parameter-type parameter))]
                     [])]
    {:op :list :pos position :synthetic true :generated-declaration? true
     :children [{:op :sym :val 'clojure.core/defn :pos position :synthetic true}
                name
                {:op :vector :children parameters :pos position :synthetic true}]}))

(defn- default-setting-kind [{setting-type :type :keys [base]}]
  (when (and (or (nil? base) (= :nil (:op base)))
             (or (nil? setting-type) (= :kw (:op setting-type))))
    (get setting-type :val :string)))

(def ^:private integer-setting-operators
  '#{+ +' - -' * *' inc inc' dec dec'})

(defn- integer-setting-default? [file node]
  (let [operators (::integer-setting-operators file)
        remaining (volatile! 64)]
    (letfn [(integer-expression? [expression]
              (when (and (pos? (vswap! remaining dec)) (empty? (:directives expression)))
                (case (:op expression)
                  :num (integer? (:val expression))
                  :list (and (contains? operators (core-form-head file expression))
                             (every? integer-expression? (rest (:children expression))))
                  false)))]
      (integer-expression? node))))

(defn- setting-default-present? [file kind {:keys [default user-local database-local]}]
  (let [site-wide? #(or (nil? %) (= :never (:val %)))]
    (and (site-wide? user-local) (site-wide? database-local)
         ;; Site-wide overrides are nonempty strings. For these types their
         ;; parsers either produce a value or throw, leaving the default as
         ;; the only remaining successful result.
         (case kind
           :string (= :str (:op default))
           :boolean (= :bool (:op default))
           :integer (integer-setting-default? file default)
           :double (and (= :num (:op default)) (double? (:val default)))
           :keyword (= :kw (:op default))
           false))))

(defn- setting-getter-type [file {:keys [getter default] :as options}]
  (when-not getter
    (let [kind (default-setting-kind options)
          raw-default? (and (some? default) (not= :nil (:op default))
                            (some options [:enabled? :feature :enabled-for-db?]))]
      ;; A disabled setting can return its default without calling the getter.
      ;; Only the standard tag constrains that value at registration.
      (when-not (and raw-default? (or (= :positive-integer kind) (:tag options)))
        (when-let [result (case kind
                            :string (t/prim :string)
                            :boolean (t/prim :boolean)
                            :integer t/integer-type
                            :positive-integer (t/fixed-integer-predicate-range 'pos-int?)
                            :double (t/prim :double)
                            :keyword (t/prim :keyword)
                            nil)]
          (if (setting-default-present? file kind options)
            result
            (t/union result t/nil-t)))))))

(defn- setting-setter-types [options]
  (when-not (:setter options)
    (let [string-type (t/prim :string)
          clear (t/union t/nil-t (t/lit false))
          parameter (case (default-setting-kind options)
                      :string string-type
                      :boolean (t/union (t/prim :boolean) string-type)
                      :integer (t/union t/integer-type string-type clear)
                      :positive-integer (t/union (t/fixed-integer-predicate-range 'pos-int?) string-type clear)
                      :double (t/union (t/prim :number) string-type clear)
                      :keyword (t/union (t/class-type "clojure.lang.Named") string-type)
                      nil)]
      (when parameter
        {:parameter (t/union parameter t/nil-t)
         :result (t/union string-type t/nil-t)}))))

(defn- setting-declaration [file form {:keys [read-types?]}]
  (let [[head target description & options] (:children form)
        sym (:val target)]
    (when (and (= :sym (:op target)) (simple-symbol? sym) (not (str/includes? (name sym) "!")) description)
      (when-let [settings (setting-options options)]
        (let [description-fn {:op :list :pos (:pos description) :synthetic true
                              :children [{:op :sym :val 'clojure.core/fn :synthetic true}
                                         {:op :vector :children [] :synthetic true} description]}
              getter-type (when read-types? (setting-getter-type file settings))
              getter (generated-accessor file target (:pos target) false {:result getter-type} settings read-types?)]
          (assoc form :children
                 (cond-> (conj (into [(assoc head :val 'clojure.core/do) description-fn] options) getter)
                   (known-setter? file settings)
                   (conj (generated-accessor file target (:pos description) true
                                             (when read-types? (setting-setter-types settings))
                                             settings read-types?)))))))))

(defn- endpoint-route? [route]
  (or (= :str (:op route))
      (when (= :vector (:op route))
        (let [[path & regexes] (:children route)]
          (and (= :str (:op path)) (seq regexes) (even? (count regexes))
               (every? (fn [[key regex]]
                         (and (= :kw (:op key))
                              (#{:str :regex :sym :list} (:op regex))))
                       (partition 2 regexes)))))))

(defn- endpoint-binding? [node]
  (s/valid? :clojure.core.specs.alpha/binding-form (parse/node->data node)))

(defn- endpoint-callback? [node]
  (and (= :sym (:op node)) (simple-symbol? (:val node))))

(s/def ::endpoint-schema (s/? (s/cat :separator #(= :- (:val %)) :schema some?)))
(s/def ::endpoint-binding (s/cat :binding endpoint-binding? :annotation ::endpoint-schema))
(s/def ::endpoint-params
  (s/cat :route (s/? ::endpoint-binding)
         :query (s/? ::endpoint-binding)
         :body (s/? ::endpoint-binding)
         :request (s/? ::endpoint-binding)
         :async (s/? (s/cat :respond endpoint-callback? :raise endpoint-callback?))))

(defn- endpoint-parameters [nodes]
  ;; Spec tries several optional positions for each binding. For up to
  ;; four valid bindings its first match always takes the leftmost slots.
  ;; Leave ambiguous callback tails and malformed inputs to the full spec.
  (or (loop [items (seq nodes), slots [:route :query :body :request], result {}]
        (if-let [node (first items)]
          (when (and (seq slots) (endpoint-binding? node))
            (let [tail (next items)
                  separator (first tail)]
              (if (= :- (:val separator))
                (when-let [schema (second tail)]
                  (recur (nnext tail) (next slots)
                         (assoc result (first slots)
                                {:binding node :annotation {:separator separator :schema schema}})))
                (recur tail (next slots) (assoc result (first slots) {:binding node})))))
          result))
      (s/conform ::endpoint-params nodes)))

(defn- preserves-map-input? [registry context root]
  (let [literals (::literal-schema-vars context)
        budget (volatile! 64)]
    (letfn [(known-schema? [context node seen]
              (when (and node (empty? (:directives node)) (pos? (vswap! budget dec)))
                (case (:op node)
                  :kw (or (= :map (:val node)) (named-schema? registry (:val node) seen))
                  :sym (named-schema? literals (source-schema-symbol context (:val node)) seen)
                  :vector (let [[head & args] (:children node)
                                args (malli-arguments args)
                                properties (when (= :map (:op (first args))) (first args))
                                options (if properties (schema-options properties) {})
                                children (if properties (rest args) args)]
                            (when (and options (= :kw (:op head)) (empty? (:directives head))
                                       (every? #{:closed :description :title :error/message :error/fn :default :json-schema :api/regex}
                                               (keys options)))
                              (case (:val head)
                                :map true
                                :merge (and (seq children) (every? #(known-schema? context % seen) children))
                                (:maybe :schema :ref) (and (= 1 (count children))
                                                           (known-schema? context (first children) seen))
                                false)))
                  false)))
            (named-schema? [entries key seen]
              (when (and key (not (contains? seen key)))
                (when-let [{:keys [context schema]} (get entries key)]
                  (known-schema? context schema (conj seen key)))))]
      (known-schema? context root #{}))))

(defn endpoint-body
  "Read the method, route, bindings and body of a configured Malli endpoint."
  [context {:keys [read-schemas? coerce-nil-maps?]} registry [method route & tail]]
  (when (and (= :kw (:op method)) (#{:get :post :put :delete :patch} (:val method))
             (endpoint-route? route))
    (let [response-schema (when (= :- (:val (first tail))) (second tail))
          tail (if response-schema (drop 2 tail) tail)
          tail (if (= :str (:op (first tail))) (rest tail) tail)
          tail (if (= :map (:op (first tail))) (rest tail) tail)
          [params & body] tail]
      (when (= :vector (:op params))
        (let [{:keys [async] :as parsed} (endpoint-parameters (:children params))]
          (when-not (= ::s/invalid parsed)
            (let [read-schema (when read-schemas? (partial malli-schema-type registry context))
                  callbacks (when async (map (fn [k] {:binding (get async k)}) [:respond :raise]))
                  params (concat callbacks (keep parsed [:route :query :body :request]))]
              {:params (mapv (fn [{:keys [binding annotation]}]
                               (let [schema (:schema annotation)
                                     type (if schema (malli-input-type context read-schema schema) t/unknown)
                                     type (if (and coerce-nil-maps? (= :union (:t type))
                                                   (some #(= :nil (:t %)) (:types type))
                                                   (preserves-map-input? registry context schema))
                                            (t/remove-nil {} type)
                                            type)]
                                 {:binding binding :type type}))
                             params)
               :return-type (when (and read-schema response-schema) (read-schema response-schema))
               :body body})))))))

(defn- declaration-symbol [file form]
  (let [op (env/head file form)]
    (if (simple-symbol? op) (symbol (str (:ns file)) (name op)) op)))

(defn- malli-registry-entry [form]
  (let [[_ key & tail] (:children form)
        schema (case (count tail)
                 1 (first tail)
                 2 (when (= :str (:op (first tail))) (second tail))
                 nil)]
    (when (and (= :list (:op form)) (= :kw (:op key)) (qualified-keyword? (:val key)) schema
               (empty? (:directives form)) (empty? (:directives key)))
      [(:val key) schema])))

(defn- instance-builder-arity [file form]
  (case (core-form-head file form)
    (defn defn-) (let [[arity & more] (:arities (env/defn-parts form))]
                   (when (empty? more) arity))
    (def defonce) (let [value (env/definition-initializer form)
                        [_ wrapped & extra] (:children value)
                        fn-form (if (and (= 'memoize (core-form-head file value)) (empty? extra))
                                  wrapped value)]
                    (when (= 'fn (core-form-head file fn-form))
                      (let [[_ params & body] (:children fn-form)]
                        {:params params :body body})))
    nil))

(defn- conditional-schema-metadata? [file params node]
  ;; Only inspect the keys. Neither conditions nor property values are evaluated.
  (let [scope (update file :locals #(into (set %) (map :val (:children params))))
        [_ initial & clauses] (:children node)]
    (and (not (::unstable-metadata-ops file))
         (= 'cond-> (core-form-head scope node))
         (seq clauses) (even? (count clauses))
         (when-let [options (schema-options initial)]
           (every? schema-metadata-key? (keys options)))
         (every? (fn [step]
                   (let [fields (next (:children step))]
                     (and (= 'assoc (core-form-head scope step))
                          (seq fields) (every? (comp empty? :directives) fields)
                          (when-let [options (keyword-options fields)]
                            (every? schema-metadata-key? (keys options))))))
                 (take-nth 2 (next clauses))))))

(defn- instance-builder-predicate [file form]
  (when-let [{:keys [params body]} (instance-builder-arity file form)]
    (let [[schema & other-body] body
          [kind & children] (:children schema)
          args (malli-arguments children)
          [predicate & other-predicates] (if (and (= :list (:op (first args))) (next args)
                                                 (conditional-schema-metadata? file params (first args)))
                                          (next args)
                                          (malli-schema-children args))]
      (when (and (= :vector (:op params) (:op schema)) (= :kw (:op kind)) (= :fn (:val kind))
                 predicate (empty? other-body) (empty? other-predicates)
                 (every? (comp empty? :directives) [params schema kind]))
        [(:children params) predicate]))))

(defn- instance-unary-lambda [file node]
  (when (= 'fn (core-form-head file node))
    (let [[_ bindings body & extra] (:children node)
          [parameter & more] (:children bindings)]
      (when (and body (empty? extra) (= :vector (:op bindings)) (= :sym (:op parameter))
                 (simple-symbol? (:val parameter)) (empty? more)
                 (every? (comp empty? :directives) [bindings parameter]))
        [parameter body]))))

(defn- instance-selector? [file node selectors]
  (or (= 'some (core-form-head file node))
      (let [head (first (:children node))]
        (and (= :list (:op node)) (= :sym (:op head))
             (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [node head])
             (contains? selectors (source-schema-symbol file (:val head)))))))

(defn- variadic-instance-predicate? [file values predicate selectors]
  (let [file (update file :locals (fnil conj #{}) values)]
    (when-let [[value some-call] (instance-unary-lambda file predicate)]
      (let [scope (update file :locals conj (:val value))
            [_ select source & extra] (:children some-call)]
        (when (and (not (env/tag-node value)) (not= values (:val value))
                   (instance-selector? scope some-call selectors) (empty? extra)
                   (= :sym (:op source)) (= values (:val source)) (empty? (:directives source))
                   (not (env/tag-node source)))
          (when-let [[class-param check] (instance-unary-lambda scope select)]
            (let [[_ class-use value-use & extra] (:children check)
                  hint (env/tag-node class-param)]
              (and (distinct? values (:val value) (:val class-param))
                   (or (nil? hint) (= "java.lang.Class" (env/hint-class file hint)))
                   (= 'instance? (core-form-head (update scope :locals conj (:val class-param)) check))
                   (= :sym (:op class-use) (:op value-use)) (empty? extra)
                   (= (:val class-param) (:val class-use)) (= (:val value) (:val value-use))
                   (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [class-use value-use])))))))))

(defn- instance-schema-builder [file form selectors]
  (when-let [[[arg rest-arg & more :as parameters] predicate] (instance-builder-predicate file form)]
    (when (and (empty? more) (every? #(and (= :sym (:op %)) (simple-symbol? (:val %))
                                           (empty? (:directives %))) parameters))
      (if (= '& (:val arg))
        (when (and rest-arg (not= '& (:val rest-arg)) (not (env/tag-node rest-arg))
                   (variadic-instance-predicate? file (:val rest-arg) predicate selectors))
          :variadic)
        (let [[_ op class-node & extra] (:children predicate)
              hint (env/tag-node arg)
              scoped (update file :locals (fnil conj #{}) (:val arg))]
          (when (and arg (nil? rest-arg) (= :sym (:op op) (:op class-node))
                     (= (:val arg) (:val class-node))
                     (or (nil? hint) (= "java.lang.Class" (env/hint-class file hint)))
                     (= 'partial (core-form-head scoped predicate)) (= 'instance? (t/core-name scoped (:val op)))
                     (empty? extra)
                     (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [op class-node]))
            :single))))))

(defn- memoized-instance-source [file form]
  (when (#{'def 'defonce} (core-form-head file form))
    (let [initializer (env/definition-initializer form)
          [_ source & more] (:children initializer)]
      (when (and (= 'memoize (core-form-head file initializer)) (= :sym (:op source))
                 (empty? more) (empty? (:directives source)) (not (env/tag-node source)))
        (source-schema-symbol file (:val source))))))

(defn- literal-schema-initializer [file form]
  (when (#{'def 'defonce} (core-form-head file form))
    (let [initializer (env/definition-initializer form)
          [node locals] (if (= 'let (core-form-head file initializer))
                          (let [[_ bindings body & more] (:children initializer)
                                pairs (:children bindings)
                                names (map :val (take-nth 2 pairs))]
                            (when (and (= :vector (:op bindings)) (even? (count pairs))
                                       (empty? (:directives bindings)) (empty? more)
                                       (every? simple-symbol? names))
                              [body (set names)]))
                          [initializer #{}])]
      (when (and (empty? (:directives node)) (not (env/tag-node node))
                 (or (#{:kw :regex :sym} (:op node))
                     (and (= :list (:op node)) (seq (::schema-wrappers file))
                          (wrapped-schema (assoc (malli-type-context file) :locals locals) node))
                     (seq (literal-map-keys node))
                     (and (= :num (:op node)) (integer? (:val node)))
                     (and (#{:vector :set} (:op node))
                          (or (and (= :vector (:op node)) (= :kw (:op (first (:children node)))))
                              (every? #(#{:nil :num :str :kw :bool :quote :list} (:op %)) (:children node))))))
        {:schema node :locals locals}))))

(defn- mutable-source-var? [namespace-env sym]
  (let [{:keys [dynamic? root-may-change? root-rebound? initializers]}
        (get-in namespace-env [:var-declarations sym])]
    (or dynamic? root-may-change? root-rebound? (next initializers))))

(defn- stable-integer-setting-operators [namespace-env]
  (into #{} (remove (fn [operator]
                      (let [sym (symbol "clojure.core" (name operator))]
                        (or (mutable-source-var? namespace-env sym)
                            (seq (get-in namespace-env [:var-declarations sym :initializers]))))))
        integer-setting-operators))

(defn- source-schema-declarations [files selectors namespace-env]
  (let [mutable? (partial mutable-source-var? namespace-env)
        selectors (into #{} (remove mutable?) selectors)
        unstable-metadata? (some mutable? '[clojure.core/cond-> clojure.core/assoc])
        unstable-enum-operators (into #{} (filter mutable?) '[clojure.core/into clojure.core/keys])
        unstable-map-utilities (into #{} (filter mutable?) malli-map-utilities)
        candidates (for [file files
                         :let [builder-file (cond-> file unstable-metadata? (assoc ::unstable-metadata-ops true))]
                         form (:forms file)
                         :let [target (second (:children form))]
                         :when (and (= :sym (:op target)) (simple-symbol? (:val target)))
                         :let [literal (literal-schema-initializer file form)
                               builder (when-not literal (or (instance-schema-builder builder-file form selectors)
                                                             (memoized-instance-source file form)))]
                         :when (or literal builder)]
                     [(symbol (str (:ns file)) (name (:val target))) file (:pos form) literal builder])]
    (if-let [candidates (seq candidates)]
      (let [stable (filter (fn [[sym file position]]
                             (let [initializer (env/stable-var-initializer namespace-env sym)]
                               (and (= (:file file) (:file initializer)) (= position (:pos initializer)))))
                           candidates)
            core-builders '#{clojure.core/memoize clojure.core/some clojure.core/partial clojure.core/instance?}
            changed-core? (some mutable? core-builders)
            direct (when-not changed-core?
                     (into {} (keep (fn [[sym _ _ _ builder]] (when (keyword? builder) [sym builder]))) stable))
            builders (into direct (keep (fn [[sym _ _ _ source]] (when-let [mode (get direct source)] [sym mode]))) stable)
            literals (into {} (keep (fn [[sym file _ {:keys [schema locals]}]]
                                      (when schema
                                        [sym {:schema schema
                                              :context (malli-type-context
                                                        (-> file
                                                            (assoc ::instance-schema-builders builders
                                                                   ::unstable-enum-operators unstable-enum-operators
                                                                   ::unstable-map-utilities unstable-map-utilities)
                                                            (update :locals #(into (set %) locals))))}])))
                           stable)]
        {:builders builders :literals literals :unstable-enum-operators unstable-enum-operators
         :unstable-map-utilities unstable-map-utilities})
      {:unstable-enum-operators unstable-enum-operators :unstable-map-utilities unstable-map-utilities})))

(defn- malli-registries [files definitions]
  (let [operators (into #{} (comp (filter :read-schemas?) (keep :registry-def)) (vals definitions))]
    (when (seq operators)
      (reduce (fn [registries [operator key entry]]
                (update registries operator
                        (fn [entries] (assoc entries key (when-not (contains? entries key) entry)))))
              {} (for [file files
                       :let [context (malli-type-context file)]
                       form (:forms file)
                       :let [operator (declaration-symbol file form)]
                       :when (operators operator)
                       :let [[key schema] (malli-registry-entry form)]
                       :when schema]
                   [operator key {:schema schema :context context}])))))

(defn prepare-files
  "Normalize top-level declarations and index source Malli schemas before building the Var index."
  [files config selectors & [wrappers]]
  (let [definitions (when (map? config)
                      (into {} (filter (fn [[sym contract]]
                                         (and (qualified-symbol? sym)
                                              (not= "clojure.core" (namespace sym))
                                              (or (malli-definition? contract) (malli-method-definition? contract)
                                                  (malli-function-definition? contract) (setting-definition? contract) (endpoint-definition? contract)
                                                  (arglists-definition? contract)
                                                  (and (:malli? contract) (named-function-body-definition? contract))))))
                            config))]
    (if (seq definitions)
      (let [read-schemas? (some :read-schemas? (vals definitions))
            read-settings? (some #(and (= :setting-accessors (:shape %)) (:read-types? %)) (vals definitions))
            defined-names (when (or read-schemas? read-settings?)
                            (reduce (fn [names file]
                                      (update names (:ns file) (fnil into #{}) (env/top-level-vars file)))
                                    {} files))
            files (if defined-names
                    (mapv #(update % :defined-symbols (fnil into #{}) (get defined-names (:ns %))) files)
                    files)
            namespace-env (when defined-names (env/namespace-vars files #{}))
            wrappers (when (and read-schemas? (seq wrappers))
                       (into {} (remove #(mutable-source-var? namespace-env (key %))) wrappers))
            files (if (seq wrappers) (mapv #(assoc % ::schema-wrappers wrappers) files) files)
            files (if read-settings?
                    (let [operators (stable-integer-setting-operators namespace-env)]
                      (mapv #(assoc % ::integer-setting-operators operators) files))
                    files)
            {:keys [builders literals unstable-enum-operators unstable-map-utilities]}
            (when read-schemas? (source-schema-declarations files selectors namespace-env))
            files (if (or (seq builders) (seq literals) (seq unstable-enum-operators) (seq unstable-map-utilities))
                    (mapv #(assoc % ::instance-schema-builders builders ::literal-schema-vars literals
                                  ::unstable-enum-operators unstable-enum-operators
                                  ::unstable-map-utilities unstable-map-utilities) files)
                    files)
            registries (malli-registries files definitions)
            root-types (update-vals registries
                                    #(vector % literals (java.util.concurrent.ConcurrentHashMap.)))]
        {:files
         (parallel/ordered-mapv
          (fn [file]
            (update file :forms
                    (fn [forms]
                      (mapv (fn [form]
                              (let [sym (declaration-symbol file form)
                                    contract (get definitions sym)
                                    types (get root-types (:registry-def contract))
                                    registry (first types)]
                                (case (:shape contract)
                                  :malli-defn (or (malli-declaration file form contract registry types) form)
                                  :malli-defmethod (or (malli-method-declaration file form contract registry types) form)
                                  :arglists-defn (or (arglists-declaration file form contract registry types) form)
                                  :setting-accessors (or (setting-declaration file form contract) form)
                                  (if (and (contains? registries sym) (malli-registry-entry form))
                                    (assoc form ::malli-schema-declaration true)
                                    form))))
                            forms))))
          files)
         :malli-registries registries})
      {:files files})))

(defn compile-contracts
  "Validate inert contract data against collected specs. Invalid entries are never
  installed. Type references must be qualified and present in env; no source
  namespace aliases apply to config types. A key that names a function known to
  env, or a form with a built-in checker rule (built-in? sym), is rejected: a
  contract would silently replace the real check. Returns {:contracts :diagnostics}."
  ([config env] (compile-contracts config env (constantly false)))
  ([config env built-in?]
  (let [diags (atom [])
        error! (fn [message]
                 (swap! diags conj {:code "TSP9004" :severity :error
                                   :file "typespec.edn"
                                   :pos {:row 1 :col 1 :end-row 1 :end-col 1}
                                   :message message}))
        parse (fn [form]
                (let [context {:aliases {} :imports {}
                               :fail #(throw (ex-info (str "not a type: " (pr-str %)) {}))}
                      ty (if (and (seq? form) (seq form) (every? vector? form))
                           (t/parse-sig context form)
                           (t/parse-type context form))]
                  (walk/postwalk
                   (fn [x]
                     (when (and (map? x) (= :ref (:t x))
                                (nil? (get-in env [:specs (:name x)])))
                       (throw (ex-info (str "unknown type reference " (pr-str x)) {})))
                     x) ty)
                  ty))]
    {:contracts
     (if-not (map? config)
       (do (error! ":macro-contracts must be a map") {})
       (reduce-kv
        (fn [acc sym contract]
          (try
            (when-not (and (qualified-symbol? sym) (not= "clojure.core" (namespace sym)))
              (throw (ex-info "macro key must be a qualified non-core symbol" {})))
            (when (and (get-in env [:vars sym]) (not (contains? (:macros env) sym)))
              (throw (ex-info "names a function, not a macro; its calls are checked by its signature" {})))
            (when (built-in? sym)
              (throw (ex-info "this form already has a built-in rule" {})))
            (cond
              (or (= {:shape :vector-comprehension} contract)
                  (= {:shape :literal-codepoint} contract) (codepoint-case-definition? contract)
                  (= {:shape :methodical-defmethod} contract)
                  (malli-definition? contract) (malli-method-definition? contract)
                  (malli-function-definition? contract) (setting-definition? contract) (endpoint-definition? contract)
                  (arglists-definition? contract) (named-function-body-definition? contract))
              (assoc acc sym contract)
              (deferred-body-definition? contract)
              (assoc acc sym (cond-> contract (contains? contract :ret) (update :ret parse)))
              (expression-args-definition? contract)
              (assoc acc sym
                     (if (contains? contract :sig)
                       (let [type (parse (:sig contract))
                             shape (if (= :all (:t type)) (:body type) type)]
                         (when-not (and (= :fn (:t shape)) (seq (:arities shape)))
                           (throw (ex-info "macro :sig must declare a callable signature" {})))
                         (assoc contract :sig type))
                       (cond-> contract (contains? contract :ret) (update :ret parse))))
              (and (= :binding-body (:shape contract))
                   (every? #{:shape :bindings :ret :leading :options :min-bindings :destructure?} (keys contract))
                   (contains? contract :ret)
                   (vector? (:bindings contract))
                   (vector? (:leading contract []))
                   (vector? (:options contract []))
                   (nat-int? (:min-bindings contract (count (:bindings contract))))
                   (<= (:min-bindings contract (count (:bindings contract))) (count (:bindings contract)))
                   (boolean? (:destructure? contract false)))
              (assoc acc sym (cond-> (-> contract (update :bindings #(mapv parse %)) (update :ret parse))
                               (contains? contract :leading) (update :leading #(mapv parse %))
                               (contains? contract :options) (update :options #(mapv parse %))))
              :else
              (throw (ex-info (str "expected {:shape :binding-body :bindings [types...] :ret type} with optional :leading, :options, :min-bindings and :destructure?"
                                   ", {:shape :vector-comprehension}, {:shape :methodical-defmethod}"
                                   ", {:shape :arglists-defn :read-schemas? boolean :return-schema-ns string :registry-def qualified/symbol}"
                                   ", {:shape :malli-defn :private? boolean :read-schemas? boolean :registry-def qualified/symbol},"
                                   " {:shape :malli-defmethod :read-schemas? boolean :registry-def qualified/symbol},"
                                   " {:shape :malli-fn :read-schemas? boolean :registry-def qualified/symbol},"
                                   " {:shape :setting-accessors :read-types? boolean},"
                                   " {:shape :malli-defendpoint :read-schemas? boolean :registry-def qualified/symbol :coerce-nil-maps? boolean},"
                                   " {:shape :deferred-body :ret type :loop? boolean},"
                                   " {:shape :named-function-body :namespace-prefix? boolean :option-keys #{keywords}"
                                   " :malli? boolean :read-schemas? boolean :registry-def qualified/symbol},"
                                   " {:shape :literal-codepoint}, {:shape :codepoint-case :label-groups {keyword [integers]}},"
                                   " or {:shape :expression-args :ret type} / {:shape :expression-args :sig signature},"
                                   " with optional :evaluation :eager or :conditional"
                                   " and :format {:index n :literal-message? boolean :throwable-first? boolean} without :sig") {})))
            (catch Exception e
              (error! (str "macro contract " (pr-str sym) ": " (.getMessage e)))
              acc))) {} config))
     :diagnostics @diags})))

(defn vector-comprehension-bindings? [bindings]
  (let [forms (:children bindings)]
    (and (= :vector (:op bindings)) (empty? (:directives bindings))
         (seq forms) (even? (count forms)) (not= :kw (:op (first forms)))
         (every? (fn [[pattern expression]]
                   (case (:op pattern)
                     (:sym :map :vector) true
                     :kw (case (:val pattern)
                           (:when :while) true
                           :let (and (= :vector (:op expression)) (even? (count (:children expression))))
                           false)
                     false))
                 (partition 2 forms)))))

(defn binding-body-invocation
  "Split literal argument syntax into leading expressions, binding patterns, options, and body forms."
  [args {:keys [bindings leading options min-bindings destructure?]}]
  (let [leading-count (count leading)
        vector-node (get args leading-count)
        forms (:children vector-node)
        binding-count (count bindings)
        patterns (take binding-count forms)
        names (keep #(when (and (= :sym (:op %)) (not= '_ (:val %))) (:val %)) patterns)]
    (when (and (= :vector (:op vector-node)) (empty? (:directives vector-node))
               (<= (or min-bindings binding-count) (count forms) (+ binding-count (count options)))
               (every? #(or (and (= :sym (:op %)) (simple-symbol? (:val %)) (not= '& (:val %)))
                            (and destructure? (#{:map :vector} (:op %)))) patterns)
               (= (count names) (count (distinct names))))
      {:leading (take leading-count args)
       :patterns patterns
       :options (drop binding-count forms)
       :body (drop (inc leading-count) args)})))

(defn literal-codepoint [node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (let [value (:val node)]
      (when (or (and (= :char (:op node)) (char? value))
                (and (= :num (:op node)) (int-case-label? value)))
        (assoc node :op :num :val (int value))))))

(defn- codepoint-label [node groups]
  (case (:op node)
    :kw (when-let [values (get groups (:val node))]
          (assoc node :op :list :children (mapv #(hash-map :op :num :val (int %) :pos (:pos node)) values)))
    :list (let [labels (mapv literal-codepoint (:children node))]
            (when (and (seq labels) (every? some? labels))
              (assoc node :children labels)))
    (literal-codepoint node)))

(defn codepoint-case-arguments [[test & clauses] groups]
  (when test
    (let [labels (mapv #(codepoint-label (first %) groups) (partition 2 clauses))
          values (mapcat (fn [label]
                           (if (= :list (:op label)) (map :val (:children label)) [(:val label)])) labels)]
      (when (and (every? some? labels) (= (count values) (count (distinct values))))
        (cond-> (into [test] (interleave labels (take-nth 2 (rest clauses))))
          (odd? (count clauses)) (conj (last clauses)))))))

(defn named-function-body
  "Read the lexical function and evaluated options of a macro with a separate public result."
  [context {:keys [namespace-prefix? option-keys malli?] :as contract} registry [target & forms]]
  (when (and (= :sym (:op target)) (simple-symbol? (:val target)))
    (let [annotation (when (and malli? (= :- (:val (first forms)))) (take 2 forms))
          forms (if annotation (drop 2 forms) forms)
          forms (if (= :str (:op (first forms))) (next forms) forms)
          prefix (first forms)
          forms (if (and namespace-prefix? (= :sym (:op prefix)) (simple-symbol? (:val prefix)))
                  (next forms) forms)
          [options body] (loop [remaining forms options []]
                           (let [[key value & more] remaining]
                             (if (and (= :kw (:op key)) (contains? option-keys (:val key)) value)
                               (recur more (conj options value))
                               [options remaining])))
          function (if malli?
                     (when (or (nil? annotation) (= 2 (count annotation)))
                       (malli-function-body context contract registry (concat [target] annotation body)))
                     (into [{:op :sym :val 'clojure.core/fn} target] body))
          clauses (drop (if malli? 1 2) function)
          clause-params (if (= :vector (:op (first clauses)))
                          [(first clauses)]
                          (when (every? #(= :list (:op %)) clauses)
                            (map (comp first :children) clauses)))]
      (when (and (seq clause-params)
                 (every? (fn [params]
                           (and (= :vector (:op params))
                                (s/valid? :clojure.core.specs.alpha/param-list (parse/node->data params))))
                         clause-params))
        {:options options :function function}))))

(defn methodical-method
  "Parse the default Methodical primary and auxiliary method declarations."
  [[target first-argument & args]]
  (let [qualifier (when (and (= :kw (:op first-argument)) (#{:before :after :around} (:val first-argument)))
                    (:val first-argument))
        [dispatch & forms] (if qualifier args (cons first-argument args))
        unique-key (when (and qualifier (first forms) (not (#{:str :list :vector :fn-lit} (:op (first forms)))))
                     (first forms))
        forms (if unique-key (rest forms) forms)
        forms (if (= :str (:op (first forms))) (rest forms) forms)
        bodies (if (= :vector (:op (first forms))) [forms] (map :children forms))]
    (when (and (= :sym (:op target)) dispatch (seq forms)
               (or (= :vector (:op (first forms))) (every? #(= :list (:op %)) forms))
               (every? (fn [[params]]
                         (and (= :vector (:op params))
                              (s/valid? :clojure.core.specs.alpha/param-list (parse/node->data params))))
                       bodies))
      {:qualifier qualifier :dispatch dispatch :unique-key unique-key :target target :bodies bodies})))

(def ^:private lint-as-targets
  '#{clojure.core/let clojure.core/loop clojure.core/binding clojure.core/with-open
     clojure.core/if clojure.core/if-not clojure.core/when clojure.core/when-not
     clojure.core/if-let clojure.core/if-some clojure.core/when-let clojure.core/when-some
     clojure.core/for clojure.core/doseq clojure.core/-> clojure.core/->>
     clojure.core/cond-> clojure.core/cond->> clojure.core/do})

(def ^:private lint-as-definition-targets
  '{schema.core/defn {:shape :malli-defn}
    schema.core/defn- {:shape :malli-defn :private? true}
    schema.core/defmethod {:shape :malli-defmethod}})

(defn lint-as-diagnostic [file severity message reason]
  {:code "TSP610-01" :severity severity :file file
   :pos {:row 1 :col 1 :end-row 1 :end-col 1}
   :message message :reasons #{reason}})

(defn- lint-target [aliases start]
  (loop [target start searched #{}]
    (if-let [definition (get lint-as-definition-targets target)]
      {:definition definition}
      (cond
        (lint-as-targets target) {:target (symbol (name target))}
        (not (qualified-symbol? target)) {:reason :invalid-lint-target}
        (contains? searched target) {:reason :lint-as-cycle}
        (= 32 (count searched)) {:reason :lint-as-depth}
        (contains? aliases target) (recur (get aliases target) (conj searched target))
        :else {:reason :unsupported-lint-target}))))

(defn compile-lint-as [direct imported env configured built-in?]
  (let [valid-direct (if (map? direct) direct {})
        valid-imported (if (map? imported) imported {})
        aliases (merge valid-imported valid-direct)
        conflicts (fn [sym]
                    (cond
                      (not (qualified-symbol? sym)) :invalid-lint-as
                      (or (built-in? sym) (= "clojure.core" (namespace sym))) :built-in-lint-source
                      (and (get-in env [:vars sym]) (not (contains? (:macros env) sym))) :function-lint-source
                      (and (contains? valid-direct sym) (contains? configured sym)) :conflicting-macro-contract))
        routes (into {} (remove (fn [[sym _]] (or (conflicts sym) (contains? configured sym)))) aliases)
        malformed (for [[value file severity] [[direct "typespec.edn" :error]
                                               [imported ".clj-kondo/config.edn" :warning]]
                        :when (and (some? value) (not (map? value)))]
                    (lint-as-diagnostic file severity ":lint-as must be a map" :invalid-lint-as))]
    (reduce (fn [result [sym _]]
              (let [explicit? (contains? valid-direct sym)
                    file (if explicit? "typespec.edn" ".clj-kondo/config.edn")
                    conflict? (contains? configured sym)
                    reason (conflicts sym)
                    resolved (when-not (or reason conflict?) (lint-target routes sym))]
                (if-let [cause (or reason (:reason resolved))]
                  (update result :diagnostics conj
                          (lint-as-diagnostic file (if explicit? :error :warning)
                                              (str "cannot use lint-as for " sym " (" (name cause) ")") cause))
                  (cond
                    (:target resolved)
                    (assoc-in result [:contracts sym] {:shape :lint-as :target (:target resolved) :origin file})

                    (:definition resolved)
                    (let [definition (:definition resolved)]
                      (assoc-in result [:contracts sym]
                                (cond-> (assoc definition :origin file)
                                  (and (= :malli-defn (:shape definition)) (= "defn-" (name sym)))
                                  (assoc :private? true))))

                    :else result))))
            {:contracts {} :diagnostics (vec malformed)}
            (sort-by (comp pr-str key) aliases))))

(defn lint-as-declarations [files {:keys [direct imported configured extern-vars]} built-in?]
  (let [aliases (merge (when (map? imported) imported) (when (map? direct) direct))]
    (when (some lint-as-definition-targets (vals aliases))
      (let [namespaces (into #{}
                             (keep (fn [sym]
                                     (when (and (qualified-symbol? sym) (:definition (lint-target aliases sym)))
                                       (symbol (namespace sym)))))
                             (keys aliases))
            index (update (env/lint-as-sources (filterv #(contains? namespaces (:ns %)) files)) :vars merge extern-vars)
            known-built-in? #(or (contains? (:import-forwarders index) %) (built-in? %))
            lint-as (compile-lint-as direct imported index configured known-built-in?)]
        (into {} (keep (fn [[sym contract]]
                         (let [definition (dissoc contract :origin)]
                           (when (or (malli-definition? definition) (malli-method-definition? definition))
                             [sym definition]))))
              (:contracts lint-as))))))

(defn lint-as-shape? [target args]
  (let [binding (first args)
        pairs? (and (= :vector (:op binding)) (even? (count (:children binding))))]
    (case target
      (let loop binding with-open for doseq) pairs?
      (if-let if-some) (and pairs? (= 2 (count (:children binding))) (<= 2 (count args) 3))
      (when-let when-some) (and pairs? (= 2 (count (:children binding))) (next args))
      (if if-not) (<= 2 (count args) 3)
      (cond-> cond->>) (and (seq args) (even? (count (rest args))))
      (when when-not -> ->>) (seq args)
      do true
      false)))

(defn- binding-name [node]
  (let [sym (:val node)]
    (when (and (= :sym (:op node)) (simple-symbol? sym)
               (not (contains? '#{& &form &env} sym)) (empty? (:meta node)))
      sym)))

(defn- parameter-locals [node]
  (if-let [sym (binding-name node)]
    [sym]
    (when (and (= :map (:op node)) (even? (count (:children node))) (empty? (:meta node)))
      (let [pairs (partition 2 (:children node))
            aliases (filter #(= :as (:val (first %))) pairs)
            fields (remove #(= :as (:val (first %))) pairs)
            alias (binding-name (second (first aliases)))]
        (when (and (= 1 (count aliases)) alias
                   (every? (fn [[local key]] (and (binding-name local) (= :kw (:op key)))) fields))
          (into [alias] (map (comp binding-name first)) fields))))))

(defn- call-head [form arity]
  (let [head (first (:children form))]
    (when (and (= :list (:op form)) (= :sym (:op head))
               (= (inc arity) (count (:children form))))
      (:val head))))

(defn- core-call? [ctx name arity form]
  (= name (t/core-name ctx (call-head form arity))))

(defn- spec-call? [ctx file name arity form]
  (when-let [head (call-head form arity)]
    (and (not (contains? (:defined-symbols ctx) head))
         (= name (env/resolve-sym file head)))))

(defn- unquoted-node [node]
  (when (and (= :unquote (:op node)) (= 1 (count (:children node))))
    (first (:children node))))

(defn- spec-key [node]
  (let [key (if (= :kw (:op node)) node (unquoted-node node))]
    (when (and (= :kw (:op key)) (qualified-keyword? (:val key)))
      (:val key))))

(defn- invalid-test? [ctx file test result]
  (let [[_ a b] (:children test)]
    (or (and (core-call? ctx '= 2 test)
             (= :kw (:op a)) (= :clojure.spec.alpha/invalid (:val a))
             (= :sym (:op b)) (= result (:val b)))
        (and (spec-call? ctx file 'clojure.spec.alpha/invalid? 1 test)
             (= :sym (:op a)) (= result (:val a))))))

(defn- rejection? [ctx file branch spec parameter]
  (let [[_ exception] (:children branch)
        [_ message explanation] (:children exception)
        [_ key arg] (:children explanation)]
    (and (core-call? ctx 'throw 1 branch)
         (core-call? ctx 'ex-info 2 exception)
         (= :str (:op message))
         (spec-call? ctx file 'clojure.spec.alpha/explain-data 2 explanation)
         (= spec (spec-key key))
         (= parameter (binding-name (unquoted-node arg))))))

(defn- direct-forwarding? [env file form parameters]
  (when-let [head (call-head form (count parameters))]
    (let [resolved (env/resolve-sym file head)
          target (if (qualified-symbol? resolved) resolved (symbol (str (:ns file)) (name resolved)))]
      (and (get-in env [:vars target :parts])
           (= 1 (get-in env [:root-definitions target]))
           (not (contains? (:macros env) target))
           (= parameters (mapv (comp binding-name unquoted-node) (rest (:children form))))))))

(defn- spec-template-contract [env file form]
  (let [{[{params :params [quoted & body] :body} & more] :arities} (env/defn-parts form)
        ctx (assoc (env/type-ctx file nil) :defined-symbols (get-in env [:ns-defs (:ns file)]))
        locals (mapv parameter-locals (:children params))
        parameters (mapv first locals)
        names (mapcat identity locals)
        template (:syntax-template quoted)
        [_ bindings conditional] (:children template)
        [binding conform] (:children bindings)
        result (binding-name binding)
        [_ spec-node argument] (:children conform)
        spec (spec-key spec-node)
        parameter (binding-name (unquoted-node argument))
        index (get (zipmap parameters (range)) parameter)
        [_ test failure success] (:children conditional)]
    (when (and (= 'defmacro (t/core-name ctx (get-in form [:children 0 :val])))
               (empty? more) (empty? body) (empty? (:meta params))
               (seq locals) (every? some? locals) (apply distinct? names)
               (core-call? ctx 'let 2 template)
               (= :vector (:op bindings)) (= 2 (count (:children bindings)))
               result (str/ends-with? (name result) "#")
               (spec-call? ctx file 'clojure.spec.alpha/conform 2 conform)
               (some? index)
               spec (get-in env [:specs spec])
               (not= t/unknown (t/resolve-t env (t/ref-t spec)))
               (core-call? ctx 'if 3 conditional)
               (invalid-test? ctx file test result)
               (rejection? ctx file failure spec parameter)
               (direct-forwarding? env file success parameters))
      {:spec spec :index index :arity (count parameters)})))

(defn- unquoted-binding-name [node]
  (let [quoted (unquoted-node node)]
    (when (and (= :quote (:op quoted)) (= 1 (count (:children quoted))))
      (binding-name (first (:children quoted))))))

(defn- let-result-binding [env file form]
  (let [{[{params :params [quoted & body] :body} & more] :arities} (env/defn-parts form)
        [initial ampersand tail & extra] (:children params)
        template (:syntax-template quoted)
        [_ bindings splice result] (:children template)
        [binding initializer] (:children bindings)
        symbol (unquoted-binding-name binding)
        ctx (assoc (env/type-ctx file nil) :defined-symbols (get-in env [:ns-defs (:ns file)]))]
    (when (and (empty? more) (empty? body) (= :vector (:op params)) (empty? (:meta params))
               (= '& (:val ampersand)) (empty? extra)
               (binding-name initial) (binding-name tail) (not= (:val initial) (:val tail))
               (core-call? ctx 'let 3 template)
               (= :vector (:op bindings)) (= 2 (count (:children bindings)))
               (some? symbol) (= symbol (unquoted-binding-name result))
               (= (:val initial) (binding-name (unquoted-node initializer)))
               (= :unquote-splicing (:op splice)) (= 1 (count (:children splice)))
               (= (:val tail) (binding-name (first (:children splice)))))
      symbol)))

(defn- constructor-argument [ctx parameters rest-name node]
  (if-let [expression (unquoted-node node)]
    (let [parameter (binding-name expression)
          [_ rest-arg] (:children expression)]
      (cond
        (contains? parameters parameter) [:parameter (parameters parameter)]
        (and rest-name (core-call? ctx 'vec 1 expression) (= rest-name (binding-name rest-arg)))
        [:rest-vector]))
    (when (#{:str :num :char :kw :bool :nil :map} (:op node))
      [:literal node])))

(defn- macro-validation-call? [env file names form]
  (let [[head & args] (:children form)
        sym (when (= :list (:op form)) (binding-name head))
        target (when sym (symbol (str (:ns file)) (name sym)))]
    (and target (not (contains? names sym))
         (= sym (env/resolve-sym file sym))
         (get-in env [:vars target :parts])
         (= 1 (get-in env [:root-definitions target]))
         (not (contains? (:macros env) target))
         (every? #(contains? names (binding-name %)) args))))

(defn- constructor-template-contract [env file form]
  (let [{[{params :params body :body} & more] :arities} (env/defn-parts form)
        [fixed rest-params] (split-with #(not= '& (:val %)) (:children params))
        rest-name (binding-name (second rest-params))
        fixed-names (mapv binding-name fixed)
        names (cond-> fixed-names rest-name (conj rest-name))
        template (:syntax-template (last body))
        [head & args] (:children template)
        ctor (:val head)]
    (when (and (empty? more) (empty? (:meta params)) (every? some? names)
               (= (count names) (count (set names)))
               (or (empty? rest-params) (and (= 2 (count rest-params)) rest-name))
               (= :sym (:op head)) (simple-symbol? ctor) (str/ends-with? (name ctor) ".")
               (> (count (name ctor)) 1)
               (every? #(macro-validation-call? env file (set names) %) (butlast body)))
      (let [ctx (assoc (env/type-ctx file nil) :defined-symbols (into (get-in env [:ns-defs (:ns file)] #{}) names))
            params-by-name (zipmap fixed-names (range))
            arguments (mapv #(constructor-argument ctx params-by-name rest-name %) args)]
        (when (every? some? arguments)
          {:arity (count fixed-names) :variadic? (some? rest-name) :arguments arguments
           :class (t/resolve-class (:imports file) (symbol (subs (name ctor) 0 (dec (count (name ctor))))))})))))

(defn- body-function-parameter-paths [fixed]
  (let [paths (map-indexed (fn [index node]
                             (if-let [name (binding-name node)]
                               [[name [index]]]
                               (when (and (= :vector (:op node)) (empty? (:meta node)))
                                 (map-indexed (fn [position child] [(binding-name child) [index position]])
                                              (:children node)))))
                           fixed)]
    (when (every? some? paths)
      (vec (mapcat identity paths)))))

(defn- body-function-forwarder [env file form]
  (let [{[{params :params [quoted & body] :body} & more] :arities} (env/defn-parts form)
        [fixed [ampersand rest-param & rest-extra]] (split-with #(not= '& (:val %)) (:children params))
        paths (body-function-parameter-paths fixed)
        names (mapv first paths)
        rest-name (binding-name rest-param)
        [head & args] (:children (:syntax-template quoted))
        callback (last args)
        [callback-head params-vector splice] (:children callback)
        forwarded (mapv (comp binding-name unquoted-node) (butlast args))
        bindings (mapv (comp binding-name unquoted-node) (:children params-vector))
        by-name (into {} paths)
        target (when (= :sym (:op head))
                 (let [sym (env/resolve-sym file (:val head))]
                   (if (qualified-symbol? sym) sym (symbol (str (:ns file)) (name sym)))))
        origin (or (get-in env [:var-imports target]) target)
        ctx (assoc (env/type-ctx file nil) :defined-symbols (get-in env [:ns-defs (:ns file)]))]
    (when (and (empty? more) (empty? body) (empty? (:meta params))
               (= '& (:val ampersand)) rest-name (empty? rest-extra)
               paths (every? some? names) (apply distinct? (conj names rest-name))
               (get-in env [:vars origin :parts]) (= 1 (get-in env [:root-definitions origin]))
               (= (frequencies names) (frequencies (concat forwarded bindings)))
               (or (core-call? ctx 'fn 2 callback) (= 'fn* (call-head callback 2)))
               (every? #(= :once (:val %)) (:meta callback-head))
               (= :vector (:op params-vector)) (empty? (:meta params-vector))
               (= :unquote-splicing (:op splice)) (= 1 (count (:children splice)))
               (= rest-name (binding-name (first (:children splice)))))
      {:target target :arity (count fixed) :argument-paths (mapv by-name forwarded)
       :binding-paths (mapv by-name bindings)})))

(defn- expression-argument-forwarder [file form]
  (let [{[{params :params [quoted & body] :body} & more] :arities} (env/defn-parts form)
        [fixed [ampersand tail & extra]] (split-with #(not= '& (:val %)) (:children params))
        names (mapv binding-name fixed)
        tail-name (binding-name tail)
        template (:syntax-template (env/clj-macro-body file quoted))
        [head & arguments] (:children template)
        splice (when ampersand (last arguments))
        [prefix forwarded] (split-with #(#{:str :num :char :kw :bool :nil} (:op %))
                                       (if ampersand (butlast arguments) arguments))
        target (when (= :sym (:op head)) (env/resolve-sym file (:val head)))]
    (when (and target (= :vector (:op params)) (empty? more) (empty? body) (empty? (:meta params))
               (every? some? names) (= (count names) (count (distinct names)))
               (= names (mapv (comp binding-name unquoted-node) forwarded))
               (or (nil? ampersand)
                   (and tail-name (empty? extra) (not (some #{tail-name} names))
                        (= :unquote-splicing (:op splice)) (= 1 (count (:children splice)))
                        (= tail-name (binding-name (first (:children splice)))))))
      {:target (if (qualified-symbol? target) target (symbol (str (:ns file)) (name target)))
       :arity (count names) :variadic? (some? ampersand) :prefix (count prefix)
       ;; A bare core name may resolve differently when the template is read
       ;; than it does after all definitions have been collected.
       :direct-call? (and (= :list (:op template)) (empty? prefix)
                          (empty? (:meta head)) (empty? (:meta template))
                          (not (special-symbol? target))
                          (not (str/starts-with? (name target) "."))
                          (not (str/ends-with? (name target) "."))
                          (not (str/ends-with? (name target) "#"))
                          (or (qualified-symbol? target)
                              (not (find-var (symbol "clojure.core" (name target))))))})))

(defn- catch-nil-branch [form binder]
  (cond
    (= :nil (:op form)) :nil
    (and (= 'throw (call-head form 1))
         (= binder (binding-name (second (:children form))))) :rethrow
    (= 'if (call-head form 3))
    (let [[_ _ yes no] (:children form)
          yes (catch-nil-branch yes binder)
          no (catch-nil-branch no binder)]
      (when (and yes no)
        (if (or (= :nil yes) (= :nil no)) :nil :rethrow)))))

(defn- try-nil-template [file form]
  (let [{[{params :params [quoted & body] :body} & more] :arities} (env/defn-parts form)
        [ampersand tail & extra] (:children params)
        tail-name (binding-name tail)
        template (:syntax-template quoted)
        [_ splice handler] (:children template)
        [_ exception binding branch] (:children handler)
        binder (binding-name binding)]
    (when (and (= 'try (call-head template 2))
               (empty? more) (empty? body) (empty? extra) (empty? (:meta params))
               (= '& (:val ampersand)) tail-name
               (= :unquote-splicing (:op splice)) (= 1 (count (:children splice)))
               (= tail-name (binding-name (first (:children splice))))
               (= 'catch (call-head handler 3)) (= :sym (:op exception))
               binder (str/ends-with? (name binder) "#")
               (= :nil (catch-nil-branch branch binder))
               (not-any? #(#{:unquote :unquote-splicing} (:op %))
                         (tree-seq :children :children handler)))
      (when-let [name (t/resolve-class (:imports file) (:val exception))]
        (when-let [^Class class (t/load-class name)]
          (when (.isAssignableFrom Throwable class) name))))))

(defn infer-source-contracts
  "Recognize supported syntax-quoted macro templates without evaluating source."
  [env]
  (reduce-kv (fn [contracts sym [[_ file form] & more]]
               (if (or (seq more) (get-in env [:root-definitions sym]))
                 contracts
                 (or (when-let [contract (spec-template-contract env file form)]
                       (assoc-in contracts [:spec-macro-contracts sym] contract))
                     (when-let [binder (let-result-binding env file form)]
                       (assoc-in contracts [:let-result-macros sym] binder))
                     (when-let [constructor (constructor-template-contract env file form)]
                       (assoc-in contracts [:constructor-macros sym] constructor))
                     (when-let [forwarder (body-function-forwarder env file form)]
                       (assoc-in contracts [:body-function-macros sym] forwarder))
                     (when-let [target (expression-argument-forwarder file form)]
                       (assoc-in contracts [:expression-argument-forwarders sym] target))
                     (when-let [exception (try-nil-template file form)]
                       (assoc-in contracts [:try-nil-macros sym] exception))
                     contracts)))
             {:spec-macro-contracts {} :let-result-macros {} :constructor-macros {}
              :body-function-macros {} :expression-argument-forwarders {} :try-nil-macros {}}
             (:macro-definitions env)))
