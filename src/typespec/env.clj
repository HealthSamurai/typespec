(ns typespec.env
  "Collects declarations from source text: s/def, s/fdef, {:t/sig ...}, type hints. No code is loaded."
  (:require [clojure.string :as str]
            [typespec.cancellation :as cancellation]
            [typespec.parse :as parse]
            [typespec.types :as t]
            [typespec.length :as length]
            [typespec.core-types :as core]
            [typespec.recursive-types :as recursive]
            [typespec.contract-sources :as contract-sources]
            [typespec.type-operators :as operators]
            [typespec.associated :as associated]
            [typespec.externs :as externs])
  (:import [java.util ArrayDeque]))

(defn resolve-sym
  "Fully qualified symbol for a symbol used in `file`. Unqualified symbols stay unqualified."
  [file sym]
  (if-let [n (namespace sym)]
    (if-let [lib (get (:aliases file) (symbol n))] (symbol (str lib) (name sym)) sym)
    (get (:refers file) sym sym)))

(defn referred-core-var [file sym]
  (when-let [original (t/core-name file sym)]
    (symbol "clojure.core" (name original))))

(defn resolved-head [raw resolved]
  (cond
    (= "clojure.core" (namespace resolved)) (symbol (name resolved))
    (and (not (identical? raw resolved)) (special-symbol? raw)) raw
    :else resolved))

(defn head [file node]
  (when (= :list (:op node))
    (let [h (first (:children node))]
      (when (= :sym (:op h))
        (let [raw (:val h)]
          (resolved-head raw (resolve-sym file raw)))))))

(defn- array-descriptor-node? [node]
  (and (= :str (:op node)) (.startsWith ^String (:val node) "[")))

(defn attr-get [attr k]
  (loop [children (seq (:children attr))]
    (when-let [values (next children)]
      (if-let [value (when (= k (:val (first children))) (first values))]
        value
        (recur (next values))))))

(defn- metadata-attribute [node k]
  (some (fn [data]
          (if (and (= :kw (:op data)) (= k (:val data)))
            {:op :bool :val true}
            (attr-get data k)))
        (:meta node)))

(defn- private-definition? [target attr final-attr default-private?]
  (if-let [value (or (attr-get final-attr :private) (attr-get attr :private)
                     (when-not default-private? (metadata-attribute target :private)))]
    (boolean (parse/node->data value))
    default-private?))

(defn raw-tag-node
  "The effective :tag metadata entry, with outer metadata taking precedence."
  [node]
  (loop [metadata (seq (:meta node))]
    (when metadata
      (let [entry (first metadata)]
        (or (case (:op entry)
              (:sym :str) entry
              :map (attr-get entry :tag)
              :kw (when (= :tag (:val entry)) entry)
              nil)
            (recur (next metadata)))))))

(defn tag-node [node]
  (let [tag (raw-tag-node node)]
    (if (and (= :quote (:op tag)) (= :sym (:op (first (:children tag)))))
      (first (:children tag))
      (when (#{:sym :str} (:op tag)) tag))))

(def ^:private array-hint-classes
  {'booleans "[Z" 'bytes "[B" 'chars "[C" 'shorts "[S" 'ints "[I"
   'longs "[J" 'floats "[F" 'doubles "[D" 'objects "[Ljava.lang.Object;"})

(defn hint-class [file tag]
  (when (#{:sym :str} (:op tag))
    (let [value (:val tag)]
      (or (array-hint-classes (if (string? value) (symbol value) value))
          (when (and (array-descriptor-node? tag) (t/load-class value)) value)
          (when (= "void" (str value)) "void")
          (t/resolve-class (:imports file) value)))))

(defn primitive-tag? [tag]
  (or (t/primitives (str (:val tag))) (= "void" (str (:val tag)))))

(defn- hint-type-from-tag [file tag]
  (when tag
    (when-let [c (hint-class file tag)]
      (cond-> (t/platform (t/class-type c) (str (:val tag)))
        (= :int (t/class->prim c))
        (assoc :java-boxed-class (get {"byte" "java.lang.Byte" "short" "java.lang.Short"
                                      "int" "java.lang.Integer" "long" "java.lang.Long"} c c))))))

(defn hint-type [file node]
  (hint-type-from-tag file (tag-node node)))

(defn return-hint [file name params]
  (let [params-tag (tag-node params)]
    (if-let [type (hint-type-from-tag file params-tag)]
      {:tag params-tag :type type}
      (when-let [tag (tag-node name)]
        ;; A primitive tag on the name does not define the arity's return.
        (when-not (primitive-tag? tag)
          (when-let [type (hint-type-from-tag file tag)]
            {:tag tag :type type}))))))

(defn- function-arities [forms]
  (let [arity (fn [[params & body]] {:params params :body (vec body)})]
    (if (= :vector (:op (first forms)))
      [(arity forms)]
      (vec (for [form forms
                 :when (and (= :list (:op form)) (= :vector (:op (first (:children form)))))]
             (arity (:children form)))))))

(defn- function-attributes [more]
  (let [more (if (= :str (:op (first more))) (rest more) more)
        [attr more] (if (= :map (:op (first more))) [(first more) (rest more)] [nil more])
        final-attr (when (and (= :list (:op (first more))) (= :map (:op (last more)))) (last more))]
    [attr final-attr more]))

(defn defn-parts [node]
  (let [[h nm & declarations] (:children node)
        [attr final-attr more] (function-attributes declarations)
        attr-tag (or (attr-get final-attr :tag) (attr-get attr :tag))
        private-default? (boolean (#{'defn- 'clojure.core/defn-} (:val h)))]
    {:name (cond-> nm attr-tag
             (update :meta #(cons {:op :map :children [{:op :kw :val :tag} attr-tag]} %)))
     :private? (private-definition? nm attr final-attr private-default?)
     :attr attr
     :final-attr final-attr
     :arities (function-arities more)}))

(defn defmethod-parts [node]
  (let [[_ target dispatch & forms] (:children node)
        local-name (when (= :sym (:op (first forms))) (first forms))]
    {:target target :dispatch dispatch :local-name local-name
     :arities (function-arities (if local-name (rest forms) forms))}))

(defn split-params
  "{:fixed [nodes] :rest node-or-nil} of a parameter vector."
  [params]
  (let [children (:children params)]
    (if (vector? children)
      (let [size (count children)]
        (loop [index 0]
          (if (< index size)
            (let [node (nth children index)]
              (if (and (= :sym (:op node)) (= '& (:val node)))
                {:fixed (subvec children 0 index) :rest (get children (inc index))}
                (recur (inc index))))
            {:fixed (cond-> children (meta children) (with-meta nil)) :rest nil})))
      (let [[fixed more] (split-with #(not (and (= :sym (:op %)) (= '& (:val %)))) children)]
        {:fixed (vec fixed) :rest (second more)}))))

(defn compiler-return-class
  "Reference return class from the metadata of an ordinary source function."
  [file {:keys [name attr final-attr arities]} argc]
  (when-not (or (attr-get attr :arglists) (attr-get final-attr :arglists)
                (metadata-attribute name :arglists))
    (let [matches (keep (fn [{:keys [params]}]
                          (let [{:keys [fixed rest]} (split-params params)]
                            (when (if rest (<= (count fixed) argc) (= (count fixed) argc))
                              [(some? rest) params])))
                        arities)
          params (or (some (fn [[variadic? params]] (when-not variadic? params)) matches)
                     (second (first matches)))
          tag (or (tag-node params) (tag-node name))]
      ;; A reference tag on the selected arglist takes precedence over the Var tag.
      (when (and params tag (not (primitive-tag? tag)))
        (hint-class file tag)))))

(defn hinted-var-function
  "A function contract from a class hint and literal :arglists metadata on def."
  [file target]
  (when-let [result (:type (return-hint file target nil))]
    (let [arglists (some #(when (= :map (:op %)) (attr-get % :arglists)) (:meta target))
          signatures (first (:children arglists))]
      (when (and (= :quote (:op arglists)) (= :list (:op signatures)) (seq (:children signatures)))
        (let [arities (mapv (fn [params]
                              (let [[fixed [ampersand rest & extra]] (split-with #(not= '& (:val %))
                                                                             (:children params))]
                                (when (and (= :vector (:op params)) (empty? extra)
                                           (or (nil? ampersand) (and rest (not= '& (:val rest))))
                                           (every? #(#{:sym :vector :map} (:op %)) (cond-> (vec fixed) rest (conj rest))))
                                  (cond-> {:params (vec (repeat (count fixed) t/unknown))
                                           :ret (or (:type (return-hint file target params)) result)}
                                    rest (assoc :rest t/unknown)))))
                            (:children signatures))]
          (when (every? some? arities)
            {:t :fn :arities arities}))))))

(defn- var-name [file node]
  (when (and (= :sym (:op node)) (simple-symbol? (:val node)))
    (symbol (str (:ns file)) (name (:val node)))))

(def empty-test-vars
  '#{clojure.core/empty? clojure.core/counted? clojure.core/bounded-count clojure.core/iterate clojure.core/count clojure.core/zero?
     clojure.core/not clojure.core/seq})

(def sequence-shape-vars
  '#{clojure.core/take clojure.core/drop clojure.core/nthrest clojure.core/nthnext
     clojure.core/take-last clojure.core/drop-last clojure.core/split-at clojure.core/splitv-at
     clojure.core/take-nth clojure.core/partition clojure.core/partition-all clojure.core/partition-by
     clojure.core/partitionv clojure.core/partitionv-all
     clojure.core/interpose clojure.core/interleave clojure.core/cycle clojure.core/repeat clojure.core/replicate clojure.core/repeatedly clojure.core/range
     clojure.core/group-by clojure.core/frequencies clojure.core/zipmap
     clojure.core/reduce clojure.core/conj clojure.core/into clojure.core/merge clojure.core/merge-with
     clojure.core/reduce-kv clojure.core.protocols/kv-reduce clojure.core/assoc
     clojure.core/update-keys clojure.core/update-vals
     clojure.core/reductions clojure.core/cons clojure.core/rest
     clojure.core/transduce clojure.core.protocols/coll-reduce clojure.core/completing clojure.core/identity
     clojure.core/atom clojure.core/swap! clojure.core/swap-vals!
     clojure.core/reset! clojure.core/reset-vals! clojure.core/compare-and-set!
     clojure.core/volatile! clojure.core/vreset! clojure.core/vswap!
     clojure.core/reduced clojure.core/reduced? clojure.core/ensure-reduced clojure.core/unreduced
     clojure.core/pop! clojure.core/dissoc! clojure.core/disj!
     clojure.core/transient clojure.core/assoc! clojure.core/conj! clojure.core/persistent!
     clojure.core/hash-set clojure.core/sorted-map clojure.core/sorted-map-by
     clojure.core/sorted-set clojure.core/sorted-set-by
     clojure.core/set clojure.core/concat clojure.core/deref clojure.core/get
     clojure.core/find clojure.core/contains? clojure.core/first clojure.core/second clojure.core/next clojure.core/peek
     clojure.core/not-empty clojure.core/empty clojure.core/select-keys
     clojure.core/key clojure.core/val
     clojure.core/name clojure.core/namespace clojure.core/keyword clojure.core/symbol
     clojure.core/flatten clojure.core/rand-nth clojure.core/shuffle clojure.core/tree-seq clojure.core/sequential?
     clojure.core/sort clojure.core/sort-by clojure.core/sequence clojure.core/eduction clojure.core/iteration clojure.core/map
     clojure.core/juxt clojure.core/fnil clojure.core/partial
     clojure.core/comp clojure.core/apply clojure.core/last clojure.core/butlast clojure.core/with-redefs-fn
     clojure.core/distinct clojure.core/distinct? clojure.core/dedupe clojure.core/replace clojure.core/vector? clojure.core/nth clojure.core/map-indexed clojure.core/cat
     clojure.core/keep clojure.core/keep-indexed clojure.core/mapcat clojure.core/pmap
     clojure.core/future-call clojure.core/random-sample clojure.core/rand
     clojure.core/filter clojure.core/filterv clojure.core/remove clojure.core/every-pred clojure.core/some-fn
     clojure.core/list* clojure.core/every? clojure.core/not-every? clojure.core/some clojure.core/not-any?
     clojure.core/take-while clojure.core/drop-while clojure.core/split-with clojure.core/complement
     clojure.core/re-find clojure.core/re-matches
     clojure.core/str clojure.string/join clojure.string/reverse clojure.string/trim
     clojure.string/index-of clojure.string/last-index-of
     clojure.string/includes? clojure.string/starts-with? clojure.string/ends-with?
     clojure.core/line-seq clojure.core/comparator clojure.core/min-key clojure.core/max-key
     clojure.core/boolean-array clojure.core/byte-array clojure.core/char-array clojure.core/short-array
     clojure.core/cast clojure.core/bytes? clojure.core/char?
     clojure.core/booleans clojure.core/bytes clojure.core/chars clojure.core/shorts
     clojure.core/ints clojure.core/longs clojure.core/floats clojure.core/doubles
     clojure.core/int-array clojure.core/long-array clojure.core/float-array clojure.core/double-array
     clojure.core/object-array clojure.core/make-array clojure.core/aclone
     clojure.core/into-array clojure.core/to-array clojure.core/to-array-2d
     clojure.core/alength clojure.core/aget clojure.core/aset
     clojure.core/aset-boolean clojure.core/aset-byte clojure.core/aset-char clojure.core/aset-short
     clojure.core/aset-int clojure.core/aset-long clojure.core/aset-float clojure.core/aset-double
     clojure.string/triml clojure.string/trimr clojure.string/trim-newline clojure.string/replace
     clojure.set/union clojure.set/intersection clojure.set/difference})

(defn- referenced-var-names [file symbol-node]
  (when (= :sym (:op symbol-node))
    (let [sym (resolve-sym file (:val symbol-node))]
      (if (namespace sym)
        [sym]
        (let [core-var (referred-core-var (assoc file :defined-symbols (::top-level-vars file)) sym)]
          ;; A nested def may also intern a Var with this name.
          (cond-> [(var-name file symbol-node)]
            (or (contains? core/table core-var) (sequence-shape-vars core-var) (empty-test-vars core-var))
            (conj core-var)))))))

(defn- literal-var-names [file node]
  (referenced-var-names file (case (:op node)
                               :var (first (:children node))
                               :list (when (= 'var (head file node)) (second (:children node)))
                               nil)))

(defn- dynamic-var? [node]
  (some #(or (= :dynamic (:val %)) (:dynamic (parse/node->data %))) (:meta node)))

(def potemkin-record-macros
  '#{potemkin/defrecord+ potemkin.types/defrecord+})

(def potemkin-protocol-macros
  '#{potemkin/defprotocol+ potemkin.types/defprotocol+})

(def potemkin-interface-macros
  '#{potemkin/definterface+ potemkin.types/definterface+})

(def potemkin-type-macros
  '#{potemkin/deftype+ potemkin.types/deftype+})

(def potemkin-map-type-macros
  '#{potemkin/def-map-type potemkin.collections/def-map-type})

(defn- protocol-declaration? [head]
  (or (= 'defprotocol head) (contains? potemkin-protocol-macros head)))

(defn- factory-kind [head]
  (cond
    (or (= 'defrecord head) (potemkin-record-macros head)) :record
    (or (= 'deftype head) (potemkin-type-macros head)) :deftype
    (potemkin-map-type-macros head) :map-type))

(defn- declared-java-interfaces [file declarations]
  (into []
        (comp (filter #(= :sym (:op %)))
              (remove #(contains? (:refers file) (:val %)))
              (keep #(t/resolve-class (:imports file) (:val %)))
              (filter #(or (contains? (::source-interface-names file) %)
                           (some-> ^Class (t/load-class %) .isInterface)))
              (distinct))
        declarations))

(def ^:private record-base-interfaces
  ["clojure.lang.IRecord" "clojure.lang.IHashEq" "clojure.lang.IKeywordLookup" "clojure.lang.ILookup"
   "clojure.lang.IObj" "clojure.lang.IPersistentMap" "java.io.Serializable" "java.util.Map"])

(defn- source-class-interfaces [file operator declarations]
  (into (if (= 'defrecord operator) record-base-interfaces ["clojure.lang.IType"])
        (declared-java-interfaces file declarations)))

(defn- source-class-protocol-references [file declarations]
  (into #{} (for [{:keys [op val]} declarations
                  :when (= :sym op)
                  :let [resolved (resolve-sym file val)]]
              (if (qualified-symbol? resolved) resolved (symbol (str (:ns file)) (name resolved))))))

(defn implementation-method-name [method]
  ;; Native implementation macros use the unqualified name inside each method group.
  (when (= :sym (:op method))
    (let [method-name (:val method)]
      (if (qualified-symbol? method-name) (symbol (name method-name)) method-name))))

(defn- source-class-protocol-methods [file declarations]
  (loop [[form & more] declarations, target nil, implementations {}]
    (if (nil? form)
      implementations
      (let [[method parameters] (:children form)]
        (case (:op form)
          :sym (let [resolved (resolve-sym file (:val form))]
                 (recur more (if (qualified-symbol? resolved) resolved (symbol (str (:ns file)) (name resolved)))
                        implementations))
          :list (let [{:keys [fixed rest]} (when (= :vector (:op parameters)) (split-params parameters))
                      name (implementation-method-name method)]
                  (recur more target
                         (cond-> implementations
                           (and target name (seq fixed) (nil? rest))
                           (update target (fnil conj #{}) [name (count fixed)]))))
          (recur more target implementations))))))

(defn- source-zero-arg-methods [declarations]
  (into #{}
        (keep (fn [{:keys [op children]}]
                (let [[method parameters] children]
                  (when (and (= :list op) (= :sym (:op method)) (= :vector (:op parameters))
                             (= 1 (count (:children parameters))))
                    (munge (name (:val method)))))))
        declarations))

(defn factory-shape? [target fields]
  (and (= :sym (:op target)) (simple-symbol? (:val target)) (= :vector (:op fields))
       (every? #(and (= :sym (:op %)) (simple-symbol? (:val %))) (:children fields))))

(defn- source-class-name [file target]
  (str (namespace-munge (:ns file)) "." (:val target)))

(defn- source-field-class [file field]
  (let [hint (hint-class file (tag-node field))]
    (if (t/primitives hint) hint "java.lang.Object")))

(defn- deftype-factory-param [file field]
  (case (source-field-class file field)
    "boolean" (t/prim :boolean)
    "char" (t/class-type "java.lang.Character")
    "java.lang.Object" t/unknown
    (t/prim :number)))

(defn- record-fields [file fields]
  (mapv (fn [field]
          (let [boxed ({"long" "java.lang.Long" "double" "java.lang.Double"} (source-field-class file field))]
            [(keyword (:val field)) (when boxed {:t :class :name boxed})]))
        fields))

(defn- record-layout [class-name interfaces fields]
  {:class class-name :fields (into #{} (map first) fields) :interfaces interfaces})

(defn- source-constructors [file operator fields class-name interfaces]
  (let [field-nodes (:children fields)
        params (mapv #(source-field-class file %) field-nodes)]
    (if (= 'defrecord operator)
      (let [layout (record-fields file field-nodes)
            positional {:params params :record-fields layout :record (record-layout class-name interfaces layout)}
            extended (assoc positional :record-extension-index (inc (count params)))]
        [positional
         (assoc extended :params (into params ["java.lang.Object" "java.lang.Object"]))
         (assoc extended :params (into params ["java.lang.Object" "java.lang.Object" "int" "int"]))])
      [{:params params}])))

(defn mutable-field? [field]
  (let [attributes (reduce (fn [attributes node]
                             (case (:op node)
                               :kw (assoc attributes (:val node) true)
                               :map (let [data (parse/node->data node)]
                                      (if (map? data) (merge attributes data) attributes))
                               attributes))
                           {} (reverse (:meta field)))]
    (boolean (or (:unsynchronized-mutable attributes) (:volatile-mutable attributes)))))

(defn- source-instance-fields [file operator fields]
  (into (if (= 'defrecord operator)
          {"__meta" {:class-name "java.lang.Object" :public? true :final? true}
           "__extmap" {:class-name "java.lang.Object" :public? true :final? true}
           "__hash" {:class-name "int" :public? false :final? false}
           "__hasheq" {:class-name "int" :public? false :final? false}}
          {})
        (map (fn [field]
               (let [field-name (name (:val field))
                     public? (not (mutable-field? field))]
                 [(munge field-name) {:class-name (source-field-class file field)
                                      :public? public? :final? public?
                                      :record-key (when (= 'defrecord operator) (keyword field-name))}])))
        (:children fields)))

(defn- positional-factories [file form kind]
  (let [[_ target fields & declarations] (:children form)
        operator (head file form)
        native? (#{'defrecord 'deftype} operator)]
    (when (factory-shape? target fields)
      (for [[prefix arity] (cond-> [["->" (count (:children fields))]] (= :record kind) (conj ["map->" 1]))]
        [(symbol (str (:ns file)) (str prefix (:val target)))
         (cond-> {:file file :pos (:pos target) :factory-arity arity
                  :factory-kind kind :field-nodes (vec (:children fields)) :record-map? (= "map->" prefix)}
           native? (assoc :class-name (source-class-name file target)
                          :class-interfaces (source-class-interfaces file operator declarations)))]))))

(defn definition-initializer [form]
  (last (drop 2 (:children form))))

(defn initialized-var
  "The name initialized by a direct def/defonce, including an explicit nil initializer."
  [file form]
  (let [[_ target] (:children form)]
    (when (and (#{'def 'defonce} (head file form)) (definition-initializer form))
      (var-name file target))))

(defn- function-bodies [parts]
  (let [parts (if (= :sym (:op (first parts))) (rest parts) parts)]
    (if (= :vector (:op (first parts)))
      (rest parts)
      (mapcat (fn [arity]
                (when (= :vector (:op (first (:children arity))))
                  (rest (:children arity))))
              parts))))

(defn- binding-values [node]
  (when (= :vector (:op node))
    (take-nth 2 (rest (:children node)))))

(defn- declaration-forms [file]
  (map (fn [form]
         (loop [form form]
           (if-let [definition (when (= 'clojure.test/with-test (head file form))
                                 (second (:children form)))]
             (recur definition)
             form)))
       (:forms file)))

(defn with-source-class-imports
  "Resolve source class names in type positions without loading generated classes."
  [file {:keys [qualified local interface-names]}]
  (let [local (get local (:ns file))]
    (cond-> file
      (seq qualified) (update :imports #(merge qualified local %))
      (seq local) (assoc :local-source-class-names (set (keys local)))
      (seq interface-names) (assoc ::source-interface-names interface-names))))

(defn- collect-native-class-imports [files initial]
  (reduce (fn [imports [file target fields declarations operator]]
            (if (= 'defprotocol operator)
              (let [class-name (str (munge (namespace-munge (:ns file))) "." (munge (:val target)))]
                (assoc-in imports [:qualified (symbol class-name)] class-name))
              (let [file (if (seq initial) (with-source-class-imports file initial) file)
                    class-name (source-class-name file target)
                    interfaces (source-class-interfaces file operator declarations)]
                (cond-> (-> imports
                            (assoc-in [:qualified (symbol class-name)] class-name)
                            (assoc-in [:interfaces class-name] interfaces)
                            (assoc-in [:protocol-references class-name] (source-class-protocol-references file declarations))
                            (assoc-in [:protocol-methods class-name] (source-class-protocol-methods file declarations))
                            (assoc-in [:constructors class-name] (source-constructors file operator fields class-name interfaces))
                            (assoc-in [:instance-fields class-name] (source-instance-fields file operator fields))
                            (assoc-in [:zero-arg-methods class-name] (source-zero-arg-methods declarations))
                            (assoc-in [:local (:ns file) (:val target)] class-name))
                  (= 'defrecord operator) (update :records (fnil conj #{}) class-name)))))
          initial (for [file files
                   form (declaration-forms file)
                   :let [operator (head file form)
                         [callee target fields & declarations] (:children form)]
                   :when (case operator
                           (defrecord deftype) (factory-shape? target fields)
                           defprotocol (and (= :sym (:op target)) (simple-symbol? (:val target))
                                            (= operator (t/core-name file (:val callee)))
                                            (not (str/ends-with? (str (:file file)) ".cljs")))
                           false)]
               [file target fields declarations operator])))

(defn- interface-method-type [qualified node]
  (if-let [tag (tag-node node)]
    (hint-class {:imports qualified} tag)
    (when-not (some-> (raw-tag-node node) parse/node->data) "java.lang.Object")))

(defn- source-interface-method [qualified class-name form]
  (let [[method parameters & extra] (:children form)
        method-name (when (simple-symbol? (:val method)) (name (:val method)))]
    (when (and (= :list (:op form)) (= :sym (:op method)) method-name (= method-name (munge method-name))
               (= :vector (:op parameters)) (empty? extra)
               (every? #(and (= :sym (:op %)) (simple-symbol? (:val %)) (not= '& (:val %))) (:children parameters)))
      (let [parameters (mapv #(interface-method-type qualified %) (:children parameters))
            result (interface-method-type qualified method)]
        (when (and result (every? #(and % (not= "void" %)) parameters))
          {:name method-name :params parameters :ret result :declaring class-name :lookup-class class-name})))))

(defn- collect-source-interface-declarations [files]
  (reduce (fn [index [file target methods]]
            (let [class-name (source-class-name file target)]
              (-> index
                  (assoc-in [:qualified (symbol class-name)] class-name)
                  (assoc-in [:local (:ns file) (:val target)] class-name)
                  (assoc-in [:interfaces class-name] [])
                  (assoc-in [:constructors class-name] [])
                  (update :interface-names (fnil conj #{}) class-name)
                  (update-in [:interface-declarations class-name] (fnil conj []) methods))))
          {} (for [file files :when (not (str/ends-with? (str (:file file)) ".cljs"))
                   :let [rename (get-in file [:refer-clojure :rename 'definterface])]
                   form (declaration-forms file)
                   :let [[callee target & methods] (:children form)
                         sym (:val callee)]
                   :when (and (= :list (:op form)) (= :sym (:op callee)) (symbol? sym)
                              (or (= "definterface" (name sym)) (= rename sym))
                              (= 'definterface (t/core-name file sym))
                              (= :sym (:op target)) (simple-symbol? (:val target)))]
               [file target methods])))

(defn- collect-source-class-imports [files]
  (let [initial (collect-source-interface-declarations files)
        index (collect-native-class-imports files initial)
        interfaces (into {} (keep (fn [[class-name [forms & duplicates]]]
                                    (when-not (seq duplicates)
                                      (let [methods (mapv (partial source-interface-method (:qualified index) class-name) forms)]
                                        [class-name {:complete? (every? some? methods)
                                                     :methods (group-by :name (keep identity methods))}]))))
                         (:interface-declarations index))]
    (assoc (dissoc index :interface-declarations) :java-interfaces interfaces)))

(defn- grouped-declaration-forms [file]
  (letfn [(forms [form]
            (case (head file form)
              do (mapcat forms (rest (:children form)))
              clojure.test/with-test (forms (second (:children form)))
              [form]))]
    (mapcat forms (:forms file))))

(declare ^:private parameter-bindings)

(defn- load-time-declarations [file form]
  (letfn [(visit [form captured locals wrapped? conditional?]
            (when (= :list (:op form))
              (let [[operator bindings & body] (:children form)
                    h (head file form)]
                (cond
                  (= h 'clojure.test/with-test) (visit bindings captured locals wrapped? conditional?)
                  (= h (t/core-name (assoc file :locals locals) (:val operator)))
                  (case h
                    do (mapcat #(visit % captured locals true conditional?) (rest (:children form)))
                    (if if-not when when-not) (mapcat #(visit % captured locals true true) body)
                    let (when (and (= :vector (:op bindings)) (even? (count (:children bindings))))
                          (let [locals (into locals (mapcat parameter-bindings)
                                             (take-nth 2 (:children bindings)))]
                            (mapcat #(visit % (conj captured bindings) locals true conditional?) body)))
                    (defn defn-) (when wrapped?
                                   [{:kind :function :form form :bindings captured :locals locals
                                     :conditional? conditional?}])
                    defmacro (when-not conditional? [{:kind :macro :form form :locals locals}])
                    nil)))))]
    (visit form [] #{} false false)))

(declare ^:private protocol-methods)

(defn top-level-vars
  "Collect source names introduced by top-level declarations."
  [file]
  (into #{}
        (mapcat (fn [form]
                  (let [[h nm & forms] (:children form)]
                    (when (and (= :list (:op form)) (= :sym (:op h)) (= :sym (:op nm))
                               (.startsWith (name (:val h)) "def")
                               (not= 'defmethod (t/core-name file (:val h))))
                      (cons (:val nm)
                            (when (or (protocol-declaration? (head file form)) (potemkin-interface-macros (head file form)))
                              (keys (protocol-methods file forms))))))))
        (declaration-forms file)))

(defn- index-load-time-declarations [file]
  (cancellation/checkpoint!)
  (let [names (top-level-vars file)
        context (assoc file :defined-symbols names)
        declarations (group-by :kind (mapcat #(load-time-declarations context %)
                                            (declaration-forms file)))]
    (assoc file ::wrapped-functions
           (into {} (map (juxt (comp :pos :form) identity)) (:function declarations))
           ::macro-declarations (:macro declarations)
           ::top-level-vars names)))

(defn- index-source-files [files cache]
  (if cache
    (let [previous @cache
          entries (mapv (fn [file]
                          (let [[input :as saved] (get previous (:file file))]
                            (if (and saved (identical? file input))
                              (do (cancellation/checkpoint!) saved)
                              [file (index-load-time-declarations file)])))
                        files)]
      ;; The index depends on the full parsed file, including its namespace
      ;; resolution context. Deleted files leave this session snapshot.
      (reset! cache (into {} (map (fn [[file :as entry]] [(:file file) entry])) entries))
      (mapv peek entries))
    (mapv index-load-time-declarations files)))

(def ^:private import-vars-heads
  '#{potemkin/import-vars potemkin.namespaces/import-vars})

(def ^:private single-var-imports
  '#{potemkin/import-fn potemkin/import-def potemkin/import-macro
     potemkin.namespaces/import-fn potemkin.namespaces/import-def potemkin.namespaces/import-macro})

(def potemkin-import-macros (into import-vars-heads single-var-imports))

(defn clj-macro-body
  "Select the JVM branch of a literal Macrovich case in a source macro."
  [file body]
  (if (and (= 'net.cgrand.macrovich/case (head file body))
           (not (contains? (:locals file) (:val (first (:children body))))))
    (let [options (rest (:children body))
          pairs (partition 2 options)
          keys (map (comp :val first) pairs)]
      (when (and (even? (count options)) (every? #{:clj :cljs :cljd} keys)
                 (= (count keys) (count (distinct keys))))
        (some (fn [[key branch]] (when (= :clj (:val key)) branch)) pairs)))
    body))

(defn- bulk-import-forwarder [file arity]
  (let [{[ampersand parameter & extra] :children} (:params arity)
        [body & more] (:body arity)
        template (:syntax-template (clj-macro-body file body))
        operator (head file template)
        [_ splice & args] (:children template)
        [forwarded & splice-extra] (:children splice)]
    (when (and (empty? extra) (empty? more)
               (= '& (:val ampersand)) (simple-symbol? (:val parameter))
               (not (#{'& '&env '&form} (:val parameter)))
               (import-vars-heads operator)
               (= :unquote-splicing (:op splice))
               (= :sym (:op forwarded)) (= (:val parameter) (:val forwarded))
               (empty? args) (empty? splice-extra))
      {:head operator})))

(defn- unquoted-import-parameter [node]
  (let [[parameter & extra] (:children node)]
    (when (and (= :unquote (:op node)) (= :sym (:op parameter)) (empty? extra))
      (:val parameter))))

(defn- single-import-branch [sym file {:keys [params body]}]
  (let [parameters (:children params)
        n (count parameters)
        names (mapv :val parameters)
        [body & more] body
        template (:syntax-template (clj-macro-body file body))
        operator (head file template)
        args (rest (:children template))]
    (when (and (#{1 2} n) (empty? more) (empty? (:meta params))
               (every? #(and (= :sym (:op %)) (simple-symbol? (:val %))
                             (not (#{'& '&env '&form} (:val %)))
                             (empty? (:meta %)) (empty? (:directives %))) parameters)
               (= n (count (distinct names)))
               (= names (mapv unquoted-import-parameter (take n args))))
      (let [[target & extra] (drop n args)
            default-target? (and (= n 1) (= :nil (:op target)) (empty? extra))]
        (cond
          (and (single-var-imports operator) (or (nil? target) default-target?)) [n operator]
          (and default-target? (or (= operator sym) (= operator (symbol (name sym)))))
          [n ::append-nil])))))

(defn- import-forwarder [sym file form]
  (let [[first-arity & more :as arities] (:arities (defn-parts form))]
    (or (when (empty? more) (bulk-import-forwarder file first-arity))
        (when (<= 1 (count arities) 2)
          (let [branches (mapv #(single-import-branch sym file %) arities)
                heads (into {} (keep identity) branches)
                resolved (cond-> heads (= ::append-nil (get heads 1)) (assoc 1 (get heads 2)))]
            (when (and (= (count heads) (count arities)) (every? some? (vals resolved)))
              {:arities resolved}))))))

(defn- import-forwarders [definitions]
  (into {}
        (keep (fn [[sym [[_ file form] & more]]]
                (when (empty? more)
                  (when-let [contract (import-forwarder sym file form)] [sym contract]))))
        definitions))

(defn import-forwarder-head [{:keys [head arities]} node]
  (or head (get arities (dec (count (:children node))))))

(defn- import-var-group [prefix node]
  (case (:op node)
    :sym (let [sym (:val node)
               source (if prefix
                        (symbol (str prefix (when-let [n (namespace sym)] (str "." n))) (name sym))
                        sym)]
           [{:source source :node node}])
    (:vector :list)
    (let [[group & members] (:children node)
          name (:val group)]
      (when (simple-symbol? name)
        (mapcat #(import-var-group (if prefix (str prefix "." name) (str name)) %) members)))
    nil))

(defn- import-var-clause [node]
  (let [[group refer members rename options & extra] (:children node)]
    (if (and (#{:vector :list} (:op node)) (= :refer (:val refer)))
      (when (and (simple-symbol? (:val group)) (#{:vector :list} (:op members)) (empty? extra)
                 (or (nil? rename) (and (= :rename (:val rename)) (= :map (:op options)))))
        (let [renames (when options (parse/node->data options))]
          (for [member (:children members)
                :let [original (:val member) target (get renames original original)]
                :when (and (simple-symbol? original) (simple-symbol? target))]
            {:source (symbol (str (:val group)) (name original)) :target target :node member})))
      (import-var-group nil node))))

(defn imported-vars
  "Literal Var references in a Potemkin import. These forms are macro syntax."
  [head node]
  (if (contains? single-var-imports head)
    (let [[_ source target & extra] (:children node)]
      (when (and (= :sym (:op source)) (empty? extra)
                 (or (contains? #{nil :nil} (:op target))
                     (and (= :sym (:op target)) (simple-symbol? (:val target)))))
        [{:source (:val source) :target (:val target) :node source
          :macro? (= "import-macro" (name head))}]))
    (mapcat import-var-clause (rest (:children node)))))

(defn- var-imports [files ns-defs forwarders]
  (into {}
        (for [file files
              form (grouped-declaration-forms file)
              :let [op (head file form)
                    qualified (when op (if (qualified-symbol? op) op
                                           (symbol (str (:ns file)) (name op))))
                    import-head (or (potemkin-import-macros op)
                                    (when-let [forwarder (get forwarders qualified)]
                                      (import-forwarder-head forwarder form)))]
              :when import-head
              {:keys [source target macro?]} (imported-vars import-head form)
              :let [source (resolve-sym file source)
                    local-names (get ns-defs (:ns file))
                    source (if (and (simple-symbol? source) (contains? local-names source))
                             (symbol (str (:ns file)) (name source))
                             source)]
              :when (qualified-symbol? source)
              :let [target (or target (symbol (name source)))]
              :when (not (contains? local-names target))]
          [(symbol (str (:ns file)) (name target)) {:source source :macro? macro?}])))

(defn- import-origin [imports target]
  (loop [sym target seen #{} macro? false]
    (when-not (contains? seen sym)
      (if-let [{source :source imported-macro? :macro?} (get imports sym)]
        (recur source (conj seen sym) (or macro? imported-macro?))
        {:source sym :macro? macro? :aliases seen}))))

(defn- imported-root-overrides [candidates origins]
  (into {}
        (keep (fn [[target {:keys [aliases]}]]
                (let [overrides (apply merge (map #(select-keys (get candidates %) [:root-may-change? :root-rebound?])
                                                  aliases))]
                  (when (seq overrides) [target overrides]))))
        origins))

(defn- expression-children [form operator]
  (let [[_ a & more] (:children form)]
    (case (:op form)
      (:vector :map :set) (:children form)
      :fn-lit [(assoc form :op :list)]
      :list
      (case operator
        (defn defn-) (mapcat :body (:arities (defn-parts form)))
        defmethod (mapcat :body (:arities (defmethod-parts form)))
        (fn fn*) (function-bodies (rest (:children form)))
        (def defonce) (when-let [init (definition-initializer form)] [init])
        (let let* loop loop* binding with-redefs with-open if-let if-some when-let when-some when-first)
        (concat (binding-values a) more)
        (dosync sync io! with-precision) (parse/wrapper-expressions operator (rest (:children form)))
        time (when (and a (empty? more)) [a])
        case (concat [a] (map second (partition 2 more))
                     (when (odd? (count more)) [(last more)]))
        (do if if-not when when-not and or cond condp while try finally throw future lazy-seq lazy-cat locking clojure.test/with-test)
        (rest (:children form))
        catch (drop 3 (:children form))
        nil)
      nil)))

(defn- literal-constant? [node]
  (and (empty? (:directives node)) (not (tag-node node))
       (case (:op node)
         (:kw :str :num :bool :char :uuid :nil) true
         (:map :vector :set) (every? literal-constant? (:children node))
         false)))

(defn- literal-collection? [node]
  (if-let [quoted (parse/quoted-node node)]
    (when (and (#{:map :vector :list} (:op quoted))
               (empty? (:directives node)) (not (tag-node node)))
      (let [forms (vec (take 257 (tree-seq :children :children quoted)))]
        (and (<= (count forms) 256)
             (every? #(and (#{:map :vector :list :set :sym :kw :str :num :bool :char :nil} (:op %))
                           (empty? (:directives %)) (not (tag-node %)))
                     forms))))
    (and (#{:map :vector :set} (:op node)) (literal-constant? node))))

(def ^:private literal-collection-constructors
  '#{clojure.core/vector clojure.core/list clojure.core/array-map clojure.core/hash-map clojure.core/hash-set})

(def ^:private core-roots-used-by-inference
  '#{clojure.core/memfn clojure.core/trampoline clojure.core/fn? clojure.core/constantly
     clojure.core/any? clojure.core/nil? clojure.core/some?
     clojure.core/true? clojure.core/false? clojure.core/ident?
     clojure.core/uuid? clojure.core/uri?
     clojure.core/associative? clojure.core/indexed? clojure.core/sorted? clojure.core/chunked-seq?
     clojure.core/seqable? clojure.core/counted?
     clojure.core/simple-ident? clojure.core/simple-keyword? clojure.core/simple-symbol?
     clojure.core/qualified-ident? clojure.core/qualified-keyword? clojure.core/qualified-symbol?
     clojure.spec.alpha/with-gen clojure.spec.alpha/with-gen*
     clojure.spec.alpha/valid? clojure.spec.alpha/invalid? clojure.spec.alpha/conform
     clojure.spec.alpha/conform* clojure.spec.alpha/specize
     clojure.spec.alpha/spec clojure.spec.alpha/nonconforming clojure.spec.alpha/nilable clojure.spec.alpha/and
     clojure.spec.alpha/or clojure.spec.alpha/tuple clojure.spec.alpha/keys clojure.spec.alpha/coll-of
     clojure.spec.alpha/map-of clojure.spec.alpha/merge
     clojure.spec.alpha/int-in clojure.spec.alpha/int-in-range?
     clojure.core/bounded-count clojure.core/distinct? clojure.core/list? clojure.core/sequential?
     clojure.core/atom clojure.core/swap! clojure.core/fnil clojure.core/apply clojure.core/reverse clojure.core/memoize clojure.core/some clojure.core/partial clojure.core/instance?
     clojure.core/map? clojure.core/vector? clojure.core/set? clojure.core/seq? clojure.core/coll? clojure.core/map-entry? clojure.core/ifn?
     clojure.core/string? clojure.core/keyword? clojure.core/symbol? clojure.core/boolean?
     clojure.core/not clojure.core/boolean clojure.core/class clojure.core/type clojure.core/when
     clojure.core/get-in clojure.core/assoc!
     clojure.core/zero? clojure.core/pos? clojure.core/neg? clojure.core/number? clojure.core/integer?
     clojure.core/int? clojure.core/pos-int? clojure.core/neg-int? clojure.core/nat-int?
     clojure.core/even? clojure.core/odd? clojure.core/decimal? clojure.core/ratio? clojure.core/rational?
     clojure.core/NaN? clojure.core/infinite? clojure.core/bigint clojure.core/biginteger
     clojure.core/float? clojure.core/double? clojure.core/float clojure.core/double
     clojure.core/+ clojure.core/- clojure.core/* clojure.core/inc clojure.core/dec
     clojure.core/+' clojure.core/-' clojure.core/*' clojure.core/inc' clojure.core/dec'
     clojure.core// clojure.core/num clojure.core/rationalize clojure.core/numerator clojure.core/denominator
     clojure.core/subvec clojure.core/quot clojure.core/rem clojure.core/mod
     clojure.core/min clojure.core/max clojure.core/abs
     clojure.core/byte clojure.core/short clojure.core/int clojure.core/long
     clojure.core/unchecked-inc-int clojure.core/unchecked-dec-int clojure.core/unchecked-negate-int
     clojure.core/unchecked-add-int clojure.core/unchecked-subtract-int clojure.core/unchecked-multiply-int
     clojure.core/unchecked-divide-int clojure.core/unchecked-remainder-int clojure.core/unchecked-byte
     clojure.core/unchecked-short clojure.core/unchecked-int clojure.core/unchecked-long
     clojure.core/char clojure.core/unchecked-char clojure.core/unchecked-float clojure.core/unchecked-double
     clojure.core/unchecked-inc clojure.core/unchecked-dec clojure.core/unchecked-negate
     clojure.core/unchecked-add clojure.core/unchecked-subtract clojure.core/unchecked-multiply
     clojure.core/< clojure.core/<= clojure.core/> clojure.core/>= clojure.core/== clojure.core/not=
     clojure.core/bit-and clojure.core/bit-or clojure.core/bit-xor clojure.core/bit-and-not clojure.core/bit-not
     clojure.core/bit-clear clojure.core/bit-set clojure.core/bit-flip clojure.core/bit-test
     clojure.core/bit-shift-left clojure.core/bit-shift-right clojure.core/unsigned-bit-shift-right})

(defn- literal-collection-constructor [file node]
  (when (and (= :list (:op node)) (empty? (:directives node)) (not (tag-node node)))
    (let [[operator & arguments] (:children node)
          core-name (when (= :sym (:op operator))
                      (t/core-name (assoc file :defined-symbols (::top-level-vars file)) (:val operator)))
          constructor (when core-name (symbol "clojure.core" (name core-name)))]
      (when (and (literal-collection-constructors constructor)
                 (or (not (#{'array-map 'hash-map} core-name)) (even? (count arguments)))
                 (every? #(or (literal-constant? %)
                              (and (empty? (:directives %)) (not (tag-node %)) (parse/quoted-symbol %)))
                         arguments))
        constructor))))

(defn- finite-set-member [quoted? member]
  (when (and (empty? (:directives member)) (not (tag-node member)))
    (case (:op member)
      (:kw :str :bool :char) (t/lit (:val member))
      :nil t/nil-t
      (when-let [sym (if quoted?
                       (when (= :sym (:op member)) (:val member))
                       (parse/quoted-symbol member))]
        (when-not (re-matches #"%(?:&|[0-9]+)?" (name sym))
          (t/lit sym))))))

(defn- finite-set-items [quoted? children]
  (when (<= (count children) 64)
    ;; Numeric equality may accept different runtime representations of a member.
    (let [members (mapv (partial finite-set-member quoted?) children)]
      (when (every? some? members) members))))

(defn- finite-set-members [node]
  (let [quoted (parse/quoted-node node)
        set-node (or quoted node)
        children (:children set-node)]
    (when (and (= :set (:op set-node))
               (empty? (:directives node)) (not (tag-node node))
               (empty? (:directives set-node)) (not (tag-node set-node)))
      (finite-set-items (some? quoted) children))))

(defn- scalar-literal-initializer [node]
  (when (and (empty? (:directives node)) (not (tag-node node)))
    (let [value (:val node)]
      (case (:op node)
        (:kw :str :num :bool) {:type (t/lit value) :class (.getName ^Class (class value))}
        :char {:type (t/class-type "java.lang.Character") :class "java.lang.Character"}
        :uuid {:type (t/prim :uuid) :class "java.util.UUID"}
        :nil {:type t/nil-t}
        nil))))

(defn- literal-root-overrides [file operator target]
  (case operator
    with-redefs (when (= :vector (:op target))
                  (mapcat #(referenced-var-names file (first %)) (partition 2 (:children target))))
    with-redefs-fn (when (= :map (:op target))
                     (mapcat #(literal-var-names file (first %)) (partition 2 (:children target))))
    nil))

(defn- combinator-initializer [file node]
  (when (and (= :list (:op node)) (<= 2 (count (:children node)))
             (empty? (:directives node)) (not (tag-node node)))
    (let [[head callback & args] (:children node)
          op (when (= :sym (:op head))
               (t/core-name (assoc file :defined-symbols (::top-level-vars file)) (:val head)))
          nested (when (and (= 'memoize op) (= :list (:op callback))
                            (#{'fnil 'partial 'comp 'complement 'every-pred 'some-fn}
                             (some->> (get-in callback [:children 0 :val])
                                      (t/core-name (assoc file :defined-symbols (::top-level-vars file))))))
                   (combinator-initializer file callback))]
      ;; Resolve callbacks against the complete namespace index at use time.
      (when (and (case op
                   memoize (and (empty? args)
                                (or nested (#{:sym :kw :fn-lit} (:op callback))
                                    (and (= :list (:op callback))
                                         (#{'fn 'fn* 'clojure.core/fn} (get-in callback [:children 0 :val])))))
                   complement (and (empty? args) (#{:sym :kw} (:op callback)))
                   (comp every-pred some-fn) (and (or (not= op 'comp) (seq args))
                                                 (every? #(#{:sym :kw} (:op %)) (rest (:children node))))
                   partial (and (seq args) (#{:sym :kw} (:op callback))
                                (or (every? literal-constant? args)
                                    (and (= :sym (:op callback)) (= 1 (count args))
                                         (= 'clojure.spec.alpha/valid? (resolve-sym file (:val callback))))))
                   fnil (and (= :sym (:op callback)) (<= 1 (count args) 3)
                             (every? #(or (literal-constant? %)
                                          (and (= :sym (:op %)) (qualified-symbol? (:val %))
                                               (#{"MIN_VALUE" "MAX_VALUE"} (name (:val %))))) args))
                   false)
                 (every? #(and (empty? (:directives %)) (not (tag-node %))) (:children node)))
        (cond-> {:file file :node node :operator (symbol "clojure.core" (name op))}
          nested (assoc :nested nested))))))

(defn- scalar-conversion-initializer [file initializer]
  (when (and (= :list (:op initializer))
             (empty? (:directives initializer)) (not (tag-node initializer)))
    (let [[head & args] (:children initializer)
          op (t/core-name (assoc file :defined-symbols (::top-level-vars file)) (:val head))]
      (when (if (= 'str op)
              ;; Reuse the normal bounded str inference for simple fragments.
              ;; Avoid following arbitrary calls from a Var initializer.
              (and (<= (count args) 64)
                   (every? #(and (#{:str :sym :kw :bool :nil :num} (:op %))
                                 (empty? (:directives %)) (not (tag-node %)))
                           (:children initializer)))
              (and (= 1 (count args))
                   (#{'boolean 'byte 'short 'int 'long 'double 'float 'char 'bigint 'biginteger 'bigdec} op)))
        {:node initializer :file file}))))

(defn- constant-initializer [file target initializer conversion]
  (let [flag (some (fn [metadata]
                     (if (and (= :kw (:op metadata)) (= :const (:val metadata)))
                       {:val true}
                       (attr-get metadata :const)))
                   (:meta target))]
    (when (true? (:val flag))
      (if (literal-constant? initializer)
        (or (scalar-literal-initializer initializer)
            {:node initializer :file file :literal? true
             :class (case (:op initializer)
                      :map "java.util.Map"
                      :vector "java.util.List"
                      :set "java.util.Set")})
        conversion))))

(defn- record-var-visibility [by-name file operator form capture-references?]
  (let [[_ target & more] (:children form)
        targets (if (= 'declare operator) (rest (:children form)) [target])
        [attr final-attr] (when (#{'defn 'defn- 'defmulti} operator) (function-attributes more))]
    (reduce (fn [entries target]
              (if-let [name (var-name file target)]
                (let [private? (private-definition? target attr final-attr (= 'defn- operator))
                      site (when (or private? capture-references?) {:file (:file file) :pos (:pos target)})]
                  (cond-> (if private?
                            (assoc-in entries [name :private-declaration] site)
                            (cond-> entries
                              (get-in entries [name :private-declaration]) (update name dissoc :private-declaration)))
                    (or (attr-get attr :dynamic) (attr-get final-attr :dynamic))
                    (assoc-in [name :dynamic?] true)
                    (and capture-references? (:pos target))
                    (update-in [name ::reference-declarations] (fnil conj []) site)))
                entries))
            by-name targets)))

(defn- var-declarations [files macros capture-references?]
  (letfn [(collect [by-name file form at-load?]
            (let [[head-node target] (:children form)
                  operator (when-not (and (pos? (count macros)) (contains? macros (var-name file head-node)))
                             (let [core-name (when (seq (get-in file [:refer-clojure :rename]))
                                               (t/core-name (assoc file :defined-symbols (::top-level-vars file))
                                                            (:val head-node)))]
                               (if (#{'with-redefs 'with-redefs-fn 'alter-var-root} core-name)
                                 core-name
                                 (head file form))))
                  factories (when-let [kind (when at-load? (factory-kind operator))]
                              (positional-factories file form kind))
                  data? (or (= 'def operator)
                            (and (#{'defonce 'declare} operator)
                                 (or at-load? (namespace (:val head-node)))))
                  wrapped-function (get (::wrapped-functions file) (:pos form))
                  conditional-function? (:conditional? wrapped-function)
                  function-init? (and (#{'defn 'defn-} operator) (not conditional-function?)
                                      (or at-load? wrapped-function))
                  multimethod-init? (and at-load? (= 'defmulti operator))
                  name (when (or data? function-init? multimethod-init? conditional-function? factories)
                         (var-name file target))
                  names (cond
                          (seq factories) (map first factories)
                          (and data? (= 'declare operator)) (keep #(var-name file %) (rest (:children form)))
                          (and name (or data? function-init? multimethod-init? conditional-function?)) [name])
                  data-initializer (when (and at-load? (#{'def 'defonce} operator))
                                     (initialized-var file form))
                  value (when (#{'def 'defonce} operator) (definition-initializer form))
                  later-writes (cond
                                 (= 'alter-var-root operator) (literal-var-names file target)
                                 (and (= 'def operator) value (not at-load?) name) [name])
                  init? (or function-init? multimethod-init? (seq factories) data-initializer)
                  hinted-function (when data-initializer (hinted-var-function file target))
                  hint (when (and data-initializer (not hinted-function)) (hint-type file target))
                  nondynamic-root? (and data-initializer (not (dynamic-var? target)))
                  combinator-root (when nondynamic-root? (combinator-initializer file value))
                  conversion (when nondynamic-root? (scalar-conversion-initializer file value))
                  constant (when data-initializer (constant-initializer file target value conversion))
                  literal-root (when (and nondynamic-root? (not constant))
                                 (:type (scalar-literal-initializer value)))
                  collection-initializer (when (and nondynamic-root? (not constant))
                                           (let [constructor (literal-collection-constructor file value)]
                                             (when (or constructor (literal-collection? value))
                                               {:file file :node value :literal? true :constructor constructor})))
                  set-root (when nondynamic-root?
                             (or (finite-set-members value)
                                 (when (= 'clojure.core/hash-set (:constructor collection-initializer))
                                   (finite-set-items false (rest (:children value))))))
                  initializer-head (when nondynamic-root? (head file value))
                  memfn-initializer? (and (= 'memfn initializer-head)
                                          (empty? (:directives value)) (not (tag-node value))
                                          (parse/valid-memfn? value))
                  regex-initializer? (and data-initializer
                                          (or (= :regex (:op value)) (= 're-pattern initializer-head)
                                              (and (= "compile" (some-> initializer-head clojure.core/name))
                                                   (when-let [owner (some-> initializer-head namespace symbol)]
                                                     (= "java.util.regex.Pattern" (t/resolve-class (:imports file) owner)))))
                                          (not (dynamic-var? target)) (empty? (:directives value))
                                          (not (tag-node value)))
                  initializer (when init?
                                (cond-> {:file (:file file) :pos (:pos form)}
                                  (and at-load? (or data-initializer function-init?))
                                  (assoc :binding-target-pos (:pos target))
                                  hinted-function (assoc :hinted-function hinted-function)
                                  hint (assoc :hint {:type hint :class (hint-class file (tag-node target))})
                                  (and nondynamic-root? (= :class (:t hint)) (#{:list :sym} (:op value))
                                       (empty? (:directives value)) (not (raw-tag-node value)))
                                  (assoc-in [:hint :java-initializer] {:node value :file file})
                                  constant (assoc :constant constant)
                                  combinator-root (assoc :combinator-initializer combinator-root)
                                  literal-root (assoc :literal-root literal-root)
                                  collection-initializer (assoc :collection-initializer collection-initializer)
                                  set-root (assoc :set-root set-root)
                                  (and conversion (not constant)) (assoc :conversion-initializer conversion)
                                  memfn-initializer? (assoc :memfn-initializer {:node value :file file})
                                  regex-initializer? (assoc :regex-initializer {:node value :file file})))
                  by-name (if (or (= '.setDynamic (:val head-node))
                                  (and (= '. (:val head-node))
                                       (= 'setDynamic (:val (nth (:children form) 2 nil)))))
                            (reduce #(assoc-in %1 [%2 :dynamic?] true) by-name (literal-var-names file target))
                            by-name)
                  by-name (reduce #(assoc-in %1 [%2 :root-may-change?] true) by-name later-writes)
                  by-name (reduce #(assoc-in %1 [%2 :root-rebound?] true) by-name
                                  (literal-root-overrides file operator target))
                  by-name (reduce (fn [acc sym]
                                    (cond-> acc
                                      data? (assoc-in [sym :tracks-root?] true)
                                      (and (= sym name) (dynamic-var? target)) (assoc-in [sym :dynamic?] true)
                                      conditional-function? (update sym merge {:tracks-root? true :conditional-function? true})
                                      init? (update-in [sym :initializers] (fnil conj [])
                                                       initializer)))
                                  by-name names)
                  by-name (cond-> by-name
                            (and (or at-load? function-init?) (#{'def 'defonce 'declare 'defn 'defn- 'defmulti} operator))
                            (record-var-visibility file operator form capture-references?))]
              (reduce (fn [acc child]
                        (collect acc file child
                                 (and at-load?
                                      (or (#{'do 'time} operator)
                                          (and (= 'clojure.test/with-test operator)
                                               (identical? child target))))))
                      by-name (expression-children form operator))))]
    (reduce (fn [acc file] (reduce #(collect %1 file %2 true) acc (:forms file))) {} files)))

(defn- known-var-declaration? [[sym entry]]
  (or (:tracks-root? entry) (seq (:initializers entry))
      (and (:root-may-change? entry) (contains? core/table sym))
      (and (or (literal-collection-constructors sym) (core-roots-used-by-inference sym)
               ('#{malli.util/dissoc malli.util/select-keys} sym)
               (sequence-shape-vars sym) (empty-test-vars sym))
           (or (:root-may-change? entry) (:root-rebound? entry)))))

(defn unique-var-initializer [env sym]
  (let [initializers (:initializers (get (:var-declarations env) sym))]
    (when (= 1 (count initializers)) (first initializers))))

(defn stable-var-initializer
  "The sole source initializer if neither the root nor its constructor has visible overrides."
  [env sym]
  (let [{:keys [dynamic? root-may-change? root-rebound?]} (get (:var-declarations env) sym)
        initializer (unique-var-initializer env sym)
        constructor (get-in initializer [:collection-initializer :constructor])
        constructor-root (get (:var-declarations env) constructor)]
    (when-not (or dynamic? root-may-change? root-rebound?
                  (:root-may-change? constructor-root) (:root-rebound? constructor-root)
                  (= :extern (get-in env [:vars constructor :source])))
      initializer)))

(defn- stable-set-root [env file node]
  (let [sym (:val node)]
    (when (and (= :sym (:op node)) (not (contains? (:locals file) sym))
               (empty? (:directives node)) (not (tag-node node)))
      (let [resolved (resolve-sym file sym)
            sym (if (qualified-symbol? resolved) resolved (var-name file node))]
        (:set-root (stable-var-initializer env sym))))))

(defn finite-set-member-types
  "Types of the members of a small literal set or the stable Var holding it."
  [env file node]
  (or (finite-set-members node) (stable-set-root env file node)))

(defn- namespace-vars-from-declarations [files macros candidates]
  (let [declarations (into {} (filter known-var-declaration?) candidates)
        top-level (reduce (fn [acc file]
                            (update acc (:ns file) (fnil into #{})
                                    (or (::top-level-vars file) (top-level-vars file))))
                          {} files)]
    {:var-declarations declarations
     :ns-defs (reduce (fn [acc sym]
                       (update acc (symbol (namespace sym)) (fnil conj #{}) (symbol (name sym))))
                     top-level (concat (keys declarations) macros))}))

(defn namespace-vars
  "Known names and Var initialization sites. Defs inside opaque macro bodies are excluded."
  [files macros]
  (namespace-vars-from-declarations files macros (var-declarations files macros false)))

(defn type-ctx [file fail]
  (assoc (select-keys file [:ns :aliases :refers :imports :refer-clojure :defined-symbols
                           :local-source-class-names :brands :validated-specs :literal-var-values])
         :fail fail))

(defn- map-pattern-keys
  "Map destructuring keys paired with requiredness and their binding nodes."
  [pattern]
  (let [pairs (partition 2 (:children pattern))
        ;; with :missing the function handles absent keys itself, so callers may omit them
        missing? (some (fn [[k _]] (= :missing (:val k))) pairs)]
    (for [[k v] pairs
          :when (and (= :kw (:op k)) (#{"keys" "keys!"} (name (:val k))) (= :vector (:op v)))
          s (:children v) :when (#{:sym :kw} (:op s))
          :let [nsp (or (namespace (:val k)) (namespace (:val s)))]]
      [(keyword nsp (name (:val s))) (and (= "keys!" (name (:val k))) (not missing?)) s])))

(defn function-conditions
  "Split conditions from the executable body, using the same source precedence as fn."
  [params body]
  (let [leading-map? (and (= :map (:op (first body))) (next body))
        entries (if leading-map? (take 1 body) (filter #(= :map (:op %)) (:meta params)))
        pre (some #(attr-get % :pre) entries)]
    {:forms (if leading-map? (next body) body)
     :pre pre
     :tests (when (#{:vector :list} (:op pre)) (:children pre))
     :post (some #(attr-get % :post) entries)}))

(def ^:private pre-preds
  '{string? :string number? :number keyword? :keyword boolean? :boolean
    map? :map vector? :vector uuid? :uuid})

(defn- precondition-predicate-type [head]
  (case head
    (some? nil? int? integer? decimal? ratio? rational? bytes? char? class?) (t/builtin-predicate-type head)
    (or (t/fixed-integer-predicate-range head)
        (t/qualification-target head)
        (when-let [primitive (pre-preds head)] (t/prim primitive)))))

(defn- precondition-head [file test]
  (let [operator (first (:children test))
        sym (:val operator)]
    (when (and (= :list (:op test)) (= :sym (:op operator))
               (empty? (:directives test)) (empty? (:directives operator))
               (not (contains? (:locals file) sym))
               (not (contains? (:defined-symbols file) sym)))
      (or (t/core-name file sym) (let [resolved (resolve-sym file sym)]
                                  (when (namespace resolved) resolved))))))

(defn parameter-bindings
  "Local names introduced by a binding pattern."
  [pattern]
  (case (:op pattern)
    :sym (when (not= '& (:val pattern)) [(:val pattern)])
    :vector (mapcat parameter-bindings (:children pattern))
    :map (mapcat (fn [[k v]]
                   (case (when (= :kw (:op k)) (name (:val k)))
                     "or" nil
                     ("as" "select" "excess" "all" "missing") (parameter-bindings v)
                     "req!" (mapcat (comp parameter-bindings first) (partition 2 (:children v)))
                     ("keys" "strs" "syms" "keys!" "strs!" "syms!")
                     (for [{:keys [op val]} (take-while #(not= '& (:val %)) (:children v)) :when (#{:sym :kw} op)]
                       (symbol (name val)))
                     (parameter-bindings k)))
                 (partition 2 (:children pattern)))
    nil))

(defn- precondition-class [file node]
  (let [sym (:val node)]
    (when (and (= :sym (:op node))
               (not (contains? (:locals file) sym))
               (not (contains? (:defined-symbols file) sym))
               (not (contains? (:refers file) sym)))
      (when-let [name (t/resolve-class (:imports file) sym)]
        (when-let [^Class class (t/load-class name)]
          (when-not (.isPrimitive class)
            (let [ty (t/class-type name)]
              (cond
                (= :any (:t ty)) t/some-t
                (#{:int :double} (:name ty)) nil
                :else ty))))))))

(declare condition-facts)

(defn- disjunction-fact [facts-of test args]
  (let [branches (mapv facts-of args)]
    (when (and (seq branches) (every? #(= 1 (bounded-count 2 %)) branches))
      (let [facts (mapv first branches)
            [param _ _ key] (first facts)]
        (when (every? (fn [[p type _ k]] (and type (= p param) (= k key))) facts)
          [(cond-> [param (apply t/union (map second facts)) test] key (conj key))])))))

(defn- negated-nil-test [file predicate]
  (let [[_ arg & more] (:children predicate)]
    (when (and arg (empty? more))
      (case (precondition-head file predicate)
        nil? [arg t/some-t]
        some? [arg t/nil-t]
        nil))))

(defn predicate-combination-test
  "Expands the truth test of a direct predicate combinator call on one argument."
  [head-of test]
  (let [[combination subject & more] (:children test)]
    (when (and (= :list (:op test) (:op combination)) subject (empty? more)
               (empty? (:directives test)) (not (tag-node test)))
      (let [predicates (rest (:children combination))
            logical (case (head-of combination)
                      some-fn 'clojure.core/or
                      every-pred 'clojure.core/and
                      nil)]
        (when (and logical (seq predicates)
                   (every? #(and (= :sym (:op %)) (empty? (:directives %)) (not (tag-node %))) predicates))
          (assoc test :children
                 (into [{:op :sym :val logical :pos (:pos combination)}]
                       (map #(assoc test :children [% subject]) predicates))))))))

(defn- set-precondition-fact [env file head test]
  (when (and (= :list (:op test)) (empty? (:directives test)) (not (tag-node test)))
    (let [[operator a b & more] (:children test)
          membership? (= 'contains? head)
          subject (if membership? b a)
          set-node (if membership? a operator)]
      (when (and (= :sym (:op subject)) (empty? (:directives subject)) (not (tag-node subject))
                 (if membership? (empty? more) (nil? b)))
        (when-let [members (finite-set-member-types env file set-node)]
          (let [accepted (if membership? members
                             (remove #(or (= t/nil-t %) (= (t/lit false) %)) members))]
            [[(:val subject) (apply t/union accepted) test]]))))))

(defn- condition-facts [env file test]
  (let [head (precondition-head file test)
        args (rest (:children test))
        [a b form & more] args
        type (when (nil? b) (precondition-predicate-type head))
        class (when (and (= 'instance? head) b (nil? form)) (precondition-class file a))]
    (cond
      (= 'and head) (mapcat #(condition-facts env file %) args)
      (= 'or head) (disjunction-fact (partial condition-facts env file) test args)
      (and (= 'not head) a (nil? b))
      (when-let [[arg type] (negated-nil-test file a)]
        (when (= :sym (:op arg)) [[(:val arg) type test]]))
      (and type (= :sym (:op a))) [[(:val a) type test]]
      (and class (= :sym (:op b))) [[(:val b) class test]]
      (and (= 'clojure.spec.alpha/valid? head) (= :kw (:op a)) (= :sym (:op b)) (empty? more))
      [[(:val b) (t/runtime-spec-type env (:val a)) test]]
      :else
      (or (set-precondition-fact env file head test)
          (when (and (= :sym (:op a)) (nil? b))
            (when-let [expanded (predicate-combination-test (partial precondition-head file) test)]
              (condition-facts env file expanded)))))))

(defn- plain-precondition-node? [node]
  (and (empty? (:directives node)) (not (tag-node node))))

(defn- literal-precondition-key [node]
  (when (plain-precondition-node? node)
    (case (:op node)
      (:kw :str :bool :nil) [(:val node)]
      :num (when (integer? (:val node)) [(:val node)])
      (:quote :list) (some-> (parse/quoted-symbol node) vector)
      nil)))

(defn- precondition-projection [file expression]
  (when (plain-precondition-node? expression)
    (case (:op expression)
      :sym [(:val expression) []]
      :list
      (let [[head source key & extra] (:children expression)
            op (precondition-head file expression)
            key-nodes (cond
                        (and (= :kw (:op head)) (nil? key)) [head]
                        (seq extra) nil
                        (= 'get op) [key]
                        (and (= 'get-in op) (= :vector (:op key)) (plain-precondition-node? key))
                        (:children key))
            keys (mapv literal-precondition-key key-nodes)]
        (when (and (seq keys) (every? some? keys))
          (when-let [[param path] (precondition-projection file source)]
            [param (into path (map first) keys)])))
      nil)))

(defn- precondition-key-facts [env file test]
  (let [[argument key & more :as args] (rest (:children test))
        head (precondition-head file test)]
    (case head
      and (mapcat #(precondition-key-facts env file %) args)
      or (disjunction-fact (partial precondition-key-facts env file) test args)
      nil (when-let [expanded (predicate-combination-test (partial precondition-head file) test)]
            (precondition-key-facts env file expanded))
      contains? (when (empty? more)
                  (when-let [[key] (literal-precondition-key key)]
                    (when-let [[param path] (precondition-projection file argument)]
                      [[param nil test (conj path key)]])))
      (let [[expression field-type]
            (cond
              (and (= 'not head) (nil? key)) (negated-nil-test file argument)
              (and (= 'clojure.spec.alpha/valid? head) (= :kw (:op argument)) key (empty? more))
              [key (t/runtime-spec-type env (:val argument))]
              (nil? key) [argument (precondition-predicate-type head)])]
        (when (and field-type (not (#{:unknown :any} (:t (t/resolve-t env field-type)))))
          (when-let [[param path] (precondition-projection file expression)]
            (when (seq path)
              [[param field-type test path]])))))))

(defn- precondition-count-term [file node]
  (when (plain-precondition-node? node)
    (let [[_ subject & extra] (:children node)]
      (cond
        (and (= :num (:op node)) (integer? (:val node))) (:val node)
        (and (= 'count (precondition-head file node)) (= :sym (:op subject))
             (empty? extra) (plain-precondition-node? subject))
        (list 'count (:val subject))))))

(defn- sized-value-facts [file value-types test]
  (let [head (precondition-head file test)
        args (rest (:children test))]
    (cond
      (= 'and head) (mapcat #(sized-value-facts file value-types %) args)
      (#{'= '< '<= '> '>= 'zero? 'pos? 'neg?} head)
      (let [terms (mapv #(precondition-count-term file %) args)
            subject (some #(when (seq? %) (second %)) terms)
            base (get value-types subject)]
        (when (and base (every? some? terms))
          (when-let [type (t/refine-count-predicate {} base (list 'fn [subject] (cons head terms)))]
            [[subject type test]]))))))

(defn pre-facts
  "Facts about parameter bindings with their source conditions from supported :pre forms."
  [env file params body]
  (when-let [tests (seq (:tests (function-conditions params body)))]
    (let [bindings (frequencies (parameter-bindings params))
          file (update file :locals #(into (set %) (keys bindings)))
          facts (mapcat #(concat (condition-facts env file %) (precondition-key-facts env file %)) tests)
          value-types (into {} (keep (fn [[param type _ path]]
                                       (when (and (nil? path) (= :prim (:t type))
                                                  (#{:vector :string} (:name type)))
                                         [param type])))
                            facts)
          sizes (when (seq value-types) (mapcat #(sized-value-facts file value-types %) tests))]
      (filter #(= 1 (get bindings (first %)))
              (concat facts sizes)))))

(defn malformed-precondition? [pre]
  (#{:bool :char :kw :num :regex :sym} (:op pre)))

(defn unchecked-preconditions
  "Find conditions whose truth cannot be represented by the extracted facts."
  [env file params pre tests facts]
  (let [file (update file :locals #(into (set %) (parameter-bindings params)))
        checked? (fn [[_ type _ path]]
                   (or (and path (nil? type))
                       (and type (not-any? #(or (#{:unknown :any} (:t %))
                                                (::t/unchecked-contract (meta %))
                                                (::t/sampled-spec (meta %)))
                                           (t/members env type)))))
        known-tests (comp (filter checked?) (map #(nth % 2)))]
    (letfn [(missing [known test]
              (let [head (precondition-head file test)
                    args (next (:children test))]
                (cond
                  (= 'and head) (mapcat (partial missing known) args)
                  (and (= 'or head) (contains? known test))
                  (mapcat (fn [branch]
                            (missing (into known known-tests (concat (condition-facts env file branch)
                                                                     (precondition-key-facts env file branch)))
                                     branch)) args)
                  (or (contains? known test) (and (= :bool (:op test)) (= true (:val test)))) []
                  :else [test])))]
      (if (and pre (not (or (#{:nil :vector :list} (:op pre)) (malformed-precondition? pre))))
        [pre]
        (mapcat (partial missing (into #{} known-tests facts)) tests)))))

(defn- precondition-domain [ty]
  (case (:t ty)
    :nil :nil
    :lit (recur (t/lit-prim (:val ty)))
    :prim (case (:name ty)
            (:int :double :number) :number
            (:string :keyword :symbol :boolean :uuid :inst) (:name ty)
            nil)
    :class (when-let [^Class cls (t/load-class (:name ty))]
             (when (.isAssignableFrom Number cls) :number))
    nil))

(defn- incompatible-preconditions? [env left right]
  (every? true?
          (for [left (t/members env left)
                right (t/members env right)]
            (cond
              (= :nil (:t left)) (not (t/may-be-nil-leaf? right))
              (= :nil (:t right)) (not (t/may-be-nil-leaf? left))
              (= :lit (:t left) (:t right)) (not= (:val left) (:val right))
              (and (:int-range left) (:int-range right))
              (= t/never (t/intersect-int-ranges [(:int-range left) (:int-range right)]))
              :else (let [a (precondition-domain left) b (precondition-domain right)
                          left-qualified (t/name-qualification left)
                          right-qualified (t/name-qualification right)]
                      (boolean (and a b (or (not= a b)
                                            (and (#{:keyword :symbol} a)
                                                 (some? left-qualified) (some? right-qualified)
                                                 (not= left-qualified right-qualified))))))))))

(defn precondition-conflict?
  "True when a known input type and an assertion fact have no possible common value."
  [env declared fact]
  (and declared fact (not= t/never declared)
       (incompatible-preconditions? (assoc env :strict-nil true) declared fact)))

(defn- intersect-precondition [env previous type]
  (cond
    ;; any? permits every input, even though ordinary subtyping treats it as a bypass.
    (some #(= :any (:t %)) (t/members env type)) previous
    (t/sub? env type previous) type

    (and (:int-range previous) (:int-range type))
    (t/intersect-int-ranges [(:int-range previous) (:int-range type)])

    (and (length/constrained? previous) (length/constrained? type)
         (= (dissoc previous :min-count :max-count) (dissoc type :min-count :max-count)))
    (let [[lower upper] (length/intersect [(length/bounds previous) (length/bounds type)])]
      (if (and upper (> lower upper)) t/never (length/with-bounds previous lower upper)))

    (or (= :union (:t previous)) (= :union (:t type)))
    (let [[alternatives other] (if (= :union (:t previous))
                                 [(:types previous) type]
                                 [(:types type) previous])
          possible (apply t/union (remove #(incompatible-preconditions? env % other) alternatives))]
      (if (t/sub? env possible previous) possible previous))

    (incompatible-preconditions? env previous type) t/never
    :else previous))

(defn- combine-preconditions [env previous type test subject conflict!]
  (let [combined (cond
                   (nil? previous) type
                   (= t/never previous) previous
                   :else (intersect-precondition env previous type))]
    (when (and previous (= t/never combined) (not= t/never previous))
      (conflict! test subject previous type))
    combined))

(defn- pre-types [env params facts conflict!]
  (when-let [conditions (seq facts)]
    (let [{:keys [fixed rest]} (split-params params)
          patterns (cond-> fixed (= :map (:op rest)) (conj rest))
          bindings (into #{}
                         (mapcat (fn [pattern]
                                   (case (:op pattern)
                                     :sym [(:val pattern)]
                                     :map (map (comp symbol name first) (map-pattern-keys pattern))
                                     nil)))
                         patterns)]
      (reduce (fn [facts [param type test]]
                (update facts param #(combine-preconditions env % type test param conflict!)))
              {} (filter (fn [[param type _ key]] (and type (nil? key) (bindings param))) conditions)))))

(defn- inferred-pattern-key-type [env file key binding locate?]
  (cond
    (get-in env [:specs key]) (t/ref-t key)
    (and locate? (:file file) (:pos binding) (not (:synthetic binding)) (not (tag-node binding)))
    (t/with-unknown-source t/unknown {:reason :untyped-destructured-field :file (:file file)
                                     :pos (:pos binding) :symbol (name (:val binding))})
    :else t/unknown))

(defn pattern-type
  "Type a parameter must have, as far as its hint or destructuring pattern says."
  [env file node]
  (or (hint-type file node)
      (when (= :map (:op node))
        (let [ks (map-pattern-keys node)]
          (when (seq ks)
            (let [counts (frequencies (map first ks))
                  unhinted? (not (tag-node node))
                  ty (fn [k binding] (inferred-pattern-key-type env file k binding (and unhinted? (= 1 (counts k)))))
                  required (into (array-map) (for [[k req? binding] ks :when req?] [k (ty k binding)]))
                  optional (into (array-map) (for [[k req? binding] ks :when (not req?)] [k (ty k binding)]))]
              (cond-> {:t :map :inferred true :req required :opt optional}
                (attr-get node :as) (assoc :unchecked-extra-keys? true :unchecked-keys (set (keys optional))))))))
      t/unknown))

(defn- uses-map-alias? [pattern body]
  (when-let [alias (:val (attr-get pattern :as))]
    (some #(and (= :sym (:op %)) (= alias (:val %)))
          (mapcat #(tree-seq (fn [node] (and (:children node) (not= :quote (:op node))))
                             :children %) body))))

(def ^:private nil-safe-map-reads
  {'get #{2 3} 'get-in #{2 3} 'contains? #{2} 'find #{2} 'select-keys #{2} 'keys #{1} 'vals #{1}})

(defn- nil-safe-map-read? [head arity path]
  (and (contains? (nil-safe-map-reads head) arity)
       (or (not= 'get-in head)
           (and (= :vector (:op path)) (seq (:children path)) (empty? (:directives path))))))

(def ^:private nil-safe-alias-contexts
  '#{let let* loop loop* if if-not when when-not if-let when-let if-some when-some
     do and or case cond condp try catch finally})

(defn- known-alias-context? [file node]
  (let [operator (first (:children node))
        head (precondition-head file node)]
    (or (= :kw (:op operator))
        (nil-safe-alias-contexts head)
        (when head
          (let [ns-sym (symbol (or (namespace head) "clojure.core"))
                name-sym (symbol (name head))]
            (and (contains? (core/stdlib-publics ns-sym) name-sym)
                 (not (core/stdlib-macro? (symbol (str ns-sym) (str name-sym))))))))))

(defn- nil-safe-map-alias? [file params pattern body]
  (when-let [alias (:val (attr-get pattern :as))]
    (let [alias? #(and (= :sym (:op %)) (= alias (:val %)))
          descend (fn [node] (when-not (= :quote (:op node)) (:children node)))
          nodes (vec (take 257 (mapcat #(tree-seq descend descend %) body)))
          ;; A nested destructuring can shadow a lookup, including via :keys.
          possible-bindings (into (set (parameter-bindings params))
                                  (comp (filter #(#{:vector :map} (:op %)))
                                        (mapcat parameter-bindings)
                                        (filter #(contains? nil-safe-map-reads (t/core-name file %))))
                                  nodes)
          file (update file :locals #(into (set %) possible-bindings))]
      (and (<= (count nodes) 256)
           (not-any? alias? body)
           (not (uses-map-alias? pattern [(attr-get pattern :or)]))
           (not-any? #(#{'with-redefs 'with-redefs-fn 'alter-var-root 'eval 'load-string}
                        (precondition-head file %)) nodes)
           (not-any? #(and (= :list (:op %)) (not (known-alias-context? file %))
                           (uses-map-alias? pattern [%])) nodes)
           (every? (fn [node]
                     (let [children (descend node)]
                       (or (not-any? alias? children)
                           (let [[operator receiver & more] children
                                 arity (count (rest children))]
                             (and (= :list (:op node)) (alias? receiver)
                                  (not (alias? operator)) (not-any? alias? more)
                                  (if (= :kw (:op operator))
                                    (<= 1 arity 2)
                                    (nil-safe-map-read? (precondition-head file node) arity (first more))))))))
                   nodes)))))

(def ^:private map-callback-wrappers '#{fn fn* delay lazy-seq lazy-cat -> ->> some-> some->>})

(defn- map-callback-requirements [file params fixed pattern body]
  (let [binding (attr-get pattern :as)
        alias (:val binding)]
    (when (and (= :sym (:op binding)) (not (tag-node binding)) (empty? (:directives binding)))
      (let [alias? #(and (= :sym (:op %)) (= alias (:val %)))
            descend (fn [node] (when-not (= :quote (:op node)) (:children node)))
            nodes (vec (take 257 (mapcat #(tree-seq descend descend %) body)))
            shadowed (into #{} (mapcat parameter-bindings) (filter #(#{:vector :map} (:op %)) nodes))
            names (parameter-bindings params)
            shadowed (if (some #(= :fn-lit (:op %)) nodes)
                       (into shadowed (filter #(re-matches #"%([0-9]+|&)?" (name %))) names)
                       shadowed)
            destructuring (concat (remove #(identical? pattern %) fixed)
                                  (mapcat identity (remove #(= :as (:val (first %)))
                                                           (partition 2 (:children pattern)))))
            file (update file :locals #(into (into (set %) names) shadowed))
            callbacks (into {} (keep-indexed (fn [i node]
                                                (when (and (= :sym (:op node)) (not (shadowed (:val node))))
                                                  [(:val node) i]))) fixed)
            thread-steps (into {} (for [node nodes
                                        :let [head (precondition-head file node)]
                                        :when (#{'-> '->> 'some-> 'some->>} head)
                                        step (drop 2 (:children node))]
                                    [step (if (#{'-> 'some->} head) :first :last)]))]
        ;; A callback proof only applies while both parameters retain their entry bindings.
        (when (and (seq callbacks) (<= (count nodes) 256) (not-any? alias? body)
                   (= (count names) (count (distinct names)))
                   (not (shadowed alias))
                   (not (uses-map-alias? pattern destructuring))
                   (not-any? (fn [node]
                               (let [head (precondition-head file node)]
                                 (or (#{'with-redefs 'with-redefs-fn 'alter-var-root 'eval 'load-string
                                        'letfn 'letfn* 'catch 'recur} head)
                                     (and (#{'fn 'fn*} head)
                                          (= :sym (:op (second (:children node))))))))
                             nodes)
                   (not-any? (fn [node]
                               (and (#{:list :fn-lit} (:op node)) (uses-map-alias? pattern [node])
                                    (let [call (assoc node :op :list)
                                          head (precondition-head file call)
                                          thread? (contains? thread-steps node)
                                          keyword? (= :kw (:op (first (:children call))))]
                                      (not (or (contains? callbacks (:val (first (:children node))))
                                               (and thread? (or keyword? (nil-safe-map-reads head)))
                                               (and (not thread?)
                                                    (or (map-callback-wrappers head)
                                                        (known-alias-context? file call))))))))
                             nodes))
          (not-empty
           (reduce (fn [requirements node]
                     (let [children (descend node)
                           uses (keep-indexed #(when (alias? %2) %1) children)]
                       (if (seq uses)
                         (let [[operator & arguments] children
                               thread-mode (get thread-steps node)
                               arity (+ (count arguments) (if thread-mode 1 0))
                               positions (map #(if (= :first thread-mode) % (dec %)) uses)]
                           (cond
                             (or (not (#{:list :fn-lit} (:op node))) (some zero? uses) (seq (:directives node))
                                 (some #(or (tag-node (nth children %)) (seq (:directives (nth children %)))) uses))
                             (reduced nil)

                             (and (= :sym (:op operator)) (contains? callbacks (:val operator)))
                             (into requirements (map #(vector (get callbacks (:val operator)) arity %) positions))

                             (and (= [0] (vec positions))
                                  (if (= :kw (:op operator))
                                    (<= 1 arity 2)
                                    (nil-safe-map-read? (precondition-head file (assoc node :op :list)) arity (second arguments))))
                             requirements

                             :else (reduced nil)))
                         requirements)))
                   #{} nodes)))))))

(defn- guard-skips-map-alias-on-nil? [file params pattern body]
  (when-let [alias (attr-get pattern :as)]
    (let [pairs (partition 2 (:children pattern))
          names (parameter-bindings params)
          file (update file :locals #(into (set %) names))
          [form] body
          [_ test then otherwise & extra] (:children form)
          fields (disj (set (parameter-bindings pattern)) (:val alias))
          field-guard? (fn [test]
                         (let [leading (if (= 'and (precondition-head file test))
                                         (second (:children test)) test)]
                           (and (= :sym (:op leading)) (contains? fields (:val leading)))))]
      (and (= 1 (count body))
           (= (count names) (count (distinct names)))
           (= :sym (:op alias))
           (every? (fn [[key value]]
                     (or (= :as (:val key))
                         (and (= :kw (:op key)) (= "keys" (name (:val key)))
                              (= :vector (:op value))
                              (every? #(#{:sym :kw} (:op %)) (:children value)))))
                   pairs)
           (case (precondition-head file form)
             if (and (field-guard? test) then (empty? extra)
                     (or (nil? otherwise) (= :nil (:op otherwise))
                         (and (= :sym (:op otherwise)) (= (:val alias) (:val otherwise)))))
             when (and (field-guard? test) (some? then))
             (cond-> cond->>)
             (let [[_ seed & steps] (:children form)]
               (and seed (even? (count steps)) (not (uses-map-alias? pattern [seed]))
                    (every? (fn [[test step]]
                              (or (field-guard? test) (not (uses-map-alias? pattern [test step]))))
                            (partition 2 steps))))
             false)))))

(defn- transient-alias-input [env file params pattern body]
  (let [alias (attr-get pattern :as)
        name (:val alias)
        locals (parameter-bindings params)
        declaration (get-in env [:var-declarations 'clojure.core/assoc!])]
    (when (and (= :sym (:op alias)) (empty? (:directives alias)) (not (tag-node alias))
               (= 1 (count (filter #{name} locals)))
               (not (or (:root-may-change? declaration) (:root-rebound? declaration)))
               (not= :extern (get-in env [:vars 'clojure.core/assoc! :source])))
      (loop [tail (peek body), scope (update file :locals (fnil into #{}) locals), steps 4]
        (when (and (pos? steps) (not (tag-node tail)))
          (let [[operator receiver & kvs] (:children tail)
                op (precondition-head scope tail)]
            (when-not (tag-node operator)
              (case op
                assoc! (when (and (= :sym (:op receiver)) (= name (:val receiver))
                                  (not (tag-node receiver)) (empty? (:directives receiver))
                                  (seq kvs) (even? (count kvs)))
                         (t/class-type
                          (if (some #(and (= :kw (:op %)) (empty? (:directives %)) (not (tag-node %)))
                                    (take-nth 2 kvs))
                            "clojure.lang.ITransientMap"
                            "clojure.lang.ITransientAssociative")))
                do (recur (peek (:children tail)) scope (dec steps))
                let (when (and (= :vector (:op receiver)) (even? (count (:children receiver))))
                      (let [bindings (mapcat parameter-bindings (take-nth 2 (:children receiver)))]
                        (when-not (some #{name} bindings)
                          (recur (peek (:children tail))
                                 (update scope :locals into bindings) (dec steps)))))
                nil))))))))

(defn- positional-pattern-type [env file params node body delegated-nil? stable?]
  (let [type (pattern-type env file node)]
    (if (and (= :map (:t type)) (:inferred type) (empty? (:req type))
             (not (seq (:tests (function-conditions params body)))))
      (let [type (cond-> type
                   (not (attr-get node :as)) (assoc :transient-lookup? true))]
        (or (when stable? (transient-alias-input env file params node body))
            (when (or delegated-nil? (not (uses-map-alias? node body))
                      (nil-safe-map-alias? file params node body)
                      (guard-skips-map-alias-on-nil? file params node body))
              (t/union type t/nil-t))
            type))
      type)))

(defn- literal-default-type [node]
  (case (:op node)
    :nil t/nil-t
    (:str :num :kw :bool) (t/lit (:val node))
    nil))

(defn- apply-precondition-field [env type key [param field-type test path] conflict!]
  (let [shape (if (= :map (:t type)) type {:t :map :req {} :opt {} :inferred true})
        current (or (get-in shape [:req key]) (get-in shape [:opt key]) t/unknown)
        subject (if (and (= 1 (count path)) (keyword? key)) (list key param) (list 'get-in param path))
        field (if field-type (combine-preconditions env current field-type test subject conflict!) current)
        required? (or (contains? (:req shape) key) (nil? field-type)
                      (= :mismatch (:status (t/sub-result env t/nil-t field-type))))]
    (if required?
      (-> shape (assoc-in [:req key] field) (update :opt dissoc key))
      (assoc-in shape [:opt key] field))))

(defn- apply-precondition-fields [env type facts depth conflict!]
  (if (and (seq facts) (or (= :map (:t type)) (= (t/prim :map) type)))
    (reduce-kv (fn [shape key facts]
                 (let [{direct true nested false} (group-by #(= (inc depth) (count (nth % 3))) facts)
                       shape (reduce #(apply-precondition-field env %1 key %2 conflict!) shape direct)]
                   ;; Keyword lookup also works on custom ILookup values.
                   (if-let [child (when (seq nested) (get-in shape [:req key]))]
                     (assoc-in shape [:req key] (apply-precondition-fields env child nested (inc depth) conflict!))
                     shape)))
               type (group-by #(nth (nth % 3) depth) facts))
    type))

(defn- precondition-map-fields [env pattern type pre]
  (if (and (seq pre) (= :map (:t type)) (:inferred type))
    (let [defaults (into {} (map (fn [[key value]] [(:val key) value]))
                         (partition 2 (:children (attr-get pattern :or))))]
      (reduce-kv (fn [shape key current]
                   (let [local (symbol (name key))
                         fact (get pre local)]
                     (if (and fact (not (#{:unknown :any} (:t fact))))
                       (let [default (get defaults local)
                             absent (if default (literal-default-type default) t/nil-t)
                             required? (and absent (= :mismatch (:status (t/sub-result env absent fact))))
                             current (if (= :mismatch (:status (t/sub-result env t/nil-t fact)))
                                       (t/remove-nil env current)
                                       current)
                             field (if (= :unknown (:t current))
                                     fact
                                     (intersect-precondition env current fact))]
                         (if required?
                           (-> shape (assoc-in [:req key] field) (update :opt dissoc key))
                           (assoc-in shape [:opt key] field)))
                       shape)))
                 type (:opt type)))
    type))

(defn- delegated-nil-positions [env file parts]
  (let [target (var-name file (:name parts))]
    (when (and (next (:arities parts)) (= 1 (get-in env [:root-definitions target]))
               (not (dynamic-var? (:name parts))))
      (into #{}
            (for [{:keys [params body]} (:arities parts)
                  :let [[call] body
                        [head & args] (:children call)
                        operator (:val head)
                        resolved (when (= :sym (:op head)) (resolve-sym file operator))
                        bound (into (set (:locals file)) (parameter-bindings params))]
                  :when (and (= 1 (count body)) (= :list (:op call)) resolved
                             (not (contains? bound operator))
                             (= target (if (simple-symbol? resolved) (var-name file head) resolved))
                             (not (:rest (split-params params)))
                             (< (count (:children params)) (count args)))
                  [index argument] (map-indexed vector args)
                  :when (and (= :nil (:op argument)) (empty? (:meta argument)) (empty? (:directives argument)))]
              [(count args) index])))))

(defn- precondition-origins [env file facts params types]
  (into {}
        (keep-indexed
         (fn [index {:keys [op val]}]
           (when (= :sym op)
             (let [origins (for [[param fact test path] facts
                                 :when (and (= val param) (nil? path) (= (nth types index) fact))
                                 :let [spec (when (= :ref (:t fact)) (get-in env [:specs (:name fact)]))]
                                 origin (cond-> [{:file (:file file) :pos (:pos test) :message "parameter precondition"}]
                                          (and (:file spec) (:pos spec))
                                          (conj (assoc (select-keys spec [:file :pos]) :message "Spec used by precondition")))]
                             origin)]
               (when (seq origins) [index (vec (distinct origins))])))))
        params))

(defn compiler-argument-type
  "The call input type accepted by a primitive Clojure parameter hint."
  [file node type]
  (if (and (= "double" (:as type)) (= :sym (:op node))
           (not (:declared-parameter-type node))
           (= "double" (hint-class file (tag-node node))))
    (with-meta (t/prim :number) (assoc (meta type) ::parameter-body-type type))
    type))

(defn parameter-body-type
  "The value bound after a compiler-generated primitive argument conversion."
  [call-type]
  (or (::parameter-body-type (meta call-type)) call-type))

(defn- parameter-hint-origins [file params types]
  (when (some tag-node params)
    (into {}
          (keep-indexed
           (fn [index param]
             (when-let [tag (tag-node param)]
               (when (and (= :sym (:op param)) (:pos tag) (not (:synthetic param))
                          (not (:declared-parameter-type param))
                          (= (parameter-body-type (nth types index)) (hint-type file param)))
                 [index (with-meta [{:file (:file file) :pos (:pos tag)
                                     :message (str "parameter type hint ^" (:val tag))}]
                          {::parameter-hint true})]))))
          params)))

(defn- hints-sig [env file parts conflict!]
  (let [delegated-nil (delegated-nil-positions env file parts)
        target (var-name file (:name parts))
        declaration (get-in env [:var-declarations target])
        stable? (and (= 1 (get-in env [:root-definitions target]))
                     (not (dynamic-var? (:name parts)))
                     (not (:root-may-change? declaration)))]
    {:t :fn
     :arities (vec (for [{:keys [params body]} (:arities parts)
                         :let [{:keys [fixed rest]} (split-params params)
                               facts (pre-facts env file params body)
                               pre (pre-types env params facts conflict!)
                               field-facts (group-by first (filter #(nth % 3 nil) facts))
                               forwarded? #(and (not rest) (contains? delegated-nil [(count fixed) %]))
                               types (mapv (fn [index node]
                                             (or (:declared-parameter-type node)
                                                 (let [name (case (:op node)
                                                              :sym (:val node)
                                                              :map (:val (attr-get node :as))
                                                              nil)
                                                       type (or (when (= :sym (:op node)) (get pre name))
                                                                (precondition-map-fields
                                                                 env node (positional-pattern-type
                                                                           env file params node body (forwarded? index)
                                                                           (and stable? (not (:root-rebound? declaration))))
                                                                 pre))
                                                       type (apply-precondition-fields env type (get field-facts name) 0 conflict!)]
                                                   (if (contains? pre name)
                                                     type
                                                     (compiler-argument-type file node type)))))
                                           (range) fixed)
                               conditions (when stable? (function-conditions params body))
                               map-parameters
                               (when (and stable? (not (:root-rebound? declaration))
                                          (not (:pre conditions)) (not (:post conditions))
                                          (some #(= :map (:op %)) fixed))
                                 (into {} (keep-indexed
                                           (fn [i pattern]
                                             (when (and (= :map (:op pattern))
                                                        (not (:declared-parameter-type pattern))
                                                        (not (tag-node pattern)))
                                               [i target]))
                                           fixed)))
                               conditional-nil (when (and stable? (not rest) (not (:pre conditions)) (not (:post conditions)))
                                                 (into {}
                                                       (keep (fn [[i pattern type]]
                                                               (when (and (= :map (:t type)) (:inferred type)
                                                                          (empty? (:req type)) (attr-get pattern :as))
                                                                 (when-let [requirements (map-callback-requirements file params fixed pattern body)]
                                                                   [i requirements]))))
                                                       (map vector (range) fixed types)))
                               schemas (when (some :parameter-schema-pos fixed)
                                         (into {} (keep-indexed
                                                   (fn [i param]
                                                     (when-let [pos (:parameter-schema-pos param)]
                                                       [i [{:file (:file file) :pos pos
                                                            :message "Malli parameter schema"}]]))
                                                   fixed)))
                               hints (parameter-hint-origins file fixed types)
                               origins (when (seq facts) (precondition-origins env file facts fixed types))]]
                     (cond-> {:params types :ret (or (:declared-return-type (:name parts))
                                                     (:type (return-hint file (:name parts) params))
                                                     (:fallback-return-type (:name parts))
                                                     t/unknown)}
                       (seq origins) (vary-meta assoc ::precondition-origins origins)
                       (or (seq hints) (seq schemas) (seq origins))
                       (vary-meta assoc ::argument-origins (merge hints origins schemas))
                       (seq map-parameters) (assoc ::map-parameters map-parameters)
                       (seq conditional-nil) (assoc ::map-callback-requirements conditional-nil)
                       (= :map (:op rest))
                       (assoc :kwargs
                              (apply-precondition-fields
                               env (precondition-map-fields env rest (pattern-type env file rest) pre)
                               (get field-facts (:val (attr-get rest :as))) 0 conflict!))
                       (and rest (not= :map (:op rest)))
                       (merge (or (:declared-rest-arity rest) {:rest t/unknown})))))}))

(defn- note [diags file node code msg & [details]]
  (swap! diags conj (merge {:code code :file (:file file) :pos (:pos node) :message msg} details)))

(defn- operator-errors [diags file pos]
  (fn [code form message]
    (note diags file {:pos (or (:typespec/pos (meta form)) pos)} code message)))

(defn- source-signature [file node spec-definitions diags]
  (when node
    (let [[head value & extra] (:children node)
          quoted (case (:op node)
                   :quote head
                   :list (when (and (= :sym (:op head)) (= 'quote (:val head)) (empty? extra)) value)
                   nil)]
      (if-not quoted
        (do (note diags file node "TSP9001" ":t/sig must be quoted data") nil)
        (let [failed? (volatile! false)
              fail (fn [form]
                     (vreset! failed? true)
                     (note diags file node "TSP9001" (str "not a type: " (pr-str form))))
              operator-error (operator-errors diags file (:pos node))
              ctx (assoc (type-ctx file fail)
                         :spec-definitions spec-definitions
                         :key-conflict (fn [code form message]
                                         (vreset! failed? true)
                                         (operator-error code form message))
                         :operator-error (fn [code form message]
                                           (vreset! failed? true)
                                           (operator-error code form message)))
              data (parse/node->data quoted true)
              type (if (and (seq? data) (seq data) (every? vector? data))
                     (t/parse-sig ctx data)
                     (t/parse-type ctx data))
              function (if (= :all (:t type)) (:body type) type)]
          (cond
            (and (= :fn (:t function)) (seq (:arities function)))
            (cond-> type
              (= :fn (:t type)) (dissoc :ret)
              @failed? (vary-meta assoc ::incomplete-signature true))

            (not @failed?) (do (note diags file node "TSP9001" ":t/sig must declare a function type")
                               nil)))))))

(defn- metadata-protocol? [forms]
  (let [options (take-while #(not= :list (:op %)) forms)
        enabled (last (for [[key value] (partition 2 1 options)
                            :when (= :extend-via-metadata (:val key))]
                        value))]
    (= [:bool true] [(:op enabled) (:val enabled)])))

(defn- protocol-methods
  ([file forms] (protocol-methods file forms false))
  ([file forms interface?]
   (into {}
         (for [form forms
               :when (= :list (:op form))
               :let [[method & parts] (:children form)]
               :when (and (= :sym (:op method)) (simple-symbol? (:val method)))
               :let [parameters (for [params parts :when (= :vector (:op params))
                                      :let [{:keys [fixed rest]} (split-params params)]
                                      :when (and (seq fixed) (nil? rest))]
                                  [params fixed])
                     arities (into (sorted-set) (map (comp count second)) parameters)]]
           [(:val method) (cond-> {:var (symbol (str (:ns file)) (name (:val method)))
                                   :file (:file file) :pos (:pos method) :arities arities}
                            interface? (assoc :hint-arities
                                              (into {} (for [[params fixed] parameters]
                                                         [(count fixed)
                                                          {:params (mapv #(or (hint-type file %) t/unknown) fixed)
                                                           :ret (or (hint-type file params) t/unknown)}]))))]))))

(defn- add-public-name [names target private?]
  (let [sym (:val target)]
    (cond
      (not (simple-symbol? sym)) names
      private? (disj names sym)
      :else (conj names sym))))

(defn- private-var-meta? [target]
  (private-definition? target nil nil false))

(defn- public-source-names [file]
  (reduce (fn [names form]
            (let [[head-node target & more] (:children form)
                  raw (:val head-node)
                  resolved (head file form)
                  operator (or (when (= 'def raw) 'def) (t/core-name file raw)
                               (when (qualified-symbol? resolved) resolved))]
              (case operator
                (def defonce) (add-public-name names target (private-var-meta? target))
                (defn defn- defmacro defmulti)
                (let [declaration (if (= 'defn- operator) (assoc-in form [:children 0 :val] operator) form)]
                  (add-public-name names target (:private? (defn-parts declaration))))
                declare (reduce #(add-public-name %1 %2 (private-var-meta? %2)) names (rest (:children form)))
                (cond
                  (protocol-declaration? operator)
                  (into (add-public-name names target (private-var-meta? target)) (keys (protocol-methods file more)))
                  :else (if-let [kind (factory-kind operator)]
                          (into names (map (comp symbol name first)) (positional-factories file form kind))
                          names)))))
          #{} (filter #(= :list (:op %)) (grouped-declaration-forms file))))

(defn- wildcard-bindings [refer-all project-publics]
  (let [bindings (mapcat (fn [[lib opts]]
                           (parse/referred-bindings lib opts (or (get project-publics lib) (core/stdlib-publics lib))))
                         refer-all)]
    (into {} (filter (comp symbol? val))
          (reduce (fn [refs [local target]]
                    (update refs local #(if (or (nil? %) (= % target)) target ::ambiguous)))
                  {} bindings))))

(defn expand-wildcard-refers
  "Resolve wildcard refers using public names visible in source or the pinned catalogue."
  [files]
  (if-not (some :refer-all files)
    files
    (let [requested (into #{} (comp (mapcat :refer-all) (map first)) files)
          publics (reduce (fn [names file]
                            (if (contains? requested (:ns file))
                              (update names (:ns file) (fnil into #{}) (public-source-names file))
                              names))
                          {} files)]
      (mapv (fn [file]
              (if-let [refer-all (:refer-all file)]
                (-> file
                    (assoc :refers (merge (wildcard-bindings refer-all publics) (:refers file)))
                    (dissoc :refer-all))
                file))
            files))))

(defn- check-native-protocol! [diags opts file name forms]
  (loop [[form & more] forms, seen {}, gaps []]
    (if form
      (let [[method & parts] (:children form)
            m (:val method)]
        (if (and (= :list (:op form)) (simple-symbol? m))
          (let [params (filter #(= :vector (:op %)) parts)
                unsupported (filter #(some? (:rest (split-params %))) params)]
            (when-let [earlier (get seen m)]
              (note diags file method "TSP430-01"
                    (str "protocol " (:val name) " declares " m " more than once")
                    {:related [{:file (:file file) :pos earlier :message "first method declaration"}]}))
            (when (or (empty? params) (some #(empty? (:children %)) params))
              (note diags file method "TSP430-01" (str "protocol method " m " requires a receiver parameter")))
            (when (#{:warning :error} (get-in opts [:levels 'TSP430-03]))
              (doseq [params unsupported]
                (note diags file params "TSP430-03" "protocol method uses an unsupported parameter vector"
                      {:severity :warning :reasons #{:protocol-parameter-vector}})))
            (recur more (if (contains? seen m) seen (assoc seen m (:pos method)))
                   (into gaps (map #(hash-map :file (:file file) :pos (:pos %) :reason :protocol-parameter-vector)) unsupported)))
          (recur more seen gaps)))
      gaps)))

(defn- plain-dispatch-node? [node]
  (and (empty? (:directives node)) (not (tag-node node))))

(defn- dispatch-local [node]
  (when (and (= :sym (:op node)) (simple-symbol? (:val node)) (not= '& (:val node))
             (plain-dispatch-node? node))
    (:val node)))

(defn- dispatch-map-binding-paths [[key value]]
  (when (every? plain-dispatch-node? [key value])
    (case (:val key)
      :as (when-let [local (dispatch-local value)] [[local []]])
      :keys (when (= :vector (:op value))
              (let [locals (mapv dispatch-local (:children value))]
                (when (every? some? locals)
                  (mapv #(vector % [(keyword %)]) locals))))
      (when (= :kw (:op value))
        (when-let [local (dispatch-local key)] [[local [(:val value)]]])))))

(defn- dispatch-binding-paths [parameter]
  (if-let [local (dispatch-local parameter)]
    [[local []]]
    (when (and (= :map (:op parameter)) (plain-dispatch-node? parameter)
               (even? (count (:children parameter))))
      (let [paths (mapv dispatch-map-binding-paths (partition 2 (:children parameter)))]
        (when (every? some? paths) (into [] cat paths))))))

(defn- dispatch-function-parameters [parameters body reader?]
  (let [paths (mapv dispatch-binding-paths parameters)
        bindings (for [[i paths] (map-indexed vector paths), [local path] paths]
                   [local {:index i :path path}])
        by-name (into {} bindings)]
    (when (and (every? some? paths) (= (count by-name) (count bindings)))
      {:bindings by-name :parameters parameters :reader? reader? :body body})))

(defn- dispatch-function [file dispatch]
  (if (= :fn-lit (:op dispatch))
    (let [{:keys [fixed rest]} (parse/reader-fn-parameters dispatch)]
      (when (and (seq fixed) (nil? rest))
        (dispatch-function-parameters fixed (assoc dispatch :op :list) true)))
    (let [[head params body & extra] (:children dispatch)]
      (when (and (#{'fn 'fn*} (t/core-name file (:val head)))
                 (= :vector (:op params)) (plain-dispatch-node? params)
                 (empty? extra) (#{:sym :list :vector} (:op body)))
        (dispatch-function-parameters (:children params) body false)))))

(defn- dispatch-parameter [{:keys [bindings reader?]} target]
  (when (= :sym (:op target))
    (get bindings (if (and reader? (= '% (:val target))) '%1 (:val target)))))

(defn- dispatch-position [op key]
  (case op
    first (when (nil? key) 0)
    second (when (nil? key) 1)
    nth (let [value (:val key)]
          (when (and (= :num (:op key)) (integer? value) (<= 0 value Integer/MAX_VALUE))
            (int value)))
    nil))

(defn- dispatch-access [ctx node]
  (when (= :list (:op node))
    (let [[head target key & more] (:children node)
          op (t/core-name ctx (:val head))
          position (dispatch-position op key)
          keys (cond
                 (and (= :kw (:op head)) (nil? key)) [head]
                 (= 'get op) [key]
                 (and (= 'get-in op) (= :vector (:op key))) (:children key))]
      (when (and (empty? more) (every? plain-dispatch-node? (into [node head target key] keys)))
        (cond
          (some? position) {:target target :path [position]}
          (and (seq keys) (every? #(= :kw (:op %)) keys)) {:target target :path (mapv :val keys)})))))

(defn- dispatch-projection [file dispatch]
  (case (:op dispatch)
    :kw {:index 0 :path [(:val dispatch)] :arity 1}
    :sym (when (plain-dispatch-node? dispatch)
           (let [op (t/core-name file (:val dispatch))]
             (if (= 'identity op)
               {:index 0 :arity 1}
               (when-some [position (dispatch-position op nil)]
                 {:index 0 :path [position] :arity 1}))))
    (:list :fn-lit)
    (when-let [{:keys [bindings parameters body] :as function} (dispatch-function file dispatch)]
      (let [[head value & extra] (:children body)
            ctx (update file :locals #(into (set %) (keys bindings)))
            operator (when (and (= :sym (:op head)) (empty? extra)) (t/core-name ctx (:val head)))
            normalize? (= 'keyword operator)
            access (dispatch-access ctx (if normalize? value body))
            target (cond
                     (= :sym (:op body)) body
                     access (:target access)
                     (#{'identity 'keyword} operator) value)]
        (when (every? plain-dispatch-node? [body head target])
          (when-let [{:keys [index path]} (dispatch-parameter function target)]
            (let [path (into path (:path access))]
              (cond-> {:index index :arity (count parameters)}
                (seq path) (assoc :path path)
                normalize? (assoc :normalize-keyword? true)))))))
    nil))

(defn- class-function-projection [file dispatch]
  (when-let [{:keys [bindings parameters body] :as function} (dispatch-function file dispatch)]
    (let [[head value & more] (:children body)
          ctx (update file :locals #(into (set %) (keys bindings)))
          access (dispatch-access ctx value)
          target (or (:target access) value)]
      (when (and (= 'class (t/core-name ctx (:val head))) (empty? more)
                 (every? plain-dispatch-node? (into parameters [body head value target])))
        (when-let [{:keys [index path]} (dispatch-parameter function target)]
          (let [path (into path (:path access))]
            (cond-> {:kind :class :index index :arity (count parameters)}
              (seq path) (assoc :path path))))))))

(defn- class-vector-dispatch-projection [file dispatch]
  (when-let [{:keys [bindings parameters body] :as function} (dispatch-function file dispatch)]
    (let [scope (update file :locals #(into (set %) (keys bindings)))
          [head test then else & extra] (:children body)
          branches (cond
                     (= :vector (:op body)) [body]
                     (and (= :list (:op body)) (= 'if (t/core-name scope (:val head)))
                          (every? plain-dispatch-node? [head test]) (empty? extra)
                          (= :vector (:op then) (:op else))) [then else])
          size (count (:children (first branches)))]
      (when (and (<= 1 size 8) (plain-dispatch-node? body)
                 (every? #(and (plain-dispatch-node? %) (= size (count (:children %)))) branches))
        (let [projection (fn [node]
                           (let [[op value & more] (:children node)
                                 operator (t/core-name scope (:val op))]
                             (when (and (= :list (:op node)) (#{'class 'type} operator) (empty? more)
                                        (every? plain-dispatch-node? [node op value]))
                               (when-let [{:keys [index path]} (dispatch-parameter function value)]
                                 (when (empty? path)
                                   {:index index :operator operator})))))
              projected (map #(mapv projection (:children %)) branches)
              positions (apply mapv (fn [position & alternatives]
                                      (when (every? #{position} alternatives) position))
                               projected)]
          (when (some some? positions)
            {:kind :class-vector :arity (count parameters) :positions positions}))))))

(defn- class-dispatch-projection [file dispatch]
  (when (plain-dispatch-node? dispatch)
    (case (:op dispatch)
      :sym (when (= 'class (t/core-name file (:val dispatch)))
             {:kind :class :index 0 :arity 1})
      :fn-lit (or (class-function-projection file dispatch) (class-vector-dispatch-projection file dispatch))
      :list (or (class-function-projection file dispatch)
                (class-vector-dispatch-projection file dispatch)
                (let [[head f key & more] (:children dispatch)]
                  (when (and (= 'comp (t/core-name file (:val head)))
                             (= :sym (:op f)) (= 'class (t/core-name file (:val f)))
                             (= :kw (:op key)) (empty? more)
                             (every? plain-dispatch-node? [head f key]))
                    {:kind :class :index 0 :path [(:val key)] :arity 1})))
      nil)))

(defn- multimethod-dispatch [file forms]
  (let [forms (if (= :str (:op (first forms))) (rest forms) forms)
        forms (if (= :map (:op (first forms))) (rest forms) forms)
        [dispatch & options] forms
        [option fallback & extra] options]
    ;; Global derive requires a namespace-qualified parent. Literal dispatch
    ;; narrowing also needs to know which method handles unmatched values.
    (when (or (empty? options)
              (and (= :kw (:op option)) (= :default (:val option))
                   (#{:kw :str :nil :num :bool :char} (:op fallback)) (empty? extra)))
      (when-let [projection (or (class-dispatch-projection file dispatch)
                               (dispatch-projection file dispatch))]
        (assoc projection :default (if (empty? options) :default (:val fallback)))))))

(defn- multimethod-declaration [file target forms]
  (let [selector (multimethod-dispatch file forms)]
    (cond-> {:file (:file file) :pos (:pos target)}
      selector (assoc :selector selector)
      (nil? selector) (assoc :reason (if (some #(= :hierarchy (:val %)) forms)
                                       :custom-multimethod-hierarchy
                                       :unmodeled-multimethod-dispatch)))))

(defn- multimethod-registration [file dispatch]
  (cond-> {:file (:file file) :pos (:pos dispatch)}
    (and (#{:kw :str :num :bool :char :nil} (:op dispatch)) (plain-dispatch-node? dispatch))
    (assoc :dispatch (:val dispatch))))

(defn- collect-multimethods [files]
  (reduce (fn [catalog [file form]]
            (let [[head target & body] (:children form)]
              (case (t/core-name file (:val head))
                defmulti (if-let [sym (var-name file target)]
                           (update-in catalog [:multimethod-declarations sym] (fnil conj [])
                                      (multimethod-declaration file target body))
                           catalog)
                defmethod (if (and (= :sym (:op target)) (first body))
                            (let [resolved (resolve-sym file (:val target))
                                  sym (if (namespace resolved) resolved (var-name file target))]
                              (update-in catalog [:multimethod-registrations sym] (fnil conj [])
                                         (multimethod-registration file (first body))))
                            catalog)
                catalog)))
          {}
          (for [file files form (grouped-declaration-forms file) :when (= :list (:op form))]
            [file form])))

(defn- same-spec-type? [left right]
  (and (t/alpha-equivalent? (:type left) (:type right))
       (= (some-> left :type meta ::t/spec-tags) (some-> right :type meta ::t/spec-tags))))

(defn- spec-definition [file form]
  (let [[_ k body] (:children form)]
    (when (and (= :kw (:op k)) body)
      [(:val k) {:file (:file file) :pos (:pos k)
                 :spec-form (parse/node->data body true)
                 :spec-context (assoc (dissoc (type-ctx file nil) :fail) :spec? true)}])))

(defn- opaque-spec [diags file node]
  (fn [form]
    (note diags file node "TSP9002" (str "this spec is opaque to the checker and is treated as t/unknown: " (pr-str form))
          {:severity :warning})))

(defn- spec-gap-recorder [gaps diags opts file node]
  (fn [form reason]
    (let [[code message] (case reason
                           :unmodeled-conjunction ["TSP112-01" "this s/and is only partially modeled"]
                           :spec-conformer ["TSP112-03" "the input and output of this conformer are unknown"]
                           :spec-function-relation ["TSP112-03" "the Spec relationship between arguments and return is unchecked"])
          pos (or (:typespec/pos (meta form)) (:pos node))
          gap {:file (:file file) :pos pos :reason reason}]
      (when-not (some #{gap} @gaps)
        (vswap! gaps conj gap)
        (when (#{:warning :error} (get-in opts [:levels (symbol code)]))
          (note diags file {:pos pos} code message {:severity :warning :reasons #{reason}}))))))

(defn- source-position [entry]
  [(:file entry) (get-in entry [:pos :row]) (get-in entry [:pos :col])])

(defn- brand-conflicts! [diags entries]
  (let [declarations (for [{:keys [type file pos]} entries
                           part (tree-seq coll? seq type)
                           :when (and (map? part) (= :brand (:t part)) (not (:validation? part)))
                           :let [base (:base part)]]
                       {:id (:id part) :base base :file file
                        :pos (or (:typespec/pos (meta part)) pos)
                        :representation (:name (if (= :lit (:t base)) (t/lit-prim (:val base)) base))})]
    (doseq [[brand group] (sort-by key (group-by :id declarations))
            :let [[first-declaration & later] (distinct (sort-by source-position group))]
            [_ conflict] (sort-by key (group-by :representation
                                               (remove #(= (:representation first-declaration) (:representation %)) later)))
            :let [entry (first conflict)]]
      (note diags entry entry "TSP290-01"
            (str "brand " brand " uses incompatible bases " (t/show (:base first-declaration))
                 " and " (t/show (:base entry)))
            {:reasons #{:brand-base-conflict}
             :related [(assoc (select-keys first-declaration [:file :pos]) :message "other brand declaration")]}))))

(defn- spec-declarations [files]
  (group-by :name
            (for [file files form (declaration-forms file)
                  :when (= 'clojure.spec.alpha/def (head file form))
                  :let [[name entry] (spec-definition file form)]
                  :when entry]
              (assoc entry :name name :body (nth (:children form) 2) :pfile file))))

(def ^:private spec-registrar 'clojure.spec.alpha/def-impl)

(defn- registry-name [file {:keys [op val]}]
  (when (and (= :sym op) (symbol? val)
             (or (#{"def" "def-impl" "quote"} (name val)) (contains? (:refers file) val)))
    (resolve-sym file val)))

(defn- registry-site [file form node dynamic?]
  (let [[_ name] (:children node)
        value (or (:val name) (:val (parse/quoted-node name)))
        key (cond (qualified-keyword? value) value dynamic? ::computed-spec-key)]
    (when key
      {:key key :runtime? (or dynamic? (not= node form)) :file (:file file) :pos (:pos node)
       :reason (if (= ::computed-spec-key key) :computed-spec-key :redefined-spec)})))

(defn- collect-registry-sites [^ArrayDeque pending sites file form]
  (loop [node form, sites sites]
    (if node
      (let [op (:op node)
            children (:children node)
            operator (when (= :list op) (registry-name file (nth children 0 nil)))
            registrar-call? (= spec-registrar operator)
            registrar-value? (and (= :sym op) (= spec-registrar (registry-name file node)))
            site (when (or registrar-call? registrar-value? (= 'clojure.spec.alpha/def operator))
                   (registry-site file form node (or registrar-call? registrar-value?)))]
        (when (and children (not (#{'quote 'clojure.core/quote} operator)) (not (#{:quote :opaque} op)))
          ;; A direct call already accounts for its operator. Only visit the arguments.
          (parse/push-source-nodes! pending (if registrar-call? (next children) children)))
        (recur (.poll pending) (cond-> sites site (conj site))))
      sites)))

(defn- registry-sites [files]
  (reduce (fn [sites file]
            (let [pending (ArrayDeque.)]
              (reduce (fn [acc form] (collect-registry-sites pending acc file form)) sites (:forms file))))
          [] files))

(defn runtime-spec-mutation [env spec]
  (let [mutations (:spec-mutations env)]
    (when (seq mutations)
      (or (::computed-spec-key mutations)
          (loop [pending [spec] visited #{}]
            (when-let [key (peek pending)]
              (cond
                (visited key) (recur (pop pending) visited)
                (get mutations key) (get mutations key)
                (>= (count visited) 256) {:reason :spec-registry-search-budget}
                :else (recur (into (pop pending) (sort (t/type-references (get-in env [:specs key :type]))))
                             (conj visited key)))))))))

(defn- validation-specs [registrations parsed mutations requested]
  (when (seq requested)
    (let [registrations (frequencies (map :key registrations))]
      (into {}
            (for [spec requested
                  :let [[entry] (get parsed spec)
                        type (:type entry)
                        reason (cond
                                 (nil? entry) :missing-runtime-spec
                                 (not= 1 (get registrations spec)) :redefined-spec
                                 (::computed-spec-key mutations) :computed-spec-key
                                 (not (and (= :prim (:t type))
                                           (#{:string :keyword :symbol :boolean :uuid :int :double} (:name type))))
                                 :unsupported-validation-type)]]
              [spec (cond-> (select-keys entry [:file :pos])
                      reason (assoc :reason reason)
                      (nil? reason) (assoc :type type))])))))

(defn- checked-spec-declaration [seed diags opts {:keys [body pfile spec-form spec-context] :as entry}]
  (let [opaque? (volatile! false)
        gaps (volatile! [])
        opaque (opaque-spec diags pfile body)
        ctx (assoc spec-context :spec-definitions seed
                   :spec-gap (spec-gap-recorder gaps diags opts pfile body)
                   :key-conflict (operator-errors diags pfile (:pos body))
                   :fail (fn [form] (vreset! opaque? true) (opaque form)))
        type (t/parse-type ctx spec-form)]
    (cond-> (assoc (dissoc entry :name :body :pfile) :type type)
      @opaque? (assoc :opaque? true)
      (seq @gaps) (assoc :contract-gaps (vec (distinct @gaps))))))

(defn- equivalent-key-spec? [left right]
  (and (same-spec-type? left right)
       (or (not-any? #(or (:opaque? %) (-> % :type meta ::t/unchecked-contract)
                          (-> % :type meta ::t/sampled-spec)) [left right])
           (= (:spec-form left) (:spec-form right)))))

(defn- report-key-spec-conflict! [diags name prior entry code severity]
  (note diags entry entry code (str "conflicting spec declarations for " name ", also declared in " (:file prior))
        {:severity severity :related [(assoc (select-keys prior [:file :pos]) :message "other Spec declaration")]}))

(defn- reconcile-key-spec [name candidates diags opts]
  (let [by-file (partition-by :file candidates)
        [first-declaration & others] (map last by-file)
        conflicts (remove #(equivalent-key-spec? first-declaration %) others)
        effective (cond-> (peek candidates)
                    (next candidates) (assoc :declarations (mapv #(select-keys % [:file :pos]) candidates)))]
    (when (#{:warning :error} (get-in opts [:levels 'TSP120-01]))
      (doseq [entries by-file
              [prior local] (partition 2 1 entries)
              :when (not (equivalent-key-spec? prior local))]
        (report-key-spec-conflict! diags name prior local "TSP120-01" :warning)))
    (if (seq conflicts)
      (do (doseq [conflict conflicts]
            (report-key-spec-conflict! diags name first-declaration conflict "TSP722-01" :error))
          (-> effective
              (dissoc :spec-form :spec-context)
              (assoc :type t/unknown ::t/runtime-type t/unknown :conflicted? true)))
      effective)))

(defn- compare-fdefs [env left right]
  (let [a (:type left) b (:type right)]
    (cond
      (or (nil? a) (nil? b)) {:status :inconclusive :reasons #{:opaque-spec-args}}
      (and (:ret a) (:ret b))
      (let [result (contract-sources/compare-types env (:ret a) (:ret b))]
        (if (and (= :equal (:status result)) (or (:opaque-args? left) (:opaque-args? right)))
          {:status :inconclusive :reasons #{:opaque-spec-args}}
          result))
      (or (:ret a) (:ret b))
      (let [[whole partial] (if (:ret a) [b a] [a b])
            result (contract-sources/compare-signatures env whole partial)]
        (if (= :different (:status result)) result {:status :inconclusive :reasons #{:opaque-spec-args}}))
      :else (contract-sources/compare-signatures env a b))))

(defn- locate-missing-return-spec [env {:keys [file type] :as entry}]
  (if-let [pos (::return-reference-position entry)]
    (let [ret (or (:ret type) (:ret (first (:arities type))))
          name (:name ret)]
      (if (and (= :ref (:t ret)) (not (get-in env [:specs name])))
        (let [located (t/with-unknown-source ret {:reason :missing-spec-definition
                                                 :file file :pos pos :symbol (str name)})]
          (assoc entry :type (cond-> type
                              (:arities type) (update :arities (fn [arities]
                                                                (with-meta (mapv #(assoc % :ret located) arities)
                                                                  (meta arities))))
                              (:ret type) (assoc :ret located))))
        entry))
    entry))

(defn- reconcile-fdefs [env declarations diags opts]
  (into {}
        (for [[sym unsorted] (sort-by key declarations)
              :let [candidates (vec (sort-by source-position unsorted))
                    latest (map last (partition-by :file candidates))
                    first-entry (or (first (remove :opaque-args? latest)) (first latest))
                    others (remove #(= (:file first-entry) (:file %)) latest)
                    unresolved (remove (comp #{:equal} :status second)
                                       (map #(vector % (compare-fdefs env first-entry %)) others))
                    chosen (cond-> (peek candidates)
                             (contract-sources/incomplete-type? env (:type (peek candidates))) (assoc :incomplete? true)
                             (next candidates) (assoc :declarations (mapv #(select-keys % [:file :pos]) candidates)))]]
          (if (seq unresolved)
            (do (doseq [[entry {:keys [status reasons path]}] unresolved]
                  (case status
                    :different (note diags entry entry "TSP722-01"
                                     (str "conflicting spec declarations for " sym ", also declared in " (:file first-entry))
                                     {:type-path path
                                      :related [(assoc (select-keys first-entry [:file :pos])
                                                       :message "other s/fdef declaration")]})
                    :inconclusive (when (#{:warning :error} (get-in opts [:levels 'TSP110-01]))
                                    (note diags entry entry "TSP110-01" (str "agreement of s/fdef declarations for " sym " is unresolved")
                                          {:severity :warning :reasons reasons :type-path path
                                           :related [(assoc (select-keys first-entry [:file :pos])
                                                            :message "other s/fdef declaration")]}))))
                [sym (assoc chosen :type nil :opaque-args? true :conflicted? true)])
            [sym (locate-missing-return-spec env chosen)]))))

(defn- stable-literal-var-values [env]
  (into {} (keep (fn [sym]
                   (let [{:keys [literal-root constant set-root]} (stable-var-initializer env sym)
                         type (or literal-root (:type constant))
                         values (cond-> {}
                                  (and (= :lit (:t type)) (integer? (:val type)))
                                  (assoc :integer (:val type))
                                  (and set-root (not-any? (comp char? :val) set-root))
                                  (assoc :set set-root))]
                     (when (seq values) [sym values]))))
        (keys (:var-declarations env))))

(defn- fdef-return-position [options]
  (let [pairs (concat (partition 2 options)
                      (when (odd? (count options)) (partition 2 (:children (last options)))))]
    (some->> pairs (filter #(= :ret (:val (first %)))) last second :pos)))

(defn- collect-file [acc file spec-definitions diags checker-options]
  (cancellation/checkpoint!)
  (reduce
   (fn [acc form]
     (let [h (head file form)
           fail (fn [n] (fn [f] (note diags file n "TSP9001" (str "not a type: " (pr-str f)))))
           opaque (partial opaque-spec diags file)
           qualify (fn [s] (let [r (resolve-sym file s)] (if (namespace r) r (symbol (str (:ns file)) (name r)))))
           constructor (factory-kind (if (qualified-symbol? h) h
                                         (t/core-name file (:val (first (:children form))))))]
       (cond
         (= 'clojure.spec.alpha/fdef h)
         (let [[_ nm & opts] (:children form)
               options (t/spec-option-map (map #(parse/node->data % true) opts))
               {:keys [args ret] relation :fn} options
               gaps (volatile! [])
               gap! (spec-gap-recorder gaps diags checker-options file form)
               unchecked? (volatile! false)
               fail (opaque form)
               ctx (assoc (type-ctx file (fn [model] (vreset! unchecked? true) (fail model)))
                          :spec-definitions spec-definitions :spec? true :spec-gap gap!
                          :key-conflict (operator-errors diags file (:pos form)))
               result (if ret (t/parse-type ctx ret) t/unknown)
               return-pos (when (= :ref (:t result)) (fdef-return-position opts))
               ars (if options
                     (t/spec-args->arities ctx args result)
                     (do ((:fail ctx) (parse/node->data form)) nil))
               type (cond
                      ars (with-meta {:t :fn :arities ars} (meta ars))
                      (not= t/unknown result) {:t :fn :ret result})
               type (cond-> type (and type (some? relation)) (vary-meta assoc ::t/unchecked-contract true))
               opaque-args? (or (nil? type) (and (some? args) (nil? ars)))]
           (when (some? relation) (gap! relation :spec-function-relation))
           (let [acc (update acc :spec-gaps into @gaps)]
             (if (= :sym (:op nm))
               (let [sym (qualify (:val nm))
                     entry (cond-> {:file (:file file) :pos (:pos form) :type type :opaque-args? opaque-args?}
                             return-pos (assoc ::return-reference-position return-pos)
                             (seq @gaps) (assoc :contract-gaps (vec (distinct @gaps)))
                             (or @unchecked? (seq @gaps)) (assoc :incomplete? true))]
                 (update-in acc [:fdef-declarations sym] (fnil conj []) entry))
               (do (note diags file (or nm form) "TSP9002" "s/fdef requires a function symbol" {:severity :warning})
                   acc))))

         (or (protocol-declaration? h) (potemkin-interface-macros h))
         (let [[_ nm & forms] (:children form)]
           (if (and (= :sym (:op nm)) (simple-symbol? (:val nm)))
             (let [interface? (contains? potemkin-interface-macros h)
                   bucket (if interface? :interfaces :protocols)
                   methods (protocol-methods file forms interface?)
                   methods (if (and (= 'defprotocol h) (metadata-protocol? forms))
                             (update-vals methods #(assoc % :metadata-dispatch? true))
                             methods)]
               (cond-> (assoc-in acc [bucket (symbol (str (:ns file)) (name (:val nm)))] methods)
                 (= 'defprotocol h) (update :protocol-gaps into (check-native-protocol! diags checker-options file nm forms))))
             acc))

         constructor
         (reduce (fn [acc [sym factory]]
                   (let [prior (get-in acc [:defns sym])
                         prior-defn (if (:parts prior) prior (:prior-defn prior))]
                     (-> acc
                         (update-in [:root-definitions sym] (fnil inc 0))
                         (assoc-in [:defns sym] (cond-> factory prior-defn (assoc :prior-defn prior-defn))))))
                 acc (positional-factories file form constructor))

         (#{'defn 'defn-} h)
         (let [parts (defn-parts form)
               sig-node (some-> (:attr parts) (attr-get :t/sig))
               sym (qualify (:val (:name parts)))
               capture (get (::wrapped-functions file) (:pos form))
               declaration {:file (cond-> file capture (assoc :locals (:locals capture)))
                            :parts parts :pos (:pos (:name parts)) :bindings (:bindings capture)
                            :definition form
                            :sig-pos (:pos sig-node)
                            :sig (source-signature file sig-node spec-definitions diags)}]
           (-> acc
               (update-in [:root-definitions sym] (fnil inc 0))
               (cond-> (:conditional? capture) (update :conditional-defns (fnil conj []) [sym declaration])
                       (not (:conditional? capture)) (assoc-in [:defns sym] declaration))))

         (and (#{'def 'defonce} h) (= :sym (:op (second (:children form)))))
         (let [target (second (:children form))
               sym (qualify (:val target))
               init (definition-initializer form)]
           (cond-> (update-in acc [:root-definitions sym] (fnil inc 0))
             (and (= 'def h) init (contains? (get-in acc [:defns sym]) :factory-arity))
             (update :defns dissoc sym)
             (and (= :list (:op init)) (#{'atom 'volatile!} (t/core-name file (:val (first (:children init)))))
                  (not (dynamic-var? target)))
             (assoc-in [:atom-initializers sym] {:file file :node init})))

         :else acc)))
   acc (let [forms (declaration-forms file)
             wrapped (vals (::wrapped-functions file))]
         (if (seq wrapped)
           (sort-by (comp (juxt :row :col) :pos) (concat forms (map :form wrapped)))
           forms))))

(defn- protocol-vars [protocols fdefs diags kind]
  (into {}
        (for [[protocol methods] (sort-by key protocols)
              [_ {:keys [var file pos arities hint-arities]}] methods
              :let [fd (get fdefs var)
                    default-return (if (and (= :protocol kind) file pos)
                                     (t/with-unknown-source t/unknown
                                                            {:reason :missing-protocol-return-contract
                                                             :file file :pos pos :symbol (str var)})
                                     t/unknown)
                    default-arity #(or (get hint-arities %) {:params (vec (repeat % t/unknown)) :ret default-return})
                    contracts (if-let [ret (get-in fd [:type :ret])]
                                (for [n arities] (assoc (default-arity n) :ret ret))
                                (get-in fd [:type :arities]))
                    valid? (fn [arity]
                             (and (contains? arities (count (:params arity)))
                                  (not (:rest arity)) (not (:kwargs arity))))
                    valid (filter valid? contracts)
                    covered (set (map #(count (:params %)) valid))]]
          (do
            (when (some (complement valid?) contracts)
              (note diags fd fd "TSP430-01"
                    (str "s/fdef of " var " has an arity outside " protocol " " arities)
                    {:related [{:file file :pos pos :message "protocol method declaration"}]}))
            [var (cond-> {:file file :pos pos :contract (select-keys fd [:file :pos])
                           :source (if fd :fdef kind)
                           :contract-arities (vec valid)
                           :type (cond-> {:t :fn :arities (into (vec valid)
                                                               (for [n arities :when (not (contains? covered n))]
                                                                 (default-arity n)))}
                                   (= :protocol kind) (vary-meta assoc ::t/protocol-method [protocol var]))}
                   (= :protocol kind) (assoc :protocol protocol))]))))

(defn- impossible-factory-return? [env class-name declared]
  (let [disjoint? (fn [{:keys [t name]}]
                    (case t
                      :nil true
                      :prim (#{:boolean :string :keyword :symbol :uuid :number :int :double} name)
                      :class (and (not= class-name name) (not= "java.lang.Object" name)
                                  (or (contains? (:source-class-names env) name)
                                      (when-let [^Class target (t/load-class name)]
                                        (not (.isInterface target)))))
                      false))]
    (every? disjoint? (t/members env declared))))

(defn- factory-var [env sym {:keys [file pos factory-arity factory-kind field-nodes record-map?
                                    class-name class-interfaces]} fdef diags]
  (let [contracts (get-in fdef [:type :arities])
        return-only (get-in fdef [:type :ret])
        matches? (fn [arity] (and (= factory-arity (count (:params arity)))
                                  (not (:rest arity)) (not (:kwargs arity))))
        valid (vec (filter matches? contracts))
        use-spec? (or (seq valid) return-only)
        fields (record-fields file field-nodes)
        params (cond
                 record-map? [t/unknown]
                 (and class-name (= :deftype factory-kind)) (mapv #(deftype-factory-param file %) field-nodes)
                 :else (mapv (fn [[_ coerced]] (if coerced (t/prim :number) t/unknown)) fields))
        check-boxes? (and record-map? (some second fields))
        record (when (and class-name (= :record factory-kind))
                 (record-layout class-name class-interfaces fields))
        default-result (cond
                         (= :map-type factory-kind) (t/prim :map)
                         (and class-name (= :deftype factory-kind))
                         (assoc (t/class-type class-name) :interfaces class-interfaces)
                         :else t/unknown)
        arities (if (seq valid)
                  (mapv (fn [arity]
                          (update arity :params #(mapv (partial t/intersect-input env) % params)))
                        valid)
                  [{:params params :ret (or return-only default-result)}])
        bad-return (when (and use-spec? class-name)
                     (some (fn [{:keys [ret]}] (when (impossible-factory-return? env class-name ret) ret)) arities))]
    (when (and fdef (some (complement matches?) contracts))
      (note diags fdef fdef "TSP2790"
            (str "s/fdef of " sym " must have the generated factory arity " factory-arity)))
    (when bad-return
      (note diags fdef fdef "TSP2790"
            (str "s/fdef of " sym " declares " (t/show bad-return)
                 ", but the generated factory returns " class-name)))
    {:file (:file file) :pos pos :factory-arity factory-arity
     :source (if use-spec? :fdef factory-kind)
     :contract (when use-spec? (select-keys fdef [:file :pos]))
     :type {:t :fn :arities (mapv (fn [arity]
                                   (let [arity (cond-> arity (= bad-return (:ret arity)) (assoc :ret default-result))]
                                     (cond-> arity
                                       (and (= :record factory-kind) (or check-boxes? (= t/unknown (:ret arity))))
                                       (assoc :record-fields fields :record-map? record-map?)
                                       (and record (= t/unknown (:ret arity))) (assoc :record record))))
                                 arities)}}))

(defn- source-hint-arities [parts file]
  (mapv (fn [{:keys [params]}]
          (let [{:keys [fixed rest]} (split-params params)]
            {:params (mapv #(or (hint-type file %) t/unknown) fixed)
             :rest (when rest t/unknown)
             :ret (or (:type (return-hint file (:name parts) params)) t/unknown)}))
        (:arities parts)))

(defn- inline-signature [operator-env sym {:keys [sig sig-pos parts file]} diags]
  (when sig
    (let [normalized (operators/normalize operator-env sig (operator-errors diags file sig-pos))
          arities (:arities (if (= :all (:t normalized)) (:body normalized) normalized))]
      (if (and (seq (:arities parts))
               (let [runtime (source-hint-arities parts file)]
                 (some (fn [arity]
                         (nil? (if (:keyword-regex? arity)
                                 (t/keyword-regex-plan operator-env runtime arity :total)
                                 (t/dispatch-plan runtime arity))))
                       arities)))
        (do (note diags file {:pos sig-pos} "TSP2790"
                  (str "implementation of " sym " does not accept every arity in " (t/show normalized)))
            nil)
        (t/with-declared-unknown-returns normalized {:reason :unknown-return-contract :file (:file file)
                                                     :pos sig-pos :symbol (str sym)})))))

(defn- report-contract-comparison! [diags opts sym file at left right details]
  (case (:comparison details)
    :different (note diags file at "TSP2790"
                     (str "t/sig and s/fdef of " (name sym) " disagree: " left " vs " right)
                     (dissoc details :comparison))
    :inconclusive (when (#{:warning :error} (get-in opts [:levels 'TSP110-01]))
                    (note diags file at "TSP110-01"
                          (str "agreement of t/sig and s/fdef of " (name sym) " is unresolved ("
                               (str/join ", " (sort (map name (:reasons details)))) ")")
                          (assoc (dissoc details :comparison) :severity :warning)))
    nil))

(defn- function-var [env operator-env sym d fd diags opts]
  (let [sig (inline-signature operator-env sym d diags)
        fd (when (or sig (:type fd) (:conflicted? fd)) fd)
        return-only (get-in fd [:type :ret])
        declared (or sig (when-not return-only (:type fd)))
        invalid? (or (operators/invalid? sig) (::incomplete-signature (meta (:sig d))))
        spec-positions (when fd (map #(assoc % :source :fdef) (or (:declarations fd) [(select-keys fd [:file :pos])])))
        sig-position (when sig {:source :sig :file (:file (:file d)) :pos (:sig-pos d)})
        positions (into (if sig-position [sig-position] []) spec-positions)
        comparison (when (and sig fd (not invalid?))
                     (let [result (when (:type fd)
                                    (contract-sources/compare-signatures operator-env sig (:type fd)))]
                       (if (and (:opaque-args? fd) (not= :different (:status result)))
                         {:status :inconclusive :reasons (conj (get result :reasons #{}) :opaque-spec-args)
                          :path (get result :path [:arities])}
                         result)))
        hints (when-not declared
                (hints-sig env (:file d) (:parts d)
                           (fn [at param previous type]
                             (note diags (:file d) at "TSP114-01"
                                   (str "incompatible preconditions on " param ": "
                                        (t/show previous) " and " (t/show type))))))
        inferred (cond-> hints (and hints return-only)
                   (update :arities #(mapv (fn [arity] (assoc arity :ret return-only)) %)))]
    (when (#{:different :inconclusive} (:status comparison))
      (report-contract-comparison! diags opts sym (:file d) (:name (:parts d))
                                   (t/show sig) (if return-only (str ":ret " (t/show return-only)) (t/show (:type fd)))
                                   (cond-> {:comparison (:status comparison)
                                            :type-path (:path comparison)
                                            :related (mapv (fn [position]
                                                             (assoc (dissoc position :source) :message
                                                                    (if (= :sig (:source position)) "t/sig declaration" "s/fdef declaration")))
                                                           positions)}
                                     (:reasons comparison) (assoc :reasons (:reasons comparison)))))
    (cond-> {:parts (:parts d) :pfile (:file d) :definition (:definition d) :bindings (:bindings d)
             :type (cond-> (or declared inferred)
                     (next (:arities declared)) (vary-meta assoc ::t/written-overloads true))
             :contract (select-keys (or sig-position fd) [:file :pos])
             :source (cond sig :sig fd :fdef :else :hints)
             :return-only? (boolean (and return-only (not sig)))
             :tagged? (boolean (or (some #(tag-node (:params %)) (:arities (:parts d)))
                                   (tag-node (:name (:parts d)))))
             :complete? (and (not (:incomplete? fd))
                             (if declared
                               (and (not invalid?) (or (nil? comparison) (= :equal (:status comparison))))
                               (and (not (:opaque-args? fd))
                                    (every? (fn [a] (and (not= :unknown (:t (:ret a)))
                                                         (not-any? #(= :unknown (:t %)) (:params a))))
                                            (:arities inferred)))))
             :private? (:private? (:parts d))
             :file (:file (:file d)) :pos (:pos d)}
      (next positions) (assoc :contract-declarations positions)
      (:contract-gaps fd) (assoc :contract-gaps (:contract-gaps fd))
      comparison (assoc :contract-comparison comparison))))

(defn- source-macro-definitions [files]
  (group-by first (for [file files {:keys [form locals]} (::macro-declarations file)
                        :let [sym (var-name file (second (:children form)))]
                        :when sym]
                    [sym (cond-> file (seq locals) (assoc :locals locals)) form])))

(defn- jvm-macro-body [file form]
  (let [[operator test result & extra] (:children form)
        [negation lookup & test-extra] (:children test)
        [keyword compiler-env & lookup-extra] (:children lookup)]
    ;; The JVM compiler's &env has symbols for keys. :ns is a CLJS sentinel.
    (when (and (= 'when (t/core-name file (:val operator)))
               (= 'not (t/core-name file (:val negation)))
               (= :kw (:op keyword)) (= :ns (:val keyword))
               (= :sym (:op compiler-env)) (= '&env (:val compiler-env))
               (= :list (:op form) (:op test) (:op lookup))
               (empty? extra) (empty? test-extra) (empty? lookup-extra)
               (every? plain-dispatch-node? [form operator test negation lookup keyword compiler-env]))
      result)))

(defn- body-splice-macro? [file form]
  (let [[{:keys [params body]} & extra-arities] (:arities (defn-parts form))
        [ampersand parameter & extra-params] (:children params)
        [body & extra-body] body
        expansion (or (:syntax-template body)
                      (:syntax-template (jvm-macro-body file body)))
        [operator splice & extra-forms] (:children expansion)
        [argument & extra-splice] (:children splice)]
    (and (= :vector (:op params)) (= :sym (:op ampersand) (:op parameter) (:op argument))
         (= '& (:val ampersand)) (simple-symbol? (:val parameter))
         (not (#{'& '&env '&form} (:val parameter)))
         (= (:val parameter) (:val argument))
         (= :list (:op expansion)) (= 'do (:val operator)) (= :unquote-splicing (:op splice))
         (every? empty? [extra-arities extra-params extra-body extra-forms extra-splice])
         (every? plain-dispatch-node? [form params ampersand parameter body expansion operator splice argument]))))

(defn- stable-body-splice-macros [files definitions contracts opts]
  (let [configured (into #{} (comp (filter map?) (mapcat keys))
                         [(:macro-contracts opts) (:lint-as opts) (:typespec.check/imported-lint-as opts)])
        candidates (into {} (keep (fn [[sym [[_ file form] & duplicates]]]
                                     (when (and (empty? duplicates)
                                                (not (str/ends-with? (str (:file file)) ".cljs"))
                                                (not (contains? configured sym))
                                                (body-splice-macro? file form))
                                       [sym {:file (:file file) :position (:pos form)}]))) definitions)]
    (when (seq candidates)
      (let [declarations (var-declarations files (set (keys definitions)) false)
            changed? (fn [sym]
                       (let [{:keys [dynamic? root-may-change? root-rebound?]} (get declarations sym)]
                         (or dynamic? root-may-change? root-rebound? (contains? (:vars contracts) sym))))]
        (when-not (some changed? '[clojure.core/when clojure.core/not])
          (into {} (remove (comp changed? key)) candidates))))))

(defn- expand-source-do [file wrappers]
  (let [source (:file file)
        namespace (:ns file)
        required (::parse/required-namespaces file)]
    (letfn [(normalize [form depth]
              (if (and (pos? depth) (= :list (:op form)) (plain-dispatch-node? form))
                (let [[operator & body] (:children form)
                      op (head file form)
                      target (when (symbol? op) (if (qualified-symbol? op) op (symbol (str namespace) (name op))))
                      {:keys [file position]} (get wrappers target)
                      known? (and file (plain-dispatch-node? operator)
                                  (if (= source file)
                                    (neg? (compare ((juxt :row :col) position) ((juxt :row :col) (:pos form))))
                                    (contains? required (symbol (clojure.core/namespace target)))))]
                  (if (or known? (= 'do op))
                    (let [children (into [(if known? (assoc operator :val 'do :synthetic true) operator)]
                                         (map #(normalize % (dec depth))) body)]
                      (cond-> (assoc form :children children)
                        known? (assoc ::source-do-call [target operator])))
                    form))
                form))]
      (when-not (str/ends-with? (str source) ".cljs")
        (let [forms (mapv #(normalize % 16) (:forms file))]
          (when (not= forms (:forms file))
            forms))))))

(defn- expanded-source-do-forms [files definitions contracts opts]
  (when-let [wrappers (not-empty (stable-body-splice-macros files definitions contracts opts))]
    (let [expand (fn [wrappers]
                   (into {} (keep (fn [file]
                                    (when-let [forms (expand-source-do file wrappers)]
                                      [(:file file) forms]))) files))
          initial (expand wrappers)]
      (when (seq initial)
        (let [expanded (mapv (fn [file]
                               (if-let [forms (get initial (:file file))]
                                 (assoc file :forms forms)
                                 file)) files)
              stable (stable-body-splice-macros expanded definitions contracts opts)]
          ;; A previously opaque body may expose mutations of a macro root.
          (if (= wrappers stable) initial (when (seq stable) (expand stable))))))))

(defn lint-as-sources [files]
  (let [indexed (mapv index-load-time-declarations files)
        definitions (source-macro-definitions indexed)
        macros (set (keys definitions))]
    {:vars (var-declarations indexed macros false)
     :macros macros
     :import-forwarders (import-forwarders definitions)}))

(defn build
  "Environment from parsed files: {:specs :vars :macros :key-nss}. Returns [env diagnostics]."
  ([files] (build files {}))
  ([files contracts] (build files contracts {}))
  ([files contracts opts]
  (let [diags (atom [])
        files (index-source-files (expand-wildcard-refers files) (::load-time-index-cache opts))
        preliminary-macros (source-macro-definitions files)
        expanded-form-index (expanded-source-do-forms files preliminary-macros contracts opts)
        files (if (seq expanded-form-index)
                (mapv (fn [file]
                        (if-let [forms (get expanded-form-index (:file file))]
                          (index-load-time-declarations (assoc file :forms forms))
                          file)) files)
                files)
        macro-definitions (if (seq expanded-form-index) (source-macro-definitions files) preliminary-macros)
        macros (set (keys macro-definitions))
        var-candidates (var-declarations files macros (::capture-reference-declarations opts))
        names (namespace-vars-from-declarations files macros var-candidates)
        forwarders (import-forwarders macro-definitions)
        imports (var-imports files (:ns-defs names) forwarders)
        origins (into {} (keep (fn [target]
                                 (when-let [source (import-origin imports target)]
                                   [target source])))
                      (keys imports))
        names (reduce (fn [env target]
                        (update-in env [:ns-defs (symbol (namespace target))] (fnil conj #{})
                                   (symbol (name target))))
                      (-> names
                          (assoc :var-imports (update-vals origins :source))
                          (update :var-declarations merge (imported-root-overrides var-candidates origins)))
                      (keys imports))
        macros (into macros
                     (keep (fn [[target {:keys [source macro?]}]]
                             (when (or macro? (contains? macros source)) target)))
                     origins)
        files (mapv #(assoc % :defined-symbols (get-in names [:ns-defs (:ns %)])) files)
        source-class-imports (collect-source-class-imports files)
        source-class-names (into (set (keys (:constructors source-class-imports))) (:interface-names source-class-imports))
        literal-var-values (stable-literal-var-values names)
        files (mapv #(assoc (with-source-class-imports % source-class-imports)
                            :literal-var-values literal-var-values)
                    files)
        declarations (update-vals (spec-declarations files) #(vec (sort-by source-position %)))
        seed (update-vals declarations #(dissoc (peek %) :name :body :pfile))
        parsed-specs (update-vals declarations #(mapv (partial checked-spec-declaration seed diags opts) %))
        specs (into {} (for [[name candidates] (sort-by key parsed-specs)]
                         [name (reconcile-key-spec name candidates diags opts)]))
        spec-definitions (reduce-kv (fn [defs name spec]
                                     (if (:conflicted? spec) (dissoc defs name) defs)) seed specs)
        acc (reduce (fn [acc file] (collect-file acc file spec-definitions diags opts))
                    {:specs specs :defns {} :protocols {}} files)
        type-env (assoc names :specs (:specs acc) :protocols (:protocols acc)
                        :source-class-names source-class-names
                        :source-class-imports source-class-imports)
        slot-data (associated/read-declarations
                    (update type-env :specs #(merge (:schema-specs contracts) (:specs contracts) %))
                    (:associated-types opts))
        _ (swap! diags into (:diagnostics slot-data))
        type-env (assoc type-env :associated-types (:registry slot-data))
        contracts (externs/normalize-contracts type-env contracts)
        operator-env (assoc type-env :specs (merge (:specs contracts) (:specs acc)))
        reconciled-fdefs (reconcile-fdefs operator-env (:fdef-declarations acc) diags opts)
        method-data (associated/method-contracts operator-env (:declarations slot-data) reconciled-fdefs)
        _ (swap! diags into (:diagnostics method-data))
        fdefs (into {} (filter (fn [[_ d]] (or (:type d) (:conflicted? d)))) reconciled-fdefs)
        opaque-fdefs (into {} (keep (fn [[sym d]] (when (:opaque-args? d) [sym (select-keys d [:file :pos])]))) reconciled-fdefs)
        spec-gaps (into (vec (:spec-gaps acc)) (mapcat :contract-gaps) (mapcat val parsed-specs))
        registrations (registry-sites files)
        spec-mutations (into {} (map (juxt :key identity))
                             (sort-by source-position (filter :runtime? registrations)))
        {:keys [multimethod-declarations multimethod-registrations]} (collect-multimethods files)
        env (assoc names :specs (:specs acc) :spec-gaps (vec (sort-by source-position (distinct spec-gaps)))
                   :spec-mutations spec-mutations
                   :validation-specs (validation-specs registrations parsed-specs spec-mutations
                                                      (when (set? (:validated-specs opts)) (:validated-specs opts)))
                   :protocol-gaps (:protocol-gaps acc)
                   :opaque-fdefs opaque-fdefs
                   :macros macros :macro-definitions macro-definitions :import-forwarders forwarders
                   ::expanded-source-forms expanded-form-index
                   :root-definitions (:root-definitions acc)
                   :protocols (:protocols acc)
                   :associated-types (:registry slot-data)
                   :record-classes (:records source-class-imports)
                   :source-class-names source-class-names
                   :source-class-imports source-class-imports
                   :atom-initializers (into {} (filter (fn [[sym]] (= 1 (get-in acc [:root-definitions sym]))))
                                            (:atom-initializers acc))
                   :multimethod-declarations multimethod-declarations
                   :multimethod-registrations multimethod-registrations
                   :multimethod-dispatches (into {}
                                                 (for [[sym [{:keys [selector]} :as declarations]] multimethod-declarations
                                                       :when (and selector (= 1 (count declarations))
                                                                  (not (contains? (:root-definitions acc) sym)))]
                                                   [sym selector]))
                   :key-nss (set (keep namespace (keys (:specs acc)))))
        conditional-vars (mapv (fn [[sym d]] [sym (function-var env operator-env sym d (get reconciled-fdefs sym) diags opts)])
                               (:conditional-defns acc))
        conditional-sites (into {} (map (fn [[sym v]] [[(:file v) (:pos (:definition v))] (assoc v :sym sym)]))
                                conditional-vars)
        vars (into (into {} (filter (fn [[sym _]] (= 1 (get-in acc [:root-definitions sym])))) conditional-vars)
                   (for [[sym d] (:defns acc)
                         :let [fd (get fdefs sym)]]
                     [sym (if (contains? d :factory-arity)
                            (cond-> (factory-var env sym d fd diags)
                              (:prior-defn d) (assoc :prior-defn
                                                     (function-var env operator-env sym (:prior-defn d) nil diags opts)))
                            (function-var env operator-env sym d (get reconciled-fdefs sym) diags opts))]))
        only-fdef (for [[sym fd] fdefs :when (not (contains? vars sym))]
                    [sym (cond-> {:type (cond-> (or (:type fd) t/unknown)
                                        (next (get-in fd [:type :arities])) (vary-meta assoc ::t/written-overloads true))
                                  :source :fdef :file (:file fd) :pos (:pos fd)}
                           (or (:opaque-args? fd) (:incomplete? fd)) (assoc :complete? false)
                           (:contract-gaps fd) (assoc :contract-gaps (:contract-gaps fd))
                           (:declarations fd) (assoc :contract-declarations (mapv #(assoc % :source :fdef) (:declarations fd))))])]
    (let [vars (merge (into vars only-fdef)
                      (protocol-vars (:interfaces acc) fdefs diags :interface)
                      (merge-with merge
                                  (protocol-vars (:protocols acc) fdefs diags :protocol)
                                  (:vars method-data)))
          [env ext-diags] (externs/merge-contracts (assoc env :vars vars :conditional-functions conditional-sites)
                                                 contracts #(source-hint-arities (:parts %) (:pfile %)))
          {:keys [diagnostics] :as recursion} (recursive/analyze (:specs env))]
      (when (true? (:brands opts))
        (brand-conflicts! diags (concat (vals (:vars env)) (vals (:specs env))
                                       (vals (:vars contracts)) (vals (:specs contracts)))))
      [(assoc env :recursive-types (dissoc recursion :diagnostics))
       (into (into @diags ext-diags) diagnostics)]))))
