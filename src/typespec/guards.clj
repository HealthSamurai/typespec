(ns typespec.guards
  "Compile guard bodies to bounded recipes over the type of a stable argument."
  (:require [clojure.string :as str]
            [typespec.length :as length]
            [typespec.types :as t])
  (:import [java.lang.reflect Modifier]
           [java.util IdentityHashMap]))

(def ^:private predicates
  {'clojure.core/string? [:string string?] 'clojure.core/keyword? [:keyword keyword?]
   'clojure.core/number? [:number number?] 'clojure.core/int? [:int int?]
   'clojure.core/pos-int? [:int pos-int?] 'clojure.core/nat-int? [:int nat-int?]
   'clojure.core/neg-int? [:int neg-int?]
   'clojure.core/map? [:map map?] 'clojure.core/vector? [:vector vector?]
   'clojure.core/set? [:set set?] 'clojure.core/seq? [:seq seq?]
   'clojure.core/boolean? [:boolean boolean?]
   'clojure.core/symbol? [:symbol symbol?]})

(def exact-number-predicates
  {'decimal? decimal? 'ratio? ratio? 'rational? rational?})

(def ^:private flow-heads
  '#{clojure.core/and clojure.core/or clojure.core/not clojure.core/if clojure.core/if-not
     clojure.core/when clojure.core/when-not clojure.core/do clojure.core/let clojure.core/throw})

(def ^:private dynamic-heads
  '#{clojure.core/with-redefs clojure.core/with-redefs-fn clojure.core/alter-var-root
     clojure.core/binding clojure.core/set! clojure.core/eval clojure.core/load-string
     clojure.spec.alpha/def})

(def ^:private spec-constructors
  '#{clojure.spec.alpha/and clojure.spec.alpha/or clojure.spec.alpha/nilable
     clojure.spec.alpha/spec clojure.spec.alpha/nonconforming clojure.spec.alpha/tuple
     clojure.spec.alpha/int-in clojure.spec.alpha/coll-of clojure.spec.alpha/map-of
     clojure.spec.alpha/keys clojure.spec.alpha/merge})

(defn- literal? [node]
  (#{:kw :str :num :bool :nil} (:op node)))

(def ^:dynamic *proof-reads* nil)

(defn summary [env sym]
  (let [result (get (:guards env) sym)]
    (when *proof-reads* (vswap! *proof-reads* assoc sym result))
    result))

(defn unary-type-test [head]
  (cond
    (#{'clojure.core/pos? 'clojure.core/neg? 'clojure.core/zero?} head) [:numeric-sign (symbol (name head))]
    (= 'clojure.core/NaN? head) [:floating-kind :nan]
    (= 'clojure.core/infinite? head) [:floating-kind :infinite]
    (= 'clojure.core/integer? head) [:integer]
    (#{'clojure.core/double? 'clojure.core/float?} head) [:floating (symbol (name head))]
    (and (= "clojure.core" (some-> head namespace)) (exact-number-predicates (symbol (name head))))
    [:exact-number (symbol (name head))]
    (= 'clojure.core/some? head) [:nil false]
    (= 'clojure.core/nil? head) [:nil true]
    (#{'clojure.core/true? 'clojure.core/false?} head) [:boolean-identity (= head 'clojure.core/true?)]
    (and (= "clojure.core" (some-> head namespace))
         (t/qualification-target (symbol (name head))))
    [:qualification (t/qualification-target (symbol (name head)))]
    (= 'clojure.core/bytes? head) [:class "[B"]
    (= 'clojure.core/char? head) [:class "java.lang.Character"]
    (= 'clojure.core/uuid? head) [:class "java.util.UUID"]
    (= 'clojure.core/uri? head) [:class "java.net.URI"]
    (= 'clojure.core/seqable? head) [:seqable]
    (= 'clojure.core/sequential? head) [:class "clojure.lang.Sequential"]
    (= 'clojure.core/counted? head) [:class "clojure.lang.Counted"]
    (and (= "clojure.core" (some-> head namespace))
         (t/collection-interface-predicates (symbol (name head))))
    [:class (t/collection-interface-predicates (symbol (name head)))]
    (= 'clojure.core/map-entry? head) [:class "java.util.Map$Entry"]
    (= 'clojure.core/ifn? head) [:class "clojure.lang.IFn"]
    (= 'clojure.core/fn? head) [:class "clojure.lang.Fn"]
    (= 'clojure.core/coll? head) [:class "clojure.lang.IPersistentCollection"]
    (predicates head) [:predicate head]))

(defn- supported-body? [body unsupported?]
  (loop [pending (list (seq body)) remaining 256]
    (if-let [nodes (first pending)]
      (let [node (first nodes)]
        (when (and (pos? remaining) (not (unsupported? node)))
          (let [siblings (next nodes)
                children (seq (:children node))]
            (recur (cond-> (next pending) siblings (conj siblings) children (conj children))
                   (dec remaining)))))
      true)))

(defn- reduce-plan [step initial plan]
  (loop [nodes (list plan), pending nil, accumulated initial]
    (if nodes
      (let [node (first nodes)
            result (step accumulated node)]
        (if (reduced? result)
          @result
          (let [siblings (next nodes)
                children (when (vector? node) (seq node))]
            (if children
              (recur children (if siblings (cons siblings pending) pending) result)
              (recur siblings pending result)))))
      (if-let [siblings (first pending)]
        (recur siblings (next pending) accumulated)
        accumulated))))

(defn- plan-within-budget? [plan]
  (not (neg? (reduce-plan (fn [remaining _]
                            (if (pos? remaining) (dec remaining) (reduced -1)))
                          256 plan))))

(defn- cached-head-resolver [resolve-head]
  (let [^IdentityHashMap heads (IdentityHashMap. 8)
        missing (Object.)]
    (fn [node]
      (if (= :list (:op node))
        (let [head (.getOrDefault heads node missing)]
          (if (identical? head missing)
            (let [resolved (resolve-head node)]
              (.put heads node resolved)
              resolved)
            head))
        (resolve-head node)))))

(defn- compile-body-in-scope
  "The resolver returns the actual var symbol for a head, without loading it.
  Scope entries either identify the original parameter or hold a saved condition recipe."
  [{:keys [resolve-head class-name macro? callable? membership-values java-list-empty-call? valid-predicate
           keyword-tests?]}
   initial-scope body projected-params]
  (let [resolve-head (if (and projected-params (< 1 (count projected-params)))
                       (cached-head-resolver resolve-head)
                       resolve-head)
        unsupported? (fn [node]
                       (or (some #(#{'t/cast 't/any} (:val (first (:children %)))) (:directives node))
                           (let [head (resolve-head node)]
                             (or (dynamic-heads head)
                                 (and (macro? head) (not (flow-heads head))
                                      (not (and valid-predicate (spec-constructors head))))))))]
    (when (supported-body? body unsupported?)
      (letfn [(argument? [scope node]
                (and (= :sym (:op node)) (= :argument (get scope (:val node)))))
              (argument-call? [scope node operator]
                (let [[head argument & more] (:children node)]
                  (and (= :list (:op node)) (empty? more)
                       (not (contains? scope (:val head)))
                       (= operator (resolve-head node))
                       (argument? scope argument))))
              (list-empty-on-argument? [scope node]
                (let [[head argument & more] (:children node)]
                  (and java-list-empty-call? (= :list (:op node)) (empty? more)
                       (not (contains? scope (:val head)))
                       (argument? scope argument) (java-list-empty-call? node))))
              (argument-key [scope node]
                (when (= :list (:op node))
                  (let [[head a b & more] (:children node)]
                    (cond
                      (and (= :kw (:op head)) (nil? b) (argument? scope a)) (:val head)
                      (and (= :kw (:op b)) (empty? more) (argument? scope a)
                           (not (contains? scope (:val head)))
                           (= 'clojure.core/get (resolve-head node))) (:val b)))))
              (equality [scope expression literal]
                (when (literal? literal)
                  (let [value (:val literal)]
                    (or (when (argument? scope expression) [:equal value])
                        (when (and (integer? value) (argument-call? scope expression 'clojure.core/count)) [:count-equal value])
                        (when (and (string? value)
                                   (or (argument-call? scope expression 'clojure.core/namespace)
                                       (and (= :sym (:op expression))
                                            (= [:namespace] (get scope (:val expression))))))
                          [:namespace-equal value])
                        (when (keyword? value)
                          (when-let [key (argument-key scope expression)]
                            [:key-equal {:key key :value value}]))))))
              (recipe [scope node]
                (cond
                  (literal? node) [:constant (boolean (:val node))]
                  (= :sym (:op node)) (let [value (get scope (:val node))]
                                        (cond (= :argument value) [:truth]
                                              (vector? value) value
                                              :else [:opaque]))
                  (not= :list (:op node)) [:opaque]
                  :else
                  (let [[operator a b c & tail] (:children node)
                        head (when-not (contains? scope (:val operator)) (resolve-head node))
                        args (rest (:children node))]
                    (case head
                      (clojure.core/and clojure.core/or)
                      [(if (= head 'clojure.core/and) :and :or) (mapv #(recipe scope %) args)]
                      clojure.core/not (if (= 1 (count args)) [:not (recipe scope a)] [:opaque])
                      (clojure.core/if clojure.core/if-not)
                      (if (and b (empty? tail))
                        (let [test (recipe scope a)
                              otherwise (if c (recipe scope c) [:constant false])]
                          (if (and (= head 'clojure.core/if) (= [:class "java.util.List"] test)
                                   (= [:count-equal 0] otherwise) (list-empty-on-argument? scope b))
                            otherwise
                            [:if (cond->> test (= head 'clojure.core/if-not) (vector :not))
                             (recipe scope b) otherwise]))
                        [:opaque])
                      (clojure.core/when clojure.core/when-not)
                      [:if (cond->> (recipe scope a) (= head 'clojure.core/when-not) (vector :not))
                       (result scope (rest args)) [:constant false]]
                      clojure.core/do (result scope args)
                      clojure.core/throw [:exit]
                      clojure.core/let
                      (if (and (= :vector (:op a)) (even? (count (:children a))))
                        (let [locals (reduce (fn [env [p init]]
                                               (if (= :sym (:op p))
                                                 (assoc env (:val p) (if (argument? env init) :argument (recipe env init)))
                                                 (reduce #(assoc %1 (:val %2) :opaque) env
                                                         (filter #(= :sym (:op %)) (tree-seq :children :children p)))))
                                             scope (partition 2 (:children a)))]
                          (result locals (rest args)))
                        [:opaque])
                      (clojure.core/= clojure.core/not=)
                      (if-let [plan (and (= 2 (count args))
                                         (or (equality scope a b) (equality scope b a)))]
                        (cond->> plan
                          (= head 'clojure.core/not=) (vector :not))
                        [:opaque])
                      clojure.core/zero?
                      (if (= 1 (count args))
                        (cond (argument-call? scope a 'clojure.core/count) [:count-equal 0]
                              (argument? scope a) [:numeric-sign 'zero?]
                              :else [:opaque])
                        [:opaque])
                      clojure.core/contains?
                      (if-let [values (when (and membership-values (= 2 (count args)) (argument? scope b)
                                                 (not (contains? scope (:val a))))
                                       (membership-values a))]
                        [:or (mapv #(vector :equal %) values)]
                        [:opaque])
                      clojure.spec.alpha/valid?
                      (if (and (= 2 (count args)) (argument? scope b))
                        (or (when (and valid-predicate
                                       (supported-body? [a] #(and (= :sym (:op %))
                                                                  (contains? scope (:val %)))))
                              (valid-predicate args))
                            (when (= :kw (:op a)) [:spec (:val a)])
                            [:opaque])
                        [:opaque])
                      clojure.core/instance?
                      (if-let [class (and (= 2 (count args)) (= :sym (:op a)) (argument? scope b)
                                          (not (contains? scope (:val a))) (class-name (:val a)))]
                        [:class class] [:opaque])
                      (if (and (= 1 (count args)) (argument? scope a))
                        (or (when (and keyword-tests? (= :kw (:op operator))
                                       (every? #(empty? (:directives %)) [node operator a]))
                              [:key-truth (:val operator)])
                            (unary-type-test head)
                            (cond
                              (= 'clojure.core/empty? head) [:count-equal 0]
                              (#{'clojure.core/seq 'clojure.core/not-empty} head) [:not [:count-equal 0]]
                              (= 'clojure.core/namespace head) [:namespace]
                              (= 'clojure.string/blank? head) [:blank]
                              (callable? head) [:call head]
                              :else [:opaque]))
                        [:opaque])))))
              (result [scope forms]
                (if-let [form (last forms)] (recipe scope form) [:constant false]))
              (bounded-plan [scope]
                (let [plan (result scope body)]
                  (when (plan-within-budget? plan) plan)))]
        (if projected-params
          (mapv #(bounded-plan (assoc initial-scope % :argument)) projected-params)
          (bounded-plan initial-scope))))))

(defn compile-body
  ([compiler aliases body]
   (compile-body-in-scope compiler (zipmap aliases (repeat :argument)) body nil))
  ([compiler params body argument]
   (compile-body-in-scope compiler (assoc (zipmap params (repeat :opaque)) argument :argument) body nil)))

(defn compile-projections [compiler params body]
  (compile-body-in-scope compiler (zipmap params (repeat :opaque)) body params))

(defn- add-plan-dependencies [found plan]
  (reduce-plan (fn [found node]
                 (if-some [dependency (when (and (vector? node) (= :call (nth node 0 nil)))
                                        (nth node 1 nil))]
                   (conj! found dependency)
                   found))
               found plan))

(defn dependencies
  ([plan] (persistent! (add-plan-dependencies (transient #{}) plan)))
  ([plan other-plans]
   (persistent! (reduce add-plan-dependencies (add-plan-dependencies (transient #{}) plan) other-plans))))

(defn useful? [plan]
  (reduce-plan (fn [_ node]
                 (if (and (vector? node) (#{:truth :nil :predicate :qualification :namespace :namespace-equal :blank :equal :count-equal
                                            :numeric-sign :floating-kind :exact-number :integer :fixed-range :floating :key-equal :key-truth :class :seqable :spec :call :boolean-identity}
                                          (nth node 0 nil)))
                   (reduced true)
                   false))
               false plan))

(defn leading-truth-projection [{[op tests] :plan}]
  (when (and (= :and op) (= [:truth] (first tests)) (next tests))
    ;; A falsy first argument returns immediately, whatever follows it.
    {:mode :checked :domain t/unknown :plan [:and [[:truth] [:opaque]]]}))

(defn evidence-type?
  "A source type can support an independent proof when expansion has no unchecked leaves."
  ([env ty] (evidence-type? env ty false))
  ([env ty allow-any?]
   (let [budget (volatile! 256)]
     (letfn [(known? [ty seen]
               (and (not (neg? (vswap! budget dec)))
                    (case (:t ty)
                      (:prim :lit :nil :never) true
                      :any allow-any?
                      :class (some? (t/load-class (:name ty)))
                      :brand (known? (t/brand-base env ty) seen)
                      :ref (let [k (:name ty) entry (get-in env [:specs k])]
                             (and entry (not= :extern (:source entry)) (not (seen k))
                                  (known? (:type entry) (conj seen k))))
                      (:union :merge) (every? #(known? % seen) (:types ty))
                      :map (every? #(known? % seen) (concat (vals (:req ty)) (vals (:opt ty))))
                      :map-of (every? #(known? % seen) [(:k ty) (:v ty)])
                      :coll (known? (:of ty) seen)
                      false)))]
       (boolean (known? ty #{}))))))

(defn proves? [env actual expected]
  (and (evidence-type? env actual) (evidence-type? env expected true)
       (binding [t/*strict-shapes* true]
         (letfn [(proof [actual expected depth]
                   (and (< depth 16)
                        (every? (fn [a]
                                  (some (fn [e]
                                          (and (t/sub? env a e)
                                               (case (:t e)
                                                 :map (every? (fn [[k field]]
                                                                (when-let [value (or (get (:req a) k) (get (:opt a) k))]
                                                                  (proof value field (inc depth))))
                                                              (concat (:req e) (:opt e)))
                                                 :map-of (and (= :map-of (:t a))
                                                              (proof (:k a) (:k e) (inc depth))
                                                              (proof (:v a) (:v e) (inc depth)))
                                                 :coll (and (= :coll (:t a))
                                                            (if (:items e)
                                                              (every? true? (map #(proof %1 %2 (inc depth)) (:items a) (:items e)))
                                                              (proof (:of a) (:of e) (inc depth))))
                                                 true)))
                                        (t/members env expected)))
                                (t/members env actual))))]
           (or (= t/never actual) (proof actual expected 0))))))

(defn input-type [ty]
  (if (:platform ty) (t/union (dissoc ty :platform) t/nil-t) ty))

(defn- literal-type [v]
  (if (nil? v) t/nil-t (t/lit v)))

(defn- value-kind [{:keys [t kind name]}]
  (case t
    :prim name
    (:map :map-of) :map
    :coll (or kind :coll)
    nil))

(defn- standard-collection-kind [type]
  ;; Only concrete persistent implementations exclude other collection
  ;; interfaces. An arbitrary user type may implement several of them.
  (case (:jvm-class type)
    ("clojure.lang.AMapEntry" "clojure.lang.MapEntry") (when (:map-entry? type) :vector)
    ("clojure.lang.PersistentVector" "clojure.lang.APersistentVector$SubVector") :vector
    ("clojure.lang.PersistentArrayMap" "clojure.lang.PersistentHashMap"
     "clojure.lang.PersistentTreeMap") :map
    ("clojure.lang.PersistentHashSet" "clojure.lang.PersistentTreeSet") :set
    ("clojure.lang.PersistentList" "clojure.lang.PersistentList$EmptyList"
     "clojure.lang.Cons" "clojure.lang.LazySeq" "clojure.lang.LongRange" "clojure.lang.StringSeq"
     "clojure.lang.Range" "clojure.lang.Repeat" "clojure.lang.Iterate" "clojure.lang.Cycle" "clojure.lang.ChunkedCons"
     "clojure.lang.APersistentVector$Seq" "clojure.lang.APersistentVector$RSeq"
     "clojure.lang.APersistentMap$KeySeq" "clojure.lang.APersistentMap$ValSeq" "clojure.lang.PersistentTreeMap$Seq"
     "clojure.lang.PersistentVector$ChunkedSeq" "clojure.lang.ArraySeq" "clojure.lang.PersistentArrayMap$Seq") :seq
    (cond
      (and (= :seq (:kind type)) (= :hash (:map-storage type))) :seq
      (and (#{:map :map-of} (:t type)) (or (:fresh type) (:plain-map? type)) (not (:record type))) :map)))

(defn- definitely-disjoint? [a b]
  (let [scalars #{:string :keyword :symbol :boolean :number :int :double}
        numbers #{:number :int :double}
        collections #{:map :vector :set :seq :coll}
        non-collection-scalar? (fn [type kind]
                                 (or (#{:string :keyword :symbol :boolean :double} kind)
                                     (and (= :int kind) (or (:fixed-int? type) (:int-range type)))))
        left (value-kind a)
        right (value-kind b)]
    ;; A Number or BigInteger subclass can implement a collection interface.
    (or (and (or (numbers right) (#{:map :vector :set :seq} right))
             (when-let [kind (standard-collection-kind a)] (not= right kind)))
        (and (non-collection-scalar? a left) (collections right))
        (and (collections left) (non-collection-scalar? b right))
        (and (scalars left) (scalars right) (not= left right)
             (not (and (numbers left) (numbers right)))))))

(def ^:private vague-tags #{:any :unknown :rigid :var :ivar :all})

(defn- truth-split [leaf]
  (case (:t leaf)
    (:any :unknown :rigid :var :ivar :all :some :brand) [leaf leaf]
    :class (let [^Class cls (t/load-class (:name leaf))]
             (if (and cls (not (.isAssignableFrom cls Boolean)))
               [leaf t/never] [leaf leaf]))
    :nil [t/never leaf]
    :lit (if (:val leaf) [leaf t/never] [t/never leaf])
    :prim (if (= :boolean (:name leaf)) [(t/lit true) (t/lit false)] [leaf t/never])
    [leaf t/never]))

(defn fixed-integer-parts [{:keys [t name val fixed-int? int-range ambiguous-number-box?] :as leaf}]
  (let [possible [t/fixed-integer-type leaf]
        accepted [leaf t/never]
        rejected [t/never leaf]]
    (case t
      :never [leaf leaf]
      :nil rejected
      :lit (cond
             fixed-int? accepted
             (and ambiguous-number-box? (integer? val)) [(t/fixed-integer-match val t/fixed-integer-type) leaf]
             (int? val) accepted
             :else rejected)
      :prim (cond
              (#{"java.lang.Float" "java.lang.Double"} (or (:java-boxed-class leaf) (:name leaf))) rejected
              (or fixed-int? int-range) accepted
              (#{:int :number :inst} name) possible
              :else rejected)
      :class (if-let [^Class cls (t/load-class name)]
               (if (some #(.isAssignableFrom cls %) [Byte Short Integer Long]) possible rejected)
               possible)
      (:coll :map :map-of :atom :fn) rejected
      possible)))

(defn fixed-integer-range-parts [leaf target]
  (let [[fixed nonfixed] (fixed-integer-parts leaf)
        [start end] (:int-range target)]
    (cond
      (= t/never fixed) [t/never nonfixed]
      (= :lit (:t fixed)) (if (and (<= start (:val fixed)) (< (:val fixed) end))
                            [fixed nonfixed] [t/never leaf])
      (not= t/never nonfixed) [target leaf]
      :else
      (let [[lower upper] (or (:int-range fixed) [Long/MIN_VALUE (inc' Long/MAX_VALUE)])
            boxed (:java-boxed-class leaf)
            refine (fn [a b]
                     (let [part (t/fixed-int-range a b)]
                       (cond-> (t/with-assumption part (t/assumption leaf))
                         (and boxed (:int-range part)) (assoc :java-boxed-class boxed))))]
        (cond
          (or (<= upper start) (<= end lower)) [t/never leaf]
          (and (<= start lower) (<= upper end)) [leaf t/never]
          :else [(refine (max lower start) (min upper end))
                 (t/union (refine lower (min upper start))
                          (refine (max lower end) upper))])))))

(defn floating-kind [n]
  ;; Both predicates take a double. Even an exact decimal can overflow
  ;; during this conversion.
  (let [d (double n)]
    (cond (Double/isNaN d) :nan (Double/isInfinite d) :infinite :else :finite)))

(defn- floating-kind-parts [kind leaf]
  (let [known (or (:floating-kind leaf)
                  (when (and (= :lit (:t leaf)) (number? (:val leaf))
                             (not (:ambiguous-number-box? leaf)))
                    (floating-kind (:val leaf)))
                  (when (or (:fixed-int? leaf) (:int-range leaf)) :finite))]
    (cond
      (= known kind) [leaf t/never]
      known [t/never leaf]
      :else [leaf leaf])))

(defn numeric-sign-parts [sign leaf]
  (let [[predicate range] (case sign
                            zero? [zero? (t/fixed-int-range 0 1)]
                            pos? [pos? (t/fixed-integer-predicate-range 'pos-int?)]
                            neg? [neg? (t/fixed-integer-predicate-range 'neg-int?)])]
    (cond
      (and (= :lit (:t leaf)) (number? (:val leaf)))
      (if (predicate (:val leaf)) [leaf t/never] [t/never leaf])
      (:floating-sign leaf)
      (if (= sign (:floating-sign leaf)) [leaf t/never] [t/never leaf])
      (or (:fixed-int? leaf) (:int-range leaf))
      (fixed-integer-range-parts leaf range)
      (and (= :int (:name leaf)) (= :int (t/class->prim (:java-boxed-class leaf))))
      (fixed-integer-range-parts (assoc leaf :fixed-int? true) range)
      :else [leaf leaf])))

(declare class-split)

(defn qualification-parts [env target leaf]
  (cond
    (= t/never leaf) [t/never t/never]
    (#{:lit :nil} (:t leaf)) (if (t/sub? env leaf target) [leaf t/never] [t/never leaf])
    :else
    (let [targets (t/members env target)]
      (if-let [arm (first (filter #(proves? env leaf (dissoc % :qualified?)) targets))]
        (if-some [qualified? (:qualified? arm)]
          (if-some [known (t/name-qualification leaf)]
            (if (= qualified? known) [leaf t/never] [t/never leaf])
            [arm (assoc arm :qualified? (not qualified?))])
          [leaf t/never])
        (if (every? #(or (definitely-disjoint? leaf %)
                         (and (= :class (:t leaf))
                              (= t/never (first (class-split env leaf (t/prim->class (:name %)))))))
                    targets)
          [t/never leaf]
          [target leaf])))))

(defn namespace-parts [env leaf]
  ;; An unqualified identifier returns nil, but a nil receiver throws.
  (cond
    (= :nil (:t leaf)) [t/never t/never]
    (proves? env leaf (t/qualification-target 'ident?))
    (qualification-parts env (t/qualification-target 'qualified-ident?) leaf)
    :else [leaf leaf]))

(defn namespace-equality-parts [value leaf]
  (cond
    (#{:never :nil} (:t leaf)) [t/never t/never]
    (and (= :lit (:t leaf)) (ident? (:val leaf)))
    (if (= value (namespace (:val leaf))) [leaf t/never] [t/never leaf])
    (and (= :prim (:t leaf)) (#{:keyword :symbol} (:name leaf)))
    (if-some [scope (::t/identifier-namespace leaf)]
      (if (= value scope) [leaf t/never] [t/never leaf])
      (if (false? (:qualified? leaf))
        [t/never leaf]
        [(assoc leaf :qualified? true ::t/identifier-namespace value) leaf]))
    :else [leaf leaf]))

(def ^:private char-sequence-type (t/class-type "java.lang.CharSequence"))

(defn blank-parts [leaf]
  (case (:t leaf)
    :never [leaf leaf]
    :nil [leaf t/never]
    :lit (let [value (:val leaf)]
           (cond
             (false? value) [leaf t/never]
             (string? value) (if (str/blank? value) [leaf t/never] [t/never leaf])
             :else [leaf leaf]))
    [leaf (cond-> leaf
            (= :unknown (:t leaf)) (assoc :non-nil? true :upper-bound char-sequence-type))]))

(defn- guard-input-class ^Class [leaf]
  (let [value (:val leaf)
        class (case (:t leaf)
                :lit (if (number? value) (t/literal-number-class leaf) (some-> value clojure.core/class))
                :class (t/load-class (:name leaf))
                :prim (some-> (or (:java-boxed-class leaf)
                                  (when (#{:string :keyword :symbol :boolean :uuid} (:name leaf))
                                    (t/prim->class (:name leaf)))) t/load-class)
                (some-> (:jvm-class leaf) t/load-class))]
    (when (and class (not (.isPrimitive ^Class class))) class)))

(defn- disjoint-guard-classes? [^Class actual ^Class expected]
  (and (not (.isAssignableFrom actual expected))
       (or (and (not (.isArray actual)) (Modifier/isFinal (.getModifiers actual)))
           (and (not (.isArray expected)) (Modifier/isFinal (.getModifiers expected)))
           (not (or (.isArray actual) (.isArray expected) (.isInterface actual) (.isInterface expected))))))

(def ^:private primitive-array-classes (set (vals t/primitive-array-casts)))

(defn incompatible-class-test? [class-name leaf]
  ;; A primitive array class has no subtypes. Object, Cloneable and
  ;; Serializable can still refer to one, unlike a reference array.
  (cond
    ;; Both are final and implement neither collection nor callable interfaces.
    (#{"java.util.UUID" "java.net.URI"} class-name)
    (case (:t leaf)
      (:map :map-of :coll :fn :atom :volatile) true
      :prim (and (contains? t/prim->class (:name leaf))
                 (not= class-name (t/prim->class (:name leaf))))
      false)

    (or (primitive-array-classes class-name) (= "java.lang.Character" class-name))
    (case (:t leaf)
      :class (when-let [^Class declared (t/load-class (:name leaf))]
               (not (.isAssignableFrom (if (= Character/TYPE declared) Character declared)
                                       (t/load-class class-name))))
      :lit (not (and (= "java.lang.Character" class-name) (char? (:val leaf))))
      (:coll :map :map-of :fn :atom) true
      :prim (contains? t/prim->class (:name leaf))
      false)
    (primitive-array-classes (:name leaf))
    (when-let [^Class target (t/load-class class-name)]
      (not (.isAssignableFrom target (t/load-class (:name leaf)))))))

(defn- known-function? [leaf]
  ;; A bare callable signature can also describe data implementing IFn.
  (and (= :fn (:t leaf))
       (or (::t/native-closure (meta leaf)) (::t/core-function (meta leaf)))))

(def ^:private collection-interfaces (set (vals t/collection-interface-predicates)))

(defn seqable-class? [^Class cls]
  (or (.isArray cls)
      (some #(.isAssignableFrom ^Class % cls)
            [clojure.lang.Seqable java.lang.Iterable java.lang.CharSequence java.util.Map])))

(defn- seqable-parts [leaf]
  (let [^Class actual (guard-input-class leaf)]
    (cond
      (= :lit (:t leaf)) (if (seqable? (:val leaf)) [leaf t/never] [t/never leaf])
      (or (#{:nil :coll :map :map-of} (:t leaf))
          (and (= :prim (:t leaf)) (#{:coll :seq :vector :set :map :string} (:name leaf)))
          (and actual (seqable-class? actual))) [leaf t/never]
      (or (known-function? leaf) (t/cell-classes (:t leaf)) (:delay-result leaf)
          (and (= :prim (:t leaf)) (#{:boolean :keyword :symbol :uuid} (:name leaf)))
          (:typespec.check/transient-kind leaf)
          (:fixed-int? leaf) (:int-range leaf) (= :double (:name leaf))
          (and actual (or (::t/exact-jvm-class (meta leaf))
                          (Modifier/isFinal (.getModifiers actual))))) [t/never leaf]
      ;; Open JVM types such as Number may also implement Seqable. Keep the
      ;; original type and record the extra capability only on the true branch.
      (and (= :prim (:t leaf)) (#{:number :int :inst} (:name leaf)))
      (if (:seqable-element leaf) [leaf t/never] [(assoc leaf :seqable-element t/unknown) leaf])
      (vague-tags (:t leaf)) [t/seqable-type (t/non-nil-leaf leaf)]
      :else [leaf leaf])))

(defn non-seqable-input? [leaf]
  (and (not (#{:never :nil :coll :map :map-of} (:t leaf)))
       (= t/never (first (seqable-parts leaf)))))

(defn counted-status [member]
  (let [kind (or (:kind member) (when (= :prim (:t member)) (:name member)))
        ^Class actual (guard-input-class member)]
    (cond
      (or (#{:vector :set :map} kind) (#{:map :map-of} (:t member))
          (and actual (.isAssignableFrom clojure.lang.Counted actual))) :counted
      (or (= :nil (:t member)) (= :string kind) (known-function? member)
          (t/cell-classes (:t member)) (:delay-result member)
          (= :seq (standard-collection-kind member))
          (and actual (or (= :lit (:t member))
                          (::t/exact-jvm-class (meta member))
                          (Modifier/isFinal (.getModifiers actual))))) :uncounted
      :else :unknown)))

(defn sequential-marker-parts [leaf]
  ;; Sequential is only a marker. Keep the unknown value gradual for
  ;; operations such as count, but remember a successful interface test.
  (let [marker (t/class-type "clojure.lang.Sequential")]
    (if (and (:non-nil? leaf) (= marker (:upper-bound leaf)))
      [leaf t/never]
      [(assoc (if (= :unknown (:t leaf)) leaf t/unknown)
              :non-nil? true :upper-bound marker) leaf])))

(defn- class-split [env leaf class-name]
  (let [target (t/class-type class-name)
        ^Class expected (t/load-class class-name)
        ^Class actual (when (and expected (not (:platform leaf))) (guard-input-class leaf))]
    (cond
      (= :nil (:t leaf)) [t/never leaf]
      (= "java.lang.Object" class-name) [leaf (if (vague-tags (:t leaf)) t/nil-t t/never)]
      (incompatible-class-test? class-name leaf) [t/never leaf]
      (= "clojure.lang.Counted" class-name)
      (case (counted-status leaf)
        :counted [leaf t/never]
        :uncounted [t/never leaf]
        (if (vague-tags (:t leaf)) [target leaf] [leaf leaf]))
      (and (= "clojure.lang.Sequential" class-name) (#{:unknown :any} (:t leaf)))
      (sequential-marker-parts leaf)
      (and (= "clojure.lang.Sequential" class-name)
           (or (#{:vector :sequential} (:kind leaf))
               (and (= :seq (:kind leaf)) (or (:plain-map? (:entry-map leaf))
                                              (= :hash (:map-storage leaf)))))) [leaf t/never]
      (and (= "clojure.lang.Sequential" class-name)
           (or (#{:map :set} (standard-collection-kind leaf))
               (:typespec.check/transient-kind leaf)
               (known-function? leaf) (t/cell-classes (:t leaf)) (:delay-result leaf))) [t/never leaf]
      (and (= "clojure.lang.IPersistentList" class-name)
           (standard-collection-kind leaf) (not (:list-kind? leaf))
           (not (and actual (.isAssignableFrom expected actual)))) [t/never leaf]
      (and (known-function? leaf)
           (#{"java.util.Map$Entry" "clojure.lang.IPersistentCollection"
              "java.lang.Double" "java.lang.Float"} class-name))
      [t/never leaf]
      (and (= "clojure.lang.Fn" class-name)
           (or (::t/native-closure (meta leaf)) (true? (::t/fn-instance (meta leaf)))
               (and (= :prim (:t leaf)) (= :fn (:name leaf)))))
      [leaf t/never]
      (and (= "clojure.lang.Fn" class-name)
           (or (false? (::t/fn-instance (meta leaf))) (standard-collection-kind leaf)
               (#{:keyword :symbol} (:name leaf))))
      [t/never leaf]
      (and (#{"clojure.lang.IFn" "clojure.lang.Fn"} class-name)
           (::t/reified (meta leaf)))
      (if (t/sub? env leaf target) [leaf t/never] [t/never leaf])
      (and (#{"clojure.lang.IFn" "clojure.lang.Fn"} class-name)
           (or (= :seq (standard-collection-kind leaf))
               (t/cell-classes (:t leaf)) (:delay-result leaf) (:future-result leaf)
               (and (= :seq (:kind leaf)) (:plain-map? (:entry-map leaf)))
               (:java-map-content leaf) (:java-factory-list? leaf) (:java-entry-items leaf)
               (and (= :prim (:t leaf))
                    (or (= :double (:name leaf)) (:fixed-int? leaf) (:int-range leaf)))))
      [t/never leaf]
      (and (= "clojure.lang.IFn" class-name)
           (or (= :fn (:t leaf)) (and (= :all (:t leaf)) (= :fn (:t (:body leaf))))
               (#{:map :vector :set} (standard-collection-kind leaf))
               (and (= :prim (:t leaf)) (= :fn (:name leaf)))))
      [leaf t/never]
      (and (= "java.util.Map$Entry" class-name) (standard-collection-kind leaf)
           (not (:map-entry? leaf))) [t/never leaf]
      (and (= "clojure.lang.IPersistentCollection" class-name)
           (= :coll (:t leaf)) (= :vector (:kind leaf))) [leaf t/never]
      (and actual (.isAssignableFrom expected actual)) [leaf t/never]
      (and (= "clojure.lang.Associative" class-name)
           (or (#{:map :map-of} (:t leaf)) (= :vector (:kind leaf)))) [leaf t/never]
      (and (= "clojure.lang.Indexed" class-name) (= :vector (:kind leaf))) [leaf t/never]
      ;; Only rule out extra interfaces for known implementations. A user
      ;; collection can implement several interfaces at the same time.
      (and (collection-interfaces class-name)
           (or (standard-collection-kind leaf) (known-function? leaf)
               (and (= :seq (:kind leaf)) (:plain-map? (:entry-map leaf)))
               (t/cell-classes (:t leaf)) (:delay-result leaf))) [t/never leaf]
      (and actual (or (= :lit (:t leaf)) (::t/exact-jvm-class (meta leaf))
                      (and (.isArray actual) (not (.isArray expected)))
                      (disjoint-guard-classes? actual expected))) [t/never leaf]
      (and (or (= :class (:t leaf))
                (= "clojure.lang.IPersistentCollection" class-name)
                (#{:string :keyword :boolean :symbol} (:name target)))
           (proves? env leaf target)) [leaf t/never]
      (#{:coll :map :map-of} (:t leaf)) [leaf leaf]
      :else [target leaf])))

(defn- predicate-split [env leaf [kind predicate] head]
  (let [target (t/prim kind)
        range (t/fixed-integer-predicate-range (symbol (name head)))]
    (cond
      (= head 'clojure.core/int?) (fixed-integer-parts leaf)
      range (fixed-integer-range-parts leaf range)
      (#{:lit :nil} (:t leaf)) (if (predicate (:val leaf)) [leaf t/never] [t/never leaf])
      ;; The collection interface is independent of the element contract.
      (or (and (= kind :vector) (= :coll (:t leaf)) (= :vector (:kind leaf)))
          (and (= kind :map) (= :map (:t leaf)))) [leaf t/never]
      (known-function? leaf) [t/never leaf]
      (proves? env leaf target) [leaf t/never]
      (and (= :class (:t leaf)) (t/prim-interface kind)
           (= t/never (first (class-split env leaf (t/prim-interface kind))))) [t/never leaf]
      (and (= :class (:t leaf)) (#{:string :keyword :symbol :boolean :number} kind))
      (class-split env leaf (t/prim->class kind))
      (definitely-disjoint? leaf target) [t/never leaf]
      :else [target leaf])))

(def ^:private integer-classes [Byte Short Integer Long clojure.lang.BigInt BigInteger])

(def ^:private numeric-classes
  {'integer? integer-classes
   'decimal? [BigDecimal]
   'ratio? [clojure.lang.Ratio]
   'rational? (conj integer-classes BigDecimal clojure.lang.Ratio)})

(defn- excludes-number-kind? [predicate leaf]
  (or (known-function? leaf) (standard-collection-kind leaf)
      (when-let [^Class actual (guard-input-class leaf)]
        (or (.isArray actual)
            (every? (fn [^Class target]
                      (and (not (.isAssignableFrom target actual))
                           (disjoint-guard-classes? actual target)))
                    (numeric-classes predicate))))))

(defn- exact-number-parts [env predicate leaf]
  (let [target (t/builtin-predicate-type predicate)]
    (cond
      (= t/never leaf) [leaf leaf]
      (#{:lit :nil} (:t leaf))
      (if ((exact-number-predicates predicate) (:val leaf)) [leaf t/never] [t/never leaf])
      (proves? env leaf target) [leaf t/never]
      (excludes-number-kind? predicate leaf) [t/never leaf]
      (and (= :prim (:t leaf))
           (or (#{:string :keyword :symbol :boolean :uuid :double} (:name leaf))
               (and (= :int (:name leaf)) (not= 'rational? predicate))))
      [t/never leaf]
      :else [target leaf])))

(defn integer-parts [env leaf]
  (let [tag (:t leaf)]
    (cond
      (= :never tag) [t/never t/never]
      (#{:lit :nil} (:t leaf)) (if (integer? (:val leaf)) [leaf t/never] [t/never leaf])
      (#{:unknown :any} tag) [t/integer-type leaf]
      (and (#{:prim :class} tag)
           (or (not= :class tag) (t/load-class (:name leaf)))
           (t/sub? env leaf t/integer-type)) [leaf t/never]
      (excludes-number-kind? 'integer? leaf) [t/never leaf]
      (and (= :prim tag) (= :number (:name leaf))) [t/integer-type leaf]
      (or (= :atom tag)
          (and (= :prim tag) (#{:string :keyword :symbol :boolean :double :uuid} (:name leaf))))
      [t/never leaf]
      ;; A BigInteger subclass can implement collection and callable interfaces.
      :else [leaf leaf])))

(defn- floating-parts [env head leaf]
  ;; The same Float can come from a cast or from a nominal class.
  (let [boxed (:java-boxed-class leaf)
        accepted [leaf t/never]
        rejected [t/never leaf]
        double-only? (= 'double? head)
        target (t/builtin-predicate-type head)]
    (cond
      (or (= :nil (:t leaf)) (standard-collection-kind leaf)) rejected
      (and (= :lit (:t leaf)) (not (:ambiguous-number-box? leaf)))
      (if ((if double-only? double? float?) (:val leaf)) accepted rejected)
      (= boxed "java.lang.Double") accepted
      (= boxed "java.lang.Float") (if double-only? rejected accepted)
      (= :double (:name leaf)) accepted
      (or (= :int (:name leaf)) (and (= :lit (:t leaf)) (not (float? (:val leaf))))) rejected
      :else
      (let [[d other] (class-split env leaf "java.lang.Double")]
        (cond
          (= t/never other) accepted
          double-only? (if (= t/never d) rejected [target leaf])
          :else (let [[f other] (class-split env other "java.lang.Float")]
                  (cond
                    (= t/never other) accepted
                    (= t/never d f) rejected
                    :else [target leaf])))))))

(defn- literal-split [env leaf value]
  (let [target (literal-type value)
        integer-match (t/fixed-integer-match value leaf)]
    (cond
      (#{:lit :nil} (:t leaf)) (if (= value (:val leaf)) [leaf t/never] [t/never leaf])
      (and (= :boolean (:name leaf)) (boolean? value)) [target (t/lit (not value))]
      integer-match [integer-match (if (and (not= t/never integer-match)
                                            (= (:int-range leaf) [value (inc' value)]))
                                     t/never
                                     leaf)]
      (and (= :prim (:t leaf)) (not (t/sub? env target leaf))) [t/never leaf]
      (and (or (keyword? value) (string? value) (boolean? value))
           (or (#{:map :map-of :coll :fn} (:t leaf))
               (= :mismatch (:status (t/sub-result env target (or (:upper-bound leaf) leaf))))))
      [t/never leaf]
      :else [target leaf])))

(defn boolean-identity-parts [env value leaf]
  (let [target (t/lit value)]
    (cond
      (= t/never leaf) [leaf leaf]
      (= :lit (:t leaf)) (if (identical? value (:val leaf)) [leaf t/never] [t/never leaf])
      (or (::new-boolean leaf) (= :mismatch (:status (t/sub-result env target leaf))))
      [t/never leaf]
      ;; boolean? and Boolean also include noncanonical boxed instances.
      :else [(t/with-assumption target (t/assumption leaf)) leaf])))

(defn scalar-without-keys?
  "True for modeled scalars on which a keyword lookup always misses."
  [leaf]
  (case (:t leaf)
    :nil true
    :lit (let [value (:val leaf)]
           (or (string? value) (boolean? value) (keyword? value) (symbol? value) (char? value) (int? value)))
    :prim (or (#{:string :boolean :keyword :symbol :char :double} (:name leaf))
              (:fixed-int? leaf) (:int-range leaf)
              (and (= :int (:name leaf)) (= :int (t/class->prim (:as leaf)))))
    false))

(defn- keyword-field-split [env leaf key value]
  (let [required (get-in leaf [:req key])
        field (or required (get-in leaf [:opt key]))]
    (cond
      field
      (let [members (vec (take 65 (t/members env (input-type field))))]
        (if (> (count members) 64)
          [leaf leaf]
          (let [parts (map (fn [member]
                             (if (scalar-without-keys? member)
                               (literal-split env member value)
                               [member member]))
                           members)
                yes (apply t/union (map first parts))
                no (apply t/union (map second parts))]
            [(if (= t/never yes)
               t/never
               (-> leaf (update :opt dissoc key) (assoc-in [:req key] yes)))
             (if (and required (= t/never no))
               t/never
               (assoc-in leaf [(if required :req :opt) key] no))])))

      (or (scalar-without-keys? leaf) (and (:complete-keys? leaf) (not (:map-index leaf))))
      [t/never leaf]

      (and (= :map (:t leaf)) (nil? (:map-index leaf)))
      [(t/assoc-map-field leaf key t/some-t) leaf]

      :else [leaf leaf])))

(defn- count-refinement-shape [member]
  (let [shape (if (:platform member) member (t/count-shape member))]
    (when (or (#{:coll :map-of} (:t shape)) (= :string (:name shape)))
      shape)))

(defn- with-count-bounds [shape lower upper]
  (cond-> (length/with-bounds shape lower upper)
    (and (= :string (:name shape)) (nil? upper) (not (length/constrained? shape)))
    (assoc ::length/guarded-minimum? true)))

(defn- map-count-part [member bounds]
  (let [refined (t/refine-count-bounds member bounds)]
    (when-not (= t/never refined)
      (or refined member))))

(defn- array-count-shape? [member]
  (and (= :class (:t member)) (not (:platform member))
       (str/starts-with? (:name member) "[")))

(defn- array-count-part [member bounds]
  (let [size (:array-length member)
        [lower upper] (length/intersect [[(or size 0) (or size Integer/MAX_VALUE)] bounds])]
    (cond
      (> lower upper) nil
      (= lower upper) (assoc member :array-length lower)
      :else member)))

(defn count-parts
  "Split a collection type by an exact count. A nil part is unreachable."
  [size member]
  (cond
    (= :never (:t member)) [nil nil]
    (= :nil (:t member)) (if (zero? size) [member nil] [nil member])
    (= :map (:t member))
    (if (= [size size] (length/bounds (t/map-length member)))
      [member nil]
      [(map-count-part member [size size]) member])
    (array-count-shape? member)
    [(array-count-part member [size size]) (when-not (= size (:array-length member)) member)]
    :else
    (if-let [shape (count-refinement-shape member)]
      (let [[lo hi] (length/bounds shape)]
        (if (or (< size lo) (and hi (> size hi)))
          [nil member]
          (let [shorter (when (< lo size) (length/with-bounds shape lo (dec' size)))
                longer (when (or (nil? hi) (< size hi)) (with-count-bounds shape (inc' size) hi))]
            [(if (= lo hi) member (length/with-bounds shape size size))
             (if (and shorter longer) (t/union shorter longer) (or shorter longer))])))
      [member member])))

(defn count-order-parts
  "Split a size test into counts below cutoff and counts at or above it."
  [cutoff member]
  (cond
    (= :never (:t member)) [nil nil]
    (= :nil (:t member)) (if (pos? cutoff) [member nil] [nil member])
    (= :map (:t member))
    [(map-count-part member [0 (dec' cutoff)]) (map-count-part member [cutoff nil])]
    (array-count-shape? member)
    [(array-count-part member [0 (dec' cutoff)]) (array-count-part member [cutoff nil])]
    :else
    (if-let [shape (count-refinement-shape member)]
      (let [[lo hi] (length/bounds shape)]
        (cond
          (and hi (< hi cutoff)) [member nil]
          (>= lo cutoff) [nil member]
          :else [(length/with-bounds shape lo (dec' cutoff))
                 (with-count-bounds shape cutoff hi)]))
      [member member])))

(defn- atoms [env [op value] leaf]
  (case op
    :truth (truth-split leaf)
    :nil (let [parts [(t/non-nil-leaf leaf) (if (t/may-be-nil-leaf? leaf) t/nil-t t/never)]]
           (if value (vec (reverse parts)) parts))
    :boolean-identity (boolean-identity-parts env value leaf)
    :predicate (predicate-split env leaf (predicates value) value)
    :qualification (qualification-parts env value leaf)
    :seqable (seqable-parts leaf)
    :namespace (namespace-parts env leaf)
    :namespace-equal (namespace-equality-parts value leaf)
    :blank (blank-parts leaf)
    :class (class-split env leaf value)
    :equal (literal-split env leaf value)
    :key-equal (keyword-field-split env leaf (:key value) (:value value))
    :count-equal (mapv #(or % t/never) (count-parts value leaf))
    :floating-kind (floating-kind-parts value leaf)
    :numeric-sign (numeric-sign-parts value leaf)
    :fixed-range (fixed-integer-range-parts leaf value)
    :integer (integer-parts env leaf)
    :floating (floating-parts env value leaf)
    :exact-number (exact-number-parts env value leaf)
    :spec (let [expected (t/runtime-spec-type env value)]
            (if (evidence-type? env expected)
              [(if (proves? env leaf expected) leaf expected) leaf]
              [leaf leaf]))))

(defn- keys-parts [env member {:keys [required fields extra-plan]} split]
  ;; A complete row proves absence. Open rows may contain additional
  ;; registered keys, so success alone cannot rule out failure.
  (let [shape (if (= :map (:t member)) member {:t :map :req {} :opt {}})
        closed? (:complete-keys? shape)
        extra (filter #(and (qualified-keyword? %) (not (contains? fields %)))
                      (concat (keys (:req shape)) (keys (:opt shape))))]
    (loop [pending (seq (concat (keys fields) extra)) row shape failures (if closed? [] [member])]
      (if-let [k (first pending)]
        (let [present? (contains? (:req row) k)
              must? (or present? (contains? required k))
              value (if present? (get-in row [:req k])
                        (get-in row [:opt k] (if closed? t/never t/unknown)))
              plan (or (get fields k)
                       (if extra-plan (extra-plan k)
                           (when (or (get-in env [:specs k]) (seq (:spec-mutations env)))
                             [:opaque])))
              actual (or (::t/recovered-key-value (meta value)) value)
              [pass fail] (if plan (split plan actual) [value t/never])]
          (if (and must? (= t/never pass))
            [t/never member]
            (recur (next pending)
                   (cond
                     (= t/never pass) (t/dissoc-map-field row k true)
                     must? (t/assoc-map-field row k pass)
                     :else (assoc-in row [:opt k] pass))
                   (cond-> failures
                     (and closed? must? (not present?)) (conj (t/dissoc-map-field row k true))
                     (and closed? (not= t/never fail)) (conj (t/assoc-map-field row k fail))))))
        [row (apply t/union failures)]))))

(defmulti split-collection-spec
  "Collection operations live in the checker. Guard summaries store only data
  and the split callback shares the enclosing guard's recursion budget."
  (fn [plan _env _member _split] (first plan)))

(defn- split-plan [env plan input]
  (let [budget (volatile! 256)]
    (letfn [(position-parts [member index plan active]
              (if-let [items (when (= :coll (:t member)) (:items member))]
                (let [parts (run plan (get items index t/nil-t) active)]
                  (mapv (fn [part]
                          (cond
                            (= t/never part) part
                            (>= index (count items)) member
                            :else (let [narrowed (assoc items index part)]
                                    (assoc member :items narrowed :of (apply t/union narrowed)))))
                        parts))
                [member member]))
            (tuple-parts [member plans active]
              (let [n (count plans)]
                (if (and (= :vector (:kind member)) (= [n n] (length/bounds member)))
                  (let [items (or (:items member)
                                  (mapv #(get (:prefix-items member) % (:of member)) (range n)))
                        tuple (-> member (dissoc :prefix-items) (assoc :items items))]
                    (loop [index 0 live tuple rejected []]
                      (if (or (= index n) (= t/never live))
                        [live (apply t/union rejected)]
                        (let [[pass fail] (position-parts live index (nth plans index) active)]
                          (recur (inc index) pass (cond-> rejected (not= t/never fail) (conj fail)))))))
                  [member member])))
            (run [[op a b c :as plan] ty active]
              (cond
                (= t/never ty) [ty ty]
                (neg? (vswap! budget dec)) [ty ty]
                :else
                (case op
                  :opaque [ty ty]
                  :exit [t/never t/never]
                  :constant (if a [ty t/never] [t/never ty])
                  :not (vec (reverse (run a ty active)))
                  :if (let [[yes no] (run a ty active)
                            [yt yf] (run b yes active)
                            [nt nf] (run c no active)]
                        [(t/union yt nt) (t/union yf nf)])
                  (:and :or)
                  (let [and? (= op :and)
                        [live stopped] (reduce (fn [[current stopped] sub]
                                                 (let [[yes no] (run sub current active)]
                                                   (if and? [yes (t/union stopped no)] [no (t/union stopped yes)])))
                                               [ty t/never] a)]
                    (if and? [live stopped] [stopped live]))
                  :call (if-let [{:keys [mode plan domain]} (summary env a)]
                          (if (and plan (= :checked mode) (not (active a))
                                   (or (= t/unknown domain) (proves? env ty domain)))
                            (run plan ty (conj active a)) [ty ty])
                          [ty ty])
                  (let [members (vec (take (inc @budget) (t/members env (input-type ty))))]
                    (if (neg? (vswap! budget - (count members)))
                      [ty ty]
                      (let [parts (mapv (fn [member]
                                          (cond
                                            (= t/never member) [t/never t/never]
                                            (= :position op) (position-parts member a b active)
                                            (= :tuple-items op) (tuple-parts member a active)
                                            (= :spec-keys op) (keys-parts env member a #(run %1 %2 active))
                                            (#{:spec-coll :spec-map :key-truth} op)
                                            (split-collection-spec plan env member #(run %1 %2 active))
                                            :else (atoms env [op a] member)))
                                        members)]
                        [(apply t/union (map first parts)) (apply t/union (map second parts))]))))))]
      (run plan input #{}))))

(defn split
  "Return [truthy-type falsy-type]. Exhausting the budget retains the input on both paths."
  [env plan input]
  (if (and (#{:lit :nil} (:t input)) (not (:platform input))
           (#{:predicate :nil} (first plan)))
    (mapv t/union (atoms env plan input))
    (split-plan env plan input)))

(defn apply-summary [env {:keys [mode plan domain target]} input]
  (if (or (= t/unknown domain) (proves? env input domain))
    (if (= :trusted mode)
      [(if (proves? env input target) input (t/with-assumption target :trusted-guard)) input]
      (split env plan input))
    [input input]))
