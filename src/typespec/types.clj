(ns typespec.types
  "Type representation, the spec-style type language (read and print), and subtyping."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [typespec.java-generics :as generics]
            [typespec.length :as length]
            [typespec.recursive-types :as recursive])
  (:import [java.lang.reflect ParameterizedType TypeVariable]
           [java.util IdentityHashMap]))

(def any {:t :any})
(def unknown {:t :unknown})
(def never {:t :never})
(def nil-t {:t :nil})
(def some-t {:t :some})
(def cell-classes {:atom "clojure.lang.Atom" :volatile "clojure.lang.Volatile"})
(defn prim [n] {:t :prim :name n})
(defn lit [v] (if (nil? v) nil-t {:t :lit :val v}))
(defn ref-t [k] {:t :ref :name k})
(defn type-references [type]
  (into #{} (mapcat (fn [node]
                     (cond-> (or (::referenced-specs (meta node)) #{})
                       (and (map? node) (= :ref (:t node))) (conj (:name node)))))
        (tree-seq coll? seq type)))
(defn validated-type [spec]
  {:t :brand :id spec :base (ref-t spec) :validation? true})
(defn brand-base [env {:keys [id base validation?]}]
  (if (and validation? (= :ref (:t base)))
    (get-in env [:validation-specs id :type] unknown)
    base))
(defn assumption [ty] (::assumption (meta ty)))
(defn with-assumption [ty reason]
  (if reason (with-meta ty (assoc (meta ty) ::assumption reason)) ty))

(defn unknown-origins [ty] (::unknown-origins (meta ty)))
(defn unknown-source [ty] (::unknown-source (meta ty)))
(defn with-unknown-source [ty source]
  (with-meta ty (assoc (meta ty) ::unknown-source source)))

(defn map-key-presence-source [type k]
  (get (::map-key-presence-sources (meta type)) k))

(defn with-map-key-presence-source [type k source]
  (vary-meta type assoc-in [::map-key-presence-sources k] source))

(defn explicitly-unknown? [type]
  (and (= :unknown (:t type)) (= #{:explicit-unknown} (unknown-origins type))))

(defn with-declared-unknown-returns [type origin]
  (let [path (if (= :all (:t type)) [:body :arities] [:arities])
        arities (get-in type path)
        located (reduce-kv (fn [result index {:keys [ret]}]
                             (if (and (explicitly-unknown? ret) (not (unknown-source ret)))
                               (assoc-in result [index :ret] (with-unknown-source ret origin))
                               result))
                           arities arities)]
    (if (identical? arities located) type (assoc-in type path located))))

(defn unknown-result [source]
  (let [evidence (meta source)]
    (if (or (::unknown-origins evidence) (::unknown-source evidence))
      (with-meta unknown (select-keys evidence [::unknown-origins ::unknown-source]))
      unknown)))

(defn unknown-from [reason]
  (with-meta unknown {::unknown-origins #{reason}}))

(defn may-be-nil-leaf? [ty]
  (and (#{:nil :unknown :any :rigid :var :ivar :all} (:t ty))
       (not (:non-nil? ty))))

(defn non-nil-leaf [ty]
  (case (:t ty)
    :nil never
    (:unknown :any) (assoc ty :non-nil? true)
    ty))

(defn literal-number-class [ty]
  (when (and (= :lit (:t ty)) (number? (:val ty)) (not (:ambiguous-number-box? ty)))
    (class (:val ty))))

(defn- plain-literal-type? [ty]
  (and (= :lit (:t ty)) (= 2 (count ty)) (nil? (meta ty)) (some? (:val ty))))

(defn same-plain-literal-type? [left right]
  (and (plain-literal-type? left) (plain-literal-type? right)
       (identical? (:val left) (:val right))))

;; These facts do not change the nominal type.
(def ^:private strip-keys
  #{:platform :as :generic-failure :exact-array? :array-length :ambiguous-number-box? :java-boxed-class :floating-sign :floating-kind
    :narrow-integer-box
    :iterate-seed :prefix-items :seqable-element
    :regex-groups :regex-required-groups :regex-total? :regex-decimals :decimal-text :java-element-class :java-element-nullness :java-element-value :java-map-classes :java-map-nullness
    :java-entry-fields :java-entry-items :java-element-entry-fields :java-known-args :java-generic-receiver :java-argument-bounds :java-map-content
    :java-element-upper-bound :java-map-covariant-slots :java-x509-factory?
    :java-list-elements :java-list-items :java-empty-collection? :java-random-access-list? :java-factory-list?
    :java-write-non-null-args :java-write-argument-types :java-class-target :java-class-array? :java-optional :java-exception
    :var-symbols :fixed-int? ::identifier-namespace ::identifier-name ::nonempty-name?})

(defn strip [type]
  (if (and (:t type)
           (let [fields (count type)]
             (or (= 1 fields)
                 (and (= 2 fields) (or (contains? type :name) (contains? type :val))))))
    type
    (reduce-kv (fn [shape key _] (if (strip-keys key) (dissoc shape key) shape))
               type type)))

(defn- join-java-nullness [left right]
  (if (= left right) left (some #{:nullable} [left right])))

(defn- join-java-map-reads [merged left right]
  (let [classes (mapv (fn [i]
                        (let [before (get (:java-map-classes left) i)
                              after (get (:java-map-classes right) i)]
                          (when (= before after) before)))
                      [0 1])
        nullness (mapv (fn [i class-name]
                         (when class-name
                           (join-java-nullness (get (:java-map-nullness left) i) (get (:java-map-nullness right) i))))
                       [0 1] classes)]
    (cond-> (dissoc merged :java-map-classes :java-map-nullness)
      (some some? classes) (assoc :java-map-classes classes)
      (some some? nullness) (assoc :java-map-nullness nullness))))

(defn java-non-null-write-args [type]
  (let [nullness (or (:java-map-nullness type)
                     (some-> (:java-element-nullness type) vector)
                     (when-let [fields (:java-entry-fields type)]
                       (mapv #(if (get % 5) :non-null (get % 1)) fields)))
        carried (get type :java-write-non-null-args #{})]
    (if (seq nullness)
      (into carried (keep-indexed #(when (= :non-null %2) %1)) nullness)
      carried)))

(defn- join-java-write-args [merged left right]
  (let [required (into (java-non-null-write-args left) (java-non-null-write-args right))]
    (cond-> merged (seq required) (assoc :java-write-non-null-args required))))

(defn java-write-argument-types [type]
  (let [fields (:java-entry-fields type)
        inherited (into {} (keep-indexed #(when-let [args (get %2 6)] [%1 args])) fields)
        declared (if fields
                   (mapv #(or (get % 3) (first %)) fields)
                   (or (:java-type-args type) (:java-known-args type) (:java-map-classes type)
                       (some-> (:java-element-class type) vector)))]
    (reduce-kv (fn [result i argument]
                 (cond-> result argument (update i (fnil conj #{}) argument)))
               (merge-with into (or (:java-write-argument-types type) {}) inherited)
               (vec declared))))

(defn- join-java-write-types [merged left right]
  (let [before (java-write-argument-types left)
        after (java-write-argument-types right)]
    (cond-> merged
      (or (:java-write-argument-types left) (:java-write-argument-types right) (not= before after))
      (assoc :java-write-argument-types (merge-with into before after)))))

(declare union ^:private join-java-map-content)

(defn- join-equal-members [left right]
  (if (identical? left right) left (union left right)))

(defn- join-callable-facts [left right]
  ;; Equal arities can carry different JVM facts in return types, captures
  ;; and deferred calls. Stop at each type and let its own union handle it.
  (cond
    (identical? left right) left
    (and (map? left) (:t left)) (join-equal-members left right)
    (map? left) (merge-with join-callable-facts left right)
    (vector? left) (mapv join-callable-facts left right)
    :else left))

(defn- join-array-length [result left right]
  (let [bounds (fn [array]
                 (if-some [size (:array-length array)]
                   [size size]
                   (length/bounds array)))
        [left-lo left-hi] (bounds left)
        [right-lo right-hi] (bounds right)
        lower (min left-lo right-lo)
        upper (when (and left-hi right-hi) (max left-hi right-hi))
        result (dissoc result :array-length :min-count :max-count)]
    (if (= lower upper)
      (assoc result :array-length lower)
      (length/with-bounds result lower upper))))

(defn- compatible-unknown-source? [source input]
  (case (:t input)
    :unknown (= source (unknown-source input))
    ;; A previously checked branch may itself have several alternatives.
    ;; Only accept a flat union with no competing or unresolved source.
    :union (and (not (unknown-source input))
                (every? #(not (or (#{:unknown :any :ref :union} (:t %)) (unknown-source %)))
                        (:types input)))
    true))

(defn external-sites [ty] (::external-sites (meta ty)))

(defn- shared-external-sites [inputs]
  ;; Keep a bounded set of alternate calls only if every unknown branch
  ;; names the same dependency. Never choose an arbitrary primary site.
  (loop [xs (seq inputs) sites #{} symbol nil]
    (if-let [x (first xs)]
      (case (:t x)
        :unknown
        (let [origin (unknown-source x)
              calls (if origin [origin] (external-sites x))
              sym (:symbol (first calls))]
          (when (and sym (or (nil? symbol) (= symbol sym))
                     (every? #(and (#{:missing-extern :missing-extern-var} (:reason %)) (:file %) (:pos %)) calls))
            (let [combined (into sites calls)]
              (when (<= (count combined) 4)
                (recur (next xs) combined sym)))))
        (:any :ref :union) nil
        (recur (next xs) sites symbol))
      (when (< 1 (count sites))
        (vec (sort-by (juxt :file #(get-in % [:pos :row]) #(get-in % [:pos :col])) sites))))))

(defn- carry-union-metadata [result inputs nullable?]
  (let [collect-origins? (#{:unknown :any} (:t result))]
    (loop [remaining (seq inputs), trusted nil, origins nil, source nil, unchecked? false]
      (if remaining
        (let [data (meta (first remaining))
              unknowns (when collect-origins? (::unknown-origins data))]
          (recur (next remaining)
                 (or trusted (::assumption data))
                 (if unknowns (into (or origins #{}) unknowns) origins)
                 (or source (when collect-origins? (::unknown-source data)))
                 (or unchecked? (::unchecked-contract data))))
        (cond-> (with-assumption result trusted)
          origins (vary-meta assoc ::unknown-origins origins)
          (and (= :unknown (:t result))
               (or source (some external-sites inputs)))
          (as-> ty
            (if (and source (every? #(compatible-unknown-source? source %) inputs))
              (with-unknown-source ty source)
              (if-let [sites (shared-external-sites inputs)]
                (vary-meta ty assoc ::external-sites sites)
                ty)))
          (and nullable? (not (#{:any :unknown :nil :never} (:t result)))) (assoc :platform true)
          unchecked? (vary-meta assoc ::unchecked-contract true))))))

(defn narrow-integer-box [ty]
  (or (:narrow-integer-box ty)
      (when (or (#{"java.lang.Byte" "java.lang.Short"} (:java-boxed-class ty))
                (#{Byte Short} (literal-number-class ty)))
        :always)))

(defn- merge-member-children [merged prior x]
  (cond-> merged
    (and (= :fn (:t x)) (not (identical? (:arities prior) (:arities x))))
    (update :arities join-callable-facts (:arities x))
    (and (:items x) (not (identical? (:items prior) (:items x))))
    (update :items (fn [items] (mapv join-equal-members items (:items x))))
    (and (#{:coll :atom :volatile} (:t x)) (not (identical? (:of prior) (:of x))))
    (update :of join-equal-members (:of x))
    (and (= :map (:t x)) (not (identical? (:req prior) (:req x))))
    (update :req (fn [keys] (merge-with join-equal-members keys (:req x))))
    (and (= :map (:t x)) (not (identical? (:opt prior) (:opt x))))
    (update :opt (fn [keys] (merge-with join-equal-members keys (:opt x))))
    (and (= :map-of (:t x)) (not (identical? (:k prior) (:k x))))
    (update :k join-equal-members (:k x))
    (and (= :map-of (:t x)) (not (identical? (:v prior) (:v x))))
    (update :v join-equal-members (:v x))))

(defn- merge-member-shape [merged prior x]
  (cond-> (merge-member-children merged prior x)
    (:platform x) (assoc :platform true)
    (not (:generic-failure x)) (dissoc :generic-failure)
    (and (::exact-jvm-class (meta prior)) (not (::exact-jvm-class (meta x))))
    (vary-meta dissoc ::exact-jvm-class)
    (and (::reified (meta prior)) (not (::reified (meta x))))
    (vary-meta dissoc ::reified)
    (and (::native-closure (meta prior)) (not (::native-closure (meta x))))
    (vary-meta dissoc ::native-closure)
    (and (::core-function (meta prior)) (not (::core-function (meta x))))
    (vary-meta dissoc ::core-function)
    (not= (::recovered-key-value (meta prior)) (::recovered-key-value (meta x)))
    (vary-meta assoc ::recovered-key-value unknown)
    (not= (::fn-instance (meta prior)) (::fn-instance (meta x)))
    (vary-meta dissoc ::fn-instance)
    (and (::character-bounds (meta prior)) (not (::character-bounds (meta x))))
    (vary-meta dissoc ::character-bounds)
    (and (::character-bounds (meta prior)) (::character-bounds (meta x)))
    (vary-meta update ::character-bounds
               (fn [[lo hi]]
                 (let [[l h] (::character-bounds (meta x))]
                   [(min lo l) (max hi h)])))
    (not (:exact-array? x)) (dissoc :exact-array?)
    (not (:fixed-int? x)) (dissoc :fixed-int?)
    (not= (:decimal-text prior) (:decimal-text x)) (dissoc :decimal-text)
    (not= (::identifier-namespace prior) (::identifier-namespace x))
    (dissoc ::identifier-namespace)
    (not= (::identifier-name prior) (::identifier-name x))
    (dissoc ::identifier-name)
    (and (::nonempty-name? prior) (not (::nonempty-name? x)))
    (dissoc ::nonempty-name?)
    (not= (:java-boxed-class prior) (:java-boxed-class x)) (dissoc :java-boxed-class)
    ;; Numeric equality can hide the distinction between a valid vector
    ;; index and a Byte or Short with the same value.
    (and (#{:prim :lit} (:t x)) (or (narrow-integer-box prior) (narrow-integer-box x)))
    (assoc :narrow-integer-box (if (= :always (narrow-integer-box prior) (narrow-integer-box x))
                                 :always :possible))
    (not= (:floating-kind prior) (:floating-kind x)) (dissoc :floating-kind)
    (not= (:floating-sign prior) (:floating-sign x)) (dissoc :floating-sign)
    (and (:iterate-seed prior) (:iterate-seed x)) (update :iterate-seed union (:iterate-seed x))
    (not (:iterate-seed x)) (dissoc :iterate-seed)
    (and (:prefix-items prior) (:prefix-items x))
    (update :prefix-items (fn [items] (mapv join-equal-members items (:prefix-items x))))
    (not (:prefix-items x)) (dissoc :prefix-items)
    (and (:seqable-element prior) (:seqable-element x)) (update :seqable-element union (:seqable-element x))
    (not (:seqable-element x)) (dissoc :seqable-element)))

(defn- merge-member-java-type [merged prior x]
  (cond-> merged
    (and (= :class (:t x)) (str/starts-with? (:name x) "["))
    (join-array-length prior x)
    (not= (:regex-groups prior) (:regex-groups x)) (dissoc :regex-groups :regex-required-groups)
    (not= (:regex-decimals prior) (:regex-decimals x)) (dissoc :regex-decimals)
    (and (:regex-total? prior) (not (:regex-total? x))) (dissoc :regex-total?)
    (and (= (:regex-groups prior) (:regex-groups x))
         (not= (:regex-required-groups prior) (:regex-required-groups x)))
    (update :regex-required-groups
            (fn [groups]
              (into #{} (filter (fn [i] (contains? (:regex-required-groups x) i)) groups))))
    (not= (:java-element-nullness prior) (:java-element-nullness x))
    (assoc :java-element-nullness
           (join-java-nullness (:java-element-nullness prior) (:java-element-nullness x)))
    (not= (:java-element-class prior) (:java-element-class x))
    (dissoc :java-element-class :java-element-nullness :java-element-entry-fields)
    (and (:java-element-value prior) (:java-element-value x))
    (update :java-element-value union (:java-element-value x))
    (not (:java-element-value x)) (dissoc :java-element-value)
    (not= (:java-element-entry-fields prior) (:java-element-entry-fields x))
    (dissoc :java-element-entry-fields)
    (not= (:java-element-upper-bound prior) (:java-element-upper-bound x))
    (assoc :java-element-upper-bound "java.lang.Object")
    (not= (:java-x509-factory? prior) (:java-x509-factory? x))
    (dissoc :java-x509-factory?)
    (not= (:java-class-target prior) (:java-class-target x))
    (dissoc :java-class-target)
    (not= (:java-class-array? prior) (:java-class-array? x))
    (dissoc :java-class-array?)))

(defn- merge-member-java-collections [merged prior x]
  (cond-> merged
    (and (:java-optional prior) (:java-optional x))
    (update :java-optional (fn [{:keys [presence value]}]
                             (let [other (:java-optional x)]
                               {:presence (if (= presence (:presence other)) presence :maybe)
                                :value (union value (:value other))})))
    (not (:java-optional x)) (dissoc :java-optional)
    (and (:java-exception prior) (:java-exception x))
    (update :java-exception
            (fn [fields]
              (reduce-kv (fn [shared key value]
                           (if-let [other (get-in x [:java-exception key])]
                             (assoc shared key (union value other))
                             shared))
                         {} fields)))
    (not (:java-exception x)) (dissoc :java-exception)
    (and (:java-list-elements prior) (:java-list-elements x))
    (update :java-list-elements union (:java-list-elements x))
    (not (:java-list-elements x)) (dissoc :java-list-elements)
    (and (:java-list-items prior) (:java-list-items x)
         (= (count (:java-list-items prior)) (count (:java-list-items x))))
    (update :java-list-items (fn [items] (mapv union items (:java-list-items x))))
    (not= (some-> prior :java-list-items count) (some-> x :java-list-items count))
    (dissoc :java-list-items)
    (not (:java-empty-collection? x)) (dissoc :java-empty-collection?)
    (not (:java-random-access-list? x)) (dissoc :java-random-access-list?)
    (not (:java-factory-list? x)) (dissoc :java-factory-list?)
    (and (:java-map-content prior) (:java-map-content x))
    (update :java-map-content join-java-map-content (:java-map-content x))
    (not (:java-map-content x)) (dissoc :java-map-content)
    (seq (:java-map-covariant-slots x))
    (update :java-map-covariant-slots (fnil into #{}) (:java-map-covariant-slots x))
    (or (not= (:java-map-classes prior) (:java-map-classes x))
        (not= (:java-map-nullness prior) (:java-map-nullness x)))
    (join-java-map-reads prior x)
    (not= (:java-known-args prior) (:java-known-args x)) (dissoc :java-known-args)
    (not= (:java-generic-receiver prior) (:java-generic-receiver x))
    (dissoc :java-generic-receiver)
    (not= (:java-argument-bounds prior) (:java-argument-bounds x))
    (dissoc :java-argument-bounds)
    (not= (:java-entry-fields prior) (:java-entry-fields x)) (dissoc :java-entry-fields)
    (and (:java-entry-items prior) (:java-entry-items x))
    (update :java-entry-items (fn [items] (mapv union items (:java-entry-items x))))
    (not (:java-entry-items x)) (dissoc :java-entry-items)
    (= :class (:t x)) (join-java-write-args prior x)
    (and (= :class (:t x))
         (some (fn [fact] (not= (get prior fact) (get x fact)))
               [:java-write-argument-types :java-element-class :java-map-classes
                :java-known-args :java-entry-fields]))
    (join-java-write-types prior x)))

(defn- merge-member-evidence [merged prior x]
  (cond-> merged
    (and (::closed-map-site (meta prior))
         (not= (::closed-map-site (meta prior)) (::closed-map-site (meta x))))
    (vary-meta dissoc ::closed-map-site)
    (::sampled-spec (meta x)) (vary-meta assoc ::sampled-spec true)
    (and (= :map (:t x)) (::map-key-presence-sources (meta prior)))
    (vary-meta update ::map-key-presence-sources
               (fn [sources]
                 (not-empty (into {} (filter (fn [[k site]] (= site (map-key-presence-source x k)))) sources))))
    (and (= :class (:t x)) (unknown-source prior) (not= (unknown-source prior) (unknown-source x)))
    (vary-meta dissoc ::unknown-source)
    (and (= :class (:t x)) (::class-origin (meta prior))
         (not= (::class-origin (meta prior)) (::class-origin (meta x))))
    (vary-meta dissoc ::class-origin)
    (and (::length-origin (meta prior)) (not= (::length-origin (meta prior)) (::length-origin (meta x))))
    (vary-meta dissoc ::length-origin)
    (and (::callback-declaration (meta prior))
         (not= (::callback-declaration (meta prior)) (::callback-declaration (meta x))))
    (vary-meta dissoc ::callback-declaration)
    (and (:var-symbols prior) (:var-symbols x)) (update :var-symbols into (:var-symbols x))
    (not (:var-symbols x)) (dissoc :var-symbols)
    (not= (literal-number-class prior) (literal-number-class x))
    (assoc :ambiguous-number-box? true)))

(defn- union-result-tag [members]
  (loop [i 0, tag :union]
    (if (= i (count members))
      tag
      (case (:t (nth members i))
        :any :any
        :unknown (recur (inc i) :unknown)
        (recur (inc i) tag)))))

(defn- all-members-have? [members fact]
  (loop [i 0]
    (or (= i (count members))
        (when (fact (nth members i))
          (recur (inc i))))))

(defn- unknown-union-type [bound non-nil? truthy?]
  (cond-> unknown
    bound (assoc :upper-bound bound)
    non-nil? (assoc :non-nil? true)
    truthy? (assoc ::truthy? true)))

(defn- finish-normalized-union [members inputs nullable?]
  (let [result (case (union-result-tag members)
                 :any any
                 :unknown (if nullable?
                            unknown
                            (unknown-union-type nil (all-members-have? members :non-nil?)
                                                (all-members-have? members ::truthy?)))
                 {:t :union :types members})]
    (carry-union-metadata result inputs nullable?)))

(defn- union-member-shape [member]
  (if (plain-literal-type? member) member (strip member)))

(defn- merge-union-member [prior member shape]
  (let [tag (:t member)]
    (cond
      (or (and (= :lit tag) (same-plain-literal-type? prior member))
          (and (not= :class tag) (identical? shape member) (identical? prior member)
               (not (::sampled-spec (meta member))))
          (and (= :prim tag) (= 2 (count member)) (contains? member :name)
               (nil? (meta member)) (nil? (meta prior)) (= prior member)))
      prior

      ;; Unknown origins and assumptions are collected from the original
      ;; inputs by carry-union-metadata, never from this intermediate member.
      (and (= :unknown tag) (= 1 (count prior) (count member))) prior

      ;; Without outer JVM facts only the children need reconciliation.
      ;; Equal children can still have different numeric boxes or metadata.
      (and (#{:map :coll} tag) (identical? shape member)
           (nil? (meta member)) (nil? (meta prior)) (identical? prior (strip prior)))
      (merge-member-children prior prior member)

      :else
      (-> prior
          (merge-member-shape prior member)
          (merge-member-java-type prior member)
          (merge-member-java-collections prior member)
          (merge-member-evidence prior member)))))

(defn- prepend-alternatives [member remaining]
  (let [types (:types member)]
    (cond
      ;; Do not force a lazy tail before normalizing the current union.
      (identical? remaining clojure.lang.PersistentList/EMPTY) types
      (and (vector? types) (= 2 (count types)))
      (cons (nth types 0) (cons (nth types 1) remaining))
      :else (concat types remaining))))

(defn- normalize-union-with-index [inputs remaining shapes members nullable?]
  (loop [xs remaining, shapes shapes, members members, nullable? nullable?, editing? false]
    (if-let [xs (seq xs)]
      (let [member (first xs)
            remaining (rest xs)]
        (case (:t member)
          :union (recur (prepend-alternatives member remaining) shapes members (or nullable? (:platform member)) editing?)
          :never (recur remaining shapes members nullable? editing?)
          (let [shape (union-member-shape member)]
            (if-some [index (get shapes shape)]
              (let [prior (nth members index)
                    merged (merge-union-member prior member shape)
                    updated (cond
                              (identical? merged prior) members
                              editing? (assoc! members index merged)
                              :else (assoc members index merged))]
                (recur remaining shapes updated nullable? editing?))
              (let [index (count members)
                    shapes (assoc! shapes shape index)]
                (cond
                  editing? (recur remaining shapes (conj! members member) nullable? true)
                  (= index 16) (recur remaining shapes (conj! (transient members) member) nullable? true)
                  :else (recur remaining shapes (conj members member) nullable? false)))))))
      (finish-normalized-union (if editing? (persistent! members) members) inputs nullable?))))

(def ^:private empty-union-shape (Object.))

(defn- finish-single-union [member inputs nullable?]
  (let [result (case (:t member)
                 :never never
                 :any (if (and (not nullable?) (:non-nil? member))
                        (assoc any :non-nil? true)
                        any)
                 :unknown (if nullable?
                            unknown
                            (unknown-union-type (:upper-bound member) (:non-nil? member) (::truthy? member)))
                 member)]
    (carry-union-metadata result inputs nullable?)))

(defn- normalize-union [inputs]
  ;; A single distinct alternative needs no shape index or members vector.
  (loop [xs inputs, first-shape empty-union-shape, first-member never, nullable? false]
    (if-let [xs (seq xs)]
      (let [member (first xs)
            remaining (rest xs)
            tag (:t member)]
        (case tag
          :union (recur (prepend-alternatives member remaining) first-shape first-member (or nullable? (:platform member)))
          :never (recur remaining first-shape first-member nullable?)
          (let [shape (union-member-shape member)]
            (cond
              (identical? first-shape empty-union-shape) (recur remaining shape member nullable?)
              (and (= tag (:t first-shape)) (= shape first-shape))
              (recur remaining first-shape (merge-union-member first-member member shape) nullable?)
              (empty? remaining) (finish-normalized-union [first-member member] inputs nullable?)
              :else
              ;; Linear map-key equality walks each earlier shape twice on insertion.
              ;; Keep only the ordered members and discard the transient index.
              (normalize-union-with-index inputs remaining
                                          (-> (transient clojure.lang.PersistentHashMap/EMPTY)
                                              (assoc! first-shape 0)
                                              (assoc! shape 1))
                                          [first-member member] nullable?)))))
      (finish-single-union first-member inputs nullable?))))

(defn union
  ([] never)
  ([type]
   (case (:t type)
     (:any :never :unknown)
     (if (or (identical? type any) (identical? type never) (identical? type unknown))
       type
       (normalize-union [type]))
     :union (normalize-union [type])
     (let [unchecked (::unchecked-contract (meta type))]
       (if (and unchecked (not (true? unchecked)))
         (vary-meta type assoc ::unchecked-contract true)
         type))))
  ([left right]
   ;; A flat pair needs neither a sequence nor a shape index. Preserve
   ;; the original inputs if they carry assumptions or unknown origins.
   (let [l (:t left) r (:t right)]
     (if (or (= l :union) (= r :union))
       (normalize-union (cons left (cons right nil)))
       (let [inputs (when (or (meta left) (meta right)) (cons left (cons right nil)))
             shape (when (= l r) (union-member-shape right))]
         (cond
           (= l :never) (finish-single-union right inputs false)
           (= r :never) (finish-single-union left inputs false)
           (and (= l r) (= (union-member-shape left) shape))
           (finish-single-union (merge-union-member left right shape) inputs false)
           :else (finish-normalized-union [left right] inputs false))))))
  ([left right & more] (normalize-union (cons left (cons right more)))))

(defn union-branches
  "Join the types of two branches that have already been checked."
  [left right]
  (if (and (= :any (:t left)) (= :union (:t right)))
    ;; The leading any absorbs the alternatives of the right branch. Both
    ;; branches still contribute their evidence in order.
    (carry-union-metadata any [left right] false)
    (union left right)))

(defn- join-java-map-content [left right]
  (let [before (:entries left)
        after (:entries right)]
    {:values (union (:values left) (:values right))
     :keys (union (:keys left) (:keys right))
     :unmodifiable? (and (:unmodifiable? left) (:unmodifiable? right))
     :entries (when (and before after (= (set (keys before)) (set (keys after))))
                (merge-with union before after))}))

(defn allow-platform-nil [ty]
  (if (:platform ty)
    (union (dissoc ty :platform) (with-meta nil-t {::platform-origin ty}))
    ty))

(defn effective-type [env ty]
  (if (:strict-nil env) (allow-platform-nil ty) ty))

(defn lit-prim [v]
  (prim (cond (string? v) :string (keyword? v) :keyword (integer? v) :int
              (float? v) :double (number? v) :number (boolean? v) :boolean
              (uuid? v) :uuid :else :symbol)))

(defn name-qualification [ty]
  (case (:t ty)
    :lit (when (ident? (:val ty)) (some? (namespace (:val ty))))
    :prim (:qualified? ty)
    nil))

(defn qualification-target [predicate]
  (case predicate
    qualified-keyword? (assoc (prim :keyword) :qualified? true)
    simple-keyword? (assoc (prim :keyword) :qualified? false)
    qualified-symbol? (assoc (prim :symbol) :qualified? true)
    simple-symbol? (assoc (prim :symbol) :qualified? false)
    qualified-ident? (union (assoc (prim :keyword) :qualified? true)
                            (assoc (prim :symbol) :qualified? true))
    simple-ident? (union (assoc (prim :keyword) :qualified? false)
                         (assoc (prim :symbol) :qualified? false))
    ident? (union (prim :keyword) (prim :symbol))
    nil))

(defn tuple
  ([items] (tuple items (apply union items)))
  ([items element] {:t :coll :kind :vector :items items :of element}))

(defn tuple-contract [items]
  (with-meta (tuple items) {::tuple-contract true}))

(defn map-entry-type
  ([key-type value-type] (map-entry-type nil key-type value-type))
  ([source key-type value-type]
   ;; Standard maps and vectors return AMapEntry subclasses. A custom
   ;; Associative only promises IMapEntry, which may implement other interfaces.
   (let [standard? (or (and (#{:map :map-of} (:t source)) (not (:record source))
                            (or (:fresh source) (:plain-map? source)))
                       (#{"clojure.lang.PersistentTreeMap" "clojure.lang.PersistentArrayMap"
                          "clojure.lang.PersistentHashMap" "clojure.lang.PersistentVector"
                          "clojure.lang.APersistentVector$SubVector"} (:jvm-class source)))]
     (assoc (tuple [key-type value-type])
            :map-entry? true :jvm-class (if standard? "clojure.lang.AMapEntry" "clojure.lang.IMapEntry")))))

;; ---- Java classes ----

(def primitives #{"long" "int" "double" "float" "boolean" "short" "byte" "char"})

(def java-generic-parameter-count
  {"java.lang.Iterable" 1
   "java.util.Iterator" 1
   "java.util.ListIterator" 1
   "java.util.Enumeration" 1
   "java.util.Optional" 1
   "java.util.Collection" 1
   "java.util.List" 1
   "java.util.Set" 1
   "java.util.SortedSet" 1
   "java.util.NavigableSet" 1
   "java.util.Queue" 1
   "java.util.Deque" 1
   "java.util.concurrent.BlockingQueue" 1
   "java.util.concurrent.BlockingDeque" 1
   "java.util.concurrent.TransferQueue" 1
   "java.util.stream.Stream" 1
   "java.util.Map" 2
   "java.util.SortedMap" 2
   "java.util.NavigableMap" 2
   "java.util.concurrent.ConcurrentMap" 2
   "java.util.concurrent.ConcurrentNavigableMap" 2})

(def ^:dynamic *class-resolutions* nil)

(defn linkage-reason [error]
  (cond
    (instance? ClassNotFoundException error) :class-not-found
    (instance? NoClassDefFoundError error) :class-dependency-not-found
    (instance? UnsupportedClassVersionError error) :class-version
    (instance? ClassFormatError error) :class-format
    (instance? SecurityException error) :class-access
    :else :class-linkage))

(defn- resolve-jvm-class [^ClassLoader loader ^String name]
  (try
    {:class (case name
              "long" Long/TYPE "int" Integer/TYPE "double" Double/TYPE "float" Float/TYPE
              "boolean" Boolean/TYPE "short" Short/TYPE "byte" Byte/TYPE "char" Character/TYPE "void" Void/TYPE
              (Class/forName name false loader))}
    (catch ClassNotFoundException error {:reason (linkage-reason error)})
    (catch LinkageError error {:reason (linkage-reason error)})
    (catch SecurityException error {:reason (linkage-reason error)})))

(defn load-class-info
  "Resolve a JVM class without initializing it and preserve the cause of a missing contract."
  [name]
  (if (string? name)
    (let [loader (.getContextClassLoader (Thread/currentThread))]
      (if-let [cache *class-resolutions*]
        (or (get (get @cache loader) name)
            (let [resolved (resolve-jvm-class loader name)]
              (swap! cache update loader assoc name resolved)
              resolved))
        (resolve-jvm-class loader name)))
    {:reason :invalid-class-name}))

(defn load-class [name]
  (:class (load-class-info name)))

(defn java-type-parameter-count [^Class cls]
  (try
    (let [arity (alength (.getTypeParameters cls))]
      (when (pos? arity) arity))
    (catch TypeNotPresentException _ nil)
    (catch LinkageError _ nil)))

(def class->prim
  {"java.lang.String" :string
   "long" :int "int" :int "short" :int "byte" :int
   "java.lang.Long" :int "java.lang.Integer" :int "java.lang.Short" :int "java.lang.Byte" :int
   "double" :double "float" :double "java.lang.Double" :double "java.lang.Float" :double
   "java.lang.Number" :number "boolean" :boolean "java.lang.Boolean" :boolean
   "clojure.lang.Keyword" :keyword "clojure.lang.Symbol" :symbol "java.util.UUID" :uuid})

(def prim->class
  {:string "java.lang.String" :int "java.lang.Long" :double "java.lang.Double" :number "java.lang.Number"
   :boolean "java.lang.Boolean" :keyword "clojure.lang.Keyword" :symbol "clojure.lang.Symbol"
   :uuid "java.util.UUID" :inst "java.util.Date" :map "java.util.Map" :vector "java.util.List"
   :set "java.util.Set" :seq "java.util.List" :coll "java.util.Collection" :fn "clojure.lang.IFn"})

(def prim-supers
  "Classes that every value of a collection predicate is an instance of (close enough for interop checks)."
  {:map ["clojure.lang.APersistentMap"] :vector ["clojure.lang.APersistentVector"]
   :set ["clojure.lang.APersistentSet"] :seq ["clojure.lang.ISeq" "java.util.List"]
   :coll ["clojure.lang.IPersistentCollection" "java.lang.Iterable"]
   :fn ["clojure.lang.Fn" "clojure.lang.IFn"]})

(def prim-interface
  "The class that guarantees a collection predicate."
  {:map "clojure.lang.IPersistentMap" :vector "clojure.lang.IPersistentVector" :set "clojure.lang.IPersistentSet"
   :seq "clojure.lang.ISeq" :coll "clojure.lang.IPersistentCollection"})

(def ^:private sequential-class "clojure.lang.Sequential")
(def ^:private counted-class "clojure.lang.Counted")
(def ^:private persistent-list-class "clojure.lang.IPersistentList")

(defn class-type [n]
  (cond (= n "void") nil-t
        (= n "java.lang.Object") any
        (#{"float" "java.lang.Float"} n) {:t :class :name "java.lang.Float"}
        :else (if-let [p (class->prim n)] (prim p) {:t :class :name n})))

(defn character-literal [value]
  (let [code (int value)]
    (with-meta (class-type "java.lang.Character") {::character-bounds [code code]})))

(defn character-bounds [ty]
  (when (= "java.lang.Character" (:name ty))
    (or (::character-bounds (meta ty)) [0 65535])))

(defn character-value [ty]
  (when-let [[lo hi] (character-bounds ty)]
    (when (= lo hi) (char lo))))

(defn java-argument-class [argument]
  (generics/argument-class argument))

(defn java-receiver-arguments [type]
  (let [owner (:name type)]
    (or (when-let [args (:java-type-args type)] {:owner owner :args args})
        (:java-generic-receiver type)
        (when-let [args (:java-known-args type)]
          {:owner owner
           :args args
           :nullness (or (:java-map-nullness type) (some-> (:java-element-nullness type) vector))}))))

(defn- java-contract-arguments [source expected-class]
  (when (= :class (:t source))
    (let [receiver (java-receiver-arguments source)]
      (or (when (= expected-class (:owner receiver)) (:args receiver))
          (let [args (mapv :argument (generics/projected-arguments load-class (:name source) receiver expected-class))]
            (when (and (seq args) (every? some? args)) args))))))

(defn- java-argument-shape [argument]
  (if (map? argument)
    {:class (:class argument) :args (mapv java-argument-shape (:args argument))}
    argument))

(defn java-parameter-facts [arguments nullness]
  (let [classes (mapv java-argument-class arguments)]
    (case (count arguments)
      1 (cond-> {:java-element-class (first classes)}
          (first nullness) (assoc :java-element-nullness (first nullness)))
      2 (cond-> {:java-map-classes classes}
          (some some? nullness) (assoc :java-map-nullness nullness))
      {})))

(def integer-type
  (assoc (union (prim :int) (class-type "clojure.lang.BigInt") (class-type "java.math.BigInteger"))
         :as "integer?"))

(def floating-type
  (assoc (union (prim :double) (class-type "java.lang.Float")) :as "float?"))

(def fixed-integer-type (assoc (prim :int) :fixed-int? true))

(defn platform
  "A type that came from a hint or from Java: nil is not checked. `shown` is how it is printed."
  [t shown]
  (cond (#{:nil :any} (:t t)) t
        (primitives shown) (assoc t :as shown)
        :else (assoc t :platform true :as shown)))

(defn resolve-class
  "JVM class name for a symbol (including Clojure array class symbols), or nil."
  [imports s]
  (let [s (str s)
        sym (symbol s)]
    (or (get imports sym)
        (when (primitives s) s)
        (when-let [[_ component rank] (re-matches #"([^/]+)/([1-9])" s)]
          (when-let [cls (some-> (resolve-class imports component) load-class)]
            (.getName ^Class (nth (iterate #(.arrayType ^Class %) cls) (parse-long rank)))))
        (when (and (or (str/includes? s ".") (str/starts-with? s "[")) (load-class s)) s)
        (when-let [^Class default-class (get clojure.lang.RT/DEFAULT_IMPORTS sym)]
          (.getName default-class))
        (when (and (re-matches #"[A-Z]\w*" s) (load-class (str "java.lang." s))) (str "java.lang." s)))))

(defn- class-sub? [a b]
  (let [ca (load-class a) cb (load-class b)]
    (if (and ca cb) (.isAssignableFrom ^Class cb ^Class ca) true)))

(defn- prim-is-class? [p cname]
  (boolean (some #(class-sub? % cname) (or (prim-supers p) [(prim->class p)]))))

(defn- modeled-class-sub? [env cname target]
  (if-let [interfaces (get-in env [:source-class-imports :interfaces cname])]
    (and target (or (= target cname) (= target "java.lang.Object")
                    (some #(class-sub? % target) interfaces)))
    (class-sub? (if (and (= cname "char") (not (primitives target)))
                  "java.lang.Character"
                  cname)
                target)))

(defn- class-is-prim? [env cname p]
  (or (and (= :int p) (= :int (class->prim cname)))
      (modeled-class-sub? env cname (or (prim-interface p) (prim->class p)))))

;; ---- resolving named types ----

(defn runtime-spec-type
  "Type evidence provided by a successful s/valid? check of a named Spec."
  [env name]
  (let [adjusted? (volatile! false)
        budget (volatile! 512)
        declared (ref-t name)]
    (letfn [(checked-kind [type]
              (case (:t type)
                :map-of (prim :map)
                :coll (let [kind (:kind type)]
                        (if (:list-kind? type)
                          (class-type persistent-list-class)
                          (prim (if (#{:seq :vector :set} kind) kind :coll))))
                unknown))
            (visit [form active]
              (cond
                (and (map? form) (:t form) (neg? (vswap! budget dec)))
                (do (vreset! adjusted? true) unknown)
                (::sampled-spec (meta form))
                (do (vreset! adjusted? true) (checked-kind form))
                (= :ref (:t form))
                (let [target (:name form)
                      entry (when-not (active target) (get-in env [:specs target]))]
                  (cond
                    (::runtime-type entry)
                    (do (vreset! adjusted? true)
                        (visit (::runtime-type entry) (conj active target)))
                    (:type entry) (visit (:type entry) (conj active target))
                    :else unknown))
                (coll? form) (walk/walk #(visit % active) identity form)
                :else form))]
      (let [result (visit declared #{})]
        (if @adjusted? result declared)))))

(defn- bounded-branches [branches]
  (let [limit 64
        result (vec (take (inc limit) (distinct branches)))]
    (when (<= (count result) limit) result)))

(declare merge-spec-maps)

(defn- merge-spec-alternatives [env seen parts]
  (reduce (fn [prefix suffix]
            (or (bounded-branches (for [a prefix b suffix] (merge-spec-maps env seen a b)))
                (reduced nil)))
          (first parts) (rest parts)))

(def array-map-max-entries 8)

(defn assoc-map-field [shape key type]
  (let [remaining (not-empty (disj (:unchecked-keys shape) key))
        shape (cond-> shape (map-key-presence-source shape key)
                (vary-meta update ::map-key-presence-sources dissoc key))]
    (cond-> (-> shape (dissoc :fresh :unchecked-keys) (assoc-in [:req key] type) (update :opt dissoc key))
      ;; Adding a ninth distinct key promotes an array map permanently.
      (and (= :array (:map-storage shape)) (>= (count (:req shape)) array-map-max-entries)
           (not (contains? (:req shape) key))) (assoc :map-storage :hash)
      (and (:fresh shape) (not (:record shape))) (assoc :plain-map? true)
      remaining (assoc :unchecked-keys remaining))))

(defn dissoc-map-field [shape key track-absence?]
  (let [remaining (not-empty (disj (:unchecked-keys shape) key))
        shape (cond-> shape (map-key-presence-source shape key)
                (vary-meta update ::map-key-presence-sources dissoc key))]
    (cond-> (-> shape (update :req dissoc key) (update :opt dissoc key) (dissoc :unchecked-keys))
      remaining (assoc :unchecked-keys remaining)
      (contains? (get-in shape [:record :fields]) key) (-> (dissoc :record) (assoc :plain-map? true))
      (and (or track-absence? (:unchecked-extra-keys? shape)) (not (:complete-keys? shape)))
      (assoc-in [:opt key] never))))

(defn row-edit [input edits]
  (with-assumption (if (= :row-edit (:t input))
                     (update input :edits into edits)
                     {:t :row-edit :input input :edits (vec edits)})
                   (or (assumption input) (some (comp assumption #(nth % 2 nil)) edits))))

(defn symbolic-row? [type]
  (or (#{:var :ivar :rigid} (:t type))
      (and (= :row-edit (:t type)) (symbolic-row? (:input type)))))

(defn associated-receiver-class [receiver]
  (case (:t receiver)
    :class (:name receiver)
    :map (get-in receiver [:record :class])
    nil))

(defn associated-slot? [env protocol slot]
  (boolean (seq (get-in env [:associated-types protocol slot]))))

(defn- row-field-class [env shape key]
  (let [class (get-in shape [:record :class])
        field (when (and class (simple-keyword? key))
                (get-in env [:source-class-imports :instance-fields class (munge (name key))]))]
    (when (= key (:record-key field))
      (case (:class-name field) "long" "java.lang.Long" "double" "java.lang.Double" nil))))

(defn- row-shape [env member]
  (let [open {:t :map :req {} :opt {} :inferred true :unchecked-extra-keys? true}]
    (case (:t member)
      :map (cond-> member (:fresh member) (assoc :plain-map? true))
      :map-of (assoc open :map-index (dissoc member :min-count :max-count))
      :prim (when (= :map (:name member)) open)
      :class (when-let [{:keys [record-fields record]}
                        (get-in env [:source-class-imports :constructors (:name member) 0])]
               (when record
                 (assoc open :record record :req (into {} (map (fn [[key boxed]] [key (or boxed unknown)])) record-fields))))
      nil)))

(defn- row-write-type [env shape key value]
  (if-let [class (row-field-class env shape key)]
    (class-type class)
    (if (and (simple-keyword? key) (not (or (:record shape) (:plain-map? shape))))
      ;; An abstract shape can describe a record with a primitive field.
      (unknown-from :abstract-row-write)
      value)))

(defn- apply-row-edits [env member edits]
  (if-let [shape (row-shape env member)]
    (reduce (fn [shape [operation key value]]
              (case operation
                :assoc (assoc-map-field shape key (row-write-type env shape key value))
                :dissoc (dissoc-map-field (dissoc shape :fresh) key true)))
            shape edits)
    (if (= :never (:t member)) never (unknown-from :unresolved-row))))

(defn- expands-members? [env t]
  (or (case (:t t) (:ref :union :row-edit :associated :merge) true false)
      (and (:platform t) (:strict-nil env))))

(defn- flat-union-alternatives [env ty read?]
  (let [alternatives (:types ty)]
    ;; Inspect at most one vector chunk so a wide union stays lazy for early readers.
    (when (and (vector? alternatives) (<= 2 (count alternatives) 32)
               (every? #(and (not (expands-members? env %))
                             (not (and read? (= :rigid (:t %)))))
                       alternatives))
      ;; Downstream lazy consumers must be able to stop after a single alternative.
      (loop [index (dec (count alternatives)), result ()]
        (if (neg? index)
          result
          (recur (dec index) (conj result (nth alternatives index))))))))

(defn members
  "Flat list of alternatives of a type, with refs resolved."
  ([env t] (members env t #{}))
  ([env t seen]
   (let [t (effective-type env t)]
     (case (:t t)
       :ref (if (or (seen (:name t)) (get-in env [:recursive-types :invalid (:name t)]))
              [unknown]
              (if-let [d (get-in env [:specs (:name t) :type])]
                (recur env d (conj seen (:name t)))
                [(if-let [origin (unknown-source t)] (with-unknown-source unknown origin) unknown)]))
       :union (or (flat-union-alternatives env t false)
                  (mapcat #(members env % seen) (:types t)))
       :row-edit (if (symbolic-row? t)
                   [t]
                   (map #(with-assumption (apply-row-edits env % (:edits t)) (assumption t))
                        (members env (:input t) seen)))
       :associated (if (#{:var :ivar :rigid} (:t (:receiver t)))
                     [t]
                     (mapcat (fn [receiver]
                               (let [class (associated-receiver-class receiver)
                                     key [(:protocol t) (:slot t) class]]
                                 (cond
                                   (= :never (:t receiver)) [never]
                                   (seen key) [(unknown-from :cyclic-associated-type)]
                                   :else (if-let [entry (get-in env (into [:associated-types] key))]
                                           (members env (:type entry) (conj seen key))
                                           [(unknown-from :missing-associated-type)]))))
                             (members env (:receiver t) seen)))
       :merge (let [parts (mapv #(bounded-branches (members env % seen)) (:types t))]
                (or (when (and (seq parts) (every? seq parts)
                               (every? #(= :map (:t %)) (mapcat identity parts)))
                      (seq (merge-spec-alternatives env seen parts)))
                    [unknown]))
       [t]))))

(defn resolve-t [env t]
  (if (expands-members? env t)
    (apply union (members env t))
    (union t)))

(defn resolve-dependent-types [env type]
  (walk/postwalk (fn [node]
                   (if (or (and (= :row-edit (:t node)) (not (symbolic-row? node)))
                           (and (= :associated (:t node)) (not (#{:var :ivar :rigid} (:t (:receiver node))))))
                     (resolve-t env node)
                     node))
                 type))

(defn- rigid-read-members [env member]
  (let [row-edit? (= :row-edit (:t member))
        input (if row-edit? (:input member) member)
        bound (:bound input)]
    (when (and (= :rigid (:t input)) bound (not= :unknown (:t bound)))
      (let [read-type (if row-edit? (assoc member :input bound) bound)]
        (cond->> (members env read-type)
          (:non-nil? input) (remove #(= :nil (:t %))))))))

(defn read-members
  "Read the properties guaranteed by a rigid parameter's bound.
  Keep the rigid type itself for assignment and substitution."
  [env ty]
  (or (when (and (= :union (:t ty)) (not (and (:platform ty) (:strict-nil env))))
        (flat-union-alternatives env ty true))
      (let [alternatives (members env ty)]
        (if (and (vector? alternatives) (= 1 (count alternatives)))
          (or (rigid-read-members env (nth alternatives 0)) alternatives)
          (mapcat #(or (rigid-read-members env %) [%]) alternatives)))))

(defn nilable? [env t]
  (if (or (= :rigid (:t t)) (expands-members? env t))
    (boolean (some #(= :nil (:t %)) (read-members env t)))
    (= :nil (:t t))))

(defn remove-nil [env t]
  (letfn [(without-nil [ty seen]
            (let [ty (if (:strict-nil env) (dissoc ty :platform) ty)]
              (case (:t ty)
                :nil never
                :union (apply union (map #(without-nil % seen) (:types ty)))
                :ref (cond
                       (contains? seen (:name ty)) unknown
                       (nilable? env ty) (recur (get-in env [:specs (:name ty) :type]) (conj seen (:name ty)))
                       :else ty)
                ty)))]
    (without-nil t #{})))

;; ---- subtyping ----

(declare sub? sub-result contract-sub-result)
(def ^:dynamic *depth* 0)
(def ^:dynamic *inconclusive* nil)
(def ^:dynamic ^:private *bypasses* nil)
(def ^:dynamic *strict-shapes*
  "When true, a bare collection predicate (vector?, map?) is not evidence about
  its elements: vector? to (s/coll-of string?) is inconclusive instead of proved.
  The solver binds it; ordinary gradual checks keep the lenient rule."
  false)
(def ^:dynamic ^:private *contract-subtyping* false)
(def ^:dynamic ^:private *preserve-map-keys* false)

(defn- inconclusive! [reason]
  (when *inconclusive* (swap! *inconclusive* conj reason))
  false)

(defn- inconclusive-sequence-kind! [kind target]
  (and (= :seq kind) (#{sequential-class counted-class} target) (inconclusive! :sequence-kind)))

(defn- prim-sub? [a b]
  (or (= a b)
      (contains? (get {:int #{:number} :double #{:number} :vector #{:coll} :set #{:coll}
                       :seq #{:coll} :map #{:coll} :keyword #{:fn}} a) b)))

(def ^:private numeric-predicate-rules
  {'pos-int? [:int pos-int? pos?]
   'nat-int? [:int nat-int? #(not (neg? %))]
   'neg-int? [:int neg-int? neg?]
   'even? [:int #(and (integer? %) (even? %))]
   'odd? [:int #(and (integer? %) (odd? %))]
   'pos? [:number pos?]
   'neg? [:number neg?]
   'zero? [:number zero?]})

(defn- numeric-literal-fits? [{:keys [val ambiguous-number-box?]} predicates]
  (or (empty? predicates)
      (and (number? val)
           (every? (fn [predicate]
                     (let [[_ exact magnitude] (numeric-predicate-rules predicate)]
                       ((or (when ambiguous-number-box? magnitude) exact) val)))
                   predicates))))

(defn fixed-int-range
  "Fixed-precision integer type with an inclusive start and exclusive end."
  [start end]
  (when (and (integer? start) (integer? end))
    (if (< start end)
      (assoc (prim :int) :int-range [start end])
      never)))

(defn fixed-integer-predicate-range
  "Values accepted by a sign predicate on fixed-precision integers."
  [predicate]
  (case predicate
    pos-int? (fixed-int-range 1 (inc' Long/MAX_VALUE))
    nat-int? (fixed-int-range 0 (inc' Long/MAX_VALUE))
    neg-int? (fixed-int-range Long/MIN_VALUE 0)
    nil))

(defn- source-var-value [ctx value kind]
  (when (and (symbol? value) (not (contains? (:locals ctx) value)))
    (let [target (if-let [n (namespace value)]
                   (symbol (str (get (:aliases ctx) (symbol n) n)) (name value))
                   (get (:refers ctx) value (when-let [n (:ns ctx)] (symbol (str n) (name value)))))]
      (get-in ctx [:literal-var-values target kind]))))

(defn- integer-bound [ctx value]
  (if (integer? value) value (source-var-value ctx value :integer)))

(defn int-range-spec-type [ctx form]
  (when (= 3 (count form))
    (fixed-int-range (integer-bound ctx (second form)) (integer-bound ctx (nth form 2)))))

(defn intersect-int-ranges
  "Type of the intersection of a nonempty sequence of integer range bounds."
  [ranges]
  (fixed-int-range (apply max (map first ranges)) (apply min (map second ranges))))

(defn- integer-literal-fits? [{:keys [val ambiguous-number-box?] :as actual} {:keys [int-range fixed-int?]}]
  (or (not (or fixed-int? int-range))
      (and (integer? val)
           (or (nil? int-range) (let [[start end] int-range] (and (<= start val) (< val end))))
           (or (:fixed-int? actual)
               (if ambiguous-number-box?
                 (inconclusive! :integer-representation)
                 (int? val))))))

(defn fixed-integer-match
  "Narrow a fixed integer by Clojure equality while retaining possible JVM boxes."
  [value {:keys [t name fixed-int? int-range] :as input}]
  (when (and (= :prim t) (= :int name) (or fixed-int? int-range) (integer? value))
    (if (<= Long/MIN_VALUE value Long/MAX_VALUE)
      (let [literal (lit (long value))]
        (if (integer-literal-fits? literal input)
          (assoc literal :fixed-int? true :ambiguous-number-box? true)
          never))
      never)))

(defn- int-range-sub? [actual [start end :as expected]]
  (or (nil? expected)
      (if-let [[actual-start actual-end] actual]
        (and (<= start actual-start) (<= actual-end end))
        (inconclusive! :integer-range))))

(defn- string-length-sub? [source target]
  (or (not (and (= :string (:name target)) (length/constrained? target)))
      (length/subset? source target)
      (let [[lower upper] (length/bounds source)
            [minimum maximum] (length/bounds target)]
        (and (or (not (length/constrained? source))
                 (and (::length/guarded-minimum? source) (nil? upper) maximum
                      (<= minimum lower maximum)))
             (inconclusive! :string-length)))))

(defn map-of-entry [env ty k]
  (when (and (not= 0 (:max-count ty))
             (not= :mismatch (:status (sub-result env (if (nil? k) nil-t (lit k)) (:k ty)))))
    (:v ty)))

(defn map-length [ty]
  (case (:t ty)
    :map (let [required (count (:req ty))]
           (length/with-bounds {} required
                               (when (:complete-keys? ty)
                                 (+ required (count (remove #{never} (vals (:opt ty))))))))
    :map-of ty
    nil))

(defn collection-target
  "Apply stored Spec bounds when the source supports the collection size check."
  [source target]
  (cond
    (:checked-map-count? target)
    (let [[lower upper] (length/bounds (map-length target))]
      (length/with-bounds target lower upper))

    (and (some? (:counted-max target))
         (or (#{:map :map-of} (:t source))
             (#{:vector :set} (:kind source))
             (and (= :prim (:t source)) (#{:map :vector :set} (:name source)))
             (when-let [class (or (:jvm-class source) (when (= :class (:t source)) (:name source)))]
               (class-sub? class counted-class))))
    (let [maximum (:counted-max target)]
      (-> target
          (dissoc :counted-max)
          (update :max-count #(min (or % maximum) maximum))))
    :else target))

(defn- map-length-fits? [source target]
  (or (not (length/constrained? target))
      (let [actual (map-length source)
            [minimum] (length/bounds actual)
            maximum (:max-count target)]
        (or (length/subset? actual target)
            (and (= :map (:t source)) (not (:complete-keys? source))
                 (or (nil? maximum) (<= minimum maximum))
                 (inconclusive! :collection-length))))))

(defn- map-as-collection? [env source target]
  (and (nil? (:kind target)) (not (:items target))
       (map-length-fits? source target)
       (let [fits? #(sub? env (map-entry-type %1 %2) (:of target))]
         (case (:t source)
           :map-of (or (= 0 (:max-count source)) (fits? (:k source) (:v source)))
           :map (and (every? (fn [[k v]] (or (= never v) (fits? (lit k) v)))
                             (concat (:req source) (:opt source)))
                     (or (:complete-keys? source)
                         (if-let [index (:map-index source)]
                           (fits? (:k index) (:v index))
                           (fits? unknown unknown))))))))

(defn- map-fields-fit? [env fields target]
  (every? (fn [[k v]]
            (or (= :never (:t v))
                (and (sub? env (lit k) (:k target)) (sub? env v (:v target)))))
          fields))

(defn- map-index-sub? [env source target]
  (if-let [index (:map-index target)]
    (and (map-fields-fit? env (remove (fn [[k]] (or (contains? (:req target) k)
                                                     (contains? (:opt target) k)))
                                     (concat (:req source) (:opt source)))
                          index)
         (if-let [source-index (:map-index source)]
           (sub? env source-index index)
           (or (:complete-keys? source) (inconclusive! :unsupported))))
    true))

(defn- unconstrained-inferred-map? [target]
  (and (:inferred target)
       (empty? (:req target))
       (nil? (:map-index target))
       (not (:complete-keys? target))
       (not (length/constrained? target))
       (every? #{unknown any} (vals (:opt target)))))

(defn- map-with-unknown-entries-sub? [target]
  (cond
    (:checked-map-count? target) (inconclusive! :collection-length)
    (unconstrained-inferred-map? target) true
    (not *contract-subtyping*) (inconclusive! :map-entries)))

(defn- closed-keys? [target]
  (or (:exact-keys? target) (and *preserve-map-keys* (:complete-keys? target))))

(defn- map-keys-fit? [source target]
  (or (not (closed-keys? target))
      (and (every? (fn [[k v]]
                     (or (= never v) (contains? (:req target) k) (contains? (:opt target) k)))
                   (concat (:req source) (:opt source)))
           (or (and (:complete-keys? source) (not (:map-index source)))
               (and (:exact-keys? target) (inconclusive! :key-presence))))))

(defn map-shape-result
  "Checks map length and key closure independently of field types."
  [source target]
  (let [check (fn [fits? reason]
                (binding [*inconclusive* (atom #{})]
                  (cond
                    (fits? source target) {:status :proved :reasons #{}}
                    (seq @*inconclusive*) {:status :inconclusive :reasons @*inconclusive*}
                    :else {:status :mismatch :reasons #{reason}})))
        length (check map-length-fits? :collection-length)
        keys (check map-keys-fit? :extra-keys)]
    (or (some #(when (= :mismatch (:status %)) %) [keys length])
        (if-let [reasons (not-empty (into (:reasons length) (:reasons keys)))]
          {:status :inconclusive :reasons reasons}
          {:status :proved :reasons #{}}))))

(def ^:dynamic ^:private *invariant-field-proof* nil)

(defn- field-sub? [env source target]
  (if (and *invariant-field-proof* (= :union (:t source) (:t target)))
    (*invariant-field-proof* env source target)
    (sub? env source target)))

(defn- map-sub? [env s t]
  (let [required (fn [[k tv]]
                   (if-let [sv (get (:req s) k)]
                     (field-sub? env sv tv)
                     (when (and (recursive/presence-unchecked? s k) (sub? env (get (:opt s) k unknown) tv))
                       (inconclusive! :key-presence))))
        optional (fn [[k tv]]
                   (if-let [sv (or (get (:req s) k) (get (:opt s) k)
                                   (when-let [index (:map-index s)]
                                     (or (map-of-entry env index k) never)))]
                     (field-sub? env sv tv)
                     (or (:complete-keys? s) (not *contract-subtyping*) (sub? env any tv))))]
    (if (or *contract-subtyping* (:unchecked-extra-keys? s) (seq (:unchecked-keys s)))
      ;; Isolate the reasons from each field. An incompatible field is decisive
      ;; even if the shape also contains an opaque sibling.
      (let [proof (fn [check field]
                    (binding [*inconclusive* (atom #{})]
                      (if (check field) #{} (not-empty @*inconclusive*))))
            results (concat (map #(proof required %) (:req t))
                            (map #(proof optional %) (:opt t)))]
        (when (every? some? results)
          (let [reasons (into #{} cat results)]
            (run! inconclusive! reasons)
            (and (empty? reasons) (map-index-sub? env s t)))))
      (and (every? required (:req t)) (every? optional (:opt t)) (map-index-sub? env s t)))))

(defn arity-minimum [arity]
  (+ (count (:params arity)) (get arity :rest-min 0)))

(defn arity-fits? [arity n]
  (if (or (:rest arity) (:kwargs arity))
    (<= (arity-minimum arity) n)
    (= (arity-minimum arity) n)))

(defn- arity-sub?
  "Source accepts every call described by target; arguments are contravariant.
  Supports fixed positional parameters and a homogeneous rest parameter only."
  [env s t]
  (let [sp (:params s) tp (:params t)
        sr (:rest s) tr (:rest t)]
    (and (not (:kwargs s)) (not (:kwargs t))
         (vector? sp) (vector? tp) (:ret s) (:ret t)
         (arity-fits? s (arity-minimum t))
         (or (nil? tr) sr)
         (every? true? (map-indexed
                       (fn [i p] (sub? env p (if (< i (count sp)) (nth sp i) sr))) tp))
         (or (nil? tr)
             (and (every? #(sub? env tr %) (drop (count tp) sp))
                  (sub? env tr sr)))
         (sub? env (:ret s) (:ret t)))))

(defn dispatch-arity
  "Clojure chooses a fixed arity before its variadic fallback."
  [arities n]
  (or (some #(when (and (not (:rest %)) (arity-fits? % n)) %) arities)
      (some #(when (and (:rest %) (arity-fits? % n)) %) arities)))

(defn dispatch-plan
  "Source branches and argument contracts needed to implement one expected arity.
  With partial coverage, intersect the arities implemented by a single method."
  ([source target] (dispatch-plan source target :total))
  ([source target coverage]
   (let [minimum (arity-minimum target)]
     (if-not (:rest target)
       (when-let [a (dispatch-arity source minimum)] [[a target]])
       (let [rest-arity (first (filter :rest source))
             fixed (remove :rest source)
             fixed-counts (into #{} (map arity-minimum) fixed)
             rest-minimum (when rest-arity
                            (let [n (arity-minimum rest-arity)]
                              (if (fixed-counts n) (inc n) n)))
             params-at (fn [n] (into (:params target) (repeat (- n (count (:params target))) (:rest target))))]
         (when (or (= :partial coverage)
                   (and rest-minimum (every? fixed-counts (range minimum rest-minimum))))
           (let [target (dissoc target :rest-min)]
             (cond-> (vec (for [a fixed :let [n (arity-minimum a)] :when (<= minimum n)]
                            [a (assoc target :params (params-at n) :rest nil)]))
               rest-arity (conj [rest-arity (assoc target :params (params-at (max rest-minimum minimum)))])))))))))

(defn keyword-regex-plan [env runtime {:keys [params kwargs] :as contract} coverage]
  (let [prefix (count params)
        required (map #(count (:req %)) (filter #(= :map (:t %)) (members env kwargs)))
        minimum (+ prefix (* 2 (apply min (or (seq required) [0]))))
        accepts? #(and (<= minimum %) (even? (- % prefix)))
        fixed (remove :rest runtime)
        fixed-counts (into #{} (map arity-minimum) fixed)
        variadic (first (filter :rest runtime))
        variadic-prefix (some-> variadic arity-minimum)
        params-at (fn [n]
                    (mapv (fn [i]
                            (if (< i prefix)
                              (nth params i)
                              (if (even? (- i prefix)) (prim :keyword) unknown)))
                          (range n)))]
    (when (or (= :partial coverage)
              (and variadic (every? fixed-counts (range minimum variadic-prefix 2))))
      (cond-> (vec (for [body fixed
                         :let [n (arity-minimum body)]
                         :when (accepts? n)]
                     [body (assoc contract :params (params-at n) :kwargs nil)]))
        variadic
        (conj (let [start (max minimum variadic-prefix)
                    start (if (accepts? start) start (inc start))
                    first-count (first (drop-while fixed-counts (iterate #(+ % 2) start)))]
                [variadic (assoc contract
                                 :params (params-at variadic-prefix)
                                 :kwargs (when (= prefix variadic-prefix)
                                           (if (= first-count variadic-prefix)
                                             (union kwargs nil-t)
                                             kwargs))
                                 :rest unknown
                                 :rest-min (- first-count variadic-prefix))]))))))

(defn- fn-sub?
  "Every target arity needs a source arity. Where overloads share a return type,
  any matching source arity can cover a target. Other overlaps need dispatch."
  [env s t]
  (let [sa (:arities s) ta (:arities t)]
    (cond
      (and (::dispatch (meta s)) (seq sa) (seq ta) (not-any? :kwargs ta))
      (every? (fn [target]
                (when-let [plan (dispatch-plan sa target)]
                  (every? (fn [[a contract]] (arity-sub? env a contract)) plan))) ta)

      (and (seq sa) (seq ta)
             (not-any? :kwargs sa) (not-any? :kwargs ta)
             (or (= 1 (count sa))
                 (apply = (map :ret sa))
                 (and (not-any? :rest sa)
                      (= (count sa) (count (distinct (map #(count (:params %)) sa)))))))
      (every? (fn [target] (some #(arity-sub? env % target) sa)) ta)
      :else (inconclusive! :unsupported-function))))

(defn- atom-content-shape [env content]
  (let [budget (volatile! 1024)
        opaque? (volatile! false)]
    (letfn [(opaque [] (vreset! opaque? true) nil)
            (shape [node active]
              (cond
                (neg? (vswap! budget dec)) (opaque)
                (or (assumption node) (::unchecked-contract (meta node))) (opaque)
                (= :unknown (:t node)) (opaque)
                (= :rigid (:t node)) (select-keys node [:t :id])
                (= :ref (:t node))
                (let [name (:name node)]
                  (if-let [target (when-not (active name) (get-in env [:specs name :type]))]
                    (shape target (conj active name))
                    (opaque)))
                (= :union (:t node)) (update node :types #(into #{} (map (fn [part] (shape part active))) %))
                :else (walk/walk #(shape % active) identity
                                 (if (keyword? (:t node)) (dissoc node :as :fresh) node))))]
      (let [result (shape content #{})]
        (when-not @opaque? result)))))

(defn- cell-sub? [env actual expected]
  (let [a (atom-content-shape env (:of actual))
        b (atom-content-shape env (:of expected))]
    (if (and a b) (= a b) (inconclusive! (if (= :volatile (:t actual)) :volatile-content :atom-content)))))

(defn- sequence-kind-fits? [source target]
  (or (= (:kind source) (:kind target))
      (and (= :sequential (:kind target))
           (case (:kind source)
             :vector true
             :seq (if-let [class-name (:jvm-class source)]
                    (class-sub? class-name sequential-class)
                    (inconclusive! :sequence-kind))
             nil (inconclusive! :sequence-kind)
             false))))

(defn sequence-kind-status
  "Evidence for the base collection kind, independent of length and elements."
  [source target]
  (binding [*inconclusive* (atom #{})]
    (cond
      (sequence-kind-fits? source target) :proved
      (seq @*inconclusive*) :inconclusive
      :else :mismatch)))

(defn- unknown-sequential-contents? [target]
  (cond
    (:items target) (inconclusive! :tuple-length)
    (length/constrained? target) (inconclusive! :collection-length)
    (= any (:of target)) true
    :else (inconclusive! :collection-elements)))

(defn list-kind-status
  "Compatibility of list? and seq? for collection shapes with compatible base kinds."
  [source target]
  (cond
    (:list-kind? target) (if-let [class-name (:jvm-class source)]
                          (if (class-sub? class-name persistent-list-class) :proved :mismatch)
                          :inconclusive)
    (and (:list-kind? source) (= :seq (:kind target))) :inconclusive
    :else :proved))

(defn direct-protocol-obligations [env protocol]
  (let [methods (get-in env [:protocols protocol])]
    (when (and (seq methods)
               (not (get-in env [:var-declarations protocol :root-may-change?]))
               (every? #(and (seq (:arities %)) (not (:metadata-dispatch? %))) (vals methods)))
      (into #{} (for [[method {:keys [arities]}] methods, arity arities] [method arity])))))

(defn- direct-protocol-sub? [env member protocol]
  (if-let [required (direct-protocol-obligations env protocol)]
    (let [class (associated-receiver-class member)
          declared-class? (contains? (:source-class-names env) class)
          implementations (or (:protocol-methods member) (get-in env [:source-class-imports :protocol-methods class]))]
      (cond
        (= :associated-source (:t member)) (= protocol (:protocol member))
        (= :nil (:t member)) false
        (or declared-class? implementations) (every? (get implementations protocol #{}) required)
        :else (inconclusive! :protocol-dispatch)))
    (inconclusive! :unresolved-protocol)))

(defn- associated-source-sub? [env member {:keys [protocol slot]}]
  (let [class (associated-receiver-class member)]
    (cond
      (= :associated-source (:t member)) (and (= protocol (:protocol member)) (= slot (:slot member)))
      (and class (get-in env [:associated-types protocol slot class])) (direct-protocol-sub? env member protocol)
      (or (= :nil (:t member)) (contains? (:source-class-names env) class) (:protocol-methods member)) false
      :else (inconclusive! :associated-receiver))))

(defn- in-conditional-arm [type input test]
  (walk/postwalk (fn [part]
                   (if (and (= :rigid (:t part)) (= (:id input) (:id part)))
                     (assoc part :bound test)
                     part))
                 type))

(defn- always-true-test? [env {:keys [bound]} test]
  (and bound (not (#{:unknown :any} (:t bound)))
       (= :proved (:status (contract-sub-result env bound test)))))

(defn- compare-conditional [env conditional other conditional-target?]
  (let [[input test yes no] (:inputs conditional)
        compare-arm (fn [subject arm]
                      (if conditional-target? (sub? env subject arm) (sub? env arm subject)))]
    (if (= :rigid (:t input))
      (if (always-true-test? env input test)
        (compare-arm other yes)
        (and (compare-arm (in-conditional-arm other input test) (in-conditional-arm yes input test))
             (compare-arm other no)))
      (inconclusive! :deferred-conditional))))

(defn- primitive-source-sub? [env s t]
  (case (:t t)
    :prim (and (prim-sub? (:name s) (:name t))
               (int-range-sub? (:int-range s) (:int-range t))
               (string-length-sub? s t)
               (or (not (contains? t :qualified?))
                   (= (:qualified? s) (:qualified? t))))
    :class (or (when-let [boxed (:java-boxed-class s)] (class-sub? boxed (:name t)))
               (and (nil? (:java-boxed-class s)) (prim-is-class? (:name s) (:name t)))
               (inconclusive-sequence-kind! (:name s) (:name t)))
    ;; A known kind never fits a different :kind (set? is not a vector).
    :coll (if (= :sequential (:kind t))
            (case (:name s)
              :vector (unknown-sequential-contents? t)
              (:seq :coll) (inconclusive! :sequence-kind)
              false)
            (if (= :map (:name s))
              (map-as-collection? env {:t :map} t)
              (and (contains? #{:vector :set :seq :coll} (:name s))
                   (or (nil? (:kind t)) (= :coll (:name s)) (= (:kind t) (:name s)))
                   (cond (:list-kind? t) (inconclusive! :sequence-kind)
                         (:items t) (inconclusive! :tuple-length)
                         (length/constrained? t) (inconclusive! :collection-length)
                         *strict-shapes* (inconclusive! :unsupported)
                         :else true))))
    :map (and (= :map (:name s)) (map-with-unknown-entries-sub? t))
    :map-of (and (= :map (:name s))
                 (cond (length/constrained? t) (inconclusive! :collection-length)
                       *strict-shapes* (inconclusive! :unsupported)
                       :else true))
    false))

(defn- class-source-sub? [env s t]
  (case (:t t)
    ;; A callable interface alone gives no arity or return contract.
    :fn (when (some #{"clojure.lang.IFn" "clojure.lang.Fn"} (cons (:name s) (:interfaces s)))
          (inconclusive! :unsupported-function))
    :class (or (modeled-class-sub? env (:name s) (:name t))
               (some #(class-sub? % (:name t)) (:interfaces s))
               (and (:java-random-access-list? s) (= "java.util.RandomAccess" (:name t)))
               (and (:future-result s)
                    (#{"clojure.lang.IPending" "clojure.lang.IDeref"
                       "clojure.lang.IBlockingDeref"} (:name t)))
               (when (= "clojure.lang.ISeq" (:name s))
                 (inconclusive-sequence-kind! :seq (:name t))))
    :atom (and (modeled-class-sub? env (:name s) "clojure.lang.Atom")
               (inconclusive! :atom-content))
    :prim (and (class-is-prim? env (:name s) (:name t)) (string-length-sub? s t))
    :map (and (or (class-is-prim? env (:name s) :map)
                  (and (:transient-lookup? t)
                       (every? #{unknown} (vals (:opt t)))
                       (modeled-class-sub? env (:name s) "clojure.lang.ITransientMap")))
              (map-with-unknown-entries-sub? t))
    :map-of (and (length/constrained? t) (class-is-prim? env (:name s) :map)
                 (inconclusive! :collection-length))
    :coll (cond
            (:list-kind? t)
            (cond
              (modeled-class-sub? env (:name s) persistent-list-class)
              (cond
                (length/constrained? t) (inconclusive! :collection-length)
                (= any (:of t)) true
                :else (inconclusive! :collection-elements))
              (= "clojure.lang.ISeq" (:name s)) (inconclusive! :sequence-kind))
            (and (= :sequential (:kind t)) (modeled-class-sub? env (:name s) sequential-class))
            (unknown-sequential-contents? t)
            (and (= :sequential (:kind t)) (class-is-prim? env (:name s) :seq))
            (inconclusive! :sequence-kind)
            (and (:items t) (class-is-prim? env (:name s) :vector))
            (inconclusive! :tuple-length)
            (class-is-prim? env (:name s) :map)
            (map-as-collection? env {:t :map} t)
            (and (length/constrained? t)
                 (class-is-prim? env (:name s) (or (:kind t) :coll)))
            (inconclusive! :collection-length))
    false))

(defn- collection-source-sub? [env s t]
  (case (:t t)
    :coll (if-let [positions (:items t)]
            (cond (:items s) (and (length/subset? s t)
                                  (sequence-kind-fits? s t)
                                  (every? true? (map #(sub? env %1 %2) (:items s) positions)))
                  (and (length/constrained? s) (not (length/subset? s t))) false
                  (and (length/subset? s t) (sequence-kind-fits? s t))
                  (every? #(sub? env (:of s) %) positions)
                  (= :sequential (:kind t))
                  (when (sequence-kind-fits? s t)
                    (inconclusive! :tuple-length))
                  (#{nil :vector} (:kind s)) (inconclusive! :tuple-length)
                  :else false)
            (if (and (= :sequential (:kind s)) (#{nil :vector :seq} (:kind t)))
              (inconclusive! :sequence-kind)
              (and (or (nil? (:kind t)) (sequence-kind-fits? s t)
                       (and (:list-kind? t) (nil? (:kind s))))
                   (length/subset? s t)
                   (not (length/repeated-item? s t))
                   (case (list-kind-status s t)
                     :proved true
                     :inconclusive (inconclusive! :sequence-kind)
                     :mismatch false)
                   (if-let [items (:items s)]
                     (every? #(sub? env % (:of t)) items)
                     (or (= 0 (:max-count s)) (sub? env (:of s) (:of t)))))))
    :prim (cond
            (= :sequential (:kind s))
            (when (#{:coll :vector :seq} (:name t)) (inconclusive! :sequence-kind))
            (and (:list-kind? s) (= :seq (:name t))) (inconclusive! :sequence-kind)
            :else (contains? (get {:vector #{:vector :coll} :set #{:set :coll} :seq #{:seq :coll}}
                                  (:kind s) #{:coll}) (:name t)))
    :class (if-let [c (:jvm-class s)]
             (or (class-sub? c (:name t))
                 (when (and (:list-kind? s) (= "clojure.lang.ISeq" (:name t)))
                   (inconclusive! :sequence-kind)))
             (if (= :sequential (:kind s))
               (or (class-sub? sequential-class (:name t))
                   (when (#{counted-class "clojure.lang.IPersistentCollection"} (:name t))
                     (inconclusive! :sequence-kind)))
               (or (prim-is-class? (or (:kind s) :coll) (:name t))
                   (inconclusive-sequence-kind! (:kind s) (:name t)))))
    false))

(defn- map-source-sub? [env s t]
  (case (:t t)
    :map (and (map-length-fits? s t) (map-sub? env s t) (map-keys-fit? s t))
    :prim (contains? #{:map :coll} (:name t))
    :coll (map-as-collection? env s t)
    :map-of (and (map-length-fits? s t)
                 (map-fields-fit? env (concat (:req s) (:opt s)) t)
                 (if-let [index (:map-index s)]
                   (sub? env index (dissoc t :min-count :max-count))
                   (or (not *strict-shapes*) (:complete-keys? s)
                       (inconclusive! :unsupported))))
    :class (cond
             (:record s) (some #(class-sub? % (:name t)) (get-in s [:record :interfaces]))
             (:jvm-class s) (class-sub? (:jvm-class s) (:name t))
             :else (prim-is-class? :map (:name t)))
    false))

(defn- map-of-source-sub? [env s t]
  (case (:t t)
    :map-of (and (map-length-fits? s t)
                 (or (= 0 (:max-count s))
                     (and (sub? env (:k s) (:k t)) (sub? env (:v s) (:v t)))))
    :prim (contains? #{:map :coll} (:name t))
    :coll (map-as-collection? env s t)
    :map (and (map-length-fits? s t)
              (if (or (:map-index t) (not (closed-keys? t)))
                (map-sub? env {:map-index s} t)
                (and (empty? (:req t))
                     (or (= 0 (:max-count s))
                         (and (not (or *preserve-map-keys* *contract-subtyping*))
                              (= unknown (:k s) (:v s))
                              (<= (first (length/bounds s))
                                  (count (remove #{never} (vals (:opt t)))))
                              (inconclusive! :map-entries))))))
    :class (if-let [cname (:jvm-class s)]
             (class-sub? cname (:name t))
             (prim-is-class? :map (:name t)))
    false))

;; Keep the hot AOT dispatch method small enough for HotSpot to JIT.
(defn- sub1? [env s t]
  (let [t (collection-target s t)
        st (:t s) tt (:t t)]
    (cond
      ;; In ordinary checking, equality can establish reflexivity even for
      ;; opaque components. Comparing revisions must account for those gaps.
      (and *contract-subtyping* (or (= :unknown st) (= :unknown tt)))
      (inconclusive! (or (:contract-reason s) (:contract-reason t) :unknown))
      (and (= st tt) (cell-classes st)) (cell-sub? env s t)
      (and (= st tt)
           (or (not *contract-subtyping*) (not (#{:map :coll} st)))
           (or (identical? s t) (= (strip s) (strip t)))) true
      (#{:any :unknown} tt) (or (not (:non-nil? t)) (sub? env s some-t))
      (= :never st) true
      (= :any st) (when (and (not *contract-subtyping*) (not= :never tt)
                             (or (not= :brand tt) (#{:any :cast} (assumption s))))
                    (when *bypasses*
                      (vswap! *bypasses* conj (or (assumption s) :any-contract)))
                    true)
      (= :intersection tt) (every? #(sub? env s %) (:types t))
      (= :intersection st) (boolean (some #(sub? env % t) (:types s)))
      (= :brand tt) (and (= :brand st) (= (:id s) (:id t))
                         (= (:validation? s) (:validation? t))
                         (or (:validation? t) (sub? env (:base s) (:base t))))
      (= :brand st) (sub? env (brand-base env s) t)
      (= :unknown st) (cond
                        (and (:non-nil? s) (= :some tt)) true
                        (and (:non-nil? s) (= :nil tt)) false
                        (when-let [bound (:upper-bound s)]
                          (= :proved (:status (sub-result env bound t)))) true
                        :else (inconclusive! :unknown))
      (= :conditional tt) (compare-conditional env t s true)
      (= :conditional st) (compare-conditional env s t false)
      (= :rigid tt) false
      ;; An arbitrary type parameter fits only itself and top (handled above):
      ;; without a bound this is a definite mismatch, not missing information.
      (= :rigid st) (if (#{:unknown :any} (:t (:bound s)))
                     false
                     (sub? env (:bound s) t))
      (= :direct-protocol tt) (direct-protocol-sub? env s (:name t))
      (= :associated-source tt) (associated-source-sub? env s t)
      (or (= :associated st) (= :associated tt)) (inconclusive! :associated-type)
      (= :row-edit tt)
      (and (= :row-edit st) (= (:input s) (:input t)) (= (count (:edits s)) (count (:edits t)))
           (every? true? (map (fn [[sop sk sv] [top tk tv]]
                                (and (= sop top) (= sk tk)
                                     (or (= :dissoc sop) (sub? env sv tv))))
                              (:edits s) (:edits t))))
      (= :row-edit st) (let [read-type (apply union (read-members env s))]
                         (if (= s read-type) (inconclusive! :unresolved-row) (sub? env read-type t)))
      (and (= :all st) (= :fn (:t (:body s))) (= :class tt)
           (#{"clojure.lang.IFn" "clojure.lang.Fn"} (:name t)))
      (sub? env (vary-meta (:body s) merge (meta s)) t)
      (or (#{:var :ivar :all} st) (#{:var :ivar :all} tt))
      (inconclusive! :unresolved-variable)
      (= :nil st) (boolean (:platform t))
      (= :some tt) true
      (= :nil tt) false
      (and (= :class tt) (:java-type-args t))
      (and (sub1? env s (dissoc t :java-type-args))
           (if-let [actual (java-contract-arguments s (:name t))]
             (= (mapv java-argument-shape actual) (mapv java-argument-shape (:java-type-args t)))
             (inconclusive! :java-type-arguments)))
      (and (= :class tt) (seq (:interfaces t)))
      (every? #(sub1? env s {:t :class :name %}) (cons (:name t) (:interfaces t)))
      (and (= :class tt) (contains? (:source-class-names env) (:name t)))
      (let [source (if (= :class st) (:name s) (get-in s [:record :class]))
            target (:name t)]
        (or (= target source)
            (some #{target} (:interfaces s))
            (some #{target} (get-in env [:source-class-imports :interfaces source]))
            (when (and source (contains? (get-in env [:source-class-imports :interface-names]) target))
              (when-let [^Class actual (load-class source)]
                (when-let [^Class expected (load-class target)]
                  (.isAssignableFrom expected actual))))))
      (::excluded-tags t)
      (and (if (= :lit st)
             (not (contains? (::excluded-tags t) (:val s)))
             (every? (or (::excluded-tags s) #{}) (::excluded-tags t)))
           (sub1? env s (dissoc t ::excluded-tags)))
      (= :lit st) (if (= :lit tt)
                    (= (:val s) (:val t))
                    (and (numeric-literal-fits? s (:numeric-predicates t))
                         (integer-literal-fits? s t)
                         (if-let [number-class (when (= :class tt) (literal-number-class s))]
                           (class-sub? (.getName ^Class number-class) (:name t))
                           (sub1? env (let [value (:val s)
                                            size (when (and (string? value) (length/constrained? t)) (count value))]
                                        (cond-> (lit-prim value)
                                          (contains? t :qualified?) (assoc :qualified? (name-qualification s))
                                          (some? size) (length/with-bounds size size)))
                                  (dissoc t :int-range)))))
      (= :lit tt) false
      (= :prim st) (primitive-source-sub? env s t)
      (= :class st) (class-source-sub? env s t)
      (= :map st) (map-source-sub? env s t)
      (= :map-of st) (map-of-source-sub? env s t)
      (cell-classes st) (and (= :class tt) (class-sub? (cell-classes st) (:name t)))
      (= :coll st) (collection-source-sub? env s t)
      (= :fn st) (case tt
                    :fn (boolean (fn-sub? env s t))
                    :class (if (= "clojure.lang.Fn" (:name t))
                             (cond
                               (::native-closure (meta s)) true
                               (contains? (meta s) ::fn-instance) (::fn-instance (meta s))
                               :else (inconclusive! :function-implementation))
                             (let [^Class c (load-class (:name t))]
                               (boolean (and c (or (.isAssignableFrom c clojure.lang.IFn)
                                                   (and (::native-closure (meta s))
                                                        (.isAssignableFrom c clojure.lang.AFunction)))))))
                    :prim (= :fn (:name t))
                    false)
      :else false)))

(defn- structural-result [env s t]
  (recursive/compare-types
   env s t
   (fn [a b]
     (binding [*inconclusive* (atom #{})]
       (cond
         (sub1? env a b) {:status :proved}
         (seq @*inconclusive*) {:status :inconclusive :reasons @*inconclusive*}
         :else {:status :mismatch :actual a :expected b})))
   *contract-subtyping*
   #(effective-type env %)))

(defn- recursive-result [env s t]
  (when (and (<= *depth* 12) (recursive/candidate? env s t))
    (binding [*strict-shapes* true]
      (structural-result env s t))))

(defn structural-mismatch-path
  "Locate a field or position inside an already incompatible structural value."
  [env actual expected original-result]
  (let [result (if (seq (:path original-result))
                 original-result
                 (structural-result env actual expected))]
    (when (and (= :mismatch (:status result)) (seq (:path result))) result)))

(defn nested-platform-mismatch
  "Locate a platform nil after a failed structural comparison."
  [env actual expected original-result]
  (when (:strict-nil env)
    (when (or (seq (:path original-result)) (recursive/contains-structural? :platform actual))
      (when-let [result (structural-mismatch-path env actual expected original-result)]
        (when-let [origin (some-> (:actual result) meta ::platform-origin)]
          (assoc result :platform-origin origin))))))

(declare seqable-type)

(defn- finite-keyword-tags [env type]
  (let [values (vec (take 9 (members env type)))]
    (when (and (<= 1 (count values) 8)
               (every? #(and (= :lit (:t %)) (keyword? (:val %))) values))
      values)))

(defn- tagged-map-sub? [env source targets]
  (when (and (= :map (:t source)) (next targets))
    (let [rows (vec (take 17 (filter #(= :map (:t %)) targets)))]
      (when (<= 2 (count rows) 16)
        (some (fn [[key type]]
                (when (#{:union :ref} (:t type))
                  (let [tags (finite-keyword-tags env type)]
                    (when (next tags)
                      (let [row-tags (mapv (fn [row]
                                            [row (some->> (finite-keyword-tags env (get-in row [:req key]))
                                                          (into #{} (map :val)))])
                                          rows)]
                        (when (every? second row-tags)
                          (every? (fn [tag]
                                    (let [variant (assoc-in source [:req key] tag)]
                                      (some (fn [[row names]]
                                              (and (contains? names (:val tag)) (sub1? env variant row)))
                                            row-tags)))
                                  tags)))))))
              (:req source))))))

(defn- subtype-of-member? [env source targets]
  (loop [remaining (seq targets)]
    (when remaining
      (or (sub1? env source (first remaining)) (recur (next remaining))))))

(def ^:private atomic-type-tags #{:any :class :lit :never :nil :prim :some :unknown})

(defn- ordinary-sub? [env s t]
  (let [source-tag (:t s) target-tag (:t t)]
    (cond
      (> *depth* 12) (inconclusive! :depth)
      (and (atomic-type-tags source-tag) (atomic-type-tags target-tag)
           (not= :sequential (:kind s))
           (not (and (:strict-nil env) (or (:platform s) (:platform t)))))
      ;; Only these atomic comparisons can recur through sub? or sub-result.
      (if (or (and (= :unknown source-tag) (:upper-bound s))
              (and (#{:unknown :any} target-tag) (:non-nil? t)))
        (binding [*depth* (inc *depth*)] (boolean (sub1? env s t)))
        (boolean (sub1? env s t)))
      :else
      (binding [*depth* (inc *depth*)]
        (let [targets (members env t)]
          (loop [sources (seq (members env s))]
            (if sources
              (let [source (first sources)]
                (if (or (and (= :sequential (:kind source)) (every? (set targets) (:types seqable-type)))
                        (subtype-of-member? env source targets)
                        (tagged-map-sub? env source targets)
                        ;; A structural value can be covered by several alternatives
                        ;; even when it is not contained in any one of them.
                        (when (and *contract-subtyping* (#{:map :coll} (:t source))
                                   (< 1 (count (filter #(= (:t source) (:t %)) targets))))
                          (inconclusive! :structural-union)))
                  (recur (next sources))
                  false))
              true)))))))

(defn sub?
  "Proven compatibility within the supported subset, with explicit any as a bypass.
  Unknown is a safe top type: every type fits it, but it does not fit a concrete
  type. Exhausting the recursion budget returns false, not evidence of a subtype.
  Callers wanting tolerant checking must handle unknown separately."
  [env s t]
  (if-let [result (recursive-result env s t)]
    (do (run! inconclusive! (:reasons result))
        (= :proved (:status result)))
    (ordinary-sub? env s t)))

(defn- invariant-field-proof [env]
  (let [pairs (IdentityHashMap.)
        remaining (volatile! 256)
        depth (inc *depth*)
        budget recursive/*max-obligations*
        classes *class-resolutions*]
    (fn [current source target]
      (if (and (identical? env current) (= depth *depth*)
               (= budget recursive/*max-obligations*) (identical? classes *class-resolutions*)
               (not (or *inconclusive* *bypasses* *strict-shapes* *contract-subtyping*)))
        (let [^IdentityHashMap targets (.get pairs source)]
          (if-some [saved (when targets (.get targets target))]
            saved
            (let [answer (sub? current source target)]
              (when (pos? @remaining)
                (let [^IdentityHashMap targets (or targets (IdentityHashMap.))]
                  (.put targets target answer)
                  (when-not (.containsKey pairs source)
                    (.put pairs source targets))
                  (vswap! remaining dec)))
              answer)))
        (sub? current source target)))))

(defn- wide-map-union? [type]
  (and (= :union (:t type)) (>= (count (:types type)) 4)
       (every? #(= :map (:t %)) (:types type))))

(defn sub-preserving-map-keys?
  "Containment that retains known key absence when proving a loop invariant."
  [env source target]
  (binding [*preserve-map-keys* true]
    (if (and *class-resolutions* (not (or *inconclusive* *bypasses* *strict-shapes* *contract-subtyping*))
             (wide-map-union? source) (wide-map-union? target)
             (identical? (ClassLoader/getSystemClassLoader) (.getContextClassLoader (Thread/currentThread))))
      ;; Branch pairs within one proof can reach the same union-valued fields.
      ;; Keep their boolean results only for the immediate map comparisons.
      (binding [*invariant-field-proof* (invariant-field-proof env)]
        (sub? env source target))
      (sub? env source target))))

(defn- ordinary-proof-result [env source target]
  (let [reasons (atom #{})
        existing-bypasses *bypasses*
        new-bypasses (when (and (not existing-bypasses) (::track-bypasses? env))
                       (volatile! #{}))
        bypasses (or existing-bypasses new-bypasses)]
    ;; Nested proofs can share an existing trust accumulator.
    (push-thread-bindings (cond-> {#'*inconclusive* reasons}
                            new-bypasses (assoc #'*bypasses* new-bypasses)))
    (try
      (if (ordinary-sub? env source target)
        (if-let [assumptions (when bypasses (seq @bypasses))]
          {:status :proved :reasons #{} :assumptions (set assumptions)}
          {:status :proved :reasons #{}})
        (let [failure-reasons @reasons]
          (if (seq failure-reasons)
            {:status :inconclusive :reasons failure-reasons}
            {:status :mismatch :reasons #{}})))
      (finally (pop-thread-bindings)))))

(defn sub-result
  "Companion to sub?: {:status :proved|:mismatch|:inconclusive :reasons #{...}}.
  Unknown sources and exhausted recursion cannot prove a concrete mismatch.
  With ::track-bypasses? in env, :assumptions records trusted steps in a
  successful check. Reasons are gathered conservatively across alternatives."
  [env s t]
  (let [result (or (some-> (recursive-result env s t) (update :reasons #(or % #{})))
                   ;; A plain top target accepts a single alternative without
                   ;; consuming a bypass or producing an inconclusive reason.
                   (when (and (#{:unknown :any} (:t t)) (not (:non-nil? t))
                              (not *contract-subtyping*) (not *bypasses*) (<= *depth* 12)
                              (not (expands-members? env s)) (not (expands-members? env t)))
                     {:status :proved :reasons #{}})
                   ;; An unbounded unknown cannot prove a concrete target.
                   ;; Keep contract reasons, nested bounds and the depth limit
                   ;; on the normal proof path.
                   (when (and (= :unknown (:t s)) (not (:upper-bound s)) (not (:non-nil? s))
                              (not *contract-subtyping*) (<= *depth* 12)
                              (not (and (:strict-nil env) (:platform s)))
                              (not (expands-members? env t))
                              (#{:nil :never :some :prim :lit :class :coll :map :map-of :fn} (:t t)))
                     {:status :inconclusive :reasons #{:unknown}})
                   (ordinary-proof-result env s t))]
    (if (and (= #{:map-entries} (:reasons result)) (nilable? env s) (not (nilable? env t)))
      {:status :mismatch :reasons #{}}
      result)))

(defn contract-sub-result
  "Directional containment for public contract shapes. any? admits every input,
  and undeclared keys in an open map have no value constraint."
  ([source target] (contract-sub-result {} source target))
  ([env source target]
   (binding [*strict-shapes* true *contract-subtyping* true]
     (sub-result env source target))))

(defn- scalar-contract [env seen type]
  (let [parts (members env type seen)]
    (when (every? #(#{:prim :class :lit :some :nil :never :any} (:t %)) parts)
      (apply union parts))))

(defn- scalar-category [{:keys [t name val]}]
  (case t
    :prim (cond (#{:int :double :number} name) :number
                (#{:string :keyword :symbol :boolean :uuid} name) name)
    :lit (cond (number? val) :number
               (string? val) :string
               (keyword? val) :keyword
               (symbol? val) :symbol
               (boolean? val) :boolean
               (instance? java.util.UUID val) :uuid)
    nil))

(defn- disjoint-scalar-types? [left right]
  (let [lt (:t left) rt (:t right)
        nonnil? #{:lit :prim :class :some}]
    (cond
      (or (:platform left) (:platform right)) false
      (and (= :lit lt) (= :lit rt)) (not= (:val left) (:val right))
      (= :nil lt) (contains? nonnil? rt)
      (= :nil rt) (contains? nonnil? lt)
      :else (let [a (scalar-category left) b (scalar-category right)]
              (and a b (not= a b))))))

(defn- scalar-intersection [left right]
  (let [ls (members {} left)
        rs (members {} right)]
    (when (<= (* (count ls) (count rs)) 256)
      (let [intersections (for [l ls r rs]
                            (cond
                              (= :proved (:status (contract-sub-result l r))) l
                              (= :proved (:status (contract-sub-result r l))) r
                              :else (or (when (:ambiguous-number-box? l) (fixed-integer-match (:val l) r))
                                        (when (:ambiguous-number-box? r) (fixed-integer-match (:val r) l))
                                        (when (disjoint-scalar-types? l r) never))))]
        (when (every? some? intersections)
          (apply union intersections))))))

(defn- narrower-scalar-contract [env seen a b]
  (when (and a b (not= a b))
    (let [left (scalar-contract env seen a)
          right (scalar-contract env seen b)]
      (when (and left right)
        (cond
          (= :any (:t left)) b
          (= :any (:t right)) a
          (= :proved (:status (contract-sub-result left right))) a
          (= :proved (:status (contract-sub-result right left))) b
          :else (scalar-intersection left right))))))

(defn intersect-input
  "Values admitted by both the declared parameter and the runtime constraint."
  [env declared required]
  (if (= unknown required)
    declared
    (let [input (resolve-t env declared)]
      (cond
        (#{:unknown :any} (:t input)) required
        (sub? env declared required) declared
        (sub? env required declared) required
        :else (or (narrower-scalar-contract env #{} declared required)
                  {:t :intersection :types [declared required]})))))

(defn- merge-spec-maps [env seen a b]
  (let [required (merge (:req a) (:req b))
        optional (apply dissoc (merge (:opt a) (:opt b)) (keys required))
        left (merge (:opt a) (:req a))
        right (merge (:opt b) (:req b))
        refine (fn [row]
                 (reduce-kv (fn [result k _]
                              (if-let [field (narrower-scalar-contract env seen (get left k) (get right k))]
                                (assoc result k field)
                                result))
                            row row))]
    {:t :map :req (refine required) :opt (refine optional)}))

(defn conjoin-open-map-rows
  "Keep the field constraints of two bounded unions of open map shapes."
  [left right]
  (let [left (bounded-branches (members {} left))
        right (bounded-branches (members {} right))
        open-row? #(and (= :map (:t %)) (not (or (:complete-keys? %) (:map-index %) (:record %))))]
    (when (and (seq left) (seq right) (<= (* (count left) (count right)) 64)
               (every? open-row? left) (every? open-row? right))
      (apply union
             (for [a left, b right
                   :let [shape (merge-spec-maps {} #{} a b)]]
               (if (some #{never} (vals (:req shape)))
                 never
                 (assoc shape :inferred true)))))))

;; ---- printing ----

(def ^:dynamic *cur-ns* nil)
(def ^:dynamic *display-namespaces* nil)
(def ^:private unrecognized-display-name (Object.))

(defn same-display-context? [observed before after]
  (or (empty? observed)
      (= before after)
      (not (or (contains? observed unrecognized-display-name)
               (contains? observed (some-> before str))
               (contains? observed (some-> after str))))))

(defn show-kw [k]
  (let [n (cond
            (or *cur-ns* (and *display-namespaces* (instance? clojure.lang.Named k))) (namespace k)
            *display-namespaces* unrecognized-display-name)]
    ;; Only names in the displayed namespace are abbreviated with ::.
    (when (and *display-namespaces* n)
      (vswap! *display-namespaces* conj n))
    (if (and *cur-ns* (= n (str *cur-ns*))) (str "::" (name k)) (str k))))

(def primitive-array-casts
  '{booleans "[Z" bytes "[B" chars "[C" shorts "[S"
    ints "[I" longs "[J" floats "[F" doubles "[D"})

(def ^:private array-class-names
  ["[Z" "[B" "[C" "[S" "[I" "[J" "[F" "[D" "[Ljava.lang.Object;"])

(def seqable-type
  "Values accepted by clojure.lang.RT/canSeq, including nil and JVM arrays."
  (apply union nil-t
         (map class-type (into ["clojure.lang.Seqable" "java.lang.Iterable" "java.lang.CharSequence" "java.util.Map"]
                              array-class-names))))

(def count-input-type
  (apply union nil-t
         (map class-type (into ["clojure.lang.Counted" "clojure.lang.IPersistentCollection"
                                "java.lang.CharSequence" "java.util.Collection" "java.util.Map" "java.util.Map$Entry"]
                              array-class-names))))

(defn- show-count-bounds [{:keys [min-count max-count counted-max]}]
  (str (when (some? counted-max) (str " :count " counted-max))
       (when (and min-count (not= min-count counted-max)) (str " :min-count " min-count))
       (when max-count (str " :max-count " max-count))))

(def ^:private sign-range-names
  (into {} (for [predicate '[pos-int? nat-int? neg-int?]]
             [(:int-range (fixed-integer-predicate-range predicate)) (str predicate)])))

(defn- show-primitive [{primitive :name :keys [numeric-predicates int-range] :as ty}]
  (let [base (cond
               int-range (or (get sign-range-names int-range)
                             (let [[start end] int-range]
                               (str "(s/int-in " (pr-str start) " " (pr-str end) ")")))
               (and (= :string primitive) (length/constrained? ty))
               (pr-str [:string (cond-> {}
                                  (:min-count ty) (assoc :min (:min-count ty))
                                  (:max-count ty) (assoc :max (:max-count ty)))])
               :else (str (when (contains? ty :qualified?)
                            (if (:qualified? ty) "qualified-" "simple-"))
                          (name primitive) "?"))]
    (if-let [[predicate & more] (seq (sort numeric-predicates))]
      (if (and (nil? int-range) (empty? more) (= primitive (first (numeric-predicate-rules predicate))))
        (str predicate)
        (str "(s/and " base " " (str/join " " (cons predicate more)) ")"))
      base)))

(defn- show-java-argument [argument]
  (if (map? argument)
    (str "(t/class " (:class argument) " " (str/join " " (map show-java-argument (:args argument))) ")")
    argument))

(defn- keyword-tail-options [{:keys [req opt map-index exact-keys?] :as type}]
  (when (and (::keyword-tail (meta type)) map-index (not exact-keys?) (not (length/constrained? map-index)))
    (reduce (fn [options [section key {:keys [t name]}]]
              (cond
                (not (and (= :ref t) (qualified-keyword? name))) (reduced nil)
                (= key name) (update options section (fnil conj []) name)
                (= key (keyword (clojure.core/name name)))
                (update options (if (= :req section) :req-un :opt-un) (fnil conj []) name)
                :else (reduced nil)))
            (array-map)
            (for [[section fields] [[:req req] [:opt opt]]
                  [key type] (sort-by (comp pr-str key) fields)]
              [section key type]))))

(defn show
  "Prints a type in the type language, so it can be pasted back into code."
  [t]
  (or (:as t)
      (when-let [excluded (::excluded-tags t)]
        (str "(s/and " (show-primitive t) " (complement " (pr-str (into (sorted-set) excluded)) "))"))
      (some-> t meta ::operator-form pr-str)
    (case (:t t)
      :any "any?" :unknown (if (:non-nil? t) "some?" "t/unknown") :never "t/never" :nil "nil?" :some "some?"
      (:var :ivar :rigid) (str (:name t))
      :direct-protocol (str "(t/direct-protocol " (:name t) ")")
      :associated-source (str "(t/associated-source " (:protocol t) " " (:slot t) ")")
      :associated (str "(t/associated " (:protocol t) " " (show (:receiver t)) " " (:slot t) ")")
      :row-edit (reduce (fn [source [operation key value]]
                          (str "(" (case operation :assoc "t/row-assoc" :dissoc "t/row-dissoc")
                               " " source " " (pr-str key) (when value (str " " (show value))) ")"))
                        (show (:input t)) (:edits t))
      :conditional (str "(t/if-sub " (str/join " " (map show (:inputs t))) ")")
      :all (str "(t/all ["
                (str/join " " (map (fn [{:keys [name bound]}]
                                      (if (= :unknown (:t bound)) (str name)
                                        (str "(" name " :< " (show bound) ")"))) (:binders t)))
                "] " (show (:body t)) ")")
      :prim (show-primitive t)
      :lit (pr-str (:val t))
      :ref (show-kw (:name t))
      :class (if-let [args (:java-type-args t)]
               (show-java-argument {:class (:name t) :args args})
               (:name t))
      :brand (if (:validation? t)
               (str "(t/validated " (pr-str (:id t)) ")")
               (let [base (:base t)
                     rendered (show base)]
                 (str "(t/brand " (if (= :lit (:t base)) (str "#{" rendered "}") rendered)
                      " " (pr-str (:id t)) ")")))
      :atom (str "(t/atom " (show (:of t)) ")")
      :volatile (str "(t/volatile " (show (:of t)) ")")
      :intersection (str "(t/and " (str/join " " (map show (:types t))) ")")
      :union (cond
               (= seqable-type t) "seqable?"
               (= count-input-type t) "t/count-input"
               :else (let [ts (:types t)
                           others (remove #(= :nil (:t %)) ts)
                           core (cond (= 1 (count others)) (show (first others))
                                      (every? #(= :lit (:t %)) others) (str "#{" (str/join " " (map show others)) "}")
                                      :else (str "(t/or " (str/join " " (map show others)) ")"))]
                       (if (some #(= :nil (:t %)) ts) (str "(s/nilable " core ")") core)))
      :merge (str "(s/merge " (str/join " " (map show (:types t))) ")")
      :map (let [tail-options (when-not (:fresh t) (keyword-tail-options t))]
             (cond
               (:fresh t)
               (str "{" (str/join ", " (map (fn [[k v]] (str (pr-str k) " " (show v))) (:req t))) "}")
               tail-options
               (str "(t/keys " (pr-str tail-options) " :rest " (show (:map-index t)) ")")
               (and (:string-keys? t) (every? string? (concat (keys (:req t)) (keys (:opt t)))))
               (let [fields (fn [entries]
                              (str "{" (str/join ", " (map (fn [[k v]] (str (pr-str k) " " (show v))) (sort-by key entries))) "}"))
                     rest-type (get-in t [:map-index :v])]
                 (str "(t/keys-str " (fields (:req t))
                      (when (seq (:opt t)) (str " :opt " (fields (:opt t))))
                      (cond (:exact-keys? t) " :closed true"
                            (and rest-type (not= unknown rest-type)) (str " :rest " (show rest-type))) ")"))
               (some (complement keyword?) (concat (keys (:req t)) (keys (:opt t))))
               "map?"
               :else
               (str "(s/keys"
                    (when (seq (:req t)) (str " :req [" (str/join " " (map show-kw (keys (:req t)))) "]"))
                    (when (seq (:opt t)) (str " :opt [" (str/join " " (map show-kw (keys (:opt t)))) "]"))
                    ")")))
      :map-of (str "(s/map-of " (show (:k t)) " " (show (:v t)) (show-count-bounds t) ")")
      :coll (cond
              (and (= :sequential (:kind t)) (:items t))
              (str "(s/spec (s/cat"
                   (apply str (map-indexed #(str " :arg" (inc %1) " " (show %2)) (:items t))) "))")
              (and (:items t) (::tuple-contract (meta t)))
              (str "(s/tuple" (apply str (map #(str " " (show %)) (:items t))) ")")
              :else
              (str "(s/coll-of " (show (:of t))
                   (when-let [k (if (:list-kind? t) :list (:kind t))] (str " :kind " (name k) "?"))
                   (show-count-bounds t)
                   (when (:distinct? t) " :distinct true")
                   ")"))
      :fn (if-let [ars (seq (:arities t))]
            (let [ar (fn [a] (str "[" (str/join " " (concat (map show (:params a))
                                                            (repeat (get a :rest-min 0) (some-> (:rest a) show))
                                                            (when (:rest a) ["&" (show (:rest a))])
                                                            (when (:kwargs a) ["&" (show (:kwargs a))])
                                                            [":->" (show (:ret a))])) "]"))]
              (if (= 1 (count ars)) (ar (first ars)) (str "(" (str/join " " (map ar ars)) ")")))
            "fn?")
      (pr-str t))))

;; ---- reading the type language ----

(def ^:private pred-prims
  '{string? :string
    double? :double number? :number
    keyword? :keyword
    symbol? :symbol boolean? :boolean uuid? :uuid inst? :inst
    map? :map vector? :vector set? :set seq? :seq coll? :coll})

(def collection-interface-predicates
  {'associative? "clojure.lang.Associative"
   'indexed? "clojure.lang.Indexed"
   'list? persistent-list-class
   'sorted? "clojure.lang.Sorted"
   'chunked-seq? "clojure.lang.IChunkedSeq"})

(defn builtin-predicate-type
  "Read a recognized core predicate by its resolved unqualified name."
  [predicate]
  (or (fixed-integer-predicate-range predicate)
      (when-let [[primitive] (numeric-predicate-rules predicate)]
        (with-meta (assoc (prim primitive) :numeric-predicates #{predicate})
          {::unchecked-contract true}))
    (when-let [primitive (pred-prims predicate)] (prim primitive))
    (some-> (collection-interface-predicates predicate) class-type)
    (case predicate
      any? any
      some? some-t
      nil? nil-t
      int? fixed-integer-type
      integer? integer-type
      ;; Clojure float? accepts both boxed floating point classes.
      float? floating-type
      decimal? (assoc (class-type "java.math.BigDecimal") :as "decimal?")
      ratio? (assoc (class-type "clojure.lang.Ratio") :as "ratio?")
      rational? (assoc (union integer-type
                              (class-type "java.math.BigDecimal")
                              (class-type "clojure.lang.Ratio"))
                       :as "rational?")
      seqable? seqable-type
      sequential? (assoc (class-type sequential-class) :as "sequential?")
      counted? (assoc (class-type counted-class) :as "counted?")
      map-entry? (class-type "java.util.Map$Entry")
      ifn? (assoc (class-type "clojure.lang.IFn") :as "ifn?")
      fn? (assoc (class-type "clojure.lang.Fn") :as "fn?")
      reversible? (class-type "clojure.lang.Reversible")
      record? (class-type "clojure.lang.IRecord")
      char? (class-type "java.lang.Character")
      uri? (class-type "java.net.URI")
      bytes? (class-type "[B")
      class? (class-type "java.lang.Class")
      future? (class-type "java.util.concurrent.Future")
      delay? (class-type "clojure.lang.Delay")
      var? (class-type "clojure.lang.Var")
      volatile? (class-type "clojure.lang.Volatile")
      true? (lit true)
      false? (lit false)
      nil)))

(defn type-form-op [ctx sym]
  (when (symbol? sym)
    (let [sym (get (:refers ctx) sym sym)
          n (namespace sym)
          full (when n (str (get (:aliases ctx) (symbol n) n)))]
      (cond (#{"clojure.spec.alpha" "s"} full) (keyword "s" (name sym))
            (= "t" n) (keyword "t" (name sym))
            (and (= "clojure.core" full) (#{"fn" "partial"} (name sym))) (keyword (name sym))
            (nil? n) (if (= sym (get-in ctx [:refer-clojure :rename 'partial])) :partial (keyword (name sym)))
            :else nil))))

(declare parse-type)

(defn- refers-name? [names sym]
  (loop [names (seq names)]
    (if names
      (or (= sym (first names)) (recur (next names)))
      false)))

(defn core-name
  "Unqualified name of a core symbol in a source context, or nil."
  [ctx head]
  (when (and (symbol? head)
             (not (contains? (:locals ctx) head))
             (not (contains? (:defined-symbols ctx) head)))
    (let [sym (get (:refers ctx) head head)]
      (if-let [n (namespace sym)]
        (let [qualifier (symbol n)]
          (when (= 'clojure.core (get (:aliases ctx) qualifier qualifier))
            (symbol (name sym))))
        (let [refers (:refer-clojure ctx)]
          (if (empty? refers)
            sym
            (let [{:keys [only exclude rename]} refers
                  original (or (when-let [renames (seq rename)]
                                 (some (fn [[from to]] (when (= sym to) from)) renames))
                               (when-not (contains? rename sym) sym))]
              (when (and original (not (refers-name? exclude original))
                         (or (not (contains? refers :only)) (refers-name? only original)))
                original))))))))

(defn- literal-set-member? [value]
  (or (nil? value) (string? value) (keyword? value) (number? value) (boolean? value)))

(defn- literal-set-type [values]
  (apply union (map (fn [value]
                      (cond
                        (nil? value) nil-t
                        (number? value) (assoc (lit value) :ambiguous-number-box? true)
                        :else (lit value)))
                    (sort-by pr-str values))))

(defn- quoted-set-symbol [value]
  (when (and (seq? value) (= 'quote (first value)) (= 2 (count value)) (symbol? (second value)))
    (second value)))

(defn- literal-set-values [form allow-bare-symbols? quoted?]
  (when (and (set? form)
             (every? #(or (literal-set-member? %)
                          (and allow-bare-symbols? (symbol? %))
                          (and (not quoted?) (quoted-set-symbol %)))
                     form))
    (if quoted? form (map #(or (quoted-set-symbol %) %) form))))

(defn- runtime-literal-set-values [form]
  (if (and (seq? form) (= 'quote (first form)) (= 2 (count form)))
    (literal-set-values (second form) true true)
    (literal-set-values form false false)))

(defn- source-set-type [ctx form membership?]
  (when-let [members (source-var-value ctx form :set)]
    (apply union (if membership? members (filter :val members)))))

(defn- reader-parameter-symbol? [ctx value]
  (and (::reader-fn ctx) (simple-symbol? value)
       (re-matches #"%(?:&|[0-9]+)?" (name value))))

(defn- runtime-set-predicate-type [ctx parameter? form membership?]
  (or (when-let [values (runtime-literal-set-values form)]
        (when-not (some #(reader-parameter-symbol? ctx %) values)
          (literal-set-type (if membership? values (filter identity values)))))
      (when-not (parameter? form) (source-set-type ctx form membership?))))

(defn- literal-equality-type [ctx form]
  (cond
    (nil? form) nil-t
    (or (boolean? form) (keyword? form) (string? form)) (lit form)
    :else (when-let [value (quoted-set-symbol form)]
            (when-not (reader-parameter-symbol? ctx value) (lit value)))))

(defn- parse-literal-set [ctx form quoted?]
  (when-let [values (literal-set-values form (or quoted? (not (:spec? ctx))) quoted?)]
    (cond
      ;; A set predicate returns the member itself.
      (:spec? ctx) (literal-set-type (filter identity values))
      (and (seq values) (not-any? nil? values)) (literal-set-type values))))

(defn instance-predicate-type
  "A type constraint from a literal class in instance?."
  [ctx class-form]
  (when (and (symbol? class-form) (not (primitives (str class-form)))
             (not (contains? (:locals ctx) class-form))
             (not (contains? (:refers ctx) class-form))
             (or (contains? (:local-source-class-names ctx) class-form)
                 (not (contains? (:defined-symbols ctx) class-form))))
    (when-let [class-name (resolve-class (:imports ctx) class-form)]
      (if (= "java.lang.Object" class-name) some-t (class-type class-name)))))

(defn- partial-instance-type [ctx form]
  (let [[head predicate class-form & extra] form]
    (when (and (= 'partial (core-name ctx head))
               (= 'instance? (core-name ctx predicate)) (empty? extra))
      (instance-predicate-type ctx class-form))))

(defn- refine-predicate-type [left right]
  (let [refined (cond
                  (and (= some-t right) (nilable? {} left)) (remove-nil {} left)
                  (and (= some-t left) (nilable? {} right)) (remove-nil {} right)
                  :else (or (narrower-scalar-contract {} #{} left right) left))
        ranges (seq (keep :int-range [left right]))
        refined (if (and ranges (= :prim (:t refined)) (= :int (:name refined)))
                  (let [overlap (intersect-int-ranges ranges)]
                    (if (= never overlap) never (assoc refined :int-range (:int-range overlap))))
                  refined)
        refined (if (and (= :prim (:t left) (:t right)) (= :string (:name left) (:name right)))
                  (let [lower (max (get left :min-count 0) (get right :min-count 0))
                        upper (when-let [bounds (seq (keep :max-count [left right]))] (apply min bounds))]
                    (if (and upper (> lower upper))
                      never
                      (length/with-bounds refined lower upper)))
                  refined)
        predicates (into (:numeric-predicates refined #{})
                         (concat (:numeric-predicates left) (:numeric-predicates right)))]
    (cond-> refined
      (and (seq predicates) (= :prim (:t refined)) (#{:int :double :number} (:name refined)))
      (assoc :numeric-predicates predicates))))

(defn predicate-intersection
  "Keep the modeled constraints of predicates that check the same input."
  [types]
  (when-let [types (seq types)]
    (vary-meta
     (reduce (fn [left right]
               (if (and (#{:map :map-of :coll} (:t right)) (sub? {} right left))
                 right
                 (refine-predicate-type left right)))
             types)
     assoc ::unchecked-contract true)))

(defn- predicate-expression-type [ctx parameter? expression]
  (when (seq? expression)
    (let [[head arg value & more] expression
          op (core-name ctx head)]
      (case op
        contains? (when (and (parameter? value) (empty? more))
                    (runtime-set-predicate-type ctx parameter? arg true))
        instance? (when (and (parameter? value) (empty? more))
                    (instance-predicate-type ctx arg))
        ;; With a literal first, the argument cannot supply a custom equals implementation.
        = (when (and (parameter? value) (empty? more))
            (literal-equality-type ctx arg))
        and (let [checks (mapv (fn [clause] [clause (predicate-expression-type ctx parameter? clause)])
                               (rest expression))]
              (when-let [known (seq (keep second checks))]
                (when-let [opaque (:fail ctx)]
                  (doseq [[clause type] checks :when (nil? type)]
                    (opaque clause)))
                (predicate-intersection known)))
        or (let [branches (mapv #(predicate-expression-type ctx parameter? %) (rest expression))]
             (when (and (seq branches) (every? some? branches))
               (apply union branches)))
        (when (and (= 2 (count expression)) (parameter? arg))
          (or (qualification-target op)
              (builtin-predicate-type op)
              (runtime-set-predicate-type ctx parameter? head false)))))))

(defn- read-predicate-body [ctx form read-body]
  (when (seq? form)
    (let [[head params body & more] form
          param (first (when (vector? params) params))
          reader-fn? (:typespec.parse/reader-fn (meta form))]
      (when (and (or reader-fn? (= 'fn* head) (= 'fn (core-name ctx head)))
                 (simple-symbol? param) (= 1 (count params)) (empty? more)
                 (not-any? (comp :typespec.parse/source-meta meta) [param params]))
        (read-body (-> ctx
                       (update :defined-symbols (fnil conj #{}) param)
                       (assoc ::reader-fn reader-fn?))
                   (fn [argument] (or (= param argument) (and reader-fn? (= '%1 argument))))
                   body)))))

(defn predicate-spec-type
  "Type of a recognized unary Spec predicate, or nil for an opaque expression."
  [ctx form]
  (read-predicate-body ctx form predicate-expression-type))

(defn- named-spec-input [ctx name seen read-input]
  (when (and (not (seen name)) (< (count seen) 64))
    (let [definitions (:spec-definitions ctx)]
      (when-let [{:keys [spec-form spec-context]} (definitions name)]
        (let [source (assoc spec-context :spec-definitions definitions :fail (constantly nil))]
          (when-let [type (read-input source spec-form (conj seen name))]
            (vary-meta type assoc ::referenced-specs #{name})))))))

(defn callable-predicate-type
  "A necessary type constraint from a recognized unary predicate expression."
  [ctx form]
  (or (some->> (runtime-literal-set-values form) (filter identity) literal-set-type)
      (cond
        (symbol? form) (let [predicate (core-name ctx form)]
                         (or (qualification-target predicate) (builtin-predicate-type predicate)
                             (source-set-type ctx form false)))
        (seq? form) (let [[head & predicates] form
                          combinator (core-name ctx head)]
                      (if (#{'every-pred 'some-fn} combinator)
                        (when (seq predicates)
                          (let [types (mapv #(callable-predicate-type ctx %) predicates)]
                            (when (every? some? types)
                              (case combinator
                                every-pred (predicate-intersection types)
                                some-fn (apply union types)))))
                        (or (partial-instance-type ctx form) (predicate-spec-type ctx form)))))))

(defn- transparent-predicate-type [ctx form seen]
  (cond
    (qualified-keyword? form) (named-spec-input ctx form seen transparent-predicate-type)
    (seq? form) (case (type-form-op ctx (first form))
                  :s/nilable (when (= 2 (count form))
                               (when-let [type (transparent-predicate-type ctx (second form) seen)]
                                 (vary-meta (union type nil-t) merge (select-keys (meta type) [::referenced-specs]))))
                  :s/int-in (int-range-spec-type ctx form)
                  (callable-predicate-type ctx form))
    :else (callable-predicate-type ctx form)))

(defn spec-option-map
  "Reads keyword argument pairs with an optional trailing map."
  [options]
  (let [m (if (even? (count options))
            (apply hash-map options)
            (when (map? (last options))
              (into (apply hash-map (butlast options)) (last options))))]
    (when (and m (every? keyword? (keys m))) m)))

(defn- unchecked-spec [ctx form reason type]
  (when-let [gap (:spec-gap ctx)] (gap form reason))
  (vary-meta type assoc ::unchecked-contract true))

(defn- wrapped-spec-form [op [_ spec & options]]
  (when (case op
          :s/spec (some? (spec-option-map options))
          :s/nonconforming (empty? options)
          :s/with-gen (= 1 (count options))
          false)
    spec))

(defn- map-input-shape [type]
  (when (and type
             (not= 's/or (::shape-form (meta type)))
             (every? #(= :map (:t %)) (members {} type)))
    type))

(defn- shape-references [shapes]
  (into #{} (mapcat #(-> % meta ::referenced-specs)) shapes))

(defn- conjunction-input-shape [ctx form seen]
  (cond
    (qualified-keyword? form) (named-spec-input ctx form seen conjunction-input-shape)
    (seq? form)
    (let [op (type-form-op ctx (first form))]
      (case op
        (:s/keys :s/tuple :s/map-of) (parse-type ctx form)
        :s/coll-of (let [{:keys [kind]} (spec-option-map (drop 2 form))]
                     (when (or (nil? kind) (#{'map? 'vector? 'set? 'list? 'seq?} (core-name ctx kind)))
                       (parse-type ctx form)))
        :s/nilable (when (= 2 (count form))
                     (when-let [inner (conjunction-input-shape ctx (second form) seen)]
                       (with-meta (union inner nil-t)
                         (select-keys (meta inner) [::referenced-specs]))))
        :s/or (let [options (rest form)
                    tags (take-nth 2 options)]
                (when (and (seq tags) (even? (count options)) (every? keyword? tags) (apply distinct? tags))
                  (let [branches (mapv #(conjunction-input-shape ctx % seen) (take-nth 2 (rest options)))]
                    (when (every? some? branches)
                      (with-meta (apply union branches)
                        {::shape-form 's/or
                         ::referenced-specs (shape-references branches)})))))
        :s/merge (let [parts (mapv #(map-input-shape (conjunction-input-shape ctx % seen)) (rest form))]
                   (when (and (seq parts) (every? some? parts))
                     (with-meta {:t :merge :types parts}
                       {::referenced-specs (shape-references parts)})))
        (when-let [inner (wrapped-spec-form op form)]
          (recur ctx inner seen))))))

(defn- nonconforming-map-input [ctx form seen]
  (cond
    (qualified-keyword? form) (named-spec-input ctx form seen nonconforming-map-input)
    (and (seq? form) (= :s/nonconforming (type-form-op ctx (first form))) (= 2 (count form)))
    (map-input-shape (conjunction-input-shape ctx (second form) seen))))

(defn- map-conjunction [ctx forms]
  (loop [[form & more] forms, shapes [], conformed-keys nil]
    (let [preserving (nonconforming-map-input ctx form #{})
          shape (or preserving (map-input-shape (conjunction-input-shape ctx form #{})))
          fields (when shape
                   (into #{} (mapcat (fn [{:keys [req opt]}] (concat (keys req) (keys opt))))
                         (members {} shape)))]
      ;; s/keys can conform every registered qualified key, as well as the
      ;; unqualified keys it declares. Other unqualified fields are untouched.
      (if (and shape
               (or (nil? conformed-keys)
                   (and (not-any? qualified-keyword? fields) (not-any? conformed-keys fields))))
        (recur more (conj shapes shape) (if preserving conformed-keys (into (or conformed-keys #{}) fields)))
        (when (< 1 (count shapes))
          (when-let [combined (map-input-shape {:t :merge :types shapes})]
            (with-meta combined
              {::referenced-specs (shape-references shapes)})))))))

(defn- dictionary-key-conjunction [ctx forms]
  (let [[dictionary fields & extra] forms]
    (when (and (empty? extra) (seq? dictionary) (seq? fields)
               (= :s/map-of (type-form-op ctx (first dictionary)))
               (= :s/keys (type-form-op ctx (first fields)))
               (= 3 (count dictionary))
               (= 'keyword? (core-name ctx (second dictionary)))
               (= 'any? (core-name ctx (nth dictionary 2))))
      (let [shape (conjunction-input-shape ctx fields #{})]
        (when (= :map (:t shape))
          (assoc shape :map-index {:t :map-of :k (prim :keyword) :v any}))))))

(defn- spec-conjunction [ctx forms]
  ;; The first transforming spec can still constrain the original input
  ;; when all earlier predicates preserve it.
  (let [prefix (seq (take-while some? (map #(transparent-predicate-type ctx % #{}) forms)))
        remaining (drop (count prefix) forms)
        map-shape (or (dictionary-key-conjunction ctx remaining)
                      (map-conjunction ctx remaining))]
    (if prefix
      (let [leading (first forms)
            refined (reduce refine-predicate-type prefix)
            shape (or map-shape (conjunction-input-shape ctx (first remaining) #{}))
            shape (if (and (= :union (:t shape)) (nilable? {} shape)
                           (= :mismatch (:status (contract-sub-result nil-t refined))))
                    (vary-meta (remove-nil {} shape) merge (select-keys (meta shape) [::referenced-specs]))
                    shape)
            refined (if (and shape (= :proved (:status (contract-sub-result shape refined))))
                      shape
                      refined)
            type (if (and (qualified-keyword? leading) (= refined (first prefix)))
                   (ref-t leading)
                   refined)
            references (shape-references (cons refined prefix))]
        {:type (cond-> type (seq references) (vary-meta assoc ::referenced-specs references))
         :exact? (and (empty? remaining)
                      (some #(= refined %) prefix)
                      (not-any? (comp seq :numeric-predicates) prefix)
                      (every? #(= :proved (:status (contract-sub-result refined %))) prefix))})
      {:type (or map-shape (parse-type ctx (first forms)))
       :exact? (empty? (next forms))})))

(defn- flat-keys [x] (cond (keyword? x) [x] (seq? x) (mapcat flat-keys (rest x)) :else []))

(defn- conjunctive-keys [groups]
  (reduce (fn [prefix suffix]
            (or (bounded-branches (for [a prefix b suffix] (into a b)))
                (reduced nil)))
          [#{}] groups))

(defn- key-group-branches [key-name form]
  (cond
    (keyword? form) [#{(key-name form)}]
    (seq? form)
    (let [[op & children] form
          branches (mapv #(key-group-branches key-name %) children)]
      (when (and (seq children) (every? some? branches))
        (case op
          and (conjunctive-keys branches)
          or (bounded-branches (mapcat identity branches))
          nil)))))

(defn- spec-keys-options [args]
  (when-let [{:keys [req opt req-un opt-un] :as options} (spec-option-map args)]
    (when (and (every? #(or (nil? %) (sequential? %)) [req opt req-un opt-un])
               (every? #(or (keyword? %) (seq? %)) (concat req req-un))
               (every? keyword? (concat opt opt-un)))
      options)))

(defn- parse-keys [ctx form {:keys [req opt req-un opt-un]}]
  (let [short-key (comp keyword name)
        un (fn [ks] (map (fn [k] [(short-key k) (ref-t k)]) ks))
        q (fn [ks] (map (fn [k] [k (ref-t k)]) ks))
        plain #(filter keyword? %)
        [qualified-groups unqualified-groups] (map #(filter seq? %) [req req-un])
        required (concat (q (plain req)) (un (plain req-un)))
        optional (concat (q (concat opt (mapcat flat-keys qualified-groups)))
                         (un (concat opt-un (mapcat flat-keys unqualified-groups))))
        req-map (into (array-map) required)
        opt-map (into (array-map) optional)
        conflicts (into (set (filter req-map (keys opt-map)))
                        (keep (fn [[k entries]] (when (next (distinct entries)) k)))
                        (group-by first (concat required optional)))
        conflicts (vec (sort-by pr-str conflicts))
        req-map (reduce #(if (contains? %1 %2) (assoc %1 %2 unknown) %1) req-map conflicts)
        opt-map (reduce #(if (contains? %1 %2) (assoc %1 %2 unknown) %1) opt-map conflicts)
        opt-map (apply dissoc opt-map (keys req-map))
        grouped? (or (seq qualified-groups) (seq unqualified-groups))
        groups (concat (map #(key-group-branches identity %) qualified-groups)
                       (map #(key-group-branches short-key %) unqualified-groups))
        row {:t :map :req req-map :opt opt-map}
        result (if grouped?
                 (if-let [branches (when (every? some? groups) (conjunctive-keys groups))]
                   (apply union (for [ks branches]
                                  (let [selected (select-keys opt-map (sort-by pr-str ks))]
                                    {:t :map :req (merge selected req-map)
                                     :opt (apply dissoc opt-map ks)})))
                   (vary-meta row assoc ::unchecked-contract true))
                 row)]
    (when (and (seq conflicts) (:key-conflict ctx))
      ((:key-conflict ctx) "TSP120-02" form (str "conflicting s/keys declarations for " (str/join ", " conflicts))))
    (vary-meta result merge
               (cond-> {}
                 (seq conflicts) (assoc ::shape-conflicts conflicts ::unchecked-contract true)
                 grouped? (assoc ::shape-form 's/keys)))))

(defn- parse-operator [ctx operator form]
  (let [[_ source & keys] form
        argc (dec (count form))
        valid-arity? (case operator
                       (t/pick t/omit) (pos? argc)
                       (t/partial t/keys-of t/exact) (= 1 argc)
                       t/get (= 2 argc))]
    (if (and valid-arity? (every? keyword? keys))
      (let [failed? (volatile! false)
            input (parse-type (assoc (dissoc ctx :key-conflict)
                                    :fail (fn [bad] (vreset! failed? true) ((:fail ctx) bad))) source)]
        (if @failed?
          (with-meta unknown {::invalid-operator true})
          (with-meta {:t :operator :operator operator :input input :keys (vec (sort-by pr-str (distinct keys)))}
            {::operator-form form})))
      (do ((:operator-error ctx) "TSP270-01" form
           (str operator " expects " (case operator
                                        (t/pick t/omit) "a map type followed by zero or more keyword literals"
                                        t/get "a map type and one keyword literal"
                                        "one map type")))
          (with-meta unknown {::invalid-operator true})))))

(defn- parse-template [ctx form]
  (let [pieces (rest form)]
    (if (seq pieces)
      (let [failed? (volatile! false)
            parse (fn [piece]
                    (if (string? piece)
                      (lit piece)
                      (parse-type (assoc ctx :fail (fn [bad] (vreset! failed? true) ((:fail ctx) bad))) piece)))
            inputs (mapv parse pieces)]
        (if @failed?
          (with-meta unknown {::invalid-operator true})
          (with-meta {:t :operator :operator 't/template :inputs inputs} {::operator-form form})))
      (do ((:operator-error ctx) "TSP273-01" form "t/template expects at least one string literal or finite string type")
          (with-meta unknown {::invalid-operator true})))))

(defn- parse-map-fields [ctx form]
  (let [[_ source fields & args] form
        {:keys [presence] :or {presence :preserve} :as options} (spec-option-map args)
        field-spec? (fn [value]
                      (or (keyword? value)
                          (and (vector? value) (= 2 (count value)) (keyword? (first value)))))]
    (if (and options (every? #{:presence} (keys options)) (#{:preserve :optional :required} presence)
             (map? fields) (every? keyword? (keys fields)) (every? field-spec? (vals fields)))
      (let [failed? (volatile! false)
            operands (assoc ctx :fail (fn [bad] (vreset! failed? true) ((:fail ctx) bad)))
            input (parse-type operands source)
            field-ctx (-> operands
                          (dissoc :operator-error)
                          (update :type-vars assoc 't/field {:t :mapped-value} 't/key {:t :mapped-key}))
            mappings (mapv (fn [[from spec]]
                             (if (keyword? spec)
                               {:from from :to spec :type {:t :mapped-value}}
                               {:from from :to (first spec) :type (parse-type field-ctx (second spec))}))
                           (sort-by (comp pr-str key) fields))]
        (if @failed?
          (with-meta unknown {::invalid-operator true})
          (with-meta {:t :operator :operator 't/map-fields :input input :mappings mappings :presence presence}
            {::operator-form form})))
      (do ((:operator-error ctx) "TSP271-01" form
           "t/map-fields expects a map type, a map of source keys to target keys or [key type], and optional :presence")
          (with-meta unknown {::invalid-operator true})))))

(defn- parse-conditional-operator [ctx operator form]
  (let [args (rest form)
        condition? (= 't/if-sub operator)]
    (if (= (count args) (if condition? 4 1))
      (let [failed? (volatile! false)
            operands (assoc ctx :fail (fn [bad] (vreset! failed? true) ((:fail ctx) bad)))
            inputs (mapv #(parse-type operands %) args)]
        (if @failed?
          (with-meta unknown {::invalid-operator true})
          (with-meta {:t :operator :operator operator :inputs inputs} {::operator-form form})))
      (do ((:operator-error ctx) "TSP272-01" form
           (str operator " expects " (if condition? "input, bound, true type, and false type" "one input type")))
          (with-meta unknown {::invalid-operator true})))))

(defn- qualify-protocol [ctx protocol]
  (when (symbol? protocol)
    (let [protocol (get (:refers ctx) protocol protocol)
          owner (if-let [alias (namespace protocol)]
                  (get (:aliases ctx) (symbol alias) alias)
                  (:ns ctx))]
      (when owner (symbol (str owner) (name protocol))))))

(defn- parse-direct-protocol [ctx [_ protocol :as form]]
  (when (and (:bound-context ctx) (= 2 (count form)))
    (when-let [name (qualify-protocol ctx protocol)] {:t :direct-protocol :name name})))

(defn- parse-associated [ctx operator form]
  (let [[_ protocol first-arg second-arg] form
        source? (= :t/associated-source operator)
        name (qualify-protocol ctx protocol)
        slot (if source? first-arg second-arg)
        valid? (and name (keyword? slot)
                    (if source? (and (:bound-context ctx) (= 3 (count form))) (= 4 (count form))))]
    (if valid?
      (if source?
        {:t :associated-source :protocol name :slot slot}
        (let [receiver (parse-type (assoc ctx :bound-context true) first-arg)]
          (if (#{:class :var} (:t receiver))
            (with-meta {:t :associated :protocol name :receiver receiver :slot slot} {::associated-form form})
            (do ((:operator-error ctx) "TSP232-01" form "t/associated requires a nominal class or generic receiver")
                (with-meta unknown {::invalid-operator true})))))
      (do ((:operator-error ctx) "TSP232-01" form
           (if source? "t/associated-source expects a protocol and slot keyword in a generic bound"
                       "t/associated expects a protocol, receiver type and slot keyword"))
          (with-meta unknown {::invalid-operator true})))))

(defn- parse-row-edit [ctx operator [_ input & args :as form]]
  (let [assoc? (= :t/row-assoc operator)
        keys (if assoc? (take-nth 2 args) args)
        valid? (and (:inside-all ctx) (not (:bound-context ctx)) (seq keys) (every? keyword? keys)
                    (or (not assoc?) (even? (count args))))]
    (if valid?
      (let [source (parse-type ctx input)]
        (if (symbolic-row? source)
          (vary-meta (row-edit source (if assoc?
                                        (mapv (fn [[key type]] [:assoc key (parse-type ctx type)]) (partition 2 args))
                                        (mapv #(vector :dissoc %) keys)))
                     assoc ::row-form form)
          (do ((:operator-error ctx) "TSP311-01" form "row operations require a generic map parameter as input")
              (with-meta unknown {::invalid-operator true}))))
      (do ((:operator-error ctx) "TSP311-01" form
           (if assoc? "t/row-assoc expects a generic map parameter and keyword/type pairs"
                      "t/row-dissoc expects a generic map parameter and keyword literals"))
          (with-meta unknown {::invalid-operator true})))))

(def ^:private spec-regex-ops #{:s/cat :s/alt :s/? :s/* :s/+ :s/& :s/keys*})

(defn- regex-op [ctx form]
  (when (seq? form)
    (spec-regex-ops (type-form-op ctx (first form)))))

(defn- resolve-regex [ctx form root?]
  (loop [ctx ctx form form]
    (let [operator (when (seq? form) (type-form-op ctx (first form)))]
      (cond
        (spec-regex-ops operator)
        {:context ctx :form form}

        (case operator
          :s/with-gen (= 3 (count form))
          :s/spec (and root? (next form) (some? (spec-option-map (drop 2 form))))
          :s/nonconforming (and root? (= 2 (count form)))
          false)
        (recur ctx (second form))

        (qualified-keyword? form)
        (when-let [{:keys [spec-form spec-context]} (get-in ctx [:spec-definitions form])]
          (if (or (contains? (:active-regex-specs ctx) form)
                  (neg? (vswap! (:regex-expansion-budget ctx) dec)))
            {:opaque? true}
            (recur (assoc spec-context
                          :fail (:fail ctx)
                          :spec-definitions (:spec-definitions ctx)
                          :unchecked-regex (:unchecked-regex ctx)
                          :regex-expansion-budget (:regex-expansion-budget ctx)
                          :active-regex-specs (conj (:active-regex-specs ctx) form))
                   spec-form)))))))

(declare regex-branches)

(defn- regex-tail? [branch]
  (or (:rest branch) (:kwargs branch)))

(defn- regex-form-branches [ctx form]
  (let [empty-branch {:params [] :rest nil}
        operator (regex-op ctx form)
        operands (when operator (rest form))
        inner (first operands)]
    (case operator
      (:s/cat :s/alt)
      (when (and (even? (count operands))
                 (every? keyword? (take-nth 2 operands))
                 (or (= :s/cat operator) (seq operands)))
        (let [branches (mapv #(regex-branches ctx %) (take-nth 2 (next operands)))]
          (when (every? some? branches)
            (if (= :s/alt operator)
              (bounded-branches (mapcat identity branches))
              (reduce (fn [prefix suffix]
                        (if (and (some regex-tail? prefix) (some #(or (regex-tail? %) (seq (:params %))) suffix))
                          (reduced nil)
                          (or (bounded-branches
                               (for [p prefix s suffix]
                                 (merge p (if (regex-tail? p) (dissoc s :rest) s)
                                        {:params (into (:params p) (:params s))})))
                              (reduced nil))))
                      [empty-branch] branches)))))

      :s/? (when (= 1 (count operands))
             (when-let [branches (regex-branches ctx inner)]
               (bounded-branches (cons empty-branch branches))))
      (:s/* :s/+) (when (and (= 1 (count operands)) (not (resolve-regex ctx inner false)))
                    [(cond-> (assoc empty-branch :rest (parse-type ctx inner))
                       (= :s/+ operator) (assoc :rest-min 1))])
      :s/& (when (seq operands)
             (when-let [branches (regex-branches ctx inner)]
               ;; The remaining predicates inspect the conformed arguments.
               ;; They can reject a match without enlarging the argument shape.
               (run! (:fail ctx) (rest operands))
               (when-let [unchecked (:unchecked-regex ctx)]
                 (when (next operands) (vreset! unchecked true)))
               branches))
      :s/keys* (when-let [options (spec-keys-options operands)]
                 [(assoc empty-branch :kwargs (parse-keys ctx form options) :keyword-regex? true)]))))

(defn- regex-branches [ctx form]
  (if-let [{source :context regex :form} (resolve-regex ctx form false)]
    (when regex (regex-form-branches source regex))
    [{:params [(parse-type ctx form)] :rest nil}]))

(defn- positional-spec-field [parameter? form]
  (when (and (seq? form) (= 2 (count form)) (keyword? (first form)) (parameter? (second form)))
    (first form)))

(defn- sequential-spec-element [ctx form]
  (when (and (seq? form) (= :s/coll-of (type-form-op ctx (first form))))
    (let [options (spec-option-map (drop 2 form))]
      (when (and (= 'sequential? (core-name ctx (:kind options))) (not (contains? options :into)))
        (second form)))))

(defn- spec-row-width-fields [ctx predicate]
  (read-predicate-body
   ctx predicate
   (fn [context parameter? expression]
     (when (seq? expression)
       (let [[apply-op equal-op columns rows & extra] expression]
         (when (and (empty? extra) (= 'apply (core-name context apply-op))
                    (= '= (core-name context equal-op)) (seq? columns) (seq? rows))
           (let [[count-op columns & more-columns] columns
                 [map-op count-row-op rows & more-rows] rows
                 columns (positional-spec-field parameter? columns)
                 rows (positional-spec-field parameter? rows)]
             (when (and columns rows (empty? more-columns) (empty? more-rows)
                        (= 'count (core-name context count-op) (core-name context count-row-op))
                        (= 'map (core-name context map-op)))
               [columns rows]))))))))

(defn- row-width-spec-positions [ctx argument-spec predicate]
  (when (and (seq? argument-spec) (= :s/cat (type-form-op ctx (first argument-spec))))
    (when-let [[columns rows] (spec-row-width-fields ctx predicate)]
      (let [fields (mapv vec (partition 2 (rest argument-spec)))
            names (mapv first fields)
            specs (into {} fields)
            col-index (.indexOf names columns)
            row-index (.indexOf names rows)]
        (when (and (<= 0 col-index) (< col-index row-index)
                   (= (count names) (count specs))
                   (sequential-spec-element ctx (get specs columns))
                   (some->> (get specs rows) (sequential-spec-element ctx) (sequential-spec-element ctx))
                   (every? (fn [[_ field-spec]]
                             (and (or (not (qualified-keyword? field-spec))
                                      (contains? (:spec-definitions ctx) field-spec))
                                  (not (resolve-regex ctx field-spec false))))
                           (subvec fields 0 (inc row-index))))
          [col-index row-index])))))

(defn- spec-argument-branches [ctx form]
  (let [[head & operands] (when (seq? form) form)]
    (case (type-form-op ctx head)
      :s/or
      (let [tags (take-nth 2 operands)]
        (when (and (seq tags) (even? (count operands)) (every? keyword? tags) (apply distinct? tags))
          (let [alternatives (mapv #(spec-argument-branches ctx %) (take-nth 2 (next operands)))]
            (when (every? some? alternatives)
              (bounded-branches (mapcat identity alternatives))))))

      :s/and
      (when-let [branches (when (seq operands) (spec-argument-branches ctx (first operands)))]
        (when (next operands)
          ((:spec-gap ctx (constantly nil)) form :unmodeled-conjunction)
          (vreset! (:unchecked-regex ctx) true))
        (let [widths (seq (keep (partial row-width-spec-positions ctx (first operands)) (next operands)))]
          (if widths
            (mapv #(update % ::row-widths (fnil into []) widths) branches)
            branches)))

      (let [{source :context regex :form} (resolve-regex ctx form true)]
        (when regex (regex-form-branches source regex))))))

(defn spec-args->arities [ctx args ret]
  (when (some? args)
    (let [unchecked (volatile! false)
          ctx (assoc ctx :active-regex-specs #{} :regex-expansion-budget (volatile! 256) :unchecked-regex unchecked)]
      (if-let [branches (spec-argument-branches ctx args)]
        (cond-> (mapv #(assoc % :ret ret) branches)
          @unchecked (with-meta {::unchecked-contract true}))
        (do ((:fail ctx) args) nil)))))

(defn- packed-regex-type [ctx form]
  (let [ctx (if (:regex-expansion-budget ctx)
              ctx
              (assoc ctx :active-regex-specs #{} :regex-expansion-budget (volatile! 256)))
        {source :context regex :form} (resolve-regex ctx form true)]
    (when-let [branches (when regex (regex-form-branches source regex))]
      (when-not (some regex-tail? branches)
        (let [positions (map :params branches)
              shapes (map #(assoc (tuple %) :kind :sequential) positions)]
          (apply union (cond-> shapes (some empty? positions) (conj nil-t))))))))

(defn parse-sig
  "[A B :-> R], [A & B :-> R], or a list of such vectors."
  [ctx form]
  (let [one (fn [v]
              (let [[params [arrow ret :as result]] (split-with #(not= :-> %) v)
                    [fixed [_ rest-type :as tail]] (split-with #(not= '& %) params)]
                (if (and (= :-> arrow) (= 2 (count result))
                         (or (empty? tail) (and (= 2 (count tail)) (not= '& rest-type))))
                  {:params (mapv #(parse-type ctx %) fixed)
                   :rest (when (seq tail) (parse-type ctx rest-type))
                   :ret (parse-type ctx ret)}
                  (do ((:fail ctx) v) nil))))
        shapes (cond (vector? form) [form]
                     (and (seq? form) (seq form) (every? vector? form)) form)]
    (if shapes
      (let [arities (mapv one shapes)]
        (if (every? some? arities) {:t :fn :arities arities} unknown))
      (do ((:fail ctx) form) unknown))))

(defn- generic-call-shape [signature]
  (let [arities (:arities signature)
        fixed (map arity-minimum (remove :rest arities))
        [variadic & others] (filter :rest arities)
        minimum (some-> variadic arity-minimum)]
    (when (and (seq arities) (empty? others) (= (count fixed) (count (distinct fixed)))
               (or (nil? minimum) (every? #(<= % minimum) fixed)))
      (cond-> signature
        (some #{minimum} fixed)
        (update :arities #(mapv (fn [arity] (cond-> arity (:rest arity) (assoc :rest-min 1))) %))))))

(defn- parse-all [ctx form]
  (let [[_ declarations body & extra] form
        failed (atom false)
        bad (fn [f] (reset! failed true) ((:fail ctx) f))
        c (assoc ctx :fail bad :inside-all true)
        binders (when (vector? declarations)
                  (loop [xs (seq declarations) out []]
                    (if-not xs out
                      (let [decl (first xs) bounded? (seq? decl)
                            n (if bounded? (first decl) decl)
                            b (if bounded? (nth decl 2 nil) 't/unknown)]
                        (if (or (not (symbol? n)) (namespace n)
                                (some #(= n (:name %)) out) (nil? b)
                                (and bounded? (or (not= 3 (count decl)) (not= :< (second decl)))))
                          (do (bad declarations) nil)
                          (let [bound (parse-type (assoc c :bound-context true) b)]
                            (if-not (and (#{:prim :unknown :class :ref :map :map-of :coll :lit
                                           :union :nil :some :never :operator :direct-protocol :associated-source} (:t bound))
                                         (not (::unchecked-contract (meta bound))))
                              (do (bad b) nil)
                              (recur (next xs)
                                     (conj out (with-meta {:id (gensym "binder") :name n :bound bound}
                                                 {::bound-form decl}))))))))))
        vars (into {} (map (fn [{:keys [id name]}] [name {:t :var :id id :name name}]) binders))]
    (if (or (:inside-all ctx) extra (not (seq binders)))
      (do (bad form) unknown)
      (let [signature (parse-sig (assoc c :type-vars vars) body)
            shape (when-not @failed (generic-call-shape signature))]
        (cond @failed unknown
              shape {:t :all :binders binders :body shape}
              :else (do (bad body) unknown))))))

(defn stable-binder-ids
  "Replace generated rank-1 binder identities for persistent fingerprints."
  [type]
  (walk/postwalk
   (fn [node]
     (if (= :all (:t node))
       (let [ids (zipmap (map :id (:binders node)) (range))]
         (-> node
             (update :binders #(mapv (fn [binder] (update binder :id ids)) %))
             (update :body
                     (partial walk/postwalk
                              (fn [part]
                                (if (and (#{:var :ivar :rigid} (:t part)) (contains? ids (:id part)))
                                  (update part :id ids)
                                  part))))))
       node))
   type))

(defn alpha-equivalent?
  "Equality modulo rank-1 binder names and equivalent rest minima."
  [a b]
  (let [normalize (fn [ty]
                    (let [ids (zipmap (map :id (:binders ty)) (range))]
                      (walk/postwalk
                       (fn [node]
                         (cond
                           (and (map? node) (contains? ids (:id node)))
                           (-> node (assoc :id (get ids (:id node))) (dissoc :name))
                           (and (map? node) (pos? (get node :rest-min 0)))
                           (-> node
                               (update :params into (repeat (:rest-min node) (:rest node)))
                               (dissoc :rest-min))
                           :else node))
                       ty)))]
    (or (= a b) (= (normalize a) (normalize b)))))

(defn- collection-bounds [{:keys [min-count max-count count]} exact?]
  (when (every? #(and (integer? %) (<= 0 % Integer/MAX_VALUE)) (remove nil? [min-count max-count count]))
    (let [lower (max (or min-count 0) (or count 0))
          upper (if (and exact? (some? count)) (min count (or max-count count)) max-count)]
      (when (or (nil? upper) (<= lower upper)) [lower upper]))))

(defn- entry-tuple-contract [ctx form seen]
  (cond
    (qualified-keyword? form) (named-spec-input ctx form seen entry-tuple-contract)
    (seq? form)
    (let [op (type-form-op ctx (first form))]
      (if (= :s/tuple op)
        (when (= 3 (count form)) (parse-type ctx form))
        (when-let [inner (wrapped-spec-form op form)]
          (recur ctx inner seen))))))

(defn- collection-type [ctx form inner {:keys [kind count distinct] :as opts}]
  (let [kinds '{coll? nil vector? :vector set? :set list? :seq seq? :seq sequential? :sequential}
        kind-name (if kind (core-name ctx kind) 'coll?)
        kind-type (get kinds kind-name)
        map-kind? (= 'map? kind-name)
        ;; Spec uses bounded-count for :count. An uncounted seq can satisfy
        ;; it with additional elements, so only counted kinds get an upper bound.
        exact? (or map-kind? (#{:vector :set} kind-type))
        [lower upper] (collection-bounds opts exact?)
        collection (when lower
                     (cond
                       map-kind? (when-let [entry (entry-tuple-contract ctx inner #{})]
                                   (let [[key value] (:items entry)]
                                     (with-meta {:t :map-of :k key :v value}
                                       (select-keys (meta entry) [::referenced-specs]))))
                       (contains? kinds kind-name) {:t :coll :of (parse-type ctx inner) :kind kind-type}))]
    (if collection
      (let [sampled? (#{:s/every :s/every-kv} (type-form-op ctx (first form)))]
        (cond-> (length/with-bounds collection lower upper)
          (= 'list? kind-name) (assoc :list-kind? true :jvm-class persistent-list-class)
          (and (true? distinct) (not map-kind?)) (assoc :distinct? true)
          (and (some? count) (not exact?)) (assoc :counted-max count)
          (or (some #(not (#{:kind :count :min-count :max-count} %)) (keys opts))
              (and (some? count) (not exact?))
              sampled?)
          (vary-meta assoc ::unchecked-contract true)
          sampled? (vary-meta assoc ::sampled-spec true)))
      (do ((:fail ctx) form) unknown))))

(defn- map-of-type [ctx [_ key value :as form] {:keys [kind] :as options}]
  (let [kind-name (if (contains? options :kind) (core-name ctx kind) 'map?)]
    (case kind-name
      map? (if-let [[lower upper] (collection-bounds options true)]
             (length/with-bounds {:t :map-of :k (parse-type ctx key) :v (parse-type ctx value)} lower upper)
             (do ((:fail ctx) form) unknown))
      (vector? set? list? seq?)
      (collection-type ctx form (list 'clojure.spec.alpha/tuple key value) options)
      (do ((:fail ctx) form) unknown))))

(defn nonempty-collection-type
  "Nonempty alternatives of a known vector, set or sequence type."
  [type]
  (let [kind (case (:t type) :prim (:name type) :coll (:kind type) nil)]
    (when (#{:vector :set :seq} kind)
      (let [collection (if (= :coll (:t type)) type {:t :coll :kind kind :of unknown})
            [minimum maximum] (length/bounds collection)]
        (with-meta (if (= 0 maximum)
                     never
                     (length/with-bounds collection (max 1 minimum) maximum))
          (meta type))))))

(defn- emptiness-preserving-spec? [ctx form]
  (or (some? (transparent-predicate-type ctx form #{}))
      (when (and (seq? form) (#{:s/coll-of :s/every} (type-form-op ctx (first form))))
        (when-let [options (spec-option-map (drop 2 form))]
          (let [target (:into options)]
            (or (nil? target) (vector? target) (set? target) (map? target)))))))

(defn- count-parameter? [ctx parameter? form]
  (and (seq? form) (= 2 (count form)) (= 'count (core-name ctx (first form)))
       (parameter? (second form))))

(defn- count-comparison [ctx parameter? operator [left right]]
  (let [size-first? (integer? left)
        [size call] (if size-first? [left right] [right left])
        comparison (if size-first? (get '{< > <= >= > < >= <=} operator operator) operator)]
    (when (and (integer? size) (<= Integer/MIN_VALUE size Integer/MAX_VALUE)
               (count-parameter? ctx parameter? call))
      (case comparison
        = [size size]
        < [0 (dec size)]
        <= [0 size]
        > [(inc size) nil]
        >= [size nil]))))

(defn- count-range-predicate [ctx parameter? expression]
  (when (seq? expression)
    (let [[head & operands] expression
          operator (core-name ctx head)]
      (cond
        (and (= 1 (count operands)) (count-parameter? ctx parameter? (first operands)))
        (case operator
          zero? [0 0]
          pos? [1 nil]
          neg? [0 -1]
          nil)

        (and (<= 2 (count operands) 3) (#{'= '< '<= '> '>=} operator))
        (let [ranges (mapv (partial count-comparison ctx parameter? operator) (partition 2 1 operands))]
          (when (every? some? ranges)
            (length/intersect ranges)))))))

(defn count-shape
  "A modeled collection or string shape usable for count constraints."
  [type]
  (case (:t type)
    (:coll :map :map-of :nil) type
    :prim (when-let [shape (case (:name type)
                            (:vector :set) {:t :coll :kind (:name type) :of unknown}
                            :map {:t :map-of :k unknown :v unknown}
                            :string type
                            nil)]
            (with-meta shape (meta type)))
    nil))

(declare count-range-spec)

(defn- count-preserving-input [ctx form seen]
  (let [simple-shape (some-> (core-name ctx form) pred-prims prim count-shape)
        operator (when (seq? form) (type-form-op ctx (first form)))]
    (cond
      (qualified-keyword? form) (named-spec-input ctx form seen count-preserving-input)
      simple-shape simple-shape
      (#{:s/spec :s/with-gen} operator)
      (when-let [inner (wrapped-spec-form operator form)]
        (count-preserving-input ctx inner seen))

      (= :s/nilable operator)
      (when (= 2 (count form))
        (when-let [inner (count-preserving-input ctx (second form) seen)]
          (vary-meta (union inner nil-t) merge (select-keys (meta inner) [::referenced-specs]))))

      (= :s/nonconforming operator)
      (when-let [inner (wrapped-spec-form :s/nonconforming form)]
        (let [input (conjunction-input-shape ctx inner seen)]
          (when (#{:coll :map :map-of} (:t input)) input)))

      (#{:s/keys :s/tuple} operator) (parse-type ctx form)

      (= :s/and operator) (count-range-spec ctx (rest form) seen)

      (= :s/map-of operator)
      (when-let [{:keys [conform-keys into] :as options}
                 (when (nnext form) (spec-option-map (drop 3 form)))]
        (when (and (or (nil? into) (= {} into))
                   (or (contains? #{nil false} conform-keys)
                       (and (true? conform-keys)
                            (transparent-predicate-type ctx (second form) seen))))
          (let [model (map-of-type ctx form options)]
            (when (= :map-of (:t model)) model))))

      (= :s/coll-of operator)
      (when-let [{:keys [kind into distinct]} (spec-option-map (drop 2 form))]
        (when (case (core-name ctx kind)
                vector? (or (nil? into) (= [] into)
                            (and (= #{} into) (true? distinct)
                                 (transparent-predicate-type ctx (second form) seen)))
                set? (and (nil? into) (transparent-predicate-type ctx (second form) seen))
                false)
          (let [model (parse-type ctx form)]
            (when (= :coll (:t model)) model)))))))

(defn refine-count-bounds
  "Restrict one known count shape to an inclusive size interval."
  [input [minimum maximum]]
  (let [kind (:t input)
        [input-lower input-upper] (case kind
                                    :nil [0 0]
                                    :map (length/bounds (map-length input))
                                    (length/bounds input))
        [lower upper] (length/intersect [[input-lower input-upper] [minimum maximum]])
        result (cond
                 (or (> lower Integer/MAX_VALUE) (and upper (> lower upper))) never
                 (= :nil kind) input
                 (= :map kind)
                 (cond
                   (= [lower upper] [input-lower input-upper]) input
                   (= upper (count (:req input)))
                   (-> input
                       (assoc :complete-keys? true :checked-map-count? true :opt {})
                       (dissoc :map-index :unchecked-extra-keys? :unchecked-keys)))
                 :else (length/with-bounds input lower upper))]
    (some-> result (with-meta (meta input)))))

(defn- refine-count-shapes [input bounds]
  (if (= :never (:t input))
    input
    (let [shapes (mapv count-shape (if (= :union (:t input)) (:types input) [input]))]
      (when (every? some? shapes)
        (let [refined (mapv #(refine-count-bounds % bounds) shapes)]
          (when (every? some? refined)
            (vary-meta (apply union refined) merge (meta input))))))))

(defn refine-count-predicate
  "Apply a recognized count predicate to a known collection or string shape."
  [ctx input predicate]
  (when-let [bounds (read-predicate-body ctx predicate count-range-predicate)]
    (refine-count-shapes input bounds)))

(defn- count-range-spec [ctx [source & predicates] seen]
  (let [{nonnil true measurements false} (group-by #(= 'some? (core-name ctx %)) predicates)
        ranges (mapv #(read-predicate-body ctx % count-range-predicate) measurements)]
    (when (and (seq ranges) (every? some? ranges))
      (when-let [input (count-preserving-input ctx source seen)]
        (let [input (if nonnil (with-meta (remove-nil {} input) (meta input)) input)]
          (refine-count-shapes input (length/intersect ranges)))))))

(defn- scalar-brand-base? [base]
  (or (and (= :prim (:t base))
           (#{:string :keyword :symbol :boolean :uuid :int :double} (:name base)))
      (and (= :lit (:t base))
           (let [value (:val base)]
             (or (string? value) (ident? value) (number? value) (boolean? value))))))

(defn- java-arguments-fit-bounds? [^Class cls arguments]
  (try
    (let [parameters (.getTypeParameters cls)
          classes (mapv #(load-class (java-argument-class %)) arguments)
          bindings (zipmap parameters classes)
          bound-class (fn [bound]
                        (cond
                          (instance? Class bound) bound
                          (instance? ParameterizedType bound) (.getRawType ^ParameterizedType bound)
                          (instance? TypeVariable bound) (get bindings bound)))]
      (and (every? some? classes)
           (every? true? (map (fn [^TypeVariable parameter ^Class actual]
                                (every? (fn [bound]
                                          (when-let [^Class upper (bound-class bound)]
                                            (.isAssignableFrom upper actual)))
                                        (.getBounds parameter)))
                              parameters classes))))
    (catch TypeNotPresentException _ false)
    (catch LinkageError _ false)))

(defn- parse-java-argument [ctx form depth]
  (when (pos? depth)
    (cond
      (symbol? form)
      (when-let [name (resolve-class (:imports ctx) form)]
        (when-not (or (= "void" name) (primitives name)) name))

      (and (seq? form) (= :t/class (type-form-op ctx (first form))))
      (let [[_ class-form & arguments] form
            class-name (when (symbol? class-form) (resolve-class (:imports ctx) class-form))
            cls (load-class class-name)]
        (when (= (some-> cls java-type-parameter-count) (count arguments))
          (let [args (mapv #(parse-java-argument ctx % (dec depth)) arguments)]
            (when (and (every? some? args) (java-arguments-fit-bounds? cls args))
              {:class class-name :args args})))))))

(defn- parse-java-class-type [ctx [_ class-form & arguments :as form]]
  (if (empty? arguments)
    (some-> (resolve-class (:imports ctx) class-form) class-type)
    (when-let [{class-name :class :keys [args]} (parse-java-argument ctx form 16)]
      (cond-> (assoc (class-type class-name) :java-type-args args)
        (java-generic-parameter-count class-name) (merge (java-parameter-facts args nil))))))

(defn- parse-string-keys [parse [_ required & args]]
  (when-let [{:keys [opt closed rest] :or {opt {} closed false} :as options} (spec-option-map args)]
    (when (and (every? #{:opt :closed :rest} (keys options)) (boolean? closed)
               (map? required) (map? opt) (every? string? (concat (keys required) (keys opt)))
               (not-any? #(contains? required %) (keys opt))
               (not (and closed (contains? options :rest))))
      (let [fields (fn [input] (into {} (map (fn [[k v]] [k (parse v)])) input))]
        (cond-> {:t :map :req (fields required) :opt (fields opt) :string-keys? true}
          closed (assoc :complete-keys? true :exact-keys? true)
          (not closed) (assoc :map-index {:t :map-of :k (prim :string) :v (if (contains? options :rest) (parse rest) unknown)}))))))

(defn- parse-bounded-string [[_ bounds & extra]]
  (when (and (map? bounds) (empty? extra)
             (every? #{:min :max} (keys bounds))
             (every? #(and (nat-int? %) (<= % Integer/MAX_VALUE)) (vals bounds)))
    (let [{:keys [min max] :or {min 0}} bounds]
      (when (or (nil? max) (<= min max))
        (length/with-bounds (prim :string) min max)))))

(defn- parse-keyword-tail [ctx [_ fields marker tail & extra :as form]]
  (when (and (= :rest marker) tail (empty? extra) (map? fields)
             (every? #{:req :opt :req-un :opt-un} (keys fields))
             (every? #(and (vector? %) (every? qualified-keyword? %)) (vals fields)))
    (let [index (parse-type ctx tail)]
      (when (and (= :map-of (:t index)) (not (length/constrained? index)))
        (vary-meta (assoc (parse-keys ctx form fields) :map-index index) assoc ::keyword-tail true)))))

(defn- parse-spec-call [ctx form op p fail]
  (case op
    :s/nilable (if (= 2 (count form))
                 (vary-meta (union (p (second form)) nil-t) assoc ::shape-form 's/nilable)
                 (fail))
    :s/or (let [clauses (rest form)
                tags (vec (take-nth 2 clauses))]
            (if (and (even? (count clauses)) (every? keyword? tags))
              (vary-meta (apply union (map p (take-nth 2 (next clauses))))
                         assoc ::shape-form 's/or ::spec-tags tags)
              (fail)))
    :s/and (let [operands (next form)
                 counted (when (:spec? ctx) (count-range-spec ctx operands #{}))
                 {:keys [type exact?]} (cond
                                         (empty? operands) {:type any :exact? true}
                                         counted {:type counted :exact? true}
                                         (:spec? ctx) (spec-conjunction ctx operands)
                                         :else {:type (p (first operands)) :exact? (empty? (next operands))})
                 nonempty (when (and (not counted) (:spec? ctx) (= 2 (count operands))
                                      (#{'seq 'not-empty} (core-name ctx (second operands)))
                                      (emptiness-preserving-spec? ctx (first operands)))
                            (nonempty-collection-type type))
                 model (vary-meta (or nonempty type) assoc ::shape-form (first form))]
             (if (or exact? nonempty)
               model
               (unchecked-spec ctx form :unmodeled-conjunction model)))
    :s/spec (if-let [inner (wrapped-spec-form :s/spec form)]
              (or (packed-regex-type ctx form) (p inner))
              (fail))
    :s/nonconforming (if (= 2 (count form))
                       (or (packed-regex-type ctx form) (p (second form)))
                       (fail))
    :s/with-gen (if (= 3 (count form)) (p (second form)) (fail))
    :s/int-in (or (int-range-spec-type ctx form) (fail))
    :s/keys (if-let [options (spec-keys-options (rest form))] (parse-keys ctx form options) (fail))
    :s/merge {:t :merge :types (mapv p (rest form))}
    (:s/coll-of :s/every) (if-let [options (when (next form) (spec-option-map (drop 2 form)))]
                           (collection-type ctx form (second form) options)
                           (fail))
    :s/every-kv (if-let [options (when (nnext form) (spec-option-map (drop 3 form)))]
                  (let [[_ key value] form]
                    (collection-type ctx form (list 'clojure.spec.alpha/tuple key value) options))
                  (fail))
    :s/map-of (if-let [options (when (nnext form) (spec-option-map (drop 3 form)))]
                (map-of-type ctx form options)
                (fail))
    :s/tuple (if (or (next form) (not (:spec? ctx)))
               (tuple-contract (mapv p (rest form)))
               (fail))
    :s/conformer (if (<= 2 (count form) 3)
                   (unchecked-spec ctx form :spec-conformer (fail))
                   (fail))
    :s/fspec (if-let [{:keys [args ret] relation :fn} (when-not (:inside-all ctx) (spec-option-map (rest form)))]
               (let [r (if ret (p ret) unknown)
                     arities (spec-args->arities ctx args r)
                     type (with-meta {:t :fn :arities arities :ret r} (meta arities))]
                 (if (some? relation)
                   (unchecked-spec ctx relation :spec-function-relation type)
                   type))
               (fail))
    (or (callable-predicate-type ctx form) (fail))))

(defn parse-type
  "Reads a type form (plain data). ctx: {:aliases :imports :fail (fn [form])}."
  [ctx form]
  (let [p #(parse-type ctx %)
        fail #(do ((:fail ctx) form) unknown)]
    (cond
      (keyword? form) (if (namespace form) (ref-t form) (fail))
      (symbol? form) (let [nm (if (= "clojure.core" (namespace form)) (symbol (name form)) form)
                           core (core-name ctx form)
                           predicate (if (:spec? ctx) core nm)
                           qualification (qualification-target core)]
                       (or (get (:type-vars ctx) nm) qualification (builtin-predicate-type predicate)
                           (when (:spec? ctx) (source-set-type ctx form false))
                           (case nm
                             t/unknown (unknown-from :explicit-unknown)
                             t/never never
                             t/count-input count-input-type
                             (if-let [c (when (or (not (:inside-all ctx)) (:bound-context ctx))
                                          (resolve-class (:imports ctx) nm))]
                               (class-type c)
                               (fail)))))
      (set? form) (or (parse-literal-set ctx form false) (fail))
      (vector? form) (cond
                       (and (not (:spec? ctx)) (= :string (first form))) (or (parse-bounded-string form) (fail))
                       (and (:inside-all ctx) (some #{'&} form)) (fail)
                       :else (parse-sig ctx form))
      (seq? form)
      (let [op (type-form-op ctx (first form))]
        (case op
          :t/all (parse-all ctx form)
          :t/atom (if (= 2 (count form)) {:t :atom :of (p (second form))} (fail))
          :t/volatile (if (= 2 (count form)) {:t :volatile :of (p (second form))} (fail))
          :t/validated (let [[_ spec & extra] form]
                         (if (and (not (:spec? ctx)) (empty? extra) (qualified-keyword? spec)
                                  (contains? (:validated-specs ctx) spec))
                           (validated-type spec)
                           (fail)))
          :t/brand (if (and (true? (:brands ctx)) (not (:spec? ctx))
                            (= 3 (count form)) (qualified-keyword? (nth form 2)))
                     (let [base (p (second form))]
                       (if (scalar-brand-base? base)
                         (with-meta {:t :brand :base base :id (nth form 2)}
                           (select-keys (meta form) [:typespec/pos]))
                         (fail)))
                     (fail))
          :quote (let [value (second form)]
                   (if (set? value)
                     (or (parse-literal-set ctx value true) (fail))
                     (p value)))
          :t/or (vary-meta (apply union (map p (rest form))) assoc ::shape-form 't/or)
          :t/and (vary-meta (p (second form)) assoc ::shape-form (first form) ::unchecked-contract true)
          :t/keys (or (when-not (:spec? ctx) (parse-keyword-tail ctx form)) (fail))
          :t/keys-str (or (when-not (:spec? ctx) (parse-string-keys p form)) (fail))
          :t/fn (if (:inside-all ctx)
                  (if (and (= 2 (count form)) (vector? (second form))) (p (second form)) (fail))
                  (parse-sig ctx (second form)))
          (:fn* :fn) (or (predicate-spec-type ctx form) (fail))
          :partial (or (partial-instance-type ctx form) (fail))
          :t/class (or (parse-java-class-type ctx form) (fail))
          (:t/pick :t/omit :t/partial :t/keys-of :t/get :t/exact)
          (if (:operator-error ctx) (parse-operator ctx (first form) form) (fail))
          :t/template (if (:operator-error ctx) (parse-template ctx form) (fail))
          :t/map-fields (if (:operator-error ctx) (parse-map-fields ctx form) (fail))
          (:t/if-sub :t/element-of :t/return-of)
          (if (:operator-error ctx) (parse-conditional-operator ctx (first form) form) (fail))
          :t/direct-protocol (or (parse-direct-protocol ctx form) (fail))
          (:t/associated :t/associated-source) (if (:operator-error ctx)
                                                (parse-associated ctx op form)
                                                (fail))
          (:t/row-assoc :t/row-dissoc) (if (:operator-error ctx)
                                       (parse-row-edit ctx op form)
                                       (fail))
          (parse-spec-call ctx form op p fail)))
      :else (fail))))
