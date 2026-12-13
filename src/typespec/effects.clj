(ns typespec.effects
  "Bounded may-effect summaries over checked source, without executing program forms."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [typespec.comparison :as comparison]
            [typespec.env :as env]
            [typespec.parse :as parse]
            [typespec.recursive-types :as graph]
            [typespec.types :as t]))

(def ^:private passive {:kind :passive})
(def ^:private unknown-value {:kind :unknown})
(def ^:private bottom {:kind :bottom})
(def ^:private empty-result {:now {} :value passive})

(def ^:private effect-kinds
  #{:read-state :write-state :allocate-state :io :nondeterministic :async :unknown :throw})

(def ^:private primitive-effects
  '{println :io print :io prn :io pr :io printf :io newline :io flush :io
    read :io read-line :io slurp :io spit :io
    rand :nondeterministic rand-int :nondeterministic random-uuid :nondeterministic
    rand-nth :nondeterministic shuffle :nondeterministic gensym :nondeterministic
    transient :allocate-state persistent! :write-state conj! :write-state assoc! :write-state
    pop! :write-state dissoc! :write-state disj! :write-state
    reset! :write-state vreset! :write-state reset-vals! :write-state
    compare-and-set! :write-state ref-set :write-state var-set :write-state
    aset :write-state aset-boolean :write-state aset-byte :write-state
    aset-char :write-state aset-short :write-state aset-float :write-state
    aset-int :write-state aset-long :write-state aset-double :write-state
    get-validator :read-state set-validator! :write-state
    deliver :write-state add-watch :write-state remove-watch :write-state
    atom :allocate-state volatile! :allocate-state ref :allocate-state agent :allocate-state promise :allocate-state
    deref :read-state var-get :read-state realized? :read-state
    future-cancel :write-state shutdown-agents :write-state send :async send-off :async})

(def ^:private math-operators
  '#{+ +' - -' * *' / inc inc' dec dec' quot rem mod min max
     num rationalize numerator denominator
     unchecked-inc unchecked-dec unchecked-negate unchecked-add unchecked-subtract unchecked-multiply
     unchecked-inc-int unchecked-dec-int unchecked-negate-int unchecked-add-int unchecked-subtract-int
     unchecked-multiply-int unchecked-divide-int unchecked-remainder-int
     unchecked-byte unchecked-short unchecked-int unchecked-long unchecked-float unchecked-double unchecked-char
     < <= > >= == zero? pos? neg? even? odd? abs})

(def ^:private predicates
  '#{nil? some? true? false? boolean boolean? not string? keyword? symbol?
     number? int? integer? double? float? decimal? ratio? rational? pos-int? nat-int? neg-int?
     map? vector? set? seq? list? fn? ifn? instance? identical?})

(def ^:private realization-ops
  '#{first second rest next seq count empty? not-empty doall dorun vec into-array last nth})

(def ^:private standard-ops
  (into (set (keys primitive-effects))
        (concat math-operators predicates realization-ops
                '#{force concat random-sample map mapv filter filterv remove keep keep-indexed reduce transduce sequence
                   apply partial comp swap! vswap! swap-vals! alter commute alter-var-root
                   str subs name namespace get get-in contains? assoc dissoc empty vector list hash-map hash-set})))

(defn- pure-claim [{:keys [name attr final-attr]}]
  (or (env/attr-get final-attr :t/pure)
      (env/attr-get attr :t/pure)
      (some #(env/attr-get % :t/pure) (:meta name))))

(defn active? [files opts]
  (or (:effects opts) (contains? opts :trusted-effects)
      (some (fn [file]
              (some (fn [form]
                      (and (#{'defn 'defn- 'clojure.core/defn 'clojure.core/defn-} (env/head file form))
                           (pure-claim (env/defn-parts form))))
                    (:forms file)))
            files)))

(defn- location [ctx node]
  {:file (:file (:file ctx)) :pos (:pos node)})

(defn- prefer [a b]
  (let [rank (fn [trace]
               [(count (:via trace)) (:file trace) (get-in trace [:pos :row]) (get-in trace [:pos :col])
                (str (:reason trace))])]
    (if (pos? (compare (rank a) (rank b))) b a)))

(defn- combine [& maps]
  (apply merge-with prefer {} maps))

(defn- at [ctx node effect reason]
  {effect (assoc (location ctx node) :reason reason)})

(defn- result [now value] {:now now :value value})

(defn- through [ctx node target effects]
  (let [step (assoc (location ctx node) :function (str target))]
    (update-vals effects #(update % :via (fn [via] (into [step] (take 7 via)))))))

(defn- observed [ctx node]
  (get (:types ctx) [(:file (:file ctx)) (:pos node)]))

(def ^:private number-classes
  #{"java.lang.Long" "java.lang.Integer" "java.lang.Short" "java.lang.Byte"
    "java.lang.Double" "java.lang.Float" "java.math.BigDecimal" "java.math.BigInteger"
    "clojure.lang.BigInt" "clojure.lang.Ratio"})

(defn- categories [ctx ty]
  (when (and ty (not (t/assumption ty)))
    (into #{}
          (map (fn [{:keys [t name val kind]}]
                 (case t
                   :lit (cond (number? val) :number (string? val) :string :else :scalar)
                   :nil :nil
                   :prim (cond (#{:int :double} name) :number
                               (= :string name) :string
                               (#{:vector :map :set} name) :persistent
                               (#{:keyword :symbol :boolean} name) :scalar
                               :else :unknown)
                   :coll (if (#{:vector :set} kind) :persistent :unknown)
                   (:map :map-of) :persistent
                   :class (cond (number-classes name) :number
                                (= "java.lang.String" name) :string
                                (= "java.lang.Character" name) :character
                                :else :unknown)
                   :unknown)))
          (t/members (assoc (:env ctx) :strict-nil true) ty))))

(defn- scalar-kind [ctx node]
  (or (case (:op node)
        :num :number
        :str :string
        :nil :nil
        (:kw :bool) :scalar
        :char :character
        (:map :set :vector) :persistent
        nil)
      (let [kinds (categories ctx (observed ctx node))]
        (when (= 1 (count kinds)) (first kinds)))))

(defn- typed-value [ctx node v]
  (let [category (scalar-kind ctx node)]
    (cond-> v
      category (assoc :category category)
      (and (= :unknown (:kind v)) (#{:number :string :scalar :character :nil} category)) (dissoc :later)
      (#{:nil :kw :str :char :num :bool} (:op node)) (assoc :literal? true :literal (:val node)))))

(defn- truth [ctx node]
  (case (:op node)
    :nil :false
    :bool (if (:val node) :true :false)
    (:kw :str :num :char :vector :map :set) :true
    (when-let [type (some-> (observed ctx node) (#(when-not (t/assumption %) %)))]
      (let [members (t/members (assoc (:env ctx) :strict-nil true) type)]
        (cond
          (every? #(or (= :nil (:t %)) (and (= :lit (:t %)) (false? (:val %)))) members) :false
          (and (seq members)
               (every? #(or (and (= :lit (:t %)) (boolean (:val %)))
                            (#{:map :map-of :coll :fn :atom :volatile} (:t %))
                            (and (= :prim (:t %)) (#{:string :int :double :number :keyword :symbol :map :vector :set} (:name %))))
                       members)) :true)))))

(declare expression invoke realize-value escaped-effects)

(defn- resolve-name [ctx raw]
  (when (symbol? raw)
    (let [file (:file ctx)
          resolved (env/resolve-sym file raw)
          local (when-not (namespace resolved) (symbol (str (:ns file)) (name resolved)))]
      (cond
        (contains? (:locals ctx) raw) nil
        (namespace resolved) resolved
        (contains? (get-in ctx [:env :ns-defs (:ns file)]) resolved) local
        :else (env/referred-core-var file resolved)))))

(defn- unstable-var? [ctx name]
  (let [{:keys [root-may-change? root-rebound?]} (get-in ctx [:env :var-declarations name])]
    (or root-may-change? root-rebound?)))

(defn- standard-name [ctx name]
  (when (and name (= "clojure.core" (namespace name))
             (not (unstable-var? ctx name))
             (not= :extern (get-in ctx [:env :vars name :source])))
    (symbol (clojure.core/name name))))

(defn- jvm-clock? [ctx name]
  (let [prefix (some-> name namespace symbol)]
    (and prefix
         (#{"nanoTime" "currentTimeMillis" "now"} (clojure.core/name name))
         (not (contains? (get-in ctx [:env :nss]) prefix))
         (not (contains? (get-in ctx [:file :aliases]) prefix))
         (let [class (t/resolve-class (get-in ctx [:file :imports]) prefix)]
           (or (and (= "java.lang.System" class) (#{"nanoTime" "currentTimeMillis"} (clojure.core/name name)))
               (and (#{"java.time.Instant" "java.time.LocalDate" "java.time.LocalDateTime" "java.time.ZonedDateTime"} class)
                    (= "now" (clojure.core/name name))))))))

(defn- variable [ctx node]
  (let [raw (:val node)]
    (if-let [local (get-in ctx [:locals raw])]
      (result {} (typed-value ctx node local))
      (let [name (resolve-name ctx raw)
            intrinsic (standard-name ctx name)
            spelling (some-> name clojure.core/name)
            dynamic? (or (unstable-var? ctx name)
                         (and spelling (< 2 (count spelling)) (str/starts-with? spelling "*") (str/ends-with? spelling "*")))]
        (cond
          dynamic? (result (at ctx node :read-state (str "read of " name)) unknown-value)
          (contains? (:functions ctx) name) (result {} {:kind :function :target name})
          (contains? (:externs ctx) name) (result {} {:kind :function :target name})
          (standard-ops intrinsic) (result {} {:kind :intrinsic :target intrinsic})
          (and name (get-in ctx [:env :var-declarations name :tracks-root?]))
          (result (at ctx node :unknown (str "value of " name " has no effect contract"))
                  (typed-value ctx node unknown-value))
          :else
          (result {} (typed-value ctx node
                                 (assoc unknown-value :later
                                        (at ctx node :unknown (str "no latent effect contract for " (or name raw)))))))))))

(defn- args [ctx nodes]
  (let [items (reduce (fn [items node]
                        (let [evaluated (expression ctx node)
                              items (conj items evaluated)]
                          (if (= :bottom (get-in evaluated [:value :kind])) (reduced items) items)))
                      [] nodes)]
    {:now (apply combine (map :now items)) :values (mapv :value items)}))

(defn- sequence-result [ctx nodes]
  (reduce (fn [{:keys [now]} node]
            (let [next (expression ctx node)
                  combined (update next :now combine now)]
              (if (= :bottom (get-in next [:value :kind])) (reduced combined) combined)))
          empty-result nodes))

(defn- join-results [ctx node results]
  (let [values (vec (remove #(= :bottom (:kind %)) (map :value results)))
        value (cond
                (empty? values) bottom
                (apply = values) (first values)
                :else {:kind :joined :alternatives (vec (distinct values))
                       :later (apply combine (map #(escaped-effects ctx node %) values))})]
    (result (apply combine (map :now results)) value)))

(defn- bind-value [ctx pattern value]
  (reduce (fn [current name]
            (assoc-in current [:locals name] (if (= :sym (:op pattern)) value unknown-value)))
          ctx (env/parameter-bindings pattern)))

(defn- local-body [ctx bindings body]
  (let [[scope now stopped?]
        (reduce (fn [[scope now] [pattern node]]
                  (let [readout (expression scope node)
                        combined (combine now (:now readout)
                                          (when-not (= :sym (:op pattern))
                                            (at scope pattern :unknown "destructuring can execute defaults or lookups")))]
                    (if (= :bottom (get-in readout [:value :kind]))
                      (reduced [scope combined true])
                      [(bind-value scope pattern (:value readout)) combined])))
                [ctx {}] (partition 2 (:children bindings)))]
    (if stopped?
      (result now bottom)
      (update (sequence-result scope body) :now combine now))))

(defn- clause-params [params]
  (let [{:keys [fixed rest]} (env/split-params params)]
    {:fixed fixed :rest rest :minimum (count fixed)}))

(declare ^:private bounded-value)

(defn- function-clauses [ctx owner arities]
  (mapv (fn [{:keys [params body]}]
          (let [{:keys [fixed rest minimum]} (clause-params params)
                binders (cond-> fixed rest (conj rest))
                with-args (reduce (fn [current [i node]]
                                    (bind-value current node
                                                (typed-value ctx node {:kind :parameter :owner owner :index i})))
                                  ctx (map-indexed vector binders))
                conditions (env/function-conditions params body)
                checked? (not= :disabled (get-in ctx [:env :assert-mode]))
                tests (when checked? (:tests conditions))
                {checks :now} (args with-args tests)
                body (sequence-result with-args (:forms conditions))
                post (when (and checked? (not= :bottom (get-in body [:value :kind]))) (:post conditions))
                {post-effects :now} (when post
                                      (args (assoc-in with-args [:locals '%] (:value body)) (:children post)))
                unreconciled (first (remove #(= :sym (:op %)) binders))
                body (cond-> (-> body (update :now combine checks post-effects)
                                 (update :value #(bounded-value ctx params % 6)))
                       unreconciled (update :now combine (at ctx unreconciled :unknown "parameter destructuring has unverified effects"))
                       (seq tests) (update :now combine (at ctx (:pre conditions) :throw "precondition may throw"))
                       post (update :now combine (at ctx post :throw "postcondition may throw")))]
            {:minimum minimum :rest? (boolean rest) :result body}))
        arities))

(defn- shape [value]
  (if (= :parameter (:kind value))
    (select-keys value [:kind :owner :index :category])
    (select-keys (if (:category value) (assoc value :kind :passive) unknown-value) [:kind :category])))

(defn- argument [owner given formal]
  (if (and (= :parameter (:kind formal)) (= owner (:owner formal)))
    (get given (:index formal) unknown-value)
    formal))

(defn- number-requirement [ctx node value]
  (cond
    (= :number (:category value)) {}
    (and (= :parameter (:kind value)) (contains? #{nil :unknown} (:category value)))
    (at ctx node [:require-number (:owner value) (:index value)] "arithmetic requires a known numeric argument")
    :else (at ctx node :unknown "arithmetic has an unproved numeric argument")))

(defn- instantiate-effects [ctx node owner given effects]
  (reduce-kv
   (fn [current effect trace]
     (if (and (vector? effect) (= owner (second effect)) (not= :trusted (first effect)))
       (let [[operation _ index formals] effect
             value (get given index unknown-value)
             invoked (when (#{:invoke :call-result} operation)
                       (invoke ctx node value (mapv #(argument owner given %) formals)))]
         (combine current
                  (case operation
                    :invoke (:now invoked)
                    :call-result (escaped-effects ctx node (:value invoked))
                    :realize (realize-value ctx node value)
                    :require-number (number-requirement ctx node value)
                    :escape (escaped-effects ctx node value))))
       (combine current {effect trace})))
   {} effects))

(defn- instantiate-value [ctx node owner given value]
  (if (and (= :parameter (:kind value)) (= owner (:owner value)))
    (get given (:index value) unknown-value)
    (let [substitute (partial instantiate-value ctx node owner given)
          effects #(instantiate-effects ctx node owner given %)]
      (cond-> value
        (:later value) (update :later effects)
        (:force value) (update :force effects)
        (:realized value) (update :realized substitute)
        (:element value) (update :element substitute)
        (:callable value) (update :callable substitute)
        (:callback value) (update :callback substitute)
        (:captured value) (update :captured #(mapv substitute %))
        (:callables value) (update :callables #(mapv substitute %))
        (:elements value) (update :elements #(mapv substitute %))
        (:segments value) (update :segments #(mapv substitute %))
        (:entries value) (update :entries #(update-vals % substitute))
        (:alternatives value) (update :alternatives #(mapv substitute %))
        (:clauses value) (update :clauses #(mapv (fn [clause]
                                                   (-> clause
                                                       (update-in [:result :now] effects)
                                                       (update-in [:result :value] substitute)))
                                                 %))))))

(defn- dispatch [clauses arity]
  (or (some #(when (and (not (:rest? %)) (= arity (:minimum %))) %) clauses)
      (some #(when (and (:rest? %) (<= (:minimum %) arity)) %) clauses)))

(defn- apply-clauses [ctx node owner clauses values]
  (if-let [{:keys [minimum rest?] summary :result} (dispatch clauses (count values))]
    (let [given (if rest?
                  (conj (subvec (vec values) 0 minimum) {:kind :passive :category :persistent})
                  values)]
      (result (instantiate-effects ctx node owner given (:now summary))
              (instantiate-value ctx node owner given (:value summary))))
    (result (at ctx node :unknown "call has no proved effect arity") unknown-value)))

(defn- all-clauses [ctx node clauses]
  (apply combine
         (map (fn [{summary :result}]
                (combine (:now summary) (escaped-effects ctx node (:value summary))))
              clauses)))

(defn- realize-value [ctx node value]
  (case (:kind value)
    (:delay :lazy) (:force value)
    :future {}
    :unknown (or (:later value) (at ctx node :unknown "realization has no effect contract"))
    :bottom {}
    :joined (apply combine (map #(realize-value ctx node %) (:alternatives value)))
    (if (or (= :sequential (:collection-kind value)) (#{:persistent :string :nil} (:category value)))
      {}
      (if (= :parameter (:kind value))
        (at ctx node [:realize (:owner value) (:index value)] "realizes a parameter")
        (at ctx node :unknown "realization has no effect contract")))))

(defn- escaped-effects [ctx node value]
  (case (:kind value)
    :parameter (if (#{:number :string :scalar :character :nil} (:category value))
                 {}
                 (at ctx node [:escape (:owner value) (:index value)] "returns a parameter with unknown latent effects"))
    :function (let [target (:target value)]
                (cond
                  (contains? (:escape-stack ctx) target) (at ctx node :unknown "recursive escaping callable")
                  (get-in ctx [:externs target]) (let [{:keys [now later]} (get-in ctx [:externs target])] (combine now later))
                  :else (when-let [clauses (get (:summaries ctx) target)]
                          (let [ctx (update ctx :escape-stack (fnil conj #{}) target)]
                            (through ctx node target (all-clauses ctx node clauses))))))
    :intrinsic (case (primitive-effects (:target value))
                 nil (if (or (predicates (:target value)) (math-operators (:target value)))
                       {}
                       (at ctx node :unknown "returned callable has an unsupported effect contract"))
                 (at ctx node (primitive-effects (:target value)) (str "returned " (:target value))))
    :closure (all-clauses ctx node (:clauses value))
    :partial (escaped-effects ctx node (:callable value))
    :composed (apply combine (map #(escaped-effects ctx node %) (:callables value)))
    (:transducer :delay :lazy :future :joined :passive :unknown :bottom) (:later value)
    {}))

(defn- element-value [source]
  (or (:element source)
      (when-let [category (:element-category source)] {:kind :passive :category category})
      (cond-> unknown-value (:later source) (assoc :later (:later source)))))

(defn- selected-element [ctx node source operation index default]
  (let [elements (when (= :sequential (:collection-kind source)) (:elements source))]
    (or (case operation
          first (first elements)
          second (second elements)
          last (last elements)
          nth (when (and (integer? index) (<= 0 index Integer/MAX_VALUE)) (get elements (int index)))
          nil)
        (when (and (= 'nth operation) (vector? elements) (integer? index)) default)
        (let [element (element-value source)]
          (if default
            (assoc element :later (combine (escaped-effects ctx node element) (escaped-effects ctx node default)))
            element)))))

(defn- exact-count [value]
  (cond
    (= :nil (:category value)) 0
    (= :sequential (:collection-kind value)) (count (:elements value))
    (and (:collection-kind value) (empty? (:elements value))) 0))

(defn- exact-elements [value]
  (cond
    (= :sequential (:collection-kind value)) (:elements value)
    (= 0 (exact-count value)) []))

(defn- sequence-remainder [ctx node op source]
  ;; A tail must not advertise the original first element or its length.
  ;; Otherwise a subsequent lazy-cat read can skip effects in the next part.
  (if-let [items (exact-elements source)]
    (let [tail (vec (rest items))]
      (if (and (= 'next op) (empty? tail))
        (assoc passive :category :nil)
        (cond-> {:kind :passive :collection-kind :sequential :elements tail
                 :later (apply combine (map #(escaped-effects ctx node %) tail))}
          (:element-category source) (assoc :element-category (:element-category source)))))
    (if (= :parameter (:kind source))
      (assoc unknown-value :later (escaped-effects ctx node source))
      (dissoc (or source unknown-value) :segments :entries :elements :collection-kind))))

(defn- lazy-segment [ctx node {:keys [now value]}]
  (let [forced (combine now (realize-value ctx node value))]
    {:kind :lazy :force forced :realized value :element (element-value value)
     :later (combine forced (escaped-effects ctx node value))}))

(defn- concatenation [ctx node segments]
  ;; Each segment has its own realization cost. Keep a bounded description
  ;; for prefix reads and the complete effects for full or unknown reads.
  (let [parts (remove #(= 0 (exact-count (:realized %))) segments)
        element (when (seq parts)
                  (:value (join-results ctx node (map #(result {} (:element %)) parts))))]
    (result {} (cond-> {:kind :lazy
                        :force (apply combine (map :force segments))
                        :later (apply combine (map :later segments))
                        :element (or element (assoc passive :category :nil))}
                 (<= (count segments) 16) (assoc :segments segments)))))

(defn- concatenation-read [source op index]
  (let [position (case op (first empty?) 0 second 1 nth index nil)]
    (when (and (:segments source) (integer? position) (<= 0 position Integer/MAX_VALUE))
      (loop [[part & more] (:segments source) i position effects {}]
        (when part
          (when-let [items (exact-elements (:realized part))]
            (let [effects (combine effects (:force part))]
              (if (< i (count items))
                (result effects (nth items i))
                (recur more (- i (count items)) effects)))))))))

(defn- advance-fold [ctx node step value item]
  (update (step value item) :value #(bounded-value ctx node % 3)))

(defn- fold-possible [ctx node initial element step]
  (loop [state initial seen #{} outcomes [] remaining 8]
    (let [value (:value state)
          outcomes (conj outcomes state)]
      (cond
        (or (= :bottom (:kind value)) (contains? seen value))
        (join-results ctx node outcomes)

        (zero? remaining)
        (-> (join-results ctx node outcomes)
            (update :now combine (at ctx node :unknown "reducer effects did not reach a fixed point")))

        :else
        (recur (advance-fold ctx node step value element) (conj seen value) outcomes (dec remaining))))))

(defn- fold-effects [ctx node initial elements element step]
  (let [known (reduce (fn [{:keys [now value] :as state} item]
                        (if (= :bottom (:kind value))
                          (reduced state)
                          (update (advance-fold ctx node step value item) :now combine now)))
                      initial (take 16 elements))]
    (if (and elements (<= (count elements) 16))
      known
      (fold-possible ctx node known element step))))

(defn- reduce-result [ctx node [reducer seed :as values]]
  (let [source (last values)
        element (element-value source)
        elements (exact-elements source)
        step (fn [acc item] (invoke ctx node reducer [acc item]))
        folded (cond
                 (= 3 (count values))
                 (fold-effects ctx node (result {} seed) elements element step)

                 (nil? elements)
                 (join-results ctx node [(invoke ctx node reducer [])
                                         (fold-effects ctx node (result {} element) nil element step)])

                 (empty? elements)
                 (invoke ctx node reducer [])

                 :else
                 (fold-effects ctx node (result {} (first elements)) (subvec elements 1) element step))]
    (update folded :now combine (realize-value ctx node source))))

(defn- transform-element [ctx node {:keys [callback transform]} element]
  (let [args (cond-> [] (= 'keep-indexed transform) (conj (assoc passive :category :number)) true (conj element))
        transformed (invoke ctx node callback args)]
    (if (and (#{'filter 'remove} transform) (not= :bottom (get-in transformed [:value :kind])))
      (assoc transformed :value element)
      transformed)))

(defn- transduce-result [ctx node transformer reducer initial source]
  (let [step (fn [acc item]
               (let [{:keys [now value] :as transformed} (transform-element ctx node transformer item)]
                 (if (= :bottom (:kind value))
                   transformed
                   (let [advanced (update (invoke ctx node reducer [acc value]) :now combine now)]
                     (if (= 'map (:transform transformer))
                       advanced
                       (join-results ctx node [(result now acc) advanced]))))))
        folded (fold-effects ctx node initial (exact-elements source) (element-value source) step)
        completed (if (= :bottom (get-in folded [:value :kind]))
                    folded
                    (update (invoke ctx node reducer [(:value folded)]) :now combine (:now folded)))]
    (update completed :now combine (realize-value ctx node source))))

(defn- map-entries [values]
  (when (every? :literal? (take-nth 2 values))
    (into {} (map (fn [[key value]] [(:literal key) value])) (partition 2 values))))

(defn- read-entry [ctx node source key default]
  (if (and (map? (:entries source)) (:literal? key))
    (get (:entries source) (:literal key) (or default (assoc passive :category :nil)))
    (assoc unknown-value :later (combine (escaped-effects ctx node source) (escaped-effects ctx node default)))))

(defn- pure-scalar? [value]
  (#{:number :string :scalar :character :nil} (:category value)))

(defn- intrinsic [ctx node name values]
  (let [[a b c & _] values
        tail (drop 2 values)
        operation (fn [effects value] (result effects value))
        unsupported (fn [] (operation (at ctx node :unknown (str "cannot prove effects of " name)) unknown-value))
        may-throw (fn [] (at ctx node :throw (str name " may throw")))]
    (cond
      (and (comparison/operators name) (seq values))
      (let [{:keys [checked]} (comparison/analyze name values)]
        (operation (if (= 1 checked) {}
                       (apply combine (may-throw) (map #(number-requirement ctx node %) (take checked values))))
                   (assoc passive :category :scalar)))
      (and (#{'num 'rationalize '+ '* '+' '*'} name) (= 1 (count values)) (= :nil (:category a)))
      (operation {} a)
      (math-operators name)
      (let [operands (if (#{'unchecked-char 'unchecked-int} name)
                       (remove #(= :character (:category %)) values)
                       values)]
        (operation (apply combine (may-throw) (map #(number-requirement ctx node %) operands))
                   (assoc passive :category (case name
                                              (zero? pos? neg? even? odd?) :scalar
                                              unchecked-char :character
                                              :number))))
      (predicates name) (operation {} (assoc passive :category :scalar))
      (= 'str name) (if (every? pure-scalar? values)
                      (operation {} (assoc passive :category :string))
                      (unsupported))
      (= 'subs name) (if (and (= :string (:category a)) (every? #(= :number (:category %)) (rest values)))
                       (operation (may-throw) (assoc passive :category :string))
                       (unsupported))
      (#{'name 'namespace} name) (if (pure-scalar? a) (operation (may-throw) passive) (unsupported))
      (#{'force 'deref} name)
      (cond
        (= :delay (:kind a)) (operation (:force a) (or (:realized a) unknown-value))
        (= :future (:kind a)) (if (= 'deref name)
                               (operation (at ctx node :read-state "awaits a future") (or (:realized a) unknown-value))
                               (operation {} a))
        (= 'deref name) (operation (at ctx node :read-state "dereferences mutable or unknown state") unknown-value)
        (or (not (#{:unknown :parameter :joined} (:kind a)))
            (pure-scalar? a) (= :persistent (:category a))) (operation {} a)
        :else (operation (realize-value ctx node a) unknown-value))
      (= 'rand-nth name)
      (operation (combine (at ctx node :nondeterministic "rand-nth") (realize-value ctx node a))
                 (element-value a))
      (= 'random-sample name)
      ;; A sample draws once per input when the filter is realized.
      (intrinsic ctx node 'filter (into [{:kind :intrinsic :target 'rand}] (rest values)))
      (= 'concat name)
      (concatenation ctx node (mapv #(lazy-segment ctx node (result {} %)) values))
      (realization-ops name)
      (let [prefix (concatenation-read a name (:literal b))
            now (or (:now prefix) (realize-value ctx node a))
            value (case name
                    (first second last nth) (or (:value prefix) (selected-element ctx node a name (:literal b) c))
                    (count empty?) (assoc passive :category (if (= 'count name) :number :scalar))
                    dorun (assoc passive :category :nil)
                    (rest next) (sequence-remainder ctx node name a)
                    (doall seq not-empty) (or a unknown-value)
                    (assoc passive :category :persistent))]
        (operation (cond-> now (= 'nth name) (combine (may-throw))) value))
      (#{'map 'mapv 'filter 'filterv 'remove 'keep 'keep-indexed} name)
      (let [immediate? (#{'mapv 'filterv} name)
            inputs (rest values)
            mapped? (#{'map 'mapv 'keep 'keep-indexed} name)
            callback-inputs (cond->> (mapv element-value inputs)
                              (= 'keep-indexed name) (into [(assoc passive :category :number)]))]
        (if (and (empty? inputs) immediate?)
          (unsupported)
          (let [computed (when (and (seq inputs) (not-any? #(= 0 (exact-count %)) inputs))
                           (invoke ctx node a callback-inputs))
                forced (when (seq inputs) (combine (:now computed)
                                                  (apply combine (map #(realize-value ctx node %) inputs))))
                element (if mapped? (:value computed) (first callback-inputs))
                content (when element (escaped-effects ctx node element))]
            (cond
              (empty? inputs) (operation {} {:kind :transducer :callback a :transform name
                                              :later (escaped-effects ctx node a)})
              immediate? (operation forced (assoc passive :category :persistent :element element :later content))
              :else (operation {} {:kind :lazy :force forced :later (combine forced content) :element element})))))
      (= 'reduce name)
      (if (#{2 3} (count values))
        (reduce-result ctx node values)
        (unsupported))
      (#{'transduce 'sequence} name)
      (if (and (= :transducer (:kind a))
               (if (= 'transduce name) (#{3 4} (count values)) (= 2 (count values))))
        (let [source (last values)]
          (if (= 'transduce name)
            (let [initial (if (= 4 (count values)) (result {} c) (invoke ctx node b []))]
              (transduce-result ctx node a b initial source))
            ;; sequence over a transducer pulls the first result before returning.
            (let [size (exact-count source)
                  {:keys [now value]} (when (not= 0 size) (transform-element ctx node a (element-value source)))
                  consumed (combine now (realize-value ctx node source))
                  remaining (when (or (nil? size) (> size 1)) consumed)]
              (operation consumed {:kind :lazy :force remaining :later (combine remaining (escaped-effects ctx node value))
                                   :element value}))))
        (unsupported))
      (= 'partial name) (operation {} {:kind :partial :callable a :captured (vec (rest values))})
      (= 'comp name) (operation {} {:kind :composed :callables values})
      (= 'apply name) (if-let [items (exact-elements (last values))]
                       (invoke ctx node a (into (vec (butlast (rest values))) items))
                       (operation (combine (realize-value ctx node (last values))
                                           (at ctx node :unknown "apply has an unknown argument suffix"))
                                  unknown-value))
      (#{'send 'send-off} name)
      (let [called (invoke ctx node b (into [unknown-value] tail))]
        (operation (combine (at ctx node :async (str name " schedules an agent action")) (:now called)) a))
      (#{'swap! 'vswap! 'swap-vals! 'alter 'commute 'alter-var-root} name)
      (let [called (invoke ctx node b (into [unknown-value] tail))]
        (operation (combine (at ctx node :write-state (str name " updates state")) (:now called)) (:value called)))
      (= 'set-validator! name)
      (let [validation (when-not (= :nil (:category b))
                         (combine (may-throw) (:now (invoke ctx node b [unknown-value]))))]
        (operation (combine (at ctx node :write-state "set-validator!") validation)
                   (assoc passive :category :nil)))
      (= 'atom name)
      (let [options (map-entries (rest values))
            validator (:validator options)
            validation (cond
                         (nil? options) (at ctx node :unknown "atom options may supply a validator")
                         (or (nil? validator) (and (:literal? validator) (not (:literal validator)))) {}
                         :else (combine (may-throw) (:now (invoke ctx node validator [a]))))]
        (operation (combine (at ctx node :allocate-state "atom") validation) unknown-value))
      (and (#{'conj! 'disj!} name) (= 1 (count values))) (operation {} a)
      (and (= 'conj! name) (empty? values))
      (operation (at ctx node :allocate-state "conj! creates a transient vector") unknown-value)
      (primitive-effects name)
      (operation (at ctx node (primitive-effects name) (str name)) unknown-value)
      (#{'vector 'list 'hash-map 'hash-set} name)
      (if (or (#{'vector 'list} name) (every? pure-scalar? (if (= 'hash-map name) (take-nth 2 values) values)))
        (operation {} (cond-> {:kind :passive :category :persistent :elements values
                              :collection-kind (if (#{'vector 'list} name) :sequential name)
                              :later (apply combine (map #(escaped-effects ctx node %) values))}
                        (= 'hash-map name) (assoc :entries (map-entries values))))
        (unsupported))
      (#{'get 'get-in 'contains? 'assoc 'dissoc 'empty} name)
      (if (and (#{:persistent :nil} (:category a))
               (or (= 'empty name) (every? pure-scalar? (if (= 'assoc name) (take-nth 2 (rest values)) (rest values)))))
        (operation {} (case name
                        (assoc dissoc empty)
                        (assoc passive :category :persistent :later
                               (combine (escaped-effects ctx node a)
                                        (when (= 'assoc name)
                                          (apply combine (map #(escaped-effects ctx node %) (take-nth 2 tail))))))
                        get (read-entry ctx node a b c)
                        get-in (assoc unknown-value :later (combine (escaped-effects ctx node a) (escaped-effects ctx node c)))
                        (assoc passive :category :scalar)))
        (unsupported))
      :else (unsupported))))

(defn invoke [ctx node value values]
  (let [budget (get ctx :invoke-budget 24)]
    (if (<= budget 0)
      (result (at ctx node :unknown "effect instantiation exceeded its budget") unknown-value)
      (let [ctx (assoc ctx :invoke-budget (dec budget))]
        (case (:kind value)
          :intrinsic (intrinsic ctx node (:target value) values)
          :function
          (let [target (:target value)]
            (if-let [external (get-in ctx [:externs target])]
              (result (through ctx node target (:now external)) {:kind :unknown :later (:later external)})
              (update (apply-clauses ctx node target (get (:summaries ctx) target) values) :now
                      #(through ctx node target %))))
          :closure (apply-clauses ctx node (:owner value) (:clauses value) values)
          :parameter
          (let [forms (mapv shape values)
                origin [(:owner value) (:index value) forms]]
            (result (at ctx node (into [:invoke] origin) "invokes a callback parameter")
                    {:kind :unknown :later (at ctx node (into [:call-result] origin) "latent effects of callback return")}))
          :partial (invoke ctx node (:callable value) (into (:captured value) values))
          :composed (let [[inner & outer] (reverse (:callables value))]
                      (if inner
                        (reduce (fn [{:keys [now value]} callback]
                                  (update (invoke ctx node callback [value]) :now combine now))
                                (invoke ctx node inner values) outer)
                        (result {} (first values))))
          :joined (join-results ctx node (mapv #(invoke ctx node % values) (:alternatives value)))
          :passive (if (and (keyword? (:literal value)) (#{1 2} (count values)))
                     (intrinsic ctx node 'get (into [(first values) value] (rest values)))
                     (result (at ctx node :unknown "value has no callable effect contract") unknown-value))
          (result (at ctx node :unknown "unresolved callable effects") unknown-value))))))

(defn- if-result [ctx node test positive negative]
  (let [tested (expression ctx test)]
    (if (= :bottom (get-in tested [:value :kind]))
      tested
      (let [branches (case (truth ctx test)
                       :true [positive]
                       :false [negative]
                       [positive negative])]
        (update (join-results ctx node (mapv #(sequence-result ctx %) branches)) :now combine (:now tested))))))

(defn- conditional-binding [ctx node operator binding forms]
  (let [[pattern source] (:children binding)
        tested (expression ctx source)
        value (:value tested)
        some? (#{'if-some 'when-some} operator)
        branches (if (#{'when-let 'when-some} operator) [forms []] [[(first forms)] [(second forms)]])
        test (if some?
               (cond
                 (= :nil (:category value)) :false
                 (#{:number :string :scalar :character :persistent} (:category value)) :true)
               (truth ctx source))
        scope (bind-value ctx pattern value)
        when-present (fn [] (cond-> (sequence-result scope (first branches))
                              (not= :sym (:op pattern)) (update :now combine (at ctx pattern :unknown "conditional destructuring effects"))))
        when-absent (fn [] (sequence-result ctx (second branches)))]
    (if (= :bottom (:kind value))
      tested
      (update (case test
                :true (when-present)
                :false (when-absent)
                (join-results ctx node [(when-present) (when-absent)]))
              :now combine (:now tested)))))

(defn- conditional-clauses [ctx node forms]
  (loop [[test branch & more] forms, now {}, outcomes []]
    (if test
      (let [evaluated (expression ctx test)
            now (combine now (:now evaluated))
            test-result (if (= :bottom (get-in evaluated [:value :kind])) :bottom (truth ctx test))]
        (case test-result
          :bottom (update (join-results ctx node (conj outcomes evaluated)) :now combine now)
          :true (update (join-results ctx node (conj outcomes (expression ctx branch))) :now combine now)
          :false (recur more now outcomes)
          (recur more now (conj outcomes (expression ctx branch)))))
      (update (join-results ctx node (conj outcomes empty-result)) :now combine now))))

(defn- try-result [ctx node forms]
  (let [clause (fn [form] (some-> form :children first :val))
        [body handlers] (split-with #(not (#{'catch 'finally} (clause %))) forms)
        attempts (into [(sequence-result ctx body)]
                       (for [handler handlers :when (= 'catch (clause handler))
                             :let [[_ _ exception & forms] (:children handler)]]
                         (sequence-result (bind-value ctx exception unknown-value) forms)))
        joined (join-results ctx node attempts)
        finally (first (filter #(= 'finally (clause %)) handlers))
        cleanup (when finally (sequence-result ctx (rest (:children finally))))]
    (cond-> (update joined :now combine (:now cleanup))
      (= :bottom (get-in cleanup [:value :kind])) (assoc :value bottom))))

(defn- short-circuit [ctx node children and?]
  (let [[now outcomes]
        (reduce (fn [[now outcomes] [position child]]
                  (let [evaluated (expression ctx child)
                        now (combine now (:now evaluated))
                        final? (= position (dec (count children)))
                        polarity (truth ctx child)
                        stop (if and? :false :true)
                        proceed (if and? :true :false)]
                    (cond
                      (or final? (= :bottom (get-in evaluated [:value :kind])) (= stop polarity))
                      (reduced [now (conj outcomes evaluated)])
                      (= proceed polarity) [now outcomes]
                      :else [now (conj outcomes evaluated)])))
                [{} []] (map-indexed vector children))]
    (if (seq outcomes)
      (assoc (join-results ctx node outcomes) :now now)
      empty-result)))

(defn- local-function [ctx node]
  (let [[head & forms] (:children node)
        name (when (= :sym (:op (first forms))) (:val (first forms)))
        owner [(:file (:file ctx)) (:pos node)]
        parts (env/defn-parts (if name node (assoc node :children (into [head nil] forms))))]
    (if name
      (result {} {:kind :closure :owner owner
                  :clauses (function-clauses (assoc-in ctx [:locals name] unknown-value) owner (:arities parts))})
      (result {} {:kind :closure :owner owner :clauses (function-clauses ctx owner (:arities parts))}))))

(defn- anonymous-function [ctx node]
  (if-let [{:keys [fixed rest]} (parse/reader-fn-parameters node)]
    (let [owner [(:file (:file ctx)) (:pos node)]
          params {:op :vector :children (cond-> fixed rest (conj {:op :sym :val '&} rest))}
          body (if (seq fixed)
                 (walk/postwalk (fn [n] (if (and (= :sym (:op n)) (= '% (:val n))) (assoc n :val '%1) n))
                                 (assoc node :op :list))
                 (assoc node :op :list))]
      (result {} {:kind :closure :owner owner
                  :clauses (function-clauses ctx owner [{:params params :body [body]}])}))
    (result {} {:kind :unknown :later (at ctx node :unknown "unsupported reader function arity")})))

(defn- deferred [ctx node kind forms]
  (let [{:keys [now value] :as body} (sequence-result ctx forms)]
    (case kind
      :lazy (result {} (lazy-segment ctx node body))
      :future (result (combine now (at ctx node :async "starts a future"))
                      {:kind :future :later (escaped-effects ctx node value) :realized value})
      :delay (result {} {:kind :delay :later (combine now (escaped-effects ctx node value))
                         :force now :realized value}))))

(defn- call-expression [ctx node]
  (let [[head & forms] (:children node)
        name (when (= :sym (:op head)) (resolve-name ctx (:val head)))
        standard (standard-name ctx name)
        [a b c] forms]
    (case standard
      (quote var) empty-result
      (fn fn*) (local-function ctx node)
      memfn (if-let [form (parse/memfn-form node)]
              (local-function ctx form)
              (result (at ctx node :unknown "invalid memfn") unknown-value))
      (let let* loop loop*) (local-body ctx a (rest forms))
      (do) (sequence-result ctx forms)
      (if if-not) (if-result ctx node a [(if (= 'if standard) b c)] [(if (= 'if standard) c b)])
      (when when-not) (if (= 'when standard)
                        (if-result ctx node a (rest forms) [])
                        (if-result ctx node a [] (rest forms)))
      (if-let when-let if-some when-some) (conditional-binding ctx node standard a (rest forms))
      cond (conditional-clauses ctx node forms)
      try (try-result ctx node forms)
      (and or) (short-circuit ctx node forms (= 'and standard))
      lazy-cat (if (standard-name ctx 'clojure.core/concat)
                 (concatenation ctx node (mapv #(lazy-segment ctx % (expression ctx %)) forms))
                 (result (at ctx node :unknown "concat has been replaced") unknown-value))
      (delay lazy-seq future) (deferred ctx node (case standard delay :delay lazy-seq :lazy future :future) forms)
      throw (let [{:keys [now]} (args ctx forms)]
              (result (combine now (at ctx node :throw "explicit throw")) bottom))
      recur (let [{:keys [now values]} (args ctx forms)]
              (result (cond-> now (not-every? pure-scalar? values)
                        (combine (at ctx node :unknown "recur can change values with latent effects")))
                      bottom))
      assert (if (= :disabled (get-in ctx [:env :assert-mode]))
               empty-result
               (let [{:keys [now]} (args ctx forms)]
                 (result (combine now (at ctx node :throw "assertion may throw")) passive)))
      set! (let [{:keys [now]} (args ctx (rest forms))]
             (result (combine now (at ctx node :write-state "set! updates a Var or field")) unknown-value))
      binding (update (local-body ctx a (rest forms)) :now combine (at ctx node :write-state "changes a dynamic binding"))
      (dosync sync)
      (update (sequence-result ctx (parse/transaction-body standard forms))
              :now combine (at ctx node :read-state "enters a transaction"))
      io! (let [failure (at ctx node :throw "io! throws in a transaction")]
            (if (::parse/transaction-expression node)
              (result failure bottom)
              (update (sequence-result ctx (parse/wrapper-expressions standard forms)) :now combine failure)))
      with-precision
      (let [{:keys [body]} (parse/precision-parts forms)
            evaluated (sequence-result ctx (parse/wrapper-expressions standard forms))]
        (cond-> (update evaluated :now combine
                        (at ctx node :write-state "changes the math context")
                        (at ctx node :throw "invalid math context may throw"))
          (and (empty? body) (not= :bottom (get-in evaluated [:value :kind]))) (assoc :value passive)))
      locking (update (sequence-result ctx forms) :now combine (at ctx node :read-state "synchronizes with external state"))
      (if (and (empty? forms) (jvm-clock? ctx name))
        (result (at ctx node :nondeterministic (str name " reads the clock")) (typed-value ctx node unknown-value))
        (let [target (expression ctx head)
            {:keys [now values]} (args ctx forms)]
        (if (or (= :bottom (get-in target [:value :kind])) (some #(= :bottom (:kind %)) values))
          (result (combine (:now target) now) bottom)
          (let [called (invoke ctx node (:value target) values)]
            (-> called
                (update :now combine (:now target) now)
                (update :value #(typed-value ctx node %))))))))))

(defn expression [ctx node]
  (let [depth (get ctx :depth 0)
        budget (:budget ctx)]
    (cond
      (nil? node) (result {} (assoc passive :category :nil))
      (or (> depth 128) (and budget (neg? (vswap! budget dec))))
      (result (at ctx node :unknown "effect analysis exceeded its expression budget") unknown-value)
      :else
      (let [ctx (update ctx :depth (fnil inc 0))]
        (case (:op node)
          :sym (variable ctx node)
          :list (call-expression ctx node)
          :fn-lit (anonymous-function ctx node)
          (:bool :kw :nil :str :char :num :regex :quote :var) (result {} (typed-value ctx node passive))
          (:vector :map :set)
          (let [{:keys [now values]} (args ctx (:children node))
                keys (case (:op node) :map (take-nth 2 values) :set values nil)
                categories (set (keep :category values))]
            (if (some #(= :bottom (:kind %)) values)
              (result now bottom)
              (result (cond-> now (not-every? pure-scalar? keys)
                        (combine (at ctx node :unknown "collection keys can call custom equality or hashing")))
                      (cond-> {:kind :passive :category :persistent :elements values
                               :collection-kind (if (= :vector (:op node)) :sequential (:op node))
                               :later (apply combine (map #(escaped-effects ctx node %) values))}
                        (= :map (:op node)) (assoc :entries (map-entries values))
                        (and (= :vector (:op node)) (= 1 (count categories)) (every? :category values))
                        (assoc :element-category (first categories))))))
          (result (at ctx node :unknown "unsupported expression for effect analysis") unknown-value))))))

(defn- bounded-value [ctx node value depth]
  (let [nested (fn [child] (bounded-value ctx node child (dec depth)))
        bounded-seq #(mapv nested (take 16 %))
        children [:realized :element :callable :callback]
        groups [:elements :segments :captured :alternatives :callables]]
    (cond
      (and (neg? depth) (or (some value children) (some value groups) (:clauses value)))
      (assoc unknown-value :later (combine (escaped-effects ctx node value)
                                           (at ctx node :unknown "escaping effect value exceeded its depth budget")))
      (some #(> (count (take 17 (get value %))) 16) groups)
      (assoc unknown-value :later (combine (escaped-effects ctx node value)
                                           (at ctx node :unknown "escaping effect value exceeded its width budget")))
      :else
      (let [value (reduce (fn [value key] (if (get value key) (update value key nested) value)) value children)
            value (reduce (fn [value key] (if (get value key) (update value key bounded-seq) value)) value groups)]
        (cond-> value
          (:entries value) (update :entries #(update-vals % nested))
          (:clauses value) (update :clauses (fn [clauses] (mapv #(update-in % [:result :value] nested) clauses))))))))

(def ^:private config-site
  {:file "typespec.edn" :pos {:row 1 :col 1 :end-row 1 :end-col 1}})

(defn- checked-externs [env functions config]
  (let [issues (atom [])
        reject! (fn [message] (swap! issues conj (assoc config-site :code "TSP450-01" :severity :error :message message)))
        declaration (fn [[name entry]]
                      (let [{:keys [now later may-throw]} entry
                            approved? (fn [effects]
                                        (and (set? effects) (every? (disj effect-kinds :throw) effects)))]
                        (if (and (qualified-symbol? name) (not (contains? functions name))
                                 (contains? (:vars env) name) (map? entry)
                                 (every? #{:now :later :may-throw} (keys entry))
                                 (approved? now) (approved? (or later #{}))
                                 (or (nil? may-throw) (boolean? may-throw)))
                          (let [trace (assoc config-site :reason (str "trusted effects of " name))]
                            [name {:now (assoc (zipmap (cond-> now may-throw (conj :throw)) (repeat trace))
                                               [:trusted name] trace)
                                   :later (zipmap later (repeat trace))}])
                          (do (reject! (str "invalid :trusted-effects declaration for " (pr-str name))) nil))))]
    (if (or (nil? config) (and (map? config) (<= (count config) 256)))
      {:entries (into {} (keep declaration) (sort-by (comp pr-str key) config)) :diagnostics @issues}
      (do (reject! ":trusted-effects must map at most 256 qualified callable Vars to effect declarations")
          {:entries {} :diagnostics @issues}))))

(defn- function-entries [env]
  (into (sorted-map)
        (filter (fn [[_ {:keys [parts pfile]}]] (and pfile (seq (:arities parts)))))
        (:vars env)))

(defn- dependencies [ctx functions]
  (let [visit (fn [node]
                (when-not (#{:quote :var} (:op node)) (:children node)))]
    (into (sorted-map)
          (for [[name {:keys [parts pfile]}] functions
                :let [ctx (assoc ctx :file pfile)]]
            [name (into #{}
                        (comp (filter #(= :sym (:op %)))
                              (keep #(resolve-name ctx (:val %)))
                              (filter functions))
                        (mapcat #(tree-seq (comp seq visit) visit %)
                                (mapcat (fn [{:keys [params body]}]
                                          (let [{:keys [forms tests post]} (env/function-conditions params body)]
                                            (concat forms tests (:children post))))
                                        (:arities parts))))]))))

(defn- seed-clauses [entry]
  (mapv (fn [{:keys [params]}]
          (let [{:keys [minimum rest]} (clause-params params)]
            {:minimum minimum :rest? (boolean rest) :result empty-result}))
        (get-in entry [:parts :arities])))

(defn- analyze-function [ctx name]
  (let [{:keys [pfile parts definition]} (get (:functions ctx) name)
        ctx (assoc ctx :file pfile :locals {} :budget (volatile! 8192))]
    (if (unstable-var? ctx name)
      (mapv #(assoc % :result (result (at ctx definition :unknown "function Var can be rebound") unknown-value))
            (seed-clauses (get (:functions ctx) name)))
      (function-clauses ctx name (:arities parts)))))

(defn- analyze-component [ctx graph summaries group]
  (let [cyclic? (or (next group) (contains? (get graph (first group)) (first group)))
        initial (into summaries (map (fn [name] [name (seed-clauses (get (:functions ctx) name))])) group)]
    (loop [prior initial attempts 32]
      (let [current (into prior
                          (map (fn [name] [name (analyze-function (assoc ctx :summaries prior) name)]))
                          group)]
        (cond
          (or (not cyclic?) (= current prior)) current
          (pos? attempts) (recur current (dec attempts))
          :else
          (reduce (fn [state name]
                    (let [{:keys [pfile definition]} (get (:functions ctx) name)
                          unknown (at (assoc ctx :file pfile) definition :unknown "recursive effects did not reach a fixed point")]
                      (update state name #(mapv (fn [clause] (update-in clause [:result :now] combine unknown)) %))))
                  current group))))))

(defn- tangible-effects [effects]
  (->> (keys effects) (filter keyword?) (remove #{:throw}) sort vec))

(defn- requirements [effects]
  (->> effects keys
       (keep (fn [effect]
               (when (and (vector? effect) (not= :trusted (first effect)))
                 (let [[operation owner index] effect]
                   {:operation operation :function (str owner) :argument index}))))
       distinct (sort-by pr-str) vec))

(defn- trusted-sources [effects]
  (->> (keys effects)
       (keep #(when (and (vector? %) (= :trusted (first %))) (str (second %))))
       sort vec))

(defn- related [trace]
  (into (mapv #(assoc (select-keys % [:file :pos]) :message (str "call to " (:function %))) (:via trace))
        [(assoc (select-keys trace [:file :pos]) :message (:reason trace))]))

(defn- purity-diagnostic [ctx name claim now later]
  (let [effects (combine now later)
        kinds (tangible-effects effects)
        unresolved (seq (requirements effects))
        violations (remove #{:unknown} kinds)
        at-claim (location ctx claim)
        trace (or (some effects violations)
                  (:unknown effects)
                  (some (fn [[effect evidence]]
                          (when (and (vector? effect) (not= :trusted (first effect))) evidence))
                        (sort-by (comp pr-str key) effects)))]
    (cond
      (not= :bool (:op claim)) (merge at-claim {:code "TSP450-01" :severity :error :message ":t/pure expects a literal boolean"})
      (not (:val claim)) nil
      (seq violations)
      (merge at-claim {:code "TSP450-02" :severity :error
                       :message (str name " violates :t/pure ("
                                     (str/join ", " (map clojure.core/name violations)) ")")
                       :reasons (set violations) :related (related trace)})
      (or (seq kinds) unresolved)
      (merge at-claim {:code "TSP450-03" :severity :error
                       :message (str name " has unproved effects under :t/pure")
                       :reasons #{:unknown-effect} :related (related trace)}))))

(defn- summarize [ctx [name {:keys [parts pfile definition]}] clauses]
  (let [ctx (assoc ctx :file pfile)
        summarize-clause (fn [{:keys [minimum rest?] {:keys [now value]} :result}]
                           (let [later (or (escaped-effects ctx definition value) {})
                                 combined (combine now later)]
                             {:minimum minimum :variadic rest?
                              :effects (tangible-effects now) :latent-effects (tangible-effects later)
                              :may-throw (contains? now :throw) :latent-may-throw (contains? later :throw)
                              :requirements (requirements combined) :trusted-sources (trusted-sources combined)
                              :now now :later later}))
        summarized (mapv summarize-clause clauses)
        claim (pure-claim parts)]
    {:summary (merge (location ctx (:name parts))
                     {:function (str name) :arities (mapv #(dissoc % :now :later) summarized)})
     :diagnostic (when claim
                   (purity-diagnostic ctx name claim (apply combine (map :now summarized))
                                      (apply combine (map :later summarized))))}))

(defn check-project [env opts observations]
  (let [functions (function-entries env)
        externs (checked-externs env functions (:trusted-effects opts))
        types (reduce (fn [types {:keys [file pos type]}] (update types [file pos] #(if % (t/union % type) type)))
                      {} observations)
        ctx {:env env :functions functions :externs (:entries externs) :types types}
        graph (dependencies ctx functions)
        summaries (reduce #(analyze-component ctx graph %1 %2) {} (graph/dependency-components graph))
        ctx (assoc ctx :summaries summaries)
        results (mapv (fn [[name :as entry]] (summarize ctx entry (get summaries name))) functions)]
    {:diagnostics (into (:diagnostics externs) (keep :diagnostic) results)
     :report {:version 1 :functions (mapv :summary results)
              :trusted-externs (vec (sort (map str (keys (:entries externs)))))}}))
