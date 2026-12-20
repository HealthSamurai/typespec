(in-ns 'typespec.check)

(defn- checked-java-overloads [ctx node label arg-nodes arg-types candidates]
  (timings/measured :java-overloads (checked-java-overloads* ctx node label arg-nodes arg-types candidates)))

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
                          (and (= 'reify (proofs/builtin-head ctx arg))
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
              assoc ::t/exact-jvm-class true)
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
