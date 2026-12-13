(ns typespec.coverage
  "Source roles and TypeSpec facts for the versioned coverage report."
  (:require [clojure.string :as str]
            [typespec.core-types :as core]
            [typespec.env :as env]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(def ^:dynamic *state* nil)
(def ^:dynamic *owner* nil)

(defn- call-name [env file locals node]
  (let [raw (:val (first (:children node)))]
    (when (and (symbol? raw) (not (contains? locals raw)))
      (let [resolved (env/resolve-sym file raw)]
        (or (when (qualified-symbol? resolved) resolved)
            (when (contains? (get-in env [:ns-defs (:ns file)]) raw)
              (symbol (str (:ns file)) (name raw)))
            (some->> (t/core-name file raw) name (symbol "clojure.core")))))))

(defn- core-head [sym]
  (if (and sym (= "clojure.core" (namespace sym))) (symbol (name sym)) sym))

(def ^:private declarations
  '#{ns in-ns declare comment import require defmacro defprotocol definterface
     clojure.spec.alpha/def clojure.spec.alpha/fdef})

(def ^:private control
  '#{do if if-not when when-not and or throw assert recur time locking
     lazy-seq lazy-cat delay future while with-out-str})

(defn- pattern-defaults [pattern]
  (case (:op pattern)
    :vector (mapcat pattern-defaults (:children pattern))
    :map (mapcat (fn [[k v]]
                   (if (= :or (:val k))
                     (take-nth 2 (rest (:children v)))
                     (pattern-defaults k)))
                 (partition 2 (:children pattern)))
    []))

(defn- quoted-map-key? [node]
  (and (empty? (:directives node))
       (or (#{:kw :str :nil :bool} (:op node))
           (and (= :num (:op node)) (integer? (:val node)))
           (parse/quoted-symbol node))))

(defn- defined-call? [env file raw sym]
  (let [qualifier (when (qualified-symbol? sym) (symbol (namespace sym)))
        actual-qualifier (when (qualified-symbol? raw) (symbol (namespace raw)))]
    (or (contains? (:vars env) sym)
        (contains? (:ns-defs env) qualifier)
        (and qualifier (contains? (core/stdlib-publics qualifier) (symbol (name sym))))
        (and actual-qualifier (t/resolve-class (:imports file) actual-qualifier))
        (and (simple-symbol? raw)
             (let [name (name raw)]
               (or (str/starts-with? name ".")
                   (and (str/ends-with? name ".")
                        (t/resolve-class (:imports file) (symbol (subs name 0 (dec (count name))))))))))))

(defn inventory [files env special?]
  (let [sites (volatile! {}) gaps (volatile! #{})]
    (doseq [file files
            :let [path (:file file)]]
      (letfn [(gap [node reason]
                (vswap! gaps conj {:file path :pos (:pos node) :reason reason}))
              (site [node role]
                (when (:pos node)
                  (vswap! sites assoc [path (:pos node)]
                          {:file path :pos (:pos node) :role role
                           :source-trust (into #{} (keep (fn [d]
                                                         (case (:val (first (:children d)))
                                                           t/ignore :ignore nil))) (:directives node))})))
              (visit-many [locals nodes] (run! #(visit locals %) nodes))
              (function [locals arities]
                (doseq [{:keys [params body]} arities
                        :let [names (into locals (env/parameter-bindings params))
                              {:keys [forms tests post]} (env/function-conditions params body)]]
                  (visit-many names (pattern-defaults params))
                  (visit-many names tests)
                  (when post (gap post :unchecked-postcondition))
                  (visit-many names forms)))
              (bindings [locals vector-node body]
                (let [locals (reduce (fn [scope [pattern init]]
                                       (visit scope init)
                                       (visit-many scope (pattern-defaults pattern))
                                       (into scope (env/parameter-bindings pattern)))
                                     locals (partition 2 (:children vector-node)))]
                  (visit-many locals body)))
              (call [locals node head args]
                (site node :call)
                (when (#{:list :fn-lit :map :vector :set} (:op head)) (visit locals head))
                (visit-many locals args))
              (list-form [locals node]
                (let [[head & args] (:children node)
                      raw (:val head)
                      sym (call-name env file locals node)
                      contract (get-in env [:macro-contracts sym])
                      h (if (= :lint-as (:shape contract)) (:target contract) (core-head sym))]
                  (cond
                    (declarations h) nil
                    (#{'defn 'defn-} h) (function locals (:arities (env/defn-parts node)))
                    (#{'def 'defonce} h) (when-let [init (env/definition-initializer node)] (visit locals init))
                    (= 'memfn h) (site node :value)
                    (#{'fn 'fn*} h) (let [named? (= :sym (:op (first args)))
                                         scope (cond-> locals named? (conj (:val (first args))))
                                         arities (:arities (env/defn-parts (if named? node
                                                                            (update node :children #(into [head nil] (rest %))))))]
                                     (site node :value)
                                     (function scope arities))
                    (#{'let 'let* 'loop 'loop* 'if-let 'if-some 'when-let 'when-some 'binding 'with-open} h)
                    (do (site node :control)
                        (bindings locals (first args) (rest args)))
                    (#{'dosync 'sync 'io! 'with-precision} h)
                    (do (site node :control)
                        (visit-many locals (parse/wrapper-expressions h args)))
                    (control h) (do (site node :control)
                                    (when-not (and (= 'assert h) (= :disabled (:assert-mode env)))
                                      (visit-many locals args)))
                    (= 'try h)
                    (do (site node :control)
                        (doseq [form args]
                          (case (parse/try-clause form)
                            catch (let [[_ _ binding & body] (:children form)]
                                    (visit-many (cond-> locals (= :sym (:op binding)) (conj (:val binding))) body))
                            finally (visit-many locals (rest (:children form)))
                            (visit locals form))))
                    (#{'-> '->> 'some-> 'some->>} h)
                    (do (site node :control)
                        (visit locals (first args))
                        (doseq [step (rest args)]
                          (if (= :sym (:op step)) (site step :call) (visit locals step))))
                    (= 'quote h) (site node :value)
                    (#{'new} h) (call locals node head (rest args))
                    (= 'var h) (site node :value)
                    (#{'eval 'load 'load-file 'load-string} h)
                    (do (call locals node head args) (gap node :dynamic-code))
                    (= :expression-args (:shape contract)) (call locals node head args)
                    (or contract (contains? (:macros env) sym) (core/stdlib-macro? sym))
                    (do (site node :call)
                        (gap node (if (or contract (special? h)) :unclassified-macro :skipped-macro)))
                    (or (#{'. '.. 'set! 'case*} h)
                        (and (special? h) (not (defined-call? env file raw sym))))
                    (do (site node :call) (gap node :unclassified-form))
                    (or (nil? head) (not= :sym (:op head)) (contains? locals raw) (defined-call? env file raw sym))
                    (call locals node head args)
                    :else (do (site node :call) (gap node :unresolved-call)))))
              (visit [locals node]
                (when node
                  (case (:op node)
                    :list (list-form locals node)
                    :fn-lit (do (site node :value)
                                (visit-many (into locals (keep :val) (:fixed (parse/reader-fn-parameters node)))
                                            (rest (:children node))))
                    :opaque (gap node :reader-form)
                    :map (do (site node :value)
                             (doseq [[k v] (partition 2 (:children node))]
                               (when-not (quoted-map-key? k) (visit locals k))
                               (visit locals v)))
                    (:set :vector) (do (site node :value) (visit-many locals (:children node)))
                    (site node :value))))]
        (visit-many #{} (:forms file))))
    {:sites @sites :gaps @gaps}))

(defn source-key [ctx node]
  (when (and *state* (not (:quiet ctx)) (:pos node) (not (:synthetic node)))
    (let [key [(:file (:file ctx)) (:pos node)]]
      (when (contains? (:sites @*state*) key) key))))

(defn visit! [ctx node type]
  (when-let [key (source-key ctx node)]
    (swap! *state* update-in [:observations key :types] (fnil conj []) type)))

(defn checked! [ctx node kind]
  (when-let [key (or (source-key ctx node) (when-not (:quiet ctx) *owner*))]
    (swap! *state* update-in [:observations key :checks] (fnil conj #{}) kind)))

(defn trusted! [ctx kind]
  (when (and *owner* (not (:quiet ctx)))
    (swap! *state* update-in [:observations *owner* :trust] (fnil conj #{}) kind)))

(defn original-type! [ctx node type]
  (when-let [key (source-key ctx node)]
    (swap! *state* update-in [:observations key :original-types] (fnil conj []) type)))

(defn hint! [ctx tag status role actual hint]
  (when (and *state* (:pos tag) (not (:quiet ctx)))
    (let [entry (binding [t/*cur-ns* nil]
                  (cond-> {:file (:file (:file ctx)) :pos (:pos tag) :tag (parse/unparse tag)
                           :status status :role role}
                    actual (assoc :actual (t/show actual))
                    hint (assoc :hint (t/show hint))))]
      (swap! *state* update :hints (fnil conj #{}) entry)
      (when (= :assumed status)
        (trusted! ctx :type-hint)))))

(defn diagnostic! [ctx node diagnostic]
  (let [target [(:file diagnostic) (:pos diagnostic)]
        key (or *owner* (source-key ctx node) (when (contains? (:sites @*state*) target) target))]
    (when key
      (swap! *state* update-in [:observations key :diagnostics] (fnil conj #{}) diagnostic))))

(defn uncovered! [ctx node reason]
  (when (and *state* (not (:quiet ctx)) (:pos node) (not (:synthetic node)))
    (swap! *state* update :gaps conj {:file (:file (:file ctx)) :pos (:pos node) :reason reason})))

(defn- named-children [prefix entries]
  (for [[key value] (sort-by (comp pr-str key) entries)] [[prefix key] value]))

(defn- type-children [type]
  (case (:t type)
    (:union :intersection :merge) (map-indexed (fn [i v] [[:types i] v]) (:types type))
    :map (concat (named-children :req (:req type)) (named-children :opt (:opt type))
                 (when-let [index (:map-index type)] [[[:map-index] index]]))
    :map-of [[[:k] (:k type)] [[:v] (:v type)]]
    :coll (if (contains? type :items)
            (map-indexed (fn [i v] [[:items i] v]) (:items type))
            [[[:of] (:of type)]])
    (:atom :volatile) [[[:of] (:of type)]]
    :row-edit (cons [[:input] (:input type)]
                    (keep-indexed (fn [index [operation _ value]]
                                    (when (= :assoc operation) [[:edits index :value] value]))
                                  (:edits type)))
    :conditional (mapv (fn [part child] [[part] child]) [:input :test :then :else] (:inputs type))
    :associated [[[:receiver] (:receiver type)]]
    :fn (mapcat (fn [i arity]
                  (concat (map-indexed (fn [j v] [[:arities i :params j] v]) (:params arity))
                          (for [slot [:ret :rest :kwargs] :when (contains? arity slot)]
                            [[:arities i slot] (get arity slot)])))
                (range) (:arities type))
    []))

(defn- type-issues [env type]
  (let [budget (volatile! 256)]
    (letfn [(scan [type path refs vars]
              (let [issue (fn [reason] {:path path :reason reason})
                    with-origins (fn [reason]
                                   (cond-> (issue reason)
                                     (seq (t/unknown-origins type))
                                     (assoc :origins (vec (sort (t/unknown-origins type))))))
                    trust (cond-> []
                            (or (:platform type) (::t/platform-origin (meta type))) (conj (issue :platform))
                            (t/assumption type) (conj (issue (t/assumption type)))
                            (::t/unchecked-contract (meta type)) (conj (issue :unchecked-contract)))]
                (if (neg? (vswap! budget dec))
                  [(issue :type-budget)]
                  (into trust
                        (case (:t type)
                          :unknown [(with-origins :unknown)]
                          :any [(with-origins :any-type)]
                          :ref (let [name (:name type)]
                                 (cond (refs name) [(issue :recursive-reference)]
                                       (get-in env [:specs name :type])
                                       (scan (get-in env [:specs name :type]) path (conj refs name) vars)
                                       :else [(issue :missing-reference)]))
                          :var (when-not (contains? vars (:id type)) [(issue :unresolved-type-var)])
                          :rigid (when-not (#{nil :unknown} (:t (:bound type)))
                                   (scan (:bound type) (conj path :bound (:name type)) refs vars))
                          :all (let [binders (:binders type)
                                     vars (into vars (map :id) binders)]
                                 (concat (mapcat #(when-not (#{nil :unknown} (:t (:bound %)))
                                                   (scan (:bound %) (conj path :bound (:name %)) refs vars)) binders)
                                         (scan (:body type) (conj path :body) refs vars)))
                          :prim (when (#{:map :vector :set :seq :coll :fn} (:name type))
                                  [(issue :unspecified-structure)])
                          :brand (scan (t/brand-base env type) (conj path :base) refs vars)
                          (:coll :map :map-of :union :intersection :merge :atom :volatile :fn :row-edit :associated :conditional)
                          (mapcat (fn [[part child]] (scan child (into path part) refs vars)) (type-children type))
                          (:lit :nil :some :never :class :direct-protocol :associated-source) nil
                          [(issue :unclassified-type)])))))]
      (scan type [] #{} #{}))))

(defn- position-key [{:keys [file pos reason]}]
  [file (:row pos) (:col pos) (:end-row pos) (:end-col pos) reason])

(defn- summarize-site [env site {:keys [types original-types checks diagnostics trust]}]
  (let [issues (vec (distinct (mapcat #(type-issues env %) types)))
        incomplete-diagnostic? #(or (= "TSP210-01" (:code %)) (contains? (:reasons %) :deferred-conditional))
        failed? (some #(and (= :error (:severity %)) (not (incomplete-diagnostic? %))) diagnostics)
        incomplete? (some incomplete-diagnostic? diagnostics)
        trust (into (into (:source-trust site) trust) (comp (map :reason) (filter #{:any :cast :platform :ignore :trusted-guard})) issues)
        obligation (cond failed? :failed incomplete? :not-checked
                         (and (= :call (:role site)) (not (contains? checks :call))) :untracked
                         (seq checks) :passed :else :none)
        proved? (and (seq types) (empty? issues) (empty? trust) (#{:passed :none} obligation))]
    (binding [t/*cur-ns* nil]
      (cond-> (-> site
                  (dissoc :source-trust)
                  (assoc :visited (boolean (seq types)) :type-issues issues :trust (vec (sort trust))
                         :types (vec (sort (distinct (map t/show types)))) :checks (vec (sort checks))
                         :obligation obligation :proved (boolean proved?)
                         :diagnostics (vec (sort-by (juxt position-key :code :message) diagnostics))))
        (seq original-types) (assoc :original-types (vec (sort (distinct (map t/show original-types)))))))))

(defn report [state env options trust diagnostics]
  (let [{:keys [sites gaps observations hints]} state
        expressions (->> sites
                         (map (fn [[key site]] (summarize-site env site (get observations key))))
                         (sort-by position-key) vec)
        unvisited (filterv (comp not :visited) expressions)
        linked (into #{} (mapcat (fn [site] (map :id (:diagnostics site)))) expressions)
        project-diagnostics (vec (remove #(contains? linked (:id %)) diagnostics))
        gaps (into (into gaps (concat (:spec-gaps env) (:protocol-gaps env)))
                   (for [{:keys [code file pos]} project-diagnostics
                         :when (#{"TSP9001" "TSP9002" "TSP9003" "TSP9004"} code)]
                     {:file file :pos pos :reason :unchecked-declaration}))
        gaps (into gaps (map #(assoc (select-keys % [:file :pos]) :reason :unvisited)) unvisited)
        complete (empty? gaps)
        n (count expressions)
        proved (count (filter :proved expressions))]
    (cond-> {:version 1 :complete complete :platform :clj :options options :trust trust
             :base-model [:core-signatures :source-contracts :java-metadata]
             :summary {:expressions n :visited (- n (count unvisited)) :proved proved
                       :failed (count (filter #(= :failed (:obligation %)) expressions))
                       :not-checked (count (filter #(#{:not-checked :untracked} (:obligation %)) expressions))
                       :type-gaps (count (filter (comp seq :type-issues) expressions))
                       :trusted (count (filter (comp seq :trust) expressions))
                       :unclassified-regions (count gaps)}
             :expressions expressions :gaps (vec (sort-by position-key gaps))
             :project-diagnostics (vec (sort-by (juxt position-key :code :message) project-diagnostics))}
      (seq hints) (assoc :hints (vec (sort-by (juxt position-key :tag :role :status :actual :hint) hints)))
      (and complete (pos? n)) (assoc :percentage (/ (* 100.0 proved) n)))))
