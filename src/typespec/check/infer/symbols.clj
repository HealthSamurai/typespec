(in-ns 'typespec.check)

;; ---- inference ----

(defn- args-of [{:keys [children]}]
  (if (vector? children)
    (if (pos? (count children)) (subvec children 1) [])
    (vec (rest children))))

(defn position-covers?
  "Whether a one-based source position lies in the half-open range."
  [pos row col]
  (let [start (compare (:row pos) row)
        end (compare (:end-row pos) row)]
    (and (or (neg? start) (and (zero? start) (<= (compare (:col pos) col) 0)))
         (or (pos? end) (and (zero? end) (pos? (compare (:end-col pos) col)))))))

(defn- reduce-keyword-nodes [forms selected? visit initial]
  (loop [pending (when-let [nodes (seq forms)] (list nodes)), result initial]
    (if-let [nodes (first pending)]
      (let [{:keys [op val pos children meta directives] :as node} (first nodes)
            included? (or (nil? selected?) (and pos (selected? pos)))
            result (if (and included? pos (= :kw op) (qualified-keyword? val))
                     (visit result node) result)]
        (if (reduced? result)
          @result
          (let [siblings (next nodes)
                descendants (when (or included? (nil? pos)) (seq children))]
            (recur (cond-> (next pending)
                     siblings (conj siblings)
                     descendants (conj descendants)
                     (seq meta) (conj (seq meta))
                     (seq directives) (conj (seq directives)))
                   result))))
      result)))

(defn- keyword-at [forms row col]
  (reduce-keyword-nodes forms #(position-covers? % row col) (fn [_ node] (reduced (:val node))) nil))

(def ^:private reference-order
  (juxt :file (comp :row :pos) (comp :col :pos) (comp :end-row :pos) (comp :end-col :pos)))

(defn- spec-reference-sites [files key entry include-declaration?]
  (let [declarations (into #{} (filter (every-pred :file :pos))
                           (or (:declarations entry) [(select-keys entry [:file :pos])]))
        sites (reduce (fn [sites {:keys [file forms]}]
                        (cancellation/checkpoint!)
                        (reduce-keyword-nodes forms nil
                                              (fn [sites node]
                                                (if (= key (:val node)) (conj sites {:file file :pos (:pos node)}) sites))
                                              sites))
                      #{} files)]
    (vec (sort-by reference-order
                  (if include-declaration? (into sites declarations) (set/difference sites declarations))))))

(defn- document-highlight-groups [env {:keys [file forms]} uses]
  ;; Group by resolved identity, including the declaration position for
  ;; locals. Keep only positions in the editor cache.
  (let [specs (:specs env)
        uses (reduce-keyword-nodes forms nil
                                   (fn [groups {:keys [val pos]}]
                                     (if (contains? specs val)
                                       (update groups val (fnil conj #{}) {:file file :pos pos})
                                       groups))
                                   uses)]
    (into []
          (keep
           (fn [[target sites]]
             (cancellation/checkpoint!)
             (let [declarations (cond
                                  (vector? target) [{:file (nth target 2) :pos (nth target 3)}]
                                  (keyword? target) (let [entry (get specs target)]
                                                      (or (:declarations entry) [entry]))
                                  :else (get-in env [:var-declarations target ::env/reference-declarations]))
                   positions (into #{} (keep #(when (= file (:file %)) (:pos %))) (concat sites declarations))]
               (when (seq positions)
                 (vec (sort-by (juxt :row :col :end-row :end-col) positions))))))
          uses)))

(defn- selected-editor-node? [ctx node]
  (when (and (:pos node) (not (:quiet ctx)) (not (:synthetic node)))
    (let [{:keys [file row col] :as query} (get-in ctx [:opts ::type-query])]
      (and (= file (get-in ctx [:file :file]))
           (or (::hover-file query) (and row col (position-covers? (:pos node) row col)))))))

(defn- record-callable! [ctx node sym type]
  (when (and (selected-editor-node? ctx node)
             (seq (:arities (if (= :all (:t type)) (:body type) type))))
    (vswap! *callables* update :entries conj
            {:name (get-in ctx [:env :var-imports sym] sym) :type type
             :pos (:pos node) :ns (get-in ctx [:file :ns])
             :thread-slot (::thread-slot ctx)})))

(defn- add-definition! [kind name {:keys [file pos]}]
  (when (and file pos)
    (swap! *definitions* conj {:kind kind :name name :file file :pos pos})))

(defn- record-editor-reference! [ctx target node]
  (when (and (:pos node) (not (:quiet ctx)) (not (:synthetic node)))
    (let [site {:file (get-in ctx [:file :file]) :pos (:pos node)}
          selected? (and (not (::highlights *observed-position*)) (selected-editor-node? ctx node))]
      (vswap! *reference-sites*
              (fn [references]
                (cond-> (update-in references [:uses target] (fnil conj #{}) site)
                  selected? (update :targets conj target)))))))

(defn- record-local-navigation! [ctx node]
  (when (= :sym (:op node))
    (let [sym (:val node)]
      (when-let [pos (get-in ctx [::binding-sites sym])]
        (let [file (get-in ctx [:file :file])]
          (when (and *definitions* (selected-editor-node? ctx node))
            (add-definition! :local sym {:file file :pos pos}))
          (when *reference-sites*
            (record-editor-reference! ctx [:local sym file pos] node)))))))

(defn- record! [ctx node ty]
  (when coverage/*state* (coverage/visit! ctx node ty))
  (when (and *types* (:pos node) (not (:synthetic node))
             (or (nil? *observed-position*)
                 (let [{:keys [file row col]} *observed-position*]
                   (and (= file (get-in ctx [:file :file]))
                        (or (::hover-file *observed-position*)
                            (and row col (position-covers? (:pos node) row col)))))))
    (let [parameter (when (= :sym (:op node)) (get-in ctx [:contextual-params (:val node)]))
          evidence (when (get-in ctx [:opts ::capture-refinements])
                     (refinements/evidence ctx (evidence-subject ctx (stable-path ctx node))))]
      (swap! *types* conj (cond-> {:file (:file (:file ctx)) :pos (:pos node) :type ty :ns (:ns (:file ctx))}
                           evidence (assoc :refinements evidence)
                           parameter (assoc :context parameter)))))
  ty)

(defn- known-ns? [ctx ns-sym]
  (or (contains? (:nss (:env ctx)) ns-sym) (some? (core/stdlib-publics ns-sym))))

(defn- stable-frequencies? [ctx]
  (and (not (:guards-disabled? ctx))
       (proofs/stable-proof-var? (:env ctx) 'clojure.core/frequencies)))

(defn- builtin-var-type [ctx sym]
  (or (get builtins/arithmetic-operator-types sym)
      (get builtins/numeric-extremum-types sym)
      (when (= 'clojure.core/subvec sym) builtins/subvec-type)
      (when (= 'clojure.core/frequencies sym)
        (if (stable-frequencies? ctx) builtins/frequencies-type t/unknown))
      (when (= 'clojure.core/count sym)
        (if (proofs/stable-collection-callable? ctx sym) builtins/count-callable-type t/unknown))
      ;; empty-test-result checks all dependencies, including the empty?
      ;; root, and falls back to its declared boolean return type.
      (when (= 'clojure.core/empty? sym) (get builtins/specialized-callable-types sym))
      (when-let [type (or (get builtins/collection-callable-types sym) (get builtins/specialized-callable-types sym))]
        (if (proofs/stable-collection-callable? ctx sym) type t/unknown))
      (get core/table sym)))

(defn- lookup-var-type [ctx sym]
  (let [env (:env ctx)]
    (or (var-type ctx sym)
        (when-let [source (get (:var-imports env) sym)]
          (let [{:keys [root-may-change? root-rebound?]} (get (:var-declarations env) sym)]
            (if (or root-may-change? (and (:guards-disabled? ctx) root-rebound?))
              t/unknown
              (or (var-type ctx source) (builtin-var-type ctx source)))))
        (builtin-var-type ctx sym)
        (when-let [class-name (get core/root-classes sym)]
          (t/platform (t/class-type class-name) class-name)))))

(defn- unqualified-var-target [env file sym local]
  (if (or (contains? (:var-declarations env) local) (get (:vars env) local)
          (contains? (:var-imports env) local) (contains? (:macros env) local))
    local
    (env/referred-core-var file sym)))

(defn- source-macro? [env file resolved macros]
  (when (pos? (count macros))
    (contains? macros
               (if (namespace resolved)
                 resolved
                 (let [local (symbol (str (:ns file)) (name resolved))]
                   (or (unqualified-var-target env file resolved local) local))))))

(defn- lookup-resolved-var [ctx r node]
  (let [file (:file ctx) env (:env ctx)]
    (if-let [n (some-> (namespace r) symbol)]
      (let [private-site (when (and (not= n (:ns file)) (not (:var-reference? ctx))
                                    (contains? (:nss env) n))
                           (:private-declaration (get (:var-declarations env) r)))
            ty (when-not private-site (lookup-var-type ctx r))
            names (or (core/stdlib-publics n) (get (:ns-defs env) n))]
        (cond
          private-site (report! ctx node "TSP2305" (str "Var " r " is private")
                                :related [(assoc private-site :message "private declaration")])
          (and names (not ty) (not (contains? names (symbol (name r)))))
          (if (core/stdlib-private? r)
            (when-not (or (:var-reference? ctx) (= n (:ns file)))
              (report! ctx node "TSP2305" (str "Var " r " is private")))
            (report! ctx node "TSP2305" (str n " has no var " (name r) (suggestions/hint-suffix (symbol (name r)) names)))))
        (cond-> {:sym r :type ty :known-ns? (boolean names)}
          private-site (assoc :private? true)))
      (let [local (symbol (str (:ns file)) (name r))
            target (unqualified-var-target env file r local)]
        {:sym (or target local) :type (when target (lookup-var-type ctx target))}))))

(defn- resolve-var
  "Resolve a Var name without reading its root."
  [ctx sym node]
  (lookup-resolved-var ctx (env/resolve-sym (:file ctx) sym) node))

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

(defn- editor-reference-result [env {:keys [file row col]} {:keys [targets uses]} include-declaration?]
  (let [declarations (:var-declarations env)
        targets (if (seq targets)
                  targets
                  (into #{}
                        (keep (fn [[sym entry]]
                                (when (some (fn [{site-file :file pos :pos}]
                                              (and (= file site-file) (position-covers? pos row col)))
                                            (::env/reference-declarations entry))
                                  sym)))
                        declarations))]
    (when (= 1 (count targets))
      (let [target (first targets)
            declarations (when include-declaration?
                           (if (vector? target)
                             (let [[_ _ file pos] target] [{:file file :pos pos}])
                             (get-in declarations [target ::env/reference-declarations])))]
        (vec (sort-by reference-order (into (get uses target #{}) declarations)))))))

(defn- record-var-use! [ctx sym node kind]
  (when (and *reference-sites* (or (= :var kind) (not (contains? (:possible-bindings ctx) (:val node)))))
    (let [env (:env ctx)]
      (when (or (contains? (:var-declarations env) sym) (contains? (:vars env) sym))
        (record-editor-reference! ctx sym node))))
  (when (and *definitions* (selected-editor-node? ctx node))
    (let [env (:env ctx)
          target (get-in env [:var-imports sym] sym)
          entry (get-in env [:vars target])
          name-pos (get-in entry [:parts :name :pos])]
      (if (and (:file entry) (:pos entry))
        (add-definition! :var target (cond-> entry name-pos (assoc :pos name-pos)))
        (doseq [site (get-in env [:var-declarations target :initializers])]
          (add-definition! :var target site)))))
  (when (and *var-uses* (not (:quiet ctx)) (not (:synthetic node)) (:pos node)
             (or (= :var kind) (not (contains? (:possible-bindings ctx) (:val node)))))
    (when-let [entry (get (:vars (:env ctx)) sym)]
      (when-not (:private? entry)
        (swap! *var-uses* conj {:var sym :kind kind :file (get-in ctx [:file :file]) :pos (:pos node)})))))

(defn- report-unbound-var! [ctx node sym]
  (report! ctx node "TSP721-01" (str "Var " sym " may be unbound at this read")
           :severity (if (:strict (:opts ctx)) :error :warning)
           :reasons #{:possibly-unbound-var}))

(defn- read-var
  ([ctx sym node kind]
   (read-var ctx sym node kind (env/resolve-sym (:file ctx) sym)))
  ([ctx sym node kind resolved-name]
   (let [{full :sym :as resolved} (lookup-resolved-var ctx resolved-name node)
         env (:env ctx)
         entry (get (:vars env) full)
         origin (when (= :extern (:source entry))
                  (or (:argument-contract entry)
                      (select-keys entry [:file :pos])))
         {:keys [tracks-root? initializers]} (get (:var-declarations env) full)]
     (record-var-use! ctx full node kind)
     (when coverage/*state*
       (when (= :extern (:source entry)) (coverage/trusted! ctx :extern))
       (when (and (= :call kind) (= :trusted (:mode (guards/summary env full))))
         (coverage/trusted! ctx :trusted-guard)))
     (if (and (not (:private? resolved)) tracks-root? (not (root-initialized? ctx full initializers node)))
       (assoc resolved :type (if (contains? (:possible-bindings ctx) sym)
                               t/unknown
                               (do (report-unbound-var! ctx node full)
                                   (unknown-at ctx node t/unknown :possibly-unbound-var full))))
       (cond-> resolved
         (and (:type resolved) (:file origin))
         (update :type vary-meta assoc ::extern-origin (assoc origin :message "external declaration"))
         (and (= :all (:t (:type resolved))) (get-in entry [:contract :file]) (get-in entry [:contract :pos]))
         (update :type vary-meta assoc ::generic-origin (assoc (:contract entry) :message "generic declaration")))))))

(defn- java-static?
  "Class name when `Foo/bar` refers to a Java class and not to a Clojure namespace."
  [ctx sym]
  (when-let [n (some-> (namespace sym) symbol)]
    (let [file (:file ctx)]
      (when-not (or (contains? (:aliases file) n)
                    (contains? (::parse/required-namespaces file) n)
                    (known-ns? ctx n))
        (t/resolve-class (:imports file) n)))))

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
