(ns typespec.parse
  "Reads Clojure source into a small AST with positions. Nothing is loaded or evaluated."
  (:require [clojure.string :as str]
            [clojure.tools.reader.impl.commons :as reader-commons]
            [clojure.tools.reader.impl.errors :as reader-errors]
            [clojure.tools.reader.reader-types :as rt]
            [rewrite-clj.parser :as p]
            [rewrite-clj.node :as n]
            [rewrite-clj.reader :as reader]
            [typespec.cancellation :as cancellation]
            [typespec.syntax :as syntax])
  (:import [java.util ArrayDeque ArrayList HashMap]
           [java.util.concurrent.atomic AtomicReferenceArray]
           [java.util.regex Pattern PatternSyntaxException]
           [rewrite_clj.node.keyword KeywordNode]
           [rewrite_clj.node.stringz StringNode]
           [rewrite_clj.node.token SymbolNode]))

(def ^:private skip-tags #{:whitespace :newline :comma :comment})

(defn push-source-nodes!
  "Push siblings onto a traversal stack for depth-first visits in source order."
  [^ArrayDeque pending nodes]
  (if (vector? nodes)
    (loop [index (dec (count nodes))]
      (when (>= index 0)
        (when-let [node (nth nodes index)] (.push pending node))
        (recur (dec index))))
    (doseq [node (reverse nodes) :when node] (.push pending node))))

(defn- npos [x]
  (let [m (meta x)]
    (if (or (instance? typespec.syntax.PackedLinePosition m)
            (instance? typespec.syntax.LinePosition m) (instance? typespec.syntax.Position m))
      m
      (syntax/position (:row m) (:col m)
                       (:end-row m) (:end-col m)))))

(def directive-heads '#{t/ignore t/cast t/any t/const t/satisfies})

(defn- directive? [d]
  (and (= :list (:op d))
       (= :sym (:op (first (:children d))))
       (contains? directive-heads (:val (first (:children d))))))

(declare convert convert-node node->data quoted-node quoted-symbol)

(defn- append-form! [^ArrayList out pending form]
  (.add out (cond-> form (seq pending) (update :directives #(into pending %)))))

(defn- reader-error! [pos message]
  (throw (ex-info message (assoc pos ::reader-error true))))

(defn- convert-seq
  "Converts sibling nodes. A `#_(t/...)` form is not dropped: it becomes a directive on the next form."
  ([nodes opts] (convert-seq nodes opts false))
  ([nodes opts top-level?]
   ;; Most siblings produce exactly one form. Accumulate in a private
   ;; buffer so each append doesn't copy the current vector's tail.
   (let [out (ArrayList. (int (if (counted? nodes) (count nodes) 4)))]
     (loop [xs (seq nodes), pending []]
       (if xs
         (let [x (first xs) more (next xs) tag (n/tag x)]
           (cond
             (skip-tags tag) (recur more pending)
             (= :uneval tag) (let [c (first (remove #(skip-tags (n/tag %)) (n/children x)))
                                   d (when c (convert c opts))]
                               (recur more (cond-> pending (directive? d) (conj d))))
             :else (let [form (convert-node x tag opts)]
                     (cond
                       (= :splice (:op form))
                       (if top-level?
                         (reader-error! (:pos form) "Reader conditional splicing not allowed at the top level")
                         (let [[first-form & following] (:children form)]
                           (if first-form
                             (do (append-form! out pending first-form)
                                 (doseq [child following] (.add out child))
                                 (recur more []))
                             (recur more pending))))
                       form (do (append-form! out pending form) (recur more []))
                       :else (recur more pending)))))
         (do
           (when (seq pending)
             (.add out {:op :opaque :pos (:pos (first pending))
                        :directives pending :missing-directive-target true}))
           (vec out)))))))

(defn- conditional-branch [x body opts]
  (loop [branches (seq (remove #(or (skip-tags (n/tag %)) (= :uneval (n/tag %))) (n/children body)))]
    (when-let [feature-node (first branches)]
      (let [{:keys [op val] :as feature} (convert feature-node opts)]
        (cond
          (nil? feature) (recur (next branches))
          (#{:opaque :splice} op) {:op :opaque :pos (npos x)}
          (not= :kw op) (reader-error! (npos feature-node) "Reader conditional feature should be a keyword")
          (#{:else :none} val) (reader-error! (npos feature-node) (str "Reader conditional feature " val " is reserved"))
          (#{:clj :default} val)
          (or (some #(convert % opts) (next branches))
              (reader-error! (npos x) "Reader conditional requires an even number of forms"))
          :else (recur (nnext branches)))))))

(defn- reader-macro [x opts]
  (let [[tok form] (remove #(skip-tags (n/tag %)) (n/children x))
        marker (when tok (n/string tok))]
    (if (#{"?" "?@"} marker)
      (do
        (when-not (and form (= :list (n/tag form)))
          (reader-error! (npos x) "Reader conditional body must be a list"))
        (let [{:keys [op children pos] :as selected} (conditional-branch x form opts)]
          (cond
            (#{:opaque :splice} op) {:op :opaque :pos (npos x)}
            (or (= "?" marker) (nil? selected)) selected
            :else {:op :splice :pos (npos x)
                   :children (case op
                               (:list :vector) children
                               (:quote :var) (into [(syntax/token :sym (if (= :quote op) 'quote 'var) pos)] children)
                               ;; The runtime expansion contains reader-generated symbols.
                               :fn-lit [{:op :opaque :pos pos}]
                               (reader-error! (npos x) "Spliced reader conditional must produce a list or vector"))})))
      ;; Recognize the standard UUID syntax without dispatching to data readers.
      (or (when (and (= "uuid" marker) form (= :token (n/tag form)))
            (let [value (convert form opts)]
              (when (= :str (:op value))
                (when-let [id (parse-uuid (:val value))]
                  (syntax/token :uuid id (npos x))))))
          {:op :opaque :pos (npos x)}))))

(defn- template-node [node opts depth]
  (let [tag (n/tag node)
        pos (npos node)]
    (cond
      (#{:token :multi-line} tag) (convert node opts)
      (and (pos? depth) (#{:list :vector :quote :unquote :unquote-splicing} tag))
      {:op tag :pos pos
       :children (mapv #(template-node % opts (dec depth))
                       (remove #(skip-tags (n/tag %)) (n/children node)))}
      (and (pos? depth) (#{:meta :meta*} tag))
      (let [[metadata target & extra] (remove #(skip-tags (n/tag %)) (n/children node))
            flag (when metadata (template-node metadata opts (dec depth)))
            form (when target (template-node target opts (dec depth)))]
        (if (and (empty? extra) (= :kw (:op flag)) (= :once (:val flag))
                 (= :sym (:op form)) (= 'fn* (:val form)))
          (update form :meta #(into [flag] %))
          {:op :opaque :pos pos}))
      (and (= :map tag) (every? #(skip-tags (n/tag %)) (n/children node)))
      {:op :map :pos pos :children []}
      :else {:op :opaque :pos pos})))

(defn- qualify-map-key [scope {:keys [op val] :as node}]
  (if (#{:kw :sym} op)
    (let [qualifier (case (namespace val) nil scope "_" nil (namespace val))
          constructor (if (= :kw op) keyword symbol)]
      (assoc node :val (constructor qualifier (name val))))
    node))

(def ^:private unknown-reader-value (Object.))
(def ^:private reader-nan (Double/valueOf Double/NaN))

(declare ^:private reader-value)

(defn- reader-children [children]
  (reduce (fn [values child]
            (if (:missing-directive-target child)
              values
              (let [value (reader-value child)]
                (if (identical? unknown-reader-value value)
                  (reduced unknown-reader-value)
                  (conj values value)))))
          [] children))

(defn- reader-value [{:keys [op val children]}]
  (case op
    (:sym :kw :str :char :bool) val
    :num (if (and (double? val) (Double/isNaN (double val))) reader-nan val)
    :nil nil
    (:list :vector :map :set :quote :var)
    (let [values (reader-children children)]
      (if (identical? unknown-reader-value values)
        unknown-reader-value
        (case op
          :list (apply list values)
          :vector values
          :map (apply array-map values)
          :set (set values)
          :quote (list 'quote (first values))
          :var (list 'var (first values)))))
    ;; Tagged data, regex identity and reader-generated symbols cannot be
    ;; compared by their printed forms.
    unknown-reader-value))

(defn duplicate-constants
  "Pairs of [repeated node, first node] for comparable reader constants."
  [nodes]
  (loop [[node & more] nodes seen {} duplicates []]
    (if node
      (let [value (reader-value node)]
        (cond
          (or (identical? unknown-reader-value value) (identical? reader-nan value))
          (recur more seen duplicates)
          (contains? seen value)
          (recur more seen (conj duplicates [node (get seen value)]))
          :else (recur more (assoc seen value node) duplicates)))
      duplicates)))

(defn- check-literal-duplicates [children map? scope]
  (let [size (count children)
        scope (when map? scope)]
    (when (> size (if map? 2 1))
      (loop [index 0, key? true, seen #{}]
        (when (< index size)
          (let [node (nth children index)
                following (inc index)]
            (cond
              (and map? (:missing-directive-target node))
              (recur following key? seen)

              (not key?)
              (recur following true seen)

              :else
              (let [node (if scope (qualify-map-key scope node) node)
                    value (reader-value node)
                    known? (not (identical? unknown-reader-value value))]
                (when (and known? (contains? seen value))
                  (throw (ex-info (str "Duplicate " (if map? "map key" "set member") ": " (pr-str value))
                                  (assoc (:pos node) ::reader-error true))))
                (recur following (not map?) (if known? (conj seen value) seen)))))))))
  children)

(defn- check-map-arity [children pos namespaced?]
  (let [form-count (reduce (fn [n child] (if (:missing-directive-target child) n (inc n))) 0 children)]
    (when (odd? form-count)
      (throw (ex-info (if namespaced?
                        "Namespaced map literal must contain an even number of forms"
                        "Map literal must contain an even number of forms")
                      (assoc pos ::reader-error true)))))
  children)

(defn- namespaced-map [x opts]
  (let [nodes (n/children x)
        scope (str (n/sexpr (first nodes) opts))
        ;; Reader conditionals and discarded forms can change which forms
        ;; are keys. Apply the map namespace after resolving those forms.
        pos (npos x)
        children (check-map-arity
                  (convert-seq (map #(if (or (n/keyword-node? %) (n/symbol-node? %))
                                      (n/map-context-clear %)
                                      %)
                                    (n/children (last nodes)))
                               opts)
                  pos true)
        children (check-literal-duplicates children true scope)]
    {:op :map :pos pos
     :children (mapv #(if (even? %1) (qualify-map-key scope %2) %2) (range) children)}))

(defn- unescaped-line? [line]
  (and (string? line)
       (let [^String line line]
         (and (neg? (.indexOf line (int \\)))
              (neg? (.indexOf line (int \")))
              (neg? (.indexOf line (int \return)))))))

(defn- located-reader-exception [e row col]
  (let [{:keys [type line] :as data} (ex-data e)]
    (if (= :reader-exception type)
      (ex-info (ex-message e)
               (assoc data ::reader-error true
                      :row (or (:row data) line row) :col (or (:col data) col))
               e)
      e)))

(defn- string-node-value [^StringNode node opts]
  (let [lines (.-lines node)]
    ;; The parser already splits literal line breaks. Plain lines require
    ;; neither quoting nor a second pass through the EDN reader.
    (or (when (vector? lines)
          (if (= 1 (count lines))
            (let [line (nth lines 0)]
              (when (unescaped-line? line) line))
            (when (every? unescaped-line? lines)
              (str/join "\n" lines))))
        ;; String escapes are decoded during conversion, after the reader
        ;; has already returned a complete tree.
        (try (n/sexpr node opts)
             (catch clojure.lang.ExceptionInfo e
               (let [{:keys [row col]} (meta node)]
                 (throw (located-reader-exception e row col))))))))

(def ^:dynamic ^:private *batch-symbols* nil)

(defn with-batch-symbols
  "Share immutable symbol names during a single multi-file read. The table
  has a fixed size and is released before checking or caching the ASTs."
  [f]
  (binding [*batch-symbols* (AtomicReferenceArray. 32768)]
    (f)))

(defn- batch-symbol [sym]
  (if-let [^AtomicReferenceArray table *batch-symbols*]
    (let [index (bit-and (hash sym) (dec (.length table)))
          previous (.get table index)]
      ;; Races and hash collisions can only cost a cache hit.
      (if (= previous sym) previous (do (.lazySet table index sym) sym)))
    sym))

(defn- source-symbol [opts sym]
  ;; Only the immutable name is shared. Locations, hints and directives
  ;; belong to the occurrence. Keep per-file sharing across slot collisions.
  (let [^HashMap symbols (::symbols opts)]
    (if (and symbols (nil? (meta sym)))
      (or (.get symbols sym)
          (let [shared (batch-symbol sym)]
            (.put symbols shared shared)
            shared))
      sym)))

(defn- token-value [node opts]
  ;; Ordinary names are already parsed. Only auto-resolved keywords
  ;; and map-qualified names need rewrite-clj to resolve them again.
  (cond
    (and (instance? SymbolNode node) (nil? (:map-qualifier node))) (:value node)
    (and (instance? KeywordNode node) (not (:auto-resolved? node)) (nil? (:map-qualifier node))) (:k node)
    :else (n/sexpr node opts)))

(defn- convert-node [x tag opts]
  (let [pos (npos x)]
    (case tag
      (:token :multi-line)
      (if (instance? StringNode x)
        (syntax/token :str (string-node-value x opts) pos)
        (let [v (token-value x opts)]
          (cond (symbol? v)  (syntax/token :sym (source-symbol opts v) pos)
                (keyword? v) (syntax/token :kw v pos)
                (string? v)  (syntax/token :str v pos)
                (number? v)  (syntax/token :num v pos)
                (nil? v)     {:op :nil :pos pos}
                (char? v)    (syntax/token :char v pos)
                (boolean? v) (syntax/token :bool v pos)
                :else        {:op :opaque :pos pos})))
      :map (let [children (check-map-arity (convert-seq (n/children x) opts) pos false)]
             (syntax/branch :map (check-literal-duplicates children true nil) pos))
      :set (syntax/branch :set (check-literal-duplicates (convert-seq (n/children x) opts) false nil) pos)
      (:list :vector) (syntax/branch tag (convert-seq (n/children x) opts) pos)
      (:meta :meta*) (let [[m t] (convert-seq (n/children x) opts)
                           m (update m :pos merge (select-keys pos [:row :col]))] ; include the ^
                       (when t (update t :meta #(into [m] %))))
      :quote (syntax/branch :quote (convert-seq (n/children x) opts) pos)
      :syntax-quote
      (let [[body & more] (remove #(skip-tags (n/tag %)) (n/children x))
            token (when (and body (empty? more) (= :token (n/tag body))) (convert body opts))]
        ;; The ordinary AST walk treats this as opaque. Macro analysis can
        ;; match the inert template without expanding it.
        (cond-> {:op :opaque :pos pos}
          (and body (empty? more) (= :list (n/tag body)))
          (assoc :syntax-template (template-node body opts 8))
          (= :sym (:op token)) (assoc :syntax-symbol (:val token))))
      :var (syntax/branch :var (convert-seq (n/children x) opts) pos)
      :fn {:op :fn-lit :children (convert-seq (n/children x) opts) :pos pos}
      :deref {:op :list :pos pos
              :children (into [(syntax/token :sym 'clojure.core/deref pos)] (convert-seq (n/children x) opts))}
      :regex {:op :regex :pattern (second (n/sexpr x opts)) :pos pos}
      :namespaced-map (namespaced-map x opts)
      :reader-macro (reader-macro x opts)
      {:op :opaque :pos pos})))

(defn convert [x opts]
  (convert-node x (n/tag x) opts))

(defn- vector-libspec? [form]
  (and (vector? form) (or (nil? (second form)) (keyword? (second form)))))

(defn- expand-libspec [form]
  (cond
    (simple-symbol? form) [[form]]
    (vector-libspec? form) [form]
    (and (sequential? form) (simple-symbol? (first form)))
    (let [[prefix & children] form]
      (keep (fn [child]
              (let [child (if (simple-symbol? child) [child] child)]
                (when (vector-libspec? child)
                  (let [lib (first child)]
                    (when (and (simple-symbol? lib) (not (pos? (.indexOf ^String (name lib) "."))))
                      (assoc child 0 (symbol (str prefix "." lib))))))))
            children))))

(defn referred-bindings [lib {:keys [exclude rename]} names]
  (let [excluded (set (when (coll? exclude) exclude))]
    (keep (fn [name]
            (let [local (or (get rename name) name)]
              (when (and (simple-symbol? name) (simple-symbol? local) (not (excluded name)))
                [local (symbol (str lib) (str name))])))
          names)))

(defn- import-bindings [spec]
  (if (symbol? spec)
    (let [full (str spec)]
      [[(symbol (subs full (inc (.lastIndexOf ^String full ".")))) full]])
    (for [class (rest spec)] [class (str (first spec) "." class)])))

(defn- parse-ns-form [form]
  (let [[_ nm & more] form
        clauses (filter seq? more)
        libspecs (for [[clause & specs] clauses :when (#{:require :use} clause)
                       s specs spec (expand-libspec s)]
                   [clause spec])
        libraries (mapv (fn [[clause [lib & opts]]]
                          (let [opts (apply hash-map opts)
                                refer (or (:refer opts) (when (= :use clause) (or (:only opts) :all)))]
                            [lib opts refer]))
                        libspecs)
        wildcard (into [] (keep (fn [[lib opts refer]]
                                  (when (and (simple-symbol? lib) (= :all refer))
                                    [lib (select-keys opts [:exclude :rename])]))
                                libraries))
        imports (for [c clauses :when (= :import (first c)) s (rest c)] s)
        core-clause (some #(when (= :refer-clojure (first %)) (rest %)) clauses)]
    (cond-> {:ns nm
             :refer-clojure (apply hash-map core-clause)
             ::required-namespaces (into #{}
                                         (keep (fn [[lib opts]]
                                                 (when (and (symbol? lib) (not (:as-alias opts))) lib)))
                                         libraries)
             :aliases (into {} (for [[lib opts] libraries
                                     a [(:as opts) (:as-alias opts)] :when a]
                                 [a lib]))
             :refers (into {} (mapcat (fn [[lib opts refer]]
                                       (when (sequential? refer) (referred-bindings lib opts refer))))
                           libraries)
             :imports (into {} (mapcat import-bindings) imports)}
      (seq wildcard) (assoc :refer-all wildcard))))

(defn- raw-list-head [node]
  (some (fn [child]
          (let [tag (n/tag child)]
            (when-not (or (skip-tags tag) (= :uneval tag)) child)))
        (n/children node)))

(defn- reader-options [info]
  {:auto-resolve (fn [alias] (if (= :current alias) (:ns info) (get (:aliases info) alias alias)))})

(defn- loader-head [{:keys [refers aliases refer-all refer-clojure]} head]
  (when (symbol? head)
    (let [resolved (get refers head head)]
      (if-let [qualifier (some-> (namespace resolved) symbol)]
        (when (= 'clojure.core (get aliases qualifier qualifier))
          (symbol (name resolved)))
        (let [{:keys [only exclude rename]} refer-clojure
              original (or (some (fn [[from to]] (when (= resolved to) from)) rename)
                           (when-not (contains? rename resolved) resolved))]
          (when (and (empty? refer-all) (not (some #{original} exclude))
                     (or (not (contains? refer-clojure :only)) (some #{original} only)))
            original))))))

(defn- literal-load [info form head]
  (let [[_ & arguments] (node->data form)
        flags (filter keyword? arguments)
        specs (mapv (fn [argument]
                      (when (and (seq? argument) (= 'quote (first argument)) (= 2 (count argument)))
                        (second argument)))
                    (remove keyword? arguments))
        expanded (into [] (mapcat expand-libspec) specs)]
    (when (and (every? #{:reload :reload-all :verbose} flags) (every? some? specs) (seq expanded)
               (every? #(and (simple-symbol? (first %)) (even? (count (rest %)))) expanded))
      (let [declaration (parse-ns-form (list 'ns (:ns info) (cons (keyword head) specs)))
            requires (for [[library & options] expanded
                           :let [{:keys [as as-alias]} (apply hash-map options)]
                           :when (or (= 'use head) as (not as-alias))]
                       {:target library :pos (:pos form)})]
        (cond-> (-> info
                    (update :aliases merge (:aliases declaration))
                    (update :refers merge (:refers declaration))
                    (update ::literal-loader-sites (fnil conj #{}) (:pos form)))
          (seq (:refer-all declaration)) (update :refer-all (fnil into []) (:refer-all declaration))
          (seq requires) (update ::runtime-requires (fnil into []) requires))))))

(defn- literal-alias [info form]
  (let [[_ name target & extra] (:children form)
        alias (quoted-symbol name)
        library (quoted-symbol target)
        previous (get-in info [:aliases alias])]
    (when (and (empty? extra) (simple-symbol? alias) (simple-symbol? library)
               (or (nil? previous) (= previous library)))
      (-> info
          (assoc-in [:aliases alias] library)
          (update ::literal-loader-sites (fnil conj #{}) (:pos form))))))

(defn- refer-filter [[key-node value-node]]
  (let [key (when (= :kw (:op key-node)) (:val key-node))
        value (if (#{:kw :nil} (:op value-node))
                (:val value-node)
                (if-let [quoted (quoted-node value-node)] (node->data quoted) ::computed))
        names? (fn [value] (and (sequential? value) (every? simple-symbol? value)))]
    (when (case key
            :refer (or (nil? value) (= :all value) (names? value))
            :only (or (nil? value) (names? value))
            :exclude (or (nil? value) (and (coll? value) (every? simple-symbol? value)))
            :rename (or (nil? value) (and (map? value) (every? simple-symbol? (keys value))
                                          (every? simple-symbol? (vals value))))
            false)
      [key value])))

(defn- literal-refer [info form]
  (let [[_ target & arguments] (:children form)
        library (quoted-symbol target)
        filters (mapv refer-filter (partition 2 arguments))]
    (when (and (simple-symbol? library) (even? (count arguments)) (every? some? filters))
      (let [options (into {} filters)
            names (or (:refer options) (:only options) :all)
            info (-> info
                     (update ::literal-loader-sites (fnil conj #{}) (:pos form))
                     (update ::runtime-requires (fnil conj []) {:target library :pos (:pos form)}))]
        (if (= :all names)
          (update info :refer-all (fnil conj []) [library (select-keys options [:exclude :rename])])
          (update info :refers into (referred-bindings library options names)))))))

(defn- apply-prelude-loader [info form head]
  (case head
    import info
    (require use) (literal-load info form head)
    alias (literal-alias info form)
    refer (literal-refer info form)
    nil))

(defn- prelude-binding [info node tag]
  (case tag
    :list (when-let [token (raw-list-head node)]
            (when (= :token (n/tag token))
              (let [head (loader-head info (n/sexpr token))]
                (when (#{'import 'require 'use 'alias 'refer} head)
                  (apply-prelude-loader info (convert node (reader-options info)) head)))))
    :reader-macro (if-let [form (convert node (reader-options info))]
                    (when (= :list (:op form))
                      (apply-prelude-loader info form (loader-head info (:val (first (:children form))))))
                    info)
    nil))

(defn- prelude-bindings [info nodes]
  (loop [info info, remaining (seq nodes)]
    (if-let [node (first remaining)]
      (let [tag (n/tag node)]
        (if-let [bound (if (or (skip-tags tag) (= :uneval tag))
                         info
                         (prelude-binding info node tag))]
          (recur bound (next remaining))
          info))
      info)))

(defn- literal-import-bindings [node]
  (let [quoted (quoted-node node)
        {:keys [op val children]} (or quoted node)]
    (case op
      :sym (when (symbol? val) (import-bindings (symbol (name val))))
      (:list :vector) (when (and (seq children) (every? #(and (= :sym (:op %)) (simple-symbol? (:val %))) children)
                                 (or quoted (= :vector op) (str/includes? (name (:val (first children))) ".")))
                        (import-bindings (mapv :val children)))
      nil)))

(defn- top-level-imports [info forms]
  (let [renamed (get (:rename (:refer-clojure info)) 'import)
        refers (:refers info)
        candidate? (fn [form]
                     (when (= :list (:op form))
                       (let [head (first (:children form))]
                         (when-let [sym (when (= :sym (:op head)) (:val head))]
                           (or (= "import" (name sym)) (= renamed sym)
                               (= 'clojure.core/import (get refers sym)))))))]
    (if-not (some candidate? forms)
      (:imports info)
      (let [import-names (into (cond-> #{'import} renamed (conj renamed))
                              (keep (fn [[local sym]] (when (= 'clojure.core/import sym) local)))
                              refers)
            ;; Preserve ordinary top-level imports in files using wildcard refers.
            explicit-refers (dissoc info :refer-all)]
        (loop [remaining (seq forms), imports (:imports info), shadowed #{}]
          (if-let [{:keys [op children]} (first remaining)]
            (let [head (first children)
                  sym (when (and (= :list op) (= :sym (:op head))) (:val head))
                  label (when sym (name sym))]
              (cond
                (and (or (= "import" label) (import-names sym)) (not (shadowed sym))
                     (= 'import (loader-head explicit-refers sym)))
                (recur (next remaining) (into imports (mapcat literal-import-bindings) (next children)) shadowed)

                (#{"def" "defn" "defn-" "defonce" "defmacro" "defmulti" "declare" "defprotocol"} label)
                (let [bindings (case label
                                 "declare" (next children)
                                 "defprotocol" (keep (comp first :children) (drop 2 children))
                                 [(second children)])]
                  (recur (next remaining) imports (into shadowed (comp (map :val) (filter import-names)) bindings)))

                :else (recur (next remaining) imports shadowed)))
            imports))))))

(defn- source-nodes [file nodes]
  (let [dummy {:auto-resolve (fn [a] (if (= :current a) 'user a))}
        ns-and-prelude (loop [remaining (seq nodes)]
                         (when-let [node (first remaining)]
                           (let [head (when (= :list (n/tag node)) (raw-list-head node))]
                             (if (and head (#{'ns 'clojure.core/ns}
                                            (try (n/sexpr head) (catch Exception _ nil))))
                               remaining
                               (recur (next remaining))))))
        ns-node (first ns-and-prelude)
        info (if ns-node
               (parse-ns-form (node->data (convert ns-node dummy)))
               {:ns 'user :aliases {} :refers {} :imports {}})
        prelude (if ns-node (next ns-and-prelude) nodes)
        info (prelude-bindings info prelude)
        forms (convert-seq nodes (assoc (reader-options info) ::symbols (HashMap.)) true)]
    (cond-> (assoc info :file file :forms forms :imports (top-level-imports info forms))
      ns-node (assoc ::namespace-declaration (npos ns-node)))))

(defn- skip-source-comment! [input]
  (loop []
    (let [character (reader/next input)]
      (when (and character (not (reader/linebreak? character)))
        (recur)))))

(declare ^:private read-source-nodes)

(defn- read-collection [input close make-node checkpoints words]
  (let [row (rt/get-line-number input)
        col (rt/get-column-number input)]
    (reader/next input)
    (let [children (read-source-nodes input close checkpoints words)]
      (with-meta (make-node children)
        (syntax/position row col
                         (rt/get-line-number input) (rt/get-column-number input))))))

(defn- word-start? [c]
  ;; Leave signed numbers, escapes and dispatch forms to the full reader.
  (let [i (int c)]
    (or (<= 65 i 90) (<= 97 i 122) (= i 95))))

(def ^:private ascii-boundaries
  (boolean-array (map #(boolean (reader/whitespace-or-boundary? (char %))) (range 128))))

(defn- read-word-part [input mode]
  ;; Append the primitive char. Appending a boxed Character allocates a
  ;; temporary String for every code unit, even for short ASCII names.
  (let [buffer (StringBuilder.)]
    (loop []
      (if-let [c (rt/read-char input)]
        (let [i (int c)
              boundary? (if (< i 128) (aget ^booleans ascii-boundaries i) (reader/whitespace-or-boundary? c))]
          (if (and boundary? (not (and mode (or (identical? \' c) (identical? \: c)))))
            (if (and (= :keyword mode) (#{\@ \` \~} c))
              (reader-errors/throw-bad-char input :keyword c)
              (do (rt/unread input c) (.toString buffer)))
            (do (.append buffer (char c)) (recur))))
        (.toString buffer)))))

(defn- word-node [^objects words ^String token]
  ;; Each read owns a bounded table of unpositioned tokens. A collision
  ;; only replaces a slot, and each occurrence still gets its own range.
  (let [index (bit-and (.hashCode token) (dec (alength words)))
        node (aget words index)]
    (if (and node (.equals token (n/string node)))
      node
      (aset words index (n/token-node (reader/read-symbol token) token)))))

(defn- read-word [input words]
  (let [token (read-word-part input nil)
        node (word-node words token)]
    ;; A quote or colon continues a symbol, but starts a new form
    ;; after a literal such as true, false or nil.
    (if (and (instance? SymbolNode node) (#{\' \:} (reader/peek input)))
      (word-node words (str token (read-word-part input :suffix)))
      node)))

(defn- read-source-keyword [input]
  (reader/next input)
  (let [c (reader/peek input)
        auto? (identical? c \:)]
    (when-not c (reader/throw-reader input "unexpected EOF while reading keyword."))
    (when auto? (reader/next input))
    ;; The EDN token reader appends boxed characters. Share the symbol
    ;; scanner for ordinary names and keep tools.reader validation.
    (let [first-char (if auto? (reader/peek input) c)
          value (if (and first-char (word-start? first-char))
                  (let [token (read-word-part input :keyword)]
                    (if-let [[ns name] (reader-commons/parse-symbol token)]
                      (keyword ns name)
                      (reader-errors/throw-invalid input :keyword token)))
                  (reader/read-keyword input))]
      (n/keyword-node value auto?))))

(defn- read-source-string [input]
  ;; Retain escaped source lines for StringNode. Decoding happens in
  ;; string-node-value so malformed escapes keep their source locations.
  (reader/next input)
  (let [buffer (StringBuilder.)]
    (loop [lines [] escaped? false]
      (let [c (reader/next input)]
        (cond
          (nil? c) (reader/throw-reader input "Unexpected EOF while reading string.")
          (and (identical? c \") (not escaped?)) (n/string-node (conj lines (.toString buffer)))
          (identical? c \newline)
          (let [line (.toString buffer)]
            (.setLength buffer 0)
            (recur (conj lines line) escaped?))
          :else
          (do (.append buffer (char c))
              (recur lines (and (not escaped?) (identical? c \\)))))))))

(defn- read-source-form [input character words]
  (let [row (rt/get-line-number input)
        col (rt/get-column-number input)]
    (try
      (if-let [node (cond
                      (identical? character \:) (read-source-keyword input)
                      (identical? character \") (read-source-string input)
                      (word-start? character) (read-word input words))]
        (with-meta node
          (syntax/position row col
                           (rt/get-line-number input) (rt/get-column-number input)))
        (p/parse input))
      (catch clojure.lang.ExceptionInfo e
        (throw (located-reader-exception e row col))))))

(defn- read-source-nodes [input close ^longs checkpoints words]
  ;; Ordinary collections need no printable separators. Let rewrite-clj
  ;; consume whole reader macros, character literals and prefix forms.
  ;; Most nodes have only a few children. A transient vector eagerly
  ;; allocates two 32-slot arrays per group, including empty groups.
  (loop [forms (ArrayList. 4)]
    ;; Count across collection boundaries so one large top-level form
    ;; remains cancellable even when each nested group has few children.
    (when checkpoints
      (let [n (aget checkpoints 0)]
        (when (zero? (bit-and n 63)) (cancellation/checkpoint!))
        (aset checkpoints 0 (unchecked-inc n))))
    (let [character (reader/peek input)]
      (cond
        (nil? character) (if close (reader/throw-reader input "Unexpected EOF.") (vec forms))
        (identical? close character) (do (reader/next input) (vec forms))
        (identical? \; character) (do (skip-source-comment! input) (recur forms))
        (reader/whitespace? character) (do (reader/next input) (recur forms))
        :else
        (let [node (case character
                     \( (read-collection input \) n/list-node checkpoints words)
                     \[ (read-collection input \] n/vector-node checkpoints words)
                     \{ (read-collection input \} n/map-node checkpoints words)
                     (read-source-form input character words))]
          (when-not (skip-tags (n/tag node)) (.add forms node))
          (recur forms))))))

(defn- read-whole-forms [input]
  (loop [forms (transient []), parsed 0]
    (when (zero? (bit-and parsed 63))
      (cancellation/checkpoint!))
    (if-let [node (p/parse input)]
      (recur (if (skip-tags (n/tag node)) forms (conj! forms node)) (inc parsed))
      (persistent! forms))))

(defn- checked-source-nodes [file ^String src nodes]
  ;; Clojure reads regex literals even in a discarded branch. Inspect the
  ;; reader nodes before conditional selection, without matching any input.
  (when (.contains src "#\"")
    (let [pending (ArrayDeque.)]
      (push-source-nodes! pending nodes)
      (loop [visited 0]
        (when-let [node (.poll pending)]
          (when (and cancellation/*requested?* (zero? (bit-and visited 255)))
            (cancellation/checkpoint!))
          (cond
            (= :regex (n/tag node))
            (try
              (Pattern/compile ^String (second (n/sexpr node)))
              (catch PatternSyntaxException e
                (reader-error! (npos node) (str "Invalid regex literal: " (.getDescription e))))
              (catch StackOverflowError _ nil))
            (n/inner? node) (push-source-nodes! pending (n/children node)))
          (recur (inc visited))))))
  (source-nodes file nodes))

(defn parse-string
  "Returns {:file :ns :aliases :refers :imports :forms}."
  [file src]
  (let [nodes (try
                (read-source-nodes (reader/string-reader src) nil
                                   (when cancellation/*requested?* (long-array 1)) (object-array 256))
                (catch clojure.lang.ExceptionInfo e
                  (cancellation/rethrow-if-canceled! e)
                  ;; Preserve rewrite-clj's delimiter context on malformed input.
                  (try
                    (read-whole-forms (reader/string-reader src))
                    (catch clojure.lang.ExceptionInfo original
                      (cancellation/rethrow-if-canceled! original)
                      ;; Keep the full reader's error, borrowing the failing
                      ;; form's start only for the same unlocated failure.
                      (let [site (when (= (ex-message original) (ex-message e))
                                   (select-keys (ex-data e) [:row :col]))]
                        (throw (ex-info (ex-message original)
                                        (assoc (merge site (ex-data original)) ::reader-error true)
                                        original)))))))]
    (checked-source-nodes file src nodes)))

(defn- ends-before? [node position]
  (let [{:keys [end-row end-col]} (meta node)]
    (not (pos? (compare [end-row end-col] position)))))

(defn recover-prefix
  "Read complete top-level forms before a reader error while retaining source positions."
  [file src {:keys [row col]}]
  (when (and (pos-int? row) (pos-int? col))
    (let [input (reader/string-reader src)
          position [row col]
          nodes (loop [nodes []]
                  (when (and cancellation/*requested?* (zero? (bit-and (count nodes) 63)))
                    (cancellation/checkpoint!))
                  (let [node (try (p/parse input) (catch clojure.lang.ExceptionInfo _ nil))]
                    (if (and node (ends-before? node position))
                      (recur (conj nodes node))
                      nodes)))]
      (loop [nodes nodes]
        (when (seq nodes)
          (let [parsed (try (checked-source-nodes file src nodes)
                            (catch clojure.lang.ExceptionInfo e
                              (let [{:keys [row col] :as error} (ex-data e)]
                                (when (and (::reader-error error) (pos-int? row) (pos-int? col))
                                  (into [] (take-while #(ends-before? % [row col])) nodes)))))]
            (if (vector? parsed)
              (when (< (count parsed) (count nodes)) (recur parsed))
              parsed)))))))

(defn parse-file [file] (parse-string (str file) (slurp file)))

(defn quoted-node
  "Return the subject of a reader quote or an explicit quote form."
  [node]
  (let [[head value & extra] (:children node)]
    (case (:op node)
      :quote head
      :list (when (and (= :sym (:op head)) (= 'quote (:val head)) (empty? extra)) value)
      nil)))

(defn quoted-symbol
  "Return the literal symbol from a quote node or explicit quote form."
  [node]
  (let [subject (quoted-node node)]
    (when (= :sym (:op subject)) (:val subject))))

(def ^:private reader-fixed-parameters
  (mapv (fn [index] {:op :sym :val (symbol (str "%" index))}) (range 1 21)))

(defn reader-fn-parameters
  "Parameter nodes for a reader function within Clojure's fixed arity limit."
  [node]
  (loop [pending (list (list node)), arity 0, rest? false]
    (if-let [nodes (first pending)]
      (let [{:keys [op val children]} (first nodes)
            token (when (and (= :sym op) (simple-symbol? val)) (name val))
            index (cond
                    (= "%" token) 1
                    (and token (.startsWith ^String token "%") (re-matches #"%[1-9][0-9]*" token))
                    (or (parse-long (subs token 1)) 21)
                    :else 0)]
        (when (<= index 20)
          (let [siblings (next nodes)
                children (seq children)]
            (recur (cond-> (next pending) siblings (conj siblings) children (conj children))
                   (max arity index) (or rest? (= "%&" token))))))
      {:fixed (subvec reader-fixed-parameters 0 arity)
       :rest (when rest? {:op :sym :val '%&})})))

(def ^:private delimiters
  {:list ["(" ")"] :vector ["[" "]"] :map ["{" "}"] :set ["#{" "}"]
   :quote ["'" ""] :var ["#'" ""] :fn-lit ["#(" ")"]})

(declare unparse)

(defn- token-text [node]
  (case (:op node)
    :sym (if-let [source (::display-form node)] (unparse source) (str (:val node)))
    (:kw :num :bool) (str (:val node))
    (:str :char) (pr-str (:val node))
    :nil "nil"
    "…"))

(defn- append-form-text! [^StringBuilder out node pair]
  (.append out ^String (nth pair 0))
  (loop [children (seq (:children node))]
    (when children
      (let [child (first children)]
        (if-let [nested (delimiters (:op child))]
          (append-form-text! out child nested)
          (.append out ^String (token-text child))))
      (when-let [more (next children)]
        (.append out \space)
        (recur more))))
  (.append out ^String (nth pair 1)))

(defn unparse
  "Short source text of a node, for messages."
  [node]
  (if-let [pair (delimiters (:op node))]
    (str (append-form-text! (StringBuilder.) node pair))
    (token-text node)))

(defn node->data
  "Plain Clojure data for a node. Type signatures can retain list positions as metadata."
  ([n] (node->data n false))
  ([n positions?]
   (let [read-child #(node->data % positions?)]
     (case (:op n)
       :sym (cond-> (:val n) (seq (:meta n)) (vary-meta assoc ::source-meta true))
       (:kw :str :num :bool :char :uuid) (:val n)
       :nil nil
       :list (let [form (apply list (map read-child (:children n)))]
               (if positions? (with-meta form {:typespec/pos (:pos n)}) form))
       :vector (cond-> (mapv read-child (:children n))
                 (seq (:meta n)) (vary-meta assoc ::source-meta true))
       :map (let [kids (map read-child (:children n))]
              (if (even? (count kids)) (apply array-map kids) ::opaque))
       :set (set (map read-child (:children n)))
       :quote (list 'quote (read-child (first (:children n))))
       :var (list 'var (read-child (first (:children n))))
       :fn-lit (with-meta (list 'fn* '[%] (apply list (map read-child (:children n))))
                 (cond-> {::reader-fn true} positions? (assoc :typespec/pos (:pos n))))
       ::opaque))))

(defn valid-memfn? [node]
  (let [[_ method & params] (:children node)]
    (and (= :sym (:op method))
         (every? #(and (= :sym (:op %)) (simple-symbol? (:val %)) (not= '& (:val %))) params))))

(defn memfn-form
  "Model (memfn ^T method arg) as (fn [^T receiver arg] (. receiver (method arg))).
   The method token is also where a receiver hint belongs in the source."
  [node]
  (when (valid-memfn? node)
    (let [[_ method & params] (:children node)
          names (set (map :val params))
          target (first (remove names (iterate #(symbol (str % "_")) 'receiver)))
          receiver (assoc method :val target :synthetic true ::memfn-method (:val method))
          member (dissoc method :meta)
          call {:op :list :pos (:pos method) :synthetic true
                :children [{:op :sym :val '.} (dissoc receiver :meta)
                           {:op :list :children (into [member] params) :synthetic true}]}]
      (assoc node :children [{:op :sym :val 'clojure.core/fn}
                             {:op :vector :children (into [receiver] params) :synthetic true}
                             call]))))

(defn precision-parts [[precision option mode :as args]]
  (let [rounding? (= :rounding (:val option))]
    {:precision precision
     :rounding? rounding?
     :mode (when rounding? mode)
     :mode-args (when (and rounding? (= :list (:op mode))) (rest (:children mode)))
     :body (if rounding? (drop 3 args) (rest args))}))

(defn wrapper-expressions
  "Executable arguments of core transaction and precision macros. Flags,
   exception messages and rounding constants are syntax, not expressions."
  [head args]
  (case head
    dosync args
    sync (rest args)
    io! (if (= :str (:op (first args))) (rest args) args)
    with-precision
    (let [{:keys [precision mode-args body]} (precision-parts args)]
      (when precision (concat [precision] mode-args body)))))

(defn transaction-body [head args]
  ;; Only mark direct expressions. A closure created in a transaction can
  ;; be invoked after the transaction ends.
  (map #(assoc % ::transaction-expression true) (wrapper-expressions head args)))

(defn try-clause
  "Returns the literal catch or finally marker in a try clause."
  [node]
  (when (= :list (:op node))
    (let [head (first (:children node))]
      (when (and (= :sym (:op head)) (#{'catch 'finally} (:val head))) (:val head)))))
