(ns typespec.destructuring
  "Source binding syntax for the supported Clojure dialects."
  (:require [clojure.string :as str]
            [typespec.parse :as parse]))

(defn dialect [version]
  (cond
    (= "1.13.0-alpha11" version) :alpha11
    (and (string? version) (re-matches #"1\.12(?:\.\d+)?" version)) :clj12))

(defn- local? [node]
  (and (= :sym (:op node)) (simple-symbol? (:val node)) (not= '& (:val node))))

(defn- ampersand? [node]
  (and (= :sym (:op node)) (= '& (:val node))))

(defn- as-marker? [node]
  (and (= :kw (:op node)) (= :as (:val node))))

(defn vector-syntax-problem [pattern params?]
  (let [items (:children pattern)
        marker? #(or (ampersand? %) (as-marker? %))
        [_ [marker binding & tail]] (split-with (complement marker?) items)
        [alias & extra] (if (ampersand? marker) tail (cons marker (cons binding tail)))]
    (cond
      (and (ampersand? marker) (or (nil? binding) (marker? binding)))
      [marker "& must be followed by a binding"]

      (and (ampersand? marker) (seq tail) (not (as-marker? alias)))
      [alias "only :as may follow a rest binding"]

      (and (as-marker? alias) params?) [alias ":as belongs inside a destructured parameter"]

      (and (as-marker? alias) (not (and (= 1 (count extra)) (local? (first extra)))))
      [alias ":as must be followed by one local symbol at the end of the binding"])))

(defn- selector-node? [kind qualified? node]
  (let [value (:val node)
        op (:op node)]
    (case kind
      ("keys" "keys!") (if qualified? (and (= :sym op) (simple-symbol? value)) (#{:kw :sym} op))
      ("syms" "syms!") (and (= :sym op) (or (not qualified?) (simple-symbol? value)))
      ("strs" "strs!") (and (= :sym op) (simple-symbol? value))
      false)))

(defn- directive-list-problem [version directive selectors]
  (let [kind (name (:val directive))
        qualified? (boolean (namespace (:val directive)))
        [names [_ & entries]] (if (= :alpha11 version)
                                (split-with (complement ampersand?) (:children selectors))
                                [(:children selectors)])]
    (cond
      (not= :vector (:op selectors)) [selectors "a binding directive expects a vector"]
      (some #(not (selector-node? kind qualified? %)) names) [selectors "invalid binding name in directive"]
      (some ampersand? entries) [selectors "a binding directive permits one & marker"]
      (some #(= :sym (:op %)) entries) [selectors "entries after & select keys without binding local symbols"])))

(defn- map-entry-problem [version [key value]]
  (let [keyword? (= :kw (:op key))
        key-name (when keyword? (name (:val key)))
        unqualified? (and keyword? (not (namespace (:val key))))
        alpha? (or (#{"keys!" "strs!" "syms!"} key-name)
                   (and unqualified? (#{"select" "all" "excess" "missing" "req!"} key-name)))]
    (cond
      (nil? value) [key "map destructuring expects pairs of bindings and selectors"]
      (and alpha? (= :clj12 version)) [key (str (:val key) " requires Clojure 1.13.0-alpha11")]
      (or (#{"keys" "keys!" "syms" "syms!"} key-name) (and unqualified? (#{"strs" "strs!"} key-name)))
      (directive-list-problem version key value)
      (and unqualified? (#{"as" "select" "all" "excess" "missing"} key-name))
      (when-not (local? value) [value (str (:val key) " expects one local symbol")])
      (and unqualified? (= "or" key-name))
      (when-not (and (= :map (:op value))
                     (or (= :alpha11 version) (every? local? (take-nth 2 (:children value)))))
        [value ":or expects a map of default values"])
      (and unqualified? (= "req!" key-name))
      (when-not (= :map (:op value)) [value ":req! expects a map of required binding pairs"])
      keyword? [key (str "unknown map binding directive " (:val key))]
      (not (or (local? key) (#{:map :vector :opaque} (:op key)))) [key "invalid map binding"])))

(defn syntax-problem
  "Return the first local syntax problem. Nested patterns are checked when bound."
  [version pattern]
  (case (:op pattern)
    :sym (when-not (local? pattern) [pattern "expected an unqualified local symbol"])
    :vector (vector-syntax-problem pattern false)
    :map (some (partial map-entry-problem version) (partition-all 2 (:children pattern)))
    :opaque nil
    [pattern "expected a local symbol, map binding, or vector binding"]))

(defn literal-selector [node]
  (when (and (empty? (:directives node)) (empty? (:meta node)))
    (case (:op node)
      (:kw :str :bool :nil :num :char) [(:val node)]
      (:quote :list) (some-> (parse/quoted-symbol node) vector)
      nil)))

(defn- alpha-directive [node selectors]
  (let [key (:val node)
        kind (name key)
        required? (str/ends-with? kind "!")
        [bindings [_ & only]] (split-with (complement ampersand?) (:children selectors))
        entry (fn [binding at literal]
                {:binding binding :at at :selector at :literal literal :required? required?})
        literal (fn [sym]
                  (cond (str/starts-with? kind "keys") (keyword (or (namespace sym) (namespace key)) (name sym))
                        (str/starts-with? kind "syms") (symbol (or (namespace sym) (namespace key)) (name sym))
                        :else (str sym)))]
    (concat (for [{:keys [op val] :as binding} bindings :when (#{:sym :kw} op)]
              (entry (assoc binding :op :sym :val (symbol (name val))) binding [(literal val)]))
            (map (fn [selector]
                   (entry nil selector
                          (if (and (str/starts-with? kind "keys") (= :kw (:op selector)))
                            [(literal (:val selector))]
                            (literal-selector selector))))
                 only))))

(defn alpha-bindings
  "Describe local bindings and selectors in a Clojure 1.13.0-alpha11 map pattern."
  [pattern]
  (let [pairs (partition 2 (:children pattern))
        data-keys (mapv (comp parse/node->data first) pairs)
        ordered (if (some #{::parse/opaque} data-keys) pairs (vals (zipmap data-keys pairs)))
        explicit (fn [binding selector required?]
                   {:binding binding :at selector :selector selector :literal (literal-selector selector) :required? required?})]
    (into []
          (mapcat (fn [[left right]]
                    (if (= :kw (:op left))
                      (let [key (:val left)]
                        (cond
                          (= :req! key) (map (fn [[binding selector]] (explicit binding selector true))
                                             (reverse (partition 2 (:children right))))
                          (#{"keys" "keys!" "syms" "syms!" "strs" "strs!"} (name key)) (alpha-directive left right)
                          :else []))
                      [(explicit left right false)])))
          ordered)))
