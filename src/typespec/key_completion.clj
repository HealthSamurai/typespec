(ns typespec.key-completion
  "Field edits for map lookups and destructuring, using the observed receiver."
  (:require [clojure.string :as str]
            [rewrite-clj.reader :as reader]
            [typespec.edits :as edits]
            [typespec.destructuring :as destructuring]
            [typespec.check :as check]
            [typespec.types :as t]))

(defn- token-char? [ch]
  (or (= ch \:) (= ch \') (not (reader/whitespace-or-boundary? ch))))

(defn- possible-selector? [^String text start]
  ;; Avoid parsing the buffer for ordinary symbol completion requests.
  ;; The syntax tree and the checker confirm the actual binding context.
  (let [open (.lastIndexOf text "[" (dec start))]
    (and (pos? open) (> open (.lastIndexOf text "]" (dec start)))
         (some (fn [^String directive]
                 (let [k (.lastIndexOf text directive open)]
                   (and (pos? k) (#{\: \/} (.charAt text (dec k)))
                        (re-matches #"!?[\s,]*(?:;[^\n]*\n[\s,]*)*"
                                    (subs text (+ k (.length directive)) open)))))
               ["keys" "strs" "syms"]))))

(defn- string-span [^String text line-start at]
  ;; Only replace the contents of a closed, single-line string. The
  ;; parsed placeholder must still be a string at the opening quote.
  (loop [i (long line-start) open nil]
    (when (and (< i (.length text)) (or open (< i at)))
      (let [ch (.charAt text i)]
        (cond
          (#{\newline \return} ch) nil
          (and (not open) (= \; ch)) nil
          (= \\ ch) (when (and (< (inc i) (.length text))
                                (not (#{\newline \return} (.charAt text (inc i)))))
                       (recur (+ i 2) open))
          (not= \" ch) (recur (inc i) open)
          (not open) (recur (inc i) i)
          (< i at) (recur (inc i) nil)
          :else [(inc open) i])))))

(defn query
  "Replace a partial keyword, string or selector with a readable token.
  The edit range includes a suffix after the cursor in the original text."
  [^String text row col]
  (when-let [at (edits/source-offset text row col)]
    (let [[left right] (string-span text (- at (dec col)) at)
          start (or left (loop [i at]
                           (if (and (pos? i) (token-char? (.charAt text (dec i)))) (recur (dec i)) i)))
          keyword? (and (not left) (< start at) (= \: (.charAt text start)))]
      (when (or left keyword? (possible-selector? text start))
        (let [end (or right (loop [i at]
                              (if (and (< i (.length text)) (token-char? (.charAt text i))) (recur (inc i)) i)))
              column (- col (- at start))
              position (fn [c] {:line (dec row) :character (dec c)})]
          (cond-> {:text (str (subs text 0 start) (if keyword? ":typespec-completion" "typespec-completion") (subs text end))
                   :prefix (subs text start at)
                   :range {:start (position column) :end (position (+ col (- end at)))}
                   :row row :col column}
            left (assoc :key-kind :string :col (dec column))))))))

(defn- selector-context [pattern selectors marker]
  (when (and (= :map (:op pattern)) (= :vector (:op selectors)))
    (let [pairs (partition 2 (:children pattern))
          directive (some (fn [[k v]] (when (and (identical? v selectors) (= :kw (:op k))) (:val k))) pairs)
          kind (case (some-> directive name)
                 ("keys" "keys!") :keyword
                 ("strs" "strs!") (when-not (namespace directive) :string)
                 ("syms" "syms!") :symbol
                 nil)]
      (when kind
        (let [entries (destructuring/alpha-bindings pattern)
              extras (for [[k v] pairs :when (#{:as :missing :all :select :excess} (:val k))] v)
              bindings (keep #(when-not (identical? marker (:at %)) (:binding %)) entries)]
          ;; Selectors after & do not introduce local names.
          (when (some #(and (identical? marker (:at %)) (:binding %)) entries)
            {:pattern (:pos pattern) :scope (namespace directive) :key-kind kind
             :bound (into #{} (keep #(when (= :sym (:op %)) (name (:val %)))) (concat extras bindings))}))))))

(defn context [forms {:keys [row col] :as query}]
  (loop [nodes forms, parent nil, outer nil]
    (when-let [node (some #(when (check/position-covers? (:pos %) row col) %) nodes)]
      (case (:op node)
        :str (when (and (= :string (:key-kind query)) (= "typespec-completion" (:val node))
                        (= col (:col (:pos node)))) query)
        :kw (when (= :typespec-completion (:val node)) query)
        :sym (when (= 'typespec-completion (:val node))
               (when-let [selector (selector-context outer parent node)]
                 (merge query selector)))
        (:list :vector :map :set :fn-lit) (recur (:children node) node parent)
        nil))))

(defn- symbol-part? [s]
  (re-matches #"(?![+-]?\d)[\p{L}_?!*+.$%<>=-][\p{L}\p{N}_?!*+.$%<>='-]*" s))

(defn- selector-spelling [{:keys [scope bound]} key]
  (let [local (name key)
        ns-part (when-not (string? key) (namespace key))]
    (when (and (or (nil? scope) (= scope ns-part))
               (not (contains? bound local))
               (not (#{"nil" "true" "false" "."} local))
               (symbol-part? local)
               (or scope (nil? ns-part) (symbol-part? ns-part)))
      (if (and ns-part (not scope)) (str ns-part "/" local) local))))

(defn- spelling [{:keys [ns aliases]} prefix key]
  (when (keyword? key)
    (if (str/starts-with? prefix "::")
      (when-let [scope (namespace key)]
        (if (= scope (str ns))
          (str "::" (name key))
          (some (fn [[alias target]]
                  (when (= scope (str target))
                    (let [label (str "::" alias "/" (name key))]
                      (when (str/starts-with? label prefix) label))))
                (sort-by (comp str first) aliases))))
      (str key))))

(defn prepare
  "Keep only field names and display strings. The spelling, prefix filter and
  replacement range depend on the current token and are applied per request."
  [env current-ns members & [key-kind]]
  (let [accept? (case key-kind :string string? :symbol symbol? keyword?)
        fields (keep (fn [member]
                       (when (= :map (:t member)) (merge (:opt member) (:req member))))
                     members)]
    (binding [t/*cur-ns* current-ns]
      (into []
            (keep (fn [key]
                    (when (accept? key)
                      (let [values (remove #(= :never (:t %)) (keep #(get % key) fields))
                            required? (every? #(contains? (:req %) key) members)]
                        (when (seq values)
                          [key (str (if required? "required" "optional") " · "
                                    (t/show (t/resolve-t env (apply t/union values))))])))))
            (distinct (mapcat keys fields))))))

(defn- string-spelling [key]
  (when (and (string? key) (seq key))
    (let [literal (pr-str key)]
      (subs literal 1 (dec (count literal))))))

(defn items [source fields {:keys [prefix range pattern key-kind] :as query}]
  (->> fields
       (keep (fn [[key detail]]
               (when-let [label (cond
                                  pattern (selector-spelling query key)
                                  (= :string key-kind) (string-spelling key)
                                  :else (spelling source prefix key))]
                 (when (and (str/starts-with? label prefix)
                            (or (= :string key-kind) (every? token-char? label)))
                   {:label label :kind 5 :detail detail
                    :textEdit {:range range :newText label}}))))
       (sort-by :label)
       vec))
