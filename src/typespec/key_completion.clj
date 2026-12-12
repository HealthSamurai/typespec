(ns typespec.key-completion
  "Keyword edits for map lookups, using the receiver observed by the checker."
  (:require [clojure.string :as str]
            [rewrite-clj.reader :as reader]
            [typespec.edits :as edits]
            [typespec.check :as check]
            [typespec.types :as t]))

(defn- token-char? [ch]
  (or (= ch \:) (= ch \') (not (reader/whitespace-or-boundary? ch))))

(defn query
  "Temporarily replace a partial keyword with a readable key. The range
  remains in the original document, including a suffix after the cursor."
  [^String text row col]
  (when-let [at (edits/source-offset text row col)]
    (let [start (loop [i at]
                  (if (and (pos? i) (token-char? (.charAt text (dec i)))) (recur (dec i)) i))]
      (when (and (< start at) (= \: (.charAt text start)))
        (let [end (loop [i at]
                    (if (and (< i (.length text)) (token-char? (.charAt text i))) (recur (inc i)) i))
              column (- col (- at start))
              position (fn [c] {:line (dec row) :character (dec c)})]
          {:text (str (subs text 0 start) ":typespec-completion" (subs text end))
           :prefix (subs text start at)
           :range {:start (position column) :end (position (+ col (- end at)))}
           :row row :col column})))))

(defn at-keyword? [forms row col]
  (loop [nodes forms]
    (when-let [node (some #(when (check/position-covers? (:pos %) row col) %) nodes)]
      (case (:op node)
        :kw (= :typespec-completion (:val node))
        (:list :vector :map :set :fn-lit) (recur (:children node))
        false))))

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
  [env current-ns members]
  (let [fields (keep (fn [member]
                       (when (= :map (:t member)) (merge (:opt member) (:req member))))
                     members)]
    (binding [t/*cur-ns* current-ns]
      (into []
            (keep (fn [key]
                    (when (keyword? key)
                      (let [values (remove #(= :never (:t %)) (keep #(get % key) fields))
                            required? (every? #(contains? (:req %) key) members)]
                        (when (seq values)
                          [key (str (if required? "required" "optional") " · "
                                    (t/show (t/resolve-t env (apply t/union values))))])))))
            (distinct (mapcat keys fields))))))

(defn items [source fields {:keys [prefix range]}]
  (->> fields
       (keep (fn [[key detail]]
               (when-let [label (spelling source prefix key)]
                 (when (and (str/starts-with? label prefix) (every? token-char? label))
                   {:label label :kind 5 :detail detail
                    :textEdit {:range range :newText label}}))))
       (sort-by :label)
       vec))
