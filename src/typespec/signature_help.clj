(ns typespec.signature-help
  "Call-site selection and LSP signature labels for editor queries."
  (:require [clojure.string :as str]
            [typespec.check :as check]
            [typespec.types :as t]))

(defn- end-position [{:keys [end-row end-col]}]
  [end-row end-col])

(defn call-site
  "Find the innermost list at the cursor. Stay on the previous parameter
  until a separator is typed, even when the cursor is just after its token."
  [forms row col]
  (let [cursor [row col]
        covers? #(check/position-covers? (:pos %) row col)]
    (loop [nodes forms site nil]
      (if-let [{:keys [op children]} (some #(when (covers? %) %) nodes)]
        (case op
          :list
          (let [[head & args] children
                index (count (take-while #(neg? (compare (end-position (:pos %)) cursor)) args))]
            (recur children
                   (when (and (= :sym (:op head))
                              (not (pos? (compare (end-position (:pos head)) cursor))))
                     {:head (:pos head) :argument index :argc (count args)})))
          (:vector :map :set :fn-lit) (recur children site)
          site)
        site))))

(defn- signature [name arity argument offsets?]
  (let [{:keys [params rest rest-min kwargs ret]} arity
        fixed (into (mapv t/show params) (repeat (or rest-min 0) (some-> rest t/show)))
        labels (cond-> fixed (or rest kwargs) (conj (str "& " (t/show (or rest kwargs)))))
        prefix (str name " [")
        starts (reductions + (count prefix) (map #(inc (count %)) labels))
        active (when (seq labels) (min argument (dec (count labels))))]
    (cond-> {:label (str prefix (str/join " " labels) (when (seq labels) " ") ":-> " (t/show ret) "]")
             :parameters (mapv (fn [label start]
                                 {:label (if offsets? [start (+ start (count label))] label)})
                               labels starts)}
      active (assoc :activeParameter active))))

(defn- arity-rank [arity argc]
  (let [variadic? (or (:rest arity) (:kwargs arity))
        minimum (t/arity-minimum arity)]
    (cond
      (and (= argc minimum) (not variadic?)) [0]
      (t/arity-fits? arity argc) [1]
      (> minimum argc) [2 minimum]
      :else [3 (- minimum)])))

(defn report [{:keys [argument argc]} {:keys [name type ns thread-slot]} offsets?]
  (let [arities (:arities (if (= :all (:t type)) (:body type) type))
        size (+ (max argc (inc argument)) (if thread-slot 1 0))
        argument (if (= thread-slot :first) (inc argument) argument)]
    (when (seq arities)
      (binding [t/*cur-ns* ns]
        (let [active (first (sort-by #(arity-rank (nth arities %) size) (range (count arities))))
              signatures (mapv #(signature name % argument offsets?) arities)
              parameter (:activeParameter (nth signatures active))]
          (cond-> {:signatures signatures :activeSignature active}
            parameter (assoc :activeParameter parameter)))))))
