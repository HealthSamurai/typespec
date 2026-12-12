(ns typespec.signature-help
  "Call-site selection and LSP signature labels for editor queries."
  (:require [clojure.string :as str]
            [typespec.cancellation :as cancellation]
            [typespec.check :as check]
            [typespec.types :as t]))

(defn close-open-forms
  "Try a single delimiter suffix for an unfinished buffer. The regular
  reader must accept the resulting source before it is used for a query."
  [^String text]
  (loop [i 0 closing () state :code]
    (when (zero? (bit-and i 4095)) (cancellation/checkpoint!))
    (cond
      (> (count closing) 64) nil
      (>= i (.length text))
      (when (and (= i (.length text)) (= state :code) (seq closing))
        (apply str text closing))
      :else
      (let [ch (.charAt text i)]
        (cond
          (= state :comment) (recur (inc i) closing (if (#{\newline \return} ch) :code :comment))
          ;; A character literal and an escaped string character both hide
          ;; the next character from delimiter matching.
          (= ch \\) (recur (+ i 2) closing state)
          (= ch \") (recur (inc i) closing (if (= state :string) :code :string))
          (= state :string) (recur (inc i) closing state)
          (or (= ch \;) (and (= ch \#) (.startsWith text "#!" i))) (recur (inc i) closing :comment)
          :else (case ch
                  \( (recur (inc i) (conj closing \)) state)
                  \[ (recur (inc i) (conj closing \]) state)
                  \{ (recur (inc i) (conj closing \}) state)
                  (\) \] \}) (when (= ch (first closing)) (recur (inc i) (rest closing) state))
                  (recur (inc i) closing state)))))))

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

(defn prepare
  "Keep only display strings and arity information for a single call head.
  A callable type can otherwise retain a deferred analysis or its environment."
  [{:keys [name type ns pos thread-slot overload]}]
  (let [arities (:arities (if (= :all (:t type)) (:body type) type))]
    (when (seq arities)
      (binding [t/*cur-ns* ns]
        {:name (str name) :pos pos :thread-slot thread-slot :overload overload
         :arities (mapv (fn [{:keys [params rest rest-min kwargs ret]}]
                          {:params (mapv t/show params) :rest (some-> (or rest kwargs) t/show)
                           :rest-min (or rest-min 0) :ret (t/show ret)})
                        arities)}))))

(defn- signature [name arity argument offsets?]
  (let [{:keys [params rest rest-min ret]} arity
        fixed (into params (repeat rest-min rest))
        labels (cond-> fixed rest (conj (str "& " rest)))
        prefix (str name " [")
        starts (reductions + (count prefix) (map #(inc (count %)) labels))
        active (when (seq labels) (min argument (dec (count labels))))]
    (cond-> {:label (str prefix (str/join " " labels) (when (seq labels) " ") ":-> " ret "]")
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

(defn report [{:keys [argument argc]} {:keys [name arities thread-slot overload]} offsets?]
  (when (seq arities)
    (let [size (+ (max argc (inc argument)) (if thread-slot 1 0))
          argument (if (= thread-slot :first) (inc argument) argument)
          rank #(arity-rank (nth arities %) size)
          default (first (sort-by rank (range (count arities))))
          [checked-size preferred] overload
          ;; Completing another argument can move the cursor to a new arity.
          active (if (and (= size checked-size) (= (rank preferred) (rank default)))
                   preferred default)
          signatures (mapv #(signature name % argument offsets?) arities)
          parameter (:activeParameter (nth signatures active))]
      (cond-> {:signatures signatures :activeSignature active}
        parameter (assoc :activeParameter parameter)))))
