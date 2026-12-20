(ns typespec.check.diagnostics
  "Match source directives, deduplicate diagnostics and assemble audit records."
  (:require [clojure.string :as str]
            [typespec.baseline :as baseline]
            [typespec.env :as env]
            [typespec.parse :as parse])
  (:import [java.util ArrayDeque]))

(def opaque-declarations
  (into '#{ns comment declare require use import in-ns defmacro defprotocol defmulti
           definterface clojure.spec.alpha/def clojure.spec.alpha/fdef}
        (concat env/potemkin-record-macros env/potemkin-protocol-macros
                env/potemkin-interface-macros env/potemkin-type-macros env/potemkin-map-type-macros)))

(def ^:private known-diagnostic-codes
  #{"TSP110-01" "TSP110-02" "TSP111-01" "TSP111-02" "TSP111-03" "TSP112-01" "TSP112-03"
    "TSP113-01" "TSP113-02" "TSP114-01" "TSP114-02" "TSP114-03" "TSP114-04" "TSP120-01" "TSP120-02"
    "TSP150-01" "TSP150-02" "TSP150-03"
    "TSP250-01" "TSP250-02" "TSP250-03"
    "TSP270-01" "TSP270-02" "TSP270-03"
    "TSP271-01" "TSP271-02" "TSP271-03" "TSP272-01" "TSP272-02" "TSP272-03"
    "TSP273-01" "TSP273-02" "TSP273-03"
    "TSP280-01" "TSP280-02" "TSP290-01"
    "TSP295-01" "TSP295-02" "TSP311-01" "TSP330-01" "TSP330-02" "TSP350-04" "TSP410-01" "TSP410-02" "TSP420-02" "TSP420-03" "TSP420-04" "TSP420-05" "TSP420-06"
    "TSP430-01" "TSP430-02" "TSP430-03" "TSP440-01" "TSP440-02" "TSP440-04"
    "TSP450-01" "TSP450-02" "TSP450-03" "TSP510-01" "TSP510-02"
    "TSP610-01" "TSP610-02"
    "TSP710-01" "TSP710-03" "TSP710-04" "TSP711-01" "TSP711-02"
    "TSP2304" "TSP2305" "TSP231-01" "TSP232-01" "TSP2322" "TSP2339" "TSP2345" "TSP2353"
    "TSP2531" "TSP2554" "TSP2578" "TSP2678" "TSP2741" "TSP2790" "TSP2791"
    "TSP7010" "TSP7020" "TSP7021" "TSP7022" "TSP7023" "TSP7025" "TSP7031" "TSP7032" "TSP721-01" "TSP722-01"
    "TSP730-01" "TSP730-02" "TSP730-03"
    "TSP8001" "TSP8002" "TSP8003" "TSP820-01" "TSP830-01" "TSP830-02" "TSP9001" "TSP9002" "TSP9003" "TSP9004" "TSP9005" "TSP9006"
    "TSP210-01" "TSP260-02"})

(defn- directive-children
  "Directive scope follows source code, not quoted data or opaque declarations.
  Keep directives on the boundary form itself, but do not inspect its contents.
  Ordinary collection expressions and function binding forms remain traversable."
  [file node]
  (when-not (or (#{:quote :var} (:op node))
                (and (= :list (:op node))
                     (let [head (env/head file node)]
                       (or (opaque-declarations head) (#{'quote 'set! 'var} head)))))
    (:children node)))

(defn- collect-ignore [acc file node directive forbidden]
  (let [args (rest (:children directive))
        broad? (and (= 1 (count args)) (= :str (:op (first args))))
        code-node (when-not broad? (first args))
        code (when (= :sym (:op code-node)) (str (:val code-node)))
        reason (if broad? (first args) (second args))
        problem (cond
                  (:missing-directive-target node) "t/ignore has no following form"
                  (not (or broad? (= 2 (count args)))) "t/ignore requires [CODE] and a nonblank string reason"
                  (or (not= :str (:op reason)) (str/blank? (:val reason))) "t/ignore requires a nonblank string reason"
                  (and (not broad?) (not (known-diagnostic-codes code))) (str "unknown t/ignore code: " (parse/unparse code-node)))
        blocked? (contains? forbidden code)
        entry {:file file :pos (:pos node) :at (:pos directive) :code code :reason (:val reason)}
        diagnostic {:severity :error :file file :pos (:pos directive)}]
    (-> (update acc :count inc)
        (cond->
          problem (update :invalid conj (assoc diagnostic :code "TSP830-01" :message problem))
          (and (not problem) blocked?)
          (update :invalid conj (assoc diagnostic :code "TSP830-02"
                                       :message (str code " cannot be suppressed with t/ignore")))
          (not (or problem blocked?)) (update :valid conj entry)))))

(defn- collect-file-ignores [initial file forbidden]
  (let [pending (ArrayDeque.)]
    (parse/push-source-nodes! pending (:forms file))
    (loop [acc initial]
      (if-let [node (.poll pending)]
        (do
          (when (:children node)
            (when-let [children (directive-children file node)]
              (parse/push-source-nodes! pending children)))
          (recur (if-let [directives (seq (:directives node))]
                   (reduce (fn [found directive]
                             (if (= 't/ignore (:val (first (:children directive))))
                               (collect-ignore found (:file file) node directive forbidden)
                               found))
                           acc directives)
                   acc)))
        acc))))

(defn collect-ignores
  "Collect once from source AST, excluding data and opaque declaration contents.
  Invalid directives never enter matching and cannot themselves be ignored."
  [files forbidden]
  (reduce #(collect-file-ignores %1 %2 forbidden) {:count 0 :valid [] :invalid []} files))

(defn inside? [pos outer]
  (let [start (juxt :row :col) end (juxt :end-row :end-col)]
    (and (every? number? (concat (start pos) (end pos) (start outer) (end outer)))
         (not (neg? (compare (start pos) (start outer))))
         (neg? (compare (start pos) (end outer)))
         (not (pos? (compare (end pos) (end outer)))))))

(defn- distinct-diagnostics [diagnostics]
  ;; Keep diagnostic identity stable when different checks of the same source
  ;; disagree about the cause of an unknown or a failed accumulator proof.
  (loop [pending (seq diagnostics), indices (transient {}), result (transient [])]
    (if-let [diagnostic (first pending)]
      (let [evidence-key (if (= #{:accumulator} (:reasons diagnostic)) :related :unknown-origin)
            evidence (get diagnostic evidence-key)
            key (if evidence (dissoc diagnostic evidence-key) diagnostic)]
        (if-some [i (get indices key)]
          (let [previous (nth result i)]
            (recur (next pending) indices
                   (if (= evidence (get previous evidence-key)) result (assoc! result i key))))
          (recur (next pending) (assoc! indices key (count result)) (conj! result diagnostic))))
      (persistent! result))))

(defn match-ignores [diagnostics ignores forbidden]
  (let [ignores-by-file (group-by :file ignores)]
    (mapv (fn [{:keys [file code pos] :as diagnostic}]
            [diagnostic (when-not (contains? forbidden code)
                          (some (fn [ignore]
                                  (when (and (or (nil? (:code ignore)) (= code (:code ignore)))
                                             (inside? pos (:pos ignore)))
                                    ignore))
                                (get ignores-by-file file)))])
          (distinct-diagnostics diagnostics))))

(defn compare-diagnostics [left right]
  (let [files (compare (:file left) (:file right))]
    (if (zero? files)
      (let [left-pos (:pos left)
            right-pos (:pos right)
            rows (compare (:row left-pos) (:row right-pos))]
        (if (zero? rows)
          (let [columns (compare (:col left-pos) (:col right-pos))]
            (if (zero? columns) (compare (:code left) (:code right)) columns))
          rows))
      files)))

(defn ignore-audit [total used matches]
  {:directives total
   :used (count used)
   :suppressed (->> matches
                    (keep (fn [[diagnostic {:keys [file at code reason] :as directive}]]
                            (when directive
                              (let [origin {:file file :pos at :code code :reason reason}]
                                {:diagnostic (assoc diagnostic :id (baseline/diagnostic-id diagnostic))
                                 :directive (assoc origin :id (baseline/diagnostic-id (assoc origin :message reason)))}))))
                    (sort-by (juxt (comp :file :diagnostic) (comp :row :pos :diagnostic)
                                   (comp :col :pos :diagnostic) (comp :code :diagnostic)))
                    vec)})

(defn trust-sites [env escape-sites valid-ignores invalid-ignores]
  (concat (for [[kind sites] escape-sites [file pos] sites]
            {:kind kind :file file :pos pos})
          (for [{:keys [file at]} valid-ignores] {:kind :ignore :file file :pos at})
          (for [{:keys [file pos]} invalid-ignores] {:kind :ignore :file file :pos pos})
          (for [[sym guard] (:guards env) :when (= :trusted (:mode guard))
                :let [{:keys [file pos]} (get-in env [:vars sym])]]
            {:kind :guard :file file :pos pos :subject (str sym)})))

(defn filter-warnings [diagnostics rules]
  (if (and (map? rules) (seq rules))
    (reduce (fn [[visible suppressed] {:keys [code severity reasons] :as diagnostic}]
              (let [rule (when (= :warning severity) (get rules (symbol code)))]
                (if (or (= :all rule)
                        (and (set? rule) (seq reasons) (every? rule reasons)))
                  [visible (inc suppressed)]
                  [(conj visible diagnostic) suppressed])))
            [[] 0] diagnostics)
    [diagnostics 0]))
