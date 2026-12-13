(ns typespec.comparison
  "Facts about adjacent numeric comparisons, in evaluation order.")

(def operators {'< < '<= <= '> > '>= >= '== ==})

;; Mixed ratio/decimal comparisons may require non-terminating division.
(defn- simple-number? [x]
  (or (int? x) (double? x)))

(defn analyze
  "Return the number of operands that may be compared and an optional constant
   result. Each input may supply fixed integer bounds and/or a numeric literal."
  [op inputs]
  (let [descending? (#{'> '>=} op)
        equality? (= '== op)
        gap (if (#{'< '>} op) 1 0)
        bounds (fn [{[lo hi :as interval] :bounds}]
                 (if (and interval descending?) [(-' hi) (-' lo)] interval))
        compare-pair (operators op)]
    ;; Feasible bounds describe the last operand if the prefix succeeded.
    ;; A gap in our knowledge breaks propagation but later pairs can still fail.
    (loop [previous (first inputs), feasible (bounds previous), more (next inputs)
           checked 1, certain? true]
      (if-let [current (first more)]
        (let [[a b] feasible
              [c d :as interval] (bounds current)
              bounded? (and feasible interval)
              [lo hi :as reachable] (if bounded?
                                      [(max (+' a gap) c) (if equality? (min b d) d)]
                                      interval)
              pair (cond
                     bounded? (cond (> lo hi) false
                                    equality? (when (= a b c d) true)
                                    (<= (+' b gap) c) true)
                     (and (simple-number? (:literal previous)) (simple-number? (:literal current)))
                     (compare-pair (:literal previous) (:literal current)))]
          (if (false? pair)
            {:checked (inc checked) :result false}
            (recur current reachable (next more) (inc checked) (and certain? (true? pair)))))
        {:checked checked :result (when certain? true)}))))
