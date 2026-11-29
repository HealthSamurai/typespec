(ns typespec.length
  "Length intervals for immutable collections and strings. A nil upper bound is unbounded.")

(defn bounds [ty]
  (if-let [items (:items ty)]
    [(count items) (count items)]
    [(get ty :min-count 0) (:max-count ty)]))

(defn intersect
  "Intersect a nonempty sequence of inclusive size intervals."
  [ranges]
  [(apply max (map first ranges))
   (when-let [uppers (seq (keep second ranges))]
     (apply min uppers))])

(defn constrained? [ty]
  (or (contains? ty :min-count) (contains? ty :max-count)))

(defn with-bounds [ty lower upper]
  (cond-> (dissoc ty :min-count :max-count)
    (pos? lower) (assoc :min-count lower)
    (some? upper) (assoc :max-count upper)))

(defn subset? [source target]
  (let [[lo hi] (bounds source)
        [minimum maximum] (bounds target)]
    (and (>= lo minimum)
         (or (nil? maximum) (and (some? hi) (<= hi maximum))))))

(defn repeated-item?
  "True when two known positions fail Clojure's distinct? predicate."
  [source target]
  (when (and (:distinct? target) (next (:items source)))
    (let [known (filter (fn [{:keys [t val platform]}]
                          (and (#{:lit :nil} t) (not platform)
                               (not (and (number? val) (Double/isNaN (double val))))))
                        (:items source))]
      (and (next known) (not (apply distinct? (map :val known)))))))

(defn position [ty index]
  (let [[lower upper] (bounds ty)]
    (cond
      (or (neg? index) (and upper (>= index upper))) :absent
      (< index lower) :present
      :else :possible)))

(defn describe [ty]
  (let [[lower upper] (bounds ty)]
    (cond (= lower upper) (str lower)
          (nil? upper) (str "at least " lower)
          (zero? lower) (str "at most " upper)
          :else (str lower " to " upper))))
