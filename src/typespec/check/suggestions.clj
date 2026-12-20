(ns typespec.check.suggestions
  "Find close names for misspelled keys, vars and methods."
  (:require [clojure.string :as str]))

(defn- bounded-edit-distance [^String a ^String b limit]
  (let [height (.length a)
        width (.length b)
        outside (int (inc limit))
        previous (int-array (inc width))
        current (int-array (inc width))]
    (dotimes [column (inc (min width outside))]
      (aset previous column (int column)))
    (loop [row 1, ^ints previous previous, ^ints current current]
      (if (> row height)
        (aget previous width)
        (let [start (max 1 (- row limit))
              end (min width (+ row limit))
              ch (.charAt a (dec row))]
          ;; A path within the limit cannot leave this band. The two sentinels
          ;; keep entries from older rows out of the three-way minimum.
          (aset current (dec start) (int (min row outside)))
          (when (< end width) (aset current (inc end) outside))
          (loop [column start]
            (when (<= column end)
              (aset current column
                    (int (min (inc (aget current (dec column))) (inc (aget previous column))
                              (+ (aget previous (dec column))
                                 (if (= ch (.charAt b (dec column))) 0 1)))))
              (recur (inc column))))
          (recur (inc row) current previous))))))

(defn- named-value? [value]
  (or (string? value) (instance? clojure.lang.Named value)))

(defn- normalize-name [value]
  (str/replace (str/lower-case value) #"[-_]" ""))

(defn- suggestion-distance [^String text normalized candidate]
  (let [candidate-text (str candidate)]
    (cond
      (= text candidate-text) nil
      (= normalized (normalize-name candidate-text)) 0
      :else (let [limit (max 1 (min 2 (quot (count (if (string? candidate) candidate (name candidate))) 2)))]
              (when (<= (abs (- (.length text) (.length candidate-text))) limit)
                (let [distance (bounded-edit-distance text candidate-text limit)]
                  (when (<= distance limit) distance)))))))

(defn similar [x candidates]
  (when (named-value? x)
    (let [text (str x)
          normalized (normalize-name text)]
      (second
       (reduce (fn [[best-distance :as best] candidate]
                 (if-some [distance (when (named-value? candidate)
                                      (suggestion-distance text normalized candidate))]
                   (cond
                     (zero? distance) (reduced [distance candidate])
                     (< distance best-distance) [distance candidate]
                     :else best)
                   best))
               [3 nil] candidates)))))

(defn hint-suffix [x candidates]
  (if-let [c (similar x candidates)] (str ". Did you mean " c "?") ""))
