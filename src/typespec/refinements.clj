(ns typespec.refinements
  "Branch evidence for stable binding identities and their projected fields.")

(defn remember [ctx subject path fact]
  (let [key [subject path]
        facts (::facts ctx)]
    (if (and subject (or (contains? facts key) (< (count facts) 64)))
      (update-in ctx [::facts key]
                 (fn [prior] (vec (take-last 8 (distinct (conj (or prior []) fact))))))
      ctx)))

(defn join [ctx branches]
  (if-let [base (::facts (first branches))]
    (let [alternatives (map ::facts (rest branches))
          common (into {}
                       (keep (fn [[key facts]]
                               (let [history (filterv (fn [fact]
                                                        (every? #(some #{fact} (get % key)) alternatives))
                                                      facts)]
                                 (when (seq history) [key history]))))
                       base)]
      (assoc ctx ::facts common))
    (dissoc ctx ::facts)))

(defn evidence [ctx subject]
  (when subject
    (->> (::facts ctx)
         (mapcat (fn [[[id path] facts]]
                   (when (= id subject) (map #(assoc % :path path) facts))))
         (sort-by (juxt :file (comp :row :pos) (comp :col :pos) (comp pr-str :path) :branch))
         (take-last 8)
         vec
         not-empty)))
