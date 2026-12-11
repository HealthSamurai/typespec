(ns typespec.cancellation
  "Cooperative checkpoints for editor requests.")

(def ^:dynamic *requested?* nil)

(defn checkpoint! []
  (when (and *requested?* (*requested?*))
    (throw (ex-info "request canceled" {::canceled true}))))

(defn rethrow-if-canceled! [exception]
  (when (::canceled (ex-data exception))
    (throw exception)))
