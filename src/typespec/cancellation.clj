(ns typespec.cancellation
  "Cooperative checkpoints for editor requests.")

(def ^:dynamic *requested?* nil)

(defn checkpoint! []
  (when (and *requested?* (*requested?*))
    (throw (ex-info "request canceled" {::canceled true}))))
