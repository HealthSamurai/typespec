(ns typespec.position
  "Compact immutable reader coordinates. Only edits and traversal need a
  regular persistent map. Individual lookups need no backing array."
  (:import [clojure.lang ArityException IFn IHashEq ILookup IObj IPersistentMap MapEquivalence]
           [java.util Map]))

(defn- fields [row col end-row end-col]
  {:row row :col col :end-row end-row :end-col end-col})

(defmacro ^:private deftype-callable-map [name fields & methods]
  ;; deftype has no AFn base class. Supply IFn's remaining overloads so
  ;; invalid invocations throw ArityException instead of AbstractMethodError.
  `(deftype ~name ~fields
     IFn
     (invoke [p# k#] (.valAt ^ILookup p# k#))
     (invoke [p# k# fallback#] (.valAt ^ILookup p# k# fallback#))
     ~@(for [n (cons 0 (range 3 22))]
         `(invoke ~(vec (repeat (inc n) '_))
            (throw (ArityException. ~n ~(str name)))))
     (call [_#] (throw (ArityException. 0 ~(str name))))
     (run [_#] (throw (ArityException. 0 ~(str name))))
     ~@methods))

(deftype-callable-map Position [row col end-row end-col]
  ILookup
  (valAt [p k] (.valAt p k nil))
  (valAt [_ k fallback]
    (cond (identical? :row k) row
          (identical? :col k) col
          (identical? :end-row k) end-row
          (identical? :end-col k) end-col
          :else fallback))
  IPersistentMap
  (count [_] 4)
  (assoc [_ k v] (assoc (fields row col end-row end-col) k v))
  (assocEx [_ k v] (.assocEx ^IPersistentMap (fields row col end-row end-col) k v))
  (without [_ k] (dissoc (fields row col end-row end-col) k))
  (entryAt [_ k] (find (fields row col end-row end-col) k))
  (empty [_] {})
  (cons [_ item] (conj (fields row col end-row end-col) item))
  (seq [_] (seq (fields row col end-row end-col)))
  (equiv [p x] (or (identical? p x) (= (fields row col end-row end-col) x)))
  (iterator [_] (.iterator ^Iterable (fields row col end-row end-col)))
  MapEquivalence
  Map
  (size [_] 4)
  (isEmpty [_] false)
  (containsKey [p k] (not (identical? p (.valAt p k p))))
  (containsValue [_ v] (.containsValue ^Map (fields row col end-row end-col) v))
  (get [p k] (.valAt p k))
  (keySet [_] (.keySet ^Map (fields row col end-row end-col)))
  (values [_] (.values ^Map (fields row col end-row end-col)))
  (entrySet [_] (.entrySet ^Map (fields row col end-row end-col)))
  (put [_ _ _] (throw (UnsupportedOperationException.)))
  (putAll [_ _] (throw (UnsupportedOperationException.)))
  (remove [_ _] (throw (UnsupportedOperationException.)))
  (clear [_] (throw (UnsupportedOperationException.)))
  (applyTo [_ args] (apply (fields row col end-row end-col) args))
  IObj
  (meta [_] nil)
  (withMeta [_ m] (with-meta (fields row col end-row end-col) m))
  IHashEq
  (hasheq [_] (hash (fields row col end-row end-col)))
  java.io.Serializable
  Object
  (equals [p x] (or (identical? p x) (.equals (fields row col end-row end-col) x)))
  (hashCode [_] (.hashCode (fields row col end-row end-col)))
  (toString [_] (.toString (fields row col end-row end-col))))
