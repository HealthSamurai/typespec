(ns typespec.syntax
  "Compact immutable reader nodes. Only edits and traversal need a
  regular persistent map. Individual lookups need no backing array."
  (:import [clojure.lang ArityException IEditableCollection IFn IKVReduce IHashEq ILookup IObj IPersistentMap MapEquivalence]
           [java.util Map]))

(definterface Materialize
  (^clojure.lang.IPersistentMap asMap []))

(defmacro ^:private def-fixed-map [type-name fields & [layout]]
  ;; Keep the small, frequent AST shapes field-backed. Preserve the literal's
  ;; key order for EDN and return a plain map on any change of shape.
  (let [entries (or layout (into (array-map) (map (juxt keyword identity)) fields))
        key-sym (gensym "key")]
    `(deftype ~type-name ~fields
       Materialize
       (asMap [_#] ~entries)
       ILookup
       (valAt [p# k#] (.valAt p# k# nil))
       (valAt [_# ~key-sym default#]
         (cond ~@(mapcat (fn [[k field]] [`(identical? ~k ~key-sym) field]) entries)
               :else default#))
       IPersistentMap
       (count [_#] ~(count entries))
       (assoc [p# k# v#] (assoc (.asMap p#) k# v#))
       (assocEx [p# k# v#] (.assocEx (.asMap p#) k# v#))
       (without [p# k#] (dissoc (.asMap p#) k#))
       (entryAt [p# k#] (find (.asMap p#) k#))
       (empty [_#] {})
       (cons [p# item#] (conj (.asMap p#) item#))
       (seq [p#] (seq (.asMap p#)))
       (equiv [p# x#] (or (identical? p# x#) (= (.asMap p#) x#)))
       (iterator [p#] (.iterator (.asMap p#)))
       IEditableCollection
       (asTransient [p#] (transient (.asMap p#)))
       IKVReduce
       (kvreduce [p# f# init#] (reduce-kv f# init# (.asMap p#)))
       MapEquivalence
       Map
       (size [_#] ~(count entries))
       (isEmpty [_#] false)
       (containsKey [p# k#] (not (identical? p# (.valAt p# k# p#))))
       (containsValue [p# v#] (.containsValue ^Map (.asMap p#) v#))
       (get [p# k#] (.valAt p# k#))
       (keySet [p#] (.keySet ^Map (.asMap p#)))
       (values [p#] (.values ^Map (.asMap p#)))
       (entrySet [p#] (.entrySet ^Map (.asMap p#)))
       (put [_# _# _#] (throw (UnsupportedOperationException.)))
       (putAll [_# _#] (throw (UnsupportedOperationException.)))
       (remove [_# _#] (throw (UnsupportedOperationException.)))
       (clear [_#] (throw (UnsupportedOperationException.)))
       IFn
       (invoke [p# k#] (.valAt p# k#))
       (invoke [p# k# fallback#] (.valAt p# k# fallback#))
       (applyTo [p# args#] (apply (.asMap p#) args#))
       ;; deftype has no AFn base class to supply arity errors.
       ~@(for [n (cons 0 (range 3 22))]
           `(invoke ~(vec (repeat (inc n) '_))
              (throw (ArityException. ~n ~(str type-name)))))
       (call [_#] (throw (ArityException. 0 ~(str type-name))))
       (run [_#] (throw (ArityException. 0 ~(str type-name))))
       IObj
       (meta [_#] nil)
       (withMeta [p# m#] (with-meta (.asMap p#) m#))
       IHashEq
       (hasheq [p#] (hash (.asMap p#)))
       java.io.Serializable
       Object
       (equals [p# x#] (or (identical? p# x#) (.equals (.asMap p#) x#)))
       (hashCode [p#] (.hashCode (.asMap p#)))
       (toString [p#] (.toString (.asMap p#))))))

(def-fixed-map Position [row col end-row end-col])
;; Single-line ranges expose all four keys using only three fields.
(def-fixed-map LinePosition [row col end-col]
  {:row row :col col :end-row row :end-col end-col})

(defn position [row col end-row end-col]
  (if (identical? row end-row)
    (->LinePosition row col end-col)
    (->Position row col end-row end-col)))

(def-fixed-map Token [op val pos])
(def-fixed-map Branch [op children pos])
