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

(def ^:private coordinates
  ;; Preserve the reader's boxed Integer values without boxing every lookup.
  (object-array (map #(Integer/valueOf (int %)) (range 4096))))

(def-fixed-map PackedLinePosition [^int bits]
  {:row (aget ^objects coordinates (bit-and 4095 (bit-shift-right bits 20)))
   :col (aget ^objects coordinates (bit-and 1023 (bit-shift-right bits 10)))
   :end-row (aget ^objects coordinates (bit-and 4095 (bit-shift-right bits 20)))
   :end-col (aget ^objects coordinates (bit-and 1023 bits))})

(defn- shared-row [row]
  (if (and (instance? Integer row) (<= 128 (int row)) (< (int row) 4096))
    (aget ^objects coordinates (int row))
    row))

(defn position [row col end-row end-col]
  ;; A 12-bit row and two 10-bit columns cover ordinary source lines.
  ;; Binary comparisons keep the hot path free of variadic argument arrays.
  (if (and (instance? Integer row) (instance? Integer end-row)
           (instance? Integer col) (instance? Integer end-col)
           (== (int row) (int end-row))
           (<= 0 (int row)) (< (int row) 4096)
           (<= 0 (int col)) (< (int col) 1024)
           (<= 0 (int end-col)) (< (int end-col) 1024))
    (PackedLinePosition. (unchecked-int (bit-or (bit-shift-left (int row) 20)
                                              (bit-or (bit-shift-left (int col) 10) (int end-col)))))
    (let [row (shared-row row)
          end-row (shared-row end-row)]
      (if (identical? row end-row)
        (->LinePosition row col end-col)
        (->Position row col end-row end-col)))))

(def-fixed-map Token [op val pos])
(def-fixed-map Branch [op children pos])

;; Inline a short range in the same space as a reference. Only consumers
;; of :pos need the map, and lookup still returns the reader's Integers.
(def-fixed-map PackedToken [op val ^int bits]
  {:op op :val val :pos (PackedLinePosition. bits)})
(def-fixed-map PackedBranch [op children ^int bits]
  {:op op :children children :pos (PackedLinePosition. bits)})

(defn token [op val pos]
  (if (instance? PackedLinePosition pos)
    (PackedToken. op val (.-bits ^PackedLinePosition pos))
    (Token. op val pos)))

(defn branch [op children pos]
  (if (instance? PackedLinePosition pos)
    (PackedBranch. op children (.-bits ^PackedLinePosition pos))
    (Branch. op children pos)))
