(ns typespec.builtins
  "Specialized callable signatures and operator tables for core functions."
  (:require [typespec.comparison :as comparison]
            [typespec.core-types :as core]
            [typespec.length :as length]
            [typespec.types :as t]))

(def jvm-type-predicates
  '{future? "java.util.concurrent.Future"
    reversible? "clojure.lang.Reversible"
    record? "clojure.lang.IRecord"
    sequential? "clojure.lang.Sequential"
    delay? "clojure.lang.Delay"
    class? "java.lang.Class"
    bytes? "[B"
    char? "java.lang.Character"
    uuid? "java.util.UUID"
    uri? "java.net.URI"
    var? "clojure.lang.Var"
    volatile? "clojure.lang.Volatile"})

(def trampoline-arity
  {:params [t/any] :rest t/any :ret t/unknown :deferred-call {:op :trampoline}})

(def ^:private promoting-operators
  {'clojure.core/+' +' 'clojure.core/-' -' 'clojure.core/*' *'
   'clojure.core/inc' inc' 'clojure.core/dec' dec'})

(def checked-operators
  {'clojure.core/+ + 'clojure.core/- - 'clojure.core/* *
   'clojure.core/inc inc 'clojure.core/dec dec})

(def arithmetic-operators
  (assoc (merge checked-operators promoting-operators) 'clojure.core// /))

(def fixed-division-operators
  {'clojure.core/quot quot 'clojure.core/rem rem 'clojure.core/mod mod})

(def fixed-extremum-operators
  {'clojure.core/min min 'clojure.core/max max})

(def fixed-order-operators
  (set (map #(symbol "clojure.core" (name %)) (keys comparison/operators))))

(def fixed-bitwise-operators
  {'clojure.core/bit-and bit-and 'clojure.core/bit-or bit-or 'clojure.core/bit-xor bit-xor
   'clojure.core/bit-and-not bit-and-not 'clojure.core/bit-not bit-not 'clojure.core/bit-test bit-test
   'clojure.core/bit-set bit-set 'clojure.core/bit-clear bit-clear 'clojure.core/bit-flip bit-flip
   'clojure.core/bit-shift-left bit-shift-left 'clojure.core/bit-shift-right bit-shift-right
   'clojure.core/unsigned-bit-shift-right unsigned-bit-shift-right})

(def integral-cast-bounds
  {'clojure.core/byte [Byte/MIN_VALUE Byte/MAX_VALUE]
   'clojure.core/short [Short/MIN_VALUE Short/MAX_VALUE]
   'clojure.core/int [Integer/MIN_VALUE Integer/MAX_VALUE]
   'clojure.core/long [Long/MIN_VALUE Long/MAX_VALUE]})

(def unchecked-fixed-operators
  '{clojure.core/unchecked-inc [clojure.core/inc' 1]
    clojure.core/unchecked-dec [clojure.core/dec' 1]
    clojure.core/unchecked-negate [clojure.core/-' 1]
    clojure.core/unchecked-add [clojure.core/+' 2]
    clojure.core/unchecked-subtract [clojure.core/-' 2]
    clojure.core/unchecked-multiply [clojure.core/*' 2]})

(def unchecked-int-operators
  '{clojure.core/unchecked-inc-int clojure.core/inc'
    clojure.core/unchecked-dec-int clojure.core/dec'
    clojure.core/unchecked-negate-int clojure.core/-'
    clojure.core/unchecked-add-int clojure.core/+'
    clojure.core/unchecked-subtract-int clojure.core/-'
    clojure.core/unchecked-multiply-int clojure.core/*'
    clojure.core/unchecked-divide-int clojure.core/quot
    clojure.core/unchecked-remainder-int clojure.core/rem})

(def unchecked-casts
  {'clojure.core/unchecked-byte 'byte
   'clojure.core/unchecked-short 'short
   'clojure.core/unchecked-int 'int
   'clojure.core/unchecked-long 'long
   'clojure.core/unchecked-char 'char
   'clojure.core/unchecked-float 'float
   'clojure.core/unchecked-double 'double})

(def arithmetic-operator-types
  (into {} (for [sym (concat '[clojure.core/abs clojure.core/num clojure.core/rationalize
                              clojure.core/numerator clojure.core/denominator
                              clojure.core/float clojure.core/double clojure.core/char
                              clojure.core/bigint clojure.core/biginteger] (keys arithmetic-operators)
                             (keys fixed-division-operators) fixed-order-operators (keys fixed-bitwise-operators)
                             (keys integral-cast-bounds) (keys unchecked-fixed-operators)
                             (keys unchecked-int-operators) (keys unchecked-casts))]
             [sym (update (get core/table sym) :arities
                          #(mapv (fn [arity] (assoc arity :typespec.check/arithmetic-operator sym)) %))])))

(def numeric-extremum-types
  (into {} (for [sym (keys fixed-extremum-operators)]
             [sym (update (get core/table sym) :arities
                          (fn [[single & multiple]]
                            (into [(assoc single :deferred-call {:op :unary-identity :operator sym})]
                                  (map #(assoc % :typespec.check/arithmetic-operator sym)) multiple)))])))

(def subvec-type
  (update (get core/table 'clojure.core/subvec) :arities
          #(mapv (fn [arity] (assoc arity :deferred-call {:op :vector-slice})) %)))

(def frequencies-type
  (assoc-in (get core/table 'clojure.core/frequencies) [:arities 0 :deferred-call] {:op :frequencies}))

(def count-callable-type
  (assoc-in (get core/table 'clojure.core/count) [:arities 0 :deferred-call]
            {:op :count :fallback (get-in core/table ['clojure.core/count :arities 0 :ret])}))

(def specialized-callable-types
  (into {}
        (for [[op operators] {:naming '[clojure.core/name clojure.core/namespace clojure.core/keyword clojure.core/symbol]
                              :string-search '[clojure.string/index-of clojure.string/last-index-of]
                              :unary-predicate '[clojure.core/not clojure.core/boolean
                                                   clojure.core/string? clojure.core/keyword? clojure.core/symbol? clojure.core/boolean?
                                                   clojure.core/map? clojure.core/vector? clojure.core/set?
                                                   clojure.core/seq? clojure.core/coll? clojure.core/map-entry?
                                                   clojure.core/ifn? clojure.core/fn?
                                                   clojure.core/uuid? clojure.core/uri?
                                                   clojure.core/associative? clojure.core/indexed? clojure.core/list?
                                                   clojure.core/sorted? clojure.core/chunked-seq?
                                                   clojure.core/seqable? clojure.core/sequential? clojure.core/counted?
                                                   clojure.core/zero? clojure.core/pos? clojure.core/neg?
                                                   clojure.core/number? clojure.core/integer? clojure.core/int?
                                                   clojure.core/pos-int? clojure.core/nat-int? clojure.core/neg-int?
                                                   clojure.core/even? clojure.core/odd? clojure.core/decimal?
                                                   clojure.core/ratio? clojure.core/rational?
                                                   clojure.core/NaN? clojure.core/infinite?
                                                   clojure.core/float? clojure.core/double?]
                              :empty-test '[clojure.core/empty?]
                              :rand-int '[clojure.core/rand-int]
                              :list-constructor '[clojure.core/list]
                              :transient-collection '[clojure.core/pop! clojure.core/disj! clojure.core/dissoc!
                                                      clojure.core/transient clojure.core/assoc!
                                                      clojure.core/conj! clojure.core/persistent!]
                              :reduced '[clojure.core/reduced clojure.core/reduced?
                                         clojure.core/ensure-reduced clojure.core/unreduced]}
              operator operators]
          [operator (update (get core/table operator) :arities
                            #(mapv (fn [arity]
                                     ;; Incomplete inputs can bypass specialization and use :ret directly.
                                     (cond-> (assoc arity :deferred-call {:op op :operator operator
                                                                         :fallback (:ret arity)})
                                       (= :string-search op)
                                       (update :ret vary-meta assoc ::t/nil-reason :search-miss)))
                                   %))])))

(def map-entry-input-type (t/class-type "java.util.Map$Entry"))

(defn- entry-reader-type [operator]
  {:t :fn :arities [{:params [map-entry-input-type] :ret t/unknown
                     :deferred-call {:op :entry-position :operator operator}}]})

(def partition-heads '#{partition partitionv partition-all partitionv-all})

(defn partition-all-head? [head]
  (contains? '#{partition-all partitionv-all} head))

(def transducer-type
  ;; Construction accepts a reducer without invoking it. The reducing
  ;; function returned by a stage can support different step arities.
  ^{::t/fn-instance true} {:t :fn :arities [{:params [t/any] :ret (t/prim :fn)}]})

(def ^:private partition-callable-types
  (let [n (t/prim :number)
        source t/seqable-type]
    (into {} (for [head partition-heads
                   :let [operator (symbol "clojure.core" (name head))
                         groups (if (partition-all-head? head) [n] [n n t/any source])]]
               [operator {:t :fn :arities (mapv (fn [params]
                                                 {:params params :ret t/unknown
                                                  :deferred-call {:op :partition :operator operator}})
                                               [[n source] [n n source] groups])}]))))

(def composed-sequence-readers
  (into {} (for [operator '[clojure.core/ffirst clojure.core/nfirst clojure.core/fnext clojure.core/nnext]]
             [operator {:t :fn :arities [{:params [t/seqable-type] :ret t/unknown
                                          :deferred-call {:op :composed-sequence :operator operator}}]}])))

(def realization-callables
  (into {} (for [operator '[clojure.core/doall clojure.core/dorun]
                 :let [ret (if (= operator 'clojure.core/dorun) t/nil-t t/unknown)
                       arity {:ret ret :deferred-call {:op :realize :operator operator}}]]
             [operator {:t :fn :arities [(assoc arity :params [t/seqable-type])
                                         (assoc arity :params [t/any t/seqable-type])]}])))

(def ^:private sort-callables
  (into {} (for [operator '[clojure.core/sort clojure.core/sort-by]
                 :let [params (if (= operator 'clojure.core/sort-by) [t/any] [])
                       arity {:ret {:t :coll :kind :seq :of t/unknown}
                              :deferred-call {:op :sort :operator operator}}]]
             [operator {:t :fn :arities [(assoc arity :params (conj params t/seqable-type))
                                         (assoc arity :params (conj params t/any t/seqable-type))]}])))

(def ^:private scan-callables
  (into {} (for [operator '[clojure.core/some clojure.core/every? clojure.core/not-every?
                            clojure.core/not-any? clojure.core/run! clojure.core/group-by]
                 :let [ret (case operator
                             clojure.core/some t/unknown
                             clojure.core/group-by (t/prim :map)
                             clojure.core/run! t/nil-t
                             (t/prim :boolean))]]
             [operator {:t :fn :arities [{:params [t/any t/any] :ret ret
                                         :deferred-call {:op :scan :operator operator}}]}])))

(def ^:private indexed-and-keep-callables
  (into {} (for [operator '[clojure.core/keep clojure.core/keep-indexed clojure.core/map-indexed]
                 :let [call {:op :indexed-or-keep :operator operator}]]
             [operator {:t :fn :arities [{:params [t/any] :ret transducer-type :deferred-call call}
                                         {:params [t/any t/any] :ret (t/prim :seq) :deferred-call call}]}])))

(def ^:private while-callables
  (into {} (for [operator '[clojure.core/take-while clojure.core/drop-while clojure.core/split-with]
                 :let [split? (= operator 'clojure.core/split-with)
                       call {:op :while-sequence :operator operator}]]
             [operator {:t :fn :arities
                        (cond-> []
                          (not split?) (conj {:params [t/any] :ret transducer-type :deferred-call call})
                          true (conj {:params [t/any t/any]
                                      :ret (if split? (t/tuple [(t/prim :seq) (t/prim :seq)]) (t/prim :seq))
                                      :deferred-call call}))}])))

(def ^:private slice-callables
  (into {} (for [operator '[clojure.core/take clojure.core/drop clojure.core/take-last clojure.core/drop-last
                            clojure.core/split-at clojure.core/splitv-at]
                 :let [call {:op :sequence-slice :operator operator}
                       seq-t (t/prim :seq)
                       ret (case operator
                             clojure.core/take-last (t/union seq-t t/nil-t)
                             clojure.core/split-at (t/tuple [seq-t seq-t])
                             clojure.core/splitv-at (t/tuple [(t/prim :vector) seq-t])
                             seq-t)]]
             [operator {:t :fn :arities
                        (cond-> []
                          (#{'clojure.core/take 'clojure.core/drop} operator)
                          (conj {:params [t/any] :ret transducer-type})
                          (= 'clojure.core/drop-last operator)
                          (conj {:params [t/any] :ret ret :deferred-call call})
                          true (conj {:params [t/any t/any] :ret ret :deferred-call call}))}])))

(def ^:private sequence-callables
  (into {}
        (for [[operator params]
              {'clojure.core/repeat [[t/any] [(t/prim :number) t/any]]
               'clojure.core/repeatedly [[t/any] [(t/prim :number) t/any]]
               'clojure.core/replicate [[(t/prim :number) t/any]]
               'clojure.core/cycle [[t/seqable-type]]
               'clojure.core/cons [[t/any t/any]]
               'clojure.core/list* [[t/any] [t/any t/any]]
               'clojure.core/nthrest [[t/any t/any]]
               'clojure.core/nthnext [[t/any t/any]]
               'clojure.core/peek [[t/any]]
               'clojure.core/rand-nth [[t/any]]
               'clojure.core/random-sample [[t/any] [t/any t/any]]
               'clojure.core/reverse [[t/any]]
               'clojure.core/butlast [[t/any]]
               'clojure.core/iterate [[t/any t/any]]
               'clojure.core/interleave [[]]
               'clojure.core/interpose [[t/any] [t/any t/any]]
               'clojure.core/take-nth [[t/any] [t/any t/any]]
               'clojure.core/bounded-count [[t/any t/any]]}
              :let [call {:op :sequence-call :operator operator}
                    shape (fn [inputs]
                            (if (and (#{'clojure.core/interpose 'clojure.core/take-nth 'clojure.core/random-sample} operator)
                                     (= 1 (count inputs)))
                              {:params inputs :ret transducer-type}
                              (cond-> {:params inputs :deferred-call call
                                       :ret (case operator
                                              clojure.core/bounded-count (t/prim :int)
                                              (clojure.core/peek clojure.core/nthrest clojure.core/rand-nth) t/unknown
                                              (clojure.core/butlast clojure.core/nthnext)
                                              (t/union t/nil-t (t/prim :seq))
                                              clojure.core/list* (if (= 1 (count inputs))
                                                                   (t/union t/nil-t (t/prim :seq))
                                                                   (t/prim :seq))
                                              (t/prim :seq))}
                                (and (= operator 'clojure.core/list*) (= 2 (count inputs))) (assoc :rest t/any)
                                (= operator 'clojure.core/interleave) (assoc :rest t/seqable-type))))]]
          [operator {:t :fn :arities (mapv shape params)}])))

(def ^:private function-constructors
  (into {}
        (for [[head sizes] '{comp [0] partial [1] constantly [1] juxt [1] fnil [2 3 4] comparator [1] completing [1 2]}
              :let [operator (symbol "clojure.core" (name head))
                    arity (fn [size]
                            (cond-> {:params (vec (repeat size t/any)) :ret (t/prim :fn)
                                     :deferred-call {:op :function-constructor :operator operator}}
                              (#{'comp 'partial 'juxt} head) (assoc :rest t/any)))]]
          [operator {:t :fn :arities (mapv arity sizes)}])))

(def ^:private collection-constructors
  (into {}
        (for [head '[hash-set sorted-set sorted-map sorted-map-by sorted-set-by]
              :let [by? (#{'sorted-map-by 'sorted-set-by} head)]]
          [(symbol "clojure.core" (name head))
           {:t :fn :arities [{:params (if by? [t/any] []) :rest t/any
                              :ret (if (#{'sorted-map 'sorted-map-by} head) (t/prim :map) (t/prim :set))
                              :deferred-call {:op (keyword head)}}]}])))

(def array-constructors
  {'boolean-array "[Z" 'byte-array "[B" 'char-array "[C" 'short-array "[S"
   'int-array "[I" 'long-array "[J" 'float-array "[F" 'double-array "[D"
   'object-array "[Ljava.lang.Object;"})

(def primitive-array-stores
  {'boolean [boolean #{"boolean"}]
   'byte    [byte    #{"byte" "short" "int" "long" "float" "double"}]
   'char    [char    #{"char" "int" "long" "float" "double"}]
   'short   [short   #{"short" "int" "long" "float" "double"}]
   'int     [int     #{"int" "long" "float" "double"}]
   'long    [long    #{"long" "float" "double"}]
   'float   [float   #{"float" "double"}]
   'double  [double  #{"double"}]})

(def primitive-store-heads
  (into {} (map (fn [[cast spec]] [(symbol (str "aset-" cast)) spec])) primitive-array-stores))

(def ^:private array-callables
  (into {}
        (for [head (concat (keys array-constructors) (keys primitive-store-heads) (keys t/primitive-array-casts)
                           '[aclone alength aget aset make-array into-array to-array to-array-2d])
              :let [operator (symbol "clojure.core" (name head))
                    ret (cond
                          (array-constructors head) (t/class-type (array-constructors head))
                          (t/primitive-array-casts head) (t/union t/nil-t (t/class-type (t/primitive-array-casts head)))
                          (= 'alength head) (t/prim :int)
                          :else t/unknown)
                    arity (fn [n]
                            {:params (vec (repeat n t/any)) :ret ret
                             :deferred-call {:op :array-call :operator operator}})
                    arities (cond
                              (or (t/primitive-array-casts head)
                                  (#{'aclone 'alength 'object-array 'to-array 'to-array-2d} head)) [(arity 1)]
                              (#{'aget 'make-array} head) [(assoc (arity 2) :rest t/any)]
                              (or (= 'aset head) (primitive-store-heads head)) [(assoc (arity 3) :rest t/any)]
                              :else [(arity 1) (arity 2)])]]
          [operator {:t :fn :arities arities}])))

(defn- class-predicate-type [operator]
  (let [class-name (jvm-type-predicates (symbol (name operator)))]
    (assoc-in (get core/table operator) [:arities 0 :deferred-call]
              {:op :instance-return :class-name class-name :guard-plan [:class class-name]
               :positive (t/lit true) :negative (t/lit false) :fallback (t/prim :boolean)})))

(def collection-callable-types
  (into (merge partition-callable-types composed-sequence-readers realization-callables sort-callables scan-callables
               indexed-and-keep-callables while-callables slice-callables sequence-callables array-callables
               collection-constructors function-constructors)
   {'clojure.core/partition-by
    (let [call {:op :partition-by :operator 'clojure.core/partition-by}]
      {:t :fn :arities [{:params [t/any] :ret transducer-type :deferred-call call}
                        {:params [t/any t/any] :ret (t/prim :seq) :deferred-call call}]})
    'clojure.core/shuffle
    {:t :fn :arities [{:params [t/any] :ret (t/prim :vector) :deferred-call {:op :shuffle}}]}
    'clojure.core/flatten
    {:t :fn :arities [{:params [t/any] :ret (t/prim :seq) :deferred-call {:op :flatten}}]}
    'clojure.core/with-meta
    {:t :fn :arities [{:params [t/any t/any] :ret t/unknown
                       :deferred-call {:op :metadata :operator 'clojure.core/with-meta}}]}
    'clojure.core/vary-meta
    {:t :fn :arities [{:params [t/any t/any] :rest t/any :ret t/unknown
                       :deferred-call {:op :metadata :operator 'clojure.core/vary-meta}}]}
    'clojure.core/apply
    {:t :fn :arities [{:params [t/any t/any] :rest t/any :ret t/unknown :deferred-call {:op :apply}}]}
   'clojure.core/conj
   {:t :fn :arities [{:params [] :ret (length/with-bounds (t/tuple []) 0 0)}
                     {:params [t/any] :ret t/unknown :deferred-call {:op :conj}}
                     {:params [t/any t/any] :rest t/any :ret t/unknown :deferred-call {:op :conj}}]}
   'clojure.core/reduce
   {:t :fn :arities [{:params [t/any t/any] :ret t/unknown :deferred-call {:op :reduce}}
                     {:params [t/any t/any t/any] :ret t/unknown :deferred-call {:op :reduce}}]}
   'clojure.core/reductions
   {:t :fn :arities [{:params [t/any t/any] :ret (t/prim :seq) :deferred-call {:op :reductions}}
                     {:params [t/any t/any t/any] :ret (t/prim :seq) :deferred-call {:op :reductions}}]}
   'clojure.core/reduce-kv
   {:t :fn :arities [{:params [t/any t/any t/any] :ret t/unknown :deferred-call {:op :reduce-kv}}]}
   'clojure.core/update-keys
   {:t :fn :arities [{:params [t/any t/any] :ret t/unknown :deferred-call {:op :update-keys}}]}
   'clojure.core/update-vals
   {:t :fn :arities [{:params [t/any t/any] :ret t/unknown :deferred-call {:op :update-vals}}]}
   'clojure.core/empty
   {:t :fn :arities [{:params [t/any] :ret t/unknown :deferred-call {:op :empty}}]}
   'clojure.core/select-keys
   {:t :fn :arities [{:params [t/any t/any] :ret (t/prim :map) :deferred-call {:op :select-keys}}]}
   'clojure.core/find
   {:t :fn :arities [{:params [t/any t/any] :ret t/unknown :deferred-call {:op :find}}]}
   'clojure.core/get-in
   {:t :fn :arities [{:params [t/any t/any] :ret t/unknown :deferred-call {:op :get-in}}
                     {:params [t/any t/any t/any] :ret t/unknown :deferred-call {:op :get-in}}]}
   'clojure.core/nth
   {:t :fn :arities [{:params [t/any (t/prim :number)] :ret t/unknown :deferred-call {:op :nth}}
                     {:params [t/any (t/prim :number) t/any] :ret t/unknown :deferred-call {:op :nth}}]}
   'clojure.core/get
   {:t :fn :arities [{:params [t/any t/any] :ret t/unknown :deferred-call {:op :get}}
                     {:params [t/any t/any t/any] :ret t/unknown :deferred-call {:op :get}}]}
   'clojure.core/seq
   {:t :fn :arities [{:params [t/seqable-type]
                      :ret (t/union t/nil-t (length/with-bounds {:t :coll :kind :seq :of t/unknown} 1 nil))
                      :deferred-call {:op :seq}}]}
   'clojure.core/contains?
   (assoc-in (get core/table 'clojure.core/contains?) [:arities 0 :deferred-call] {:op :contains?})
   'clojure.core/cast
   (assoc-in (get core/table 'clojure.core/cast) [:arities 0 :deferred-call] {:op :runtime-cast})
   'clojure.core/bytes? (class-predicate-type 'clojure.core/bytes?)
   'clojure.core/char? (class-predicate-type 'clojure.core/char?)
   'clojure.core/set-validator!
   (assoc-in (get core/table 'clojure.core/set-validator!) [:arities 0 :deferred-call] {:op :set-validator!})
   'clojure.core/atom
   {:t :fn :arities [{:params [t/any] :rest t/any :ret (t/class-type "clojure.lang.Atom")
                      :deferred-call {:op :atom}}]}
   'clojure.core/reset!
   {:t :fn :arities [{:params [t/any t/any] :ret t/unknown :deferred-call {:op :reset!}}]}
   'clojure.core/reset-vals!
   {:t :fn :arities [{:params [t/any t/any] :ret (t/prim :vector) :deferred-call {:op :reset-vals!}}]}
   'clojure.core/compare-and-set!
   {:t :fn :arities [{:params [t/any t/any t/any] :ret (t/prim :boolean)
                      :deferred-call {:op :compare-and-set!}}]}
   'clojure.core/swap!
   {:t :fn :arities [{:params [t/any t/any] :rest t/any :ret t/unknown :deferred-call {:op :swap!}}]}
   'clojure.core/swap-vals!
   {:t :fn :arities [{:params [t/any t/any] :rest t/any :ret (t/prim :vector)
                      :deferred-call {:op :swap-vals!}}]}
   'clojure.core/deref
   {:t :fn :arities [{:params [t/any] :ret t/unknown :deferred-call {:op :deref}}
                     {:params [t/any t/any t/any] :ret t/unknown :deferred-call {:op :deref}}]}
   'clojure.core/first
   {:t :fn :arities [{:params [t/seqable-type] :ret t/unknown
                      :deferred-call {:op :sequence-position :index 0}}]}
   'clojure.core/second
   {:t :fn :arities [{:params [t/seqable-type] :ret t/unknown
                      :deferred-call {:op :sequence-position :index 1}}]}
   'clojure.core/rest
   {:t :fn :arities [{:params [t/any] :ret t/unknown
                      :deferred-call {:op :sequence-tail :operator 'clojure.core/rest}}]}
   'clojure.core/next
   {:t :fn :arities [{:params [t/any] :ret t/unknown
                      :deferred-call {:op :sequence-tail :operator 'clojure.core/next :nullable? true}}]}
   'clojure.core/last
   {:t :fn :arities [{:params [t/any] :ret t/unknown :deferred-call {:op :sequence-last}}]}
   'clojure.core/pop
   {:t :fn :arities [{:params [t/any] :ret t/unknown :deferred-call {:op :pop-stack}}]}
   'clojure.core/distinct?
   {:t :fn :arities [{:params [t/any] :rest t/any :ret (t/prim :boolean)
                      :deferred-call {:op :distinct-predicate}}]}
   'clojure.core/replace
   {:t :fn :arities [{:params [t/any] :ret transducer-type}
                     {:params [t/any t/seqable-type] :ret t/unknown :deferred-call {:op :replace}}]}
   'clojure.core/dedupe
   {:t :fn :arities [{:params [] :ret transducer-type}
                     {:params [t/seqable-type] :ret {:t :coll :kind :seq :of t/unknown}
                      :deferred-call {:op :dedupe}}]}
   'clojure.core/distinct
   {:t :fn :arities [{:params [] :ret transducer-type}
                     {:params [t/seqable-type] :ret {:t :coll :kind :seq :of t/unknown}
                      :deferred-call {:op :distinct}}]}
   'clojure.core/set
   {:t :fn :arities [{:params [(t/union t/seqable-type (t/class-type "clojure.lang.IReduceInit"))]
                      :ret {:t :coll :kind :set :of t/unknown}
                      :deferred-call {:op :set}}]}
   'clojure.core/concat
   {:t :fn :arities [{:params [] :rest t/any
                      :ret {:t :coll :kind :seq :of t/unknown :jvm-class "clojure.lang.LazySeq"}
                      :deferred-call {:op :concat}}]}
   'clojure.core/merge-with
   {:t :fn :arities [{:params [t/unknown] :rest t/unknown :ret t/unknown
                      :deferred-call {:op :merge-with}}]}
   'clojure.core/assoc
   {:t :fn :arities [{:params [t/any t/any t/any] :rest t/any :ret t/unknown
                      :deferred-call {:op :assoc}}]}
   'clojure.core/assoc-in
   {:t :fn :arities [{:params [t/any t/any t/any] :ret t/unknown
                      :deferred-call {:op :assoc-in}}]}
   'clojure.core/hash-map
   {:t :fn :arities [{:params [] :rest t/any :ret t/unknown
                      :deferred-call {:op :construct-map :operator 'clojure.core/hash-map}}]}
   'clojure.core/array-map
   {:t :fn :arities [{:params [] :rest t/any :ret t/unknown
                      :deferred-call {:op :construct-map :operator 'clojure.core/array-map}}]}
   'clojure.core/dissoc
   {:t :fn :arities [{:params [t/any] :rest t/any :ret t/unknown
                      :deferred-call {:op :dissoc}}]}
   'clojure.core/update
   {:t :fn :arities [{:params [t/any t/any t/any] :rest t/any :ret t/unknown
                      :deferred-call {:op :update :operator 'clojure.core/update}}]}
   'clojure.core/update-in
   {:t :fn :arities [{:params [t/any t/any t/any] :rest t/any :ret t/unknown
                      :deferred-call {:op :update :operator 'clojure.core/update-in}}]}
   'clojure.core/into
   {:t :fn :arities [{:params [] :ret (length/with-bounds (t/tuple []) 0 0)}
                     {:params [t/any] :ret t/unknown
                      :deferred-call {:op :unary-identity :operator 'clojure.core/into}}
                     {:params [t/any t/any] :ret t/unknown :deferred-call {:op :into-binary}}
                     {:params [t/any t/any t/any] :ret t/unknown :deferred-call {:op :into-transducer}}]}
   'clojure.core/disj
   {:t :fn :arities [{:params [t/any] :ret t/unknown
                      :deferred-call {:op :unary-identity :operator 'clojure.core/disj}}
                     {:params [t/any t/any]
                      :rest t/any :ret t/unknown :deferred-call {:op :disj}}]}
   'clojure.set/union
   {:t :fn :arities [{:params [] :rest t/unknown :ret t/unknown
                      :deferred-call {:op :set-union}}]}
   'clojure.core/range
   (update (get core/table 'clojure.core/range) :arities
           #(mapv (fn [arity] (assoc arity :deferred-call {:op :range :fallback (:ret arity)})) %))
   'clojure.core/identity
   (assoc-in (get core/table 'clojure.core/identity) [:arities 0 :deferred-call]
             {:op :unary-identity :operator 'clojure.core/identity})
   'clojure.core/not-empty
   {:t :fn :arities [{:params [t/any] :ret t/unknown :deferred-call {:op :not-empty}}]}
   'clojure.core/zipmap
   {:t :fn :arities [{:params [t/any t/any] :ret (t/prim :map)
                     :deferred-call {:op :zipmap}}]}
   'clojure.core/trampoline {:t :fn :arities [trampoline-arity]}
   'clojure.core/memoize
   {:t :fn :arities [{:params [t/any] :ret (t/prim :fn)
                      :deferred-call {:op :memoize}}]}
   'clojure.core/complement
   {:t :fn :arities [{:params [t/any] :ret (t/prim :fn)
                      :deferred-call {:op :complement-constructor}}]}
   'clojure.core/every-pred
   {:t :fn :arities [{:params [t/any] :rest t/any :ret (t/prim :fn)
                      :deferred-call {:op :every-pred-constructor}}]}
   'clojure.core/some-fn
   {:t :fn :arities [{:params [t/any] :rest t/any :ret (t/prim :fn)
                      :deferred-call {:op :some-fn-constructor}}]}
   'clojure.core/mapcat
   {:t :fn :arities [{:params [t/any] :ret transducer-type :deferred-call {:op :mapcat}}
                     {:params [t/any t/any] :rest t/any :ret (t/prim :seq)
                      :deferred-call {:op :mapcat}}]}
   'clojure.core/map
   {:t :fn :arities [{:params [t/any] :ret transducer-type}
                     {:params [t/any t/any] :rest t/any :ret (t/prim :seq)
                      :deferred-call {:op :map}}]}
   'clojure.core/pmap
   {:t :fn :arities [{:params [t/any t/any] :rest t/any :ret (t/prim :seq)
                      :deferred-call {:op :pmap}}]}
   'clojure.core/filter
   {:t :fn :arities [{:params [t/any] :ret transducer-type}
                     {:params [t/any t/any] :ret (t/prim :seq)
                      :deferred-call {:op :filter-collection :operator 'clojure.core/filter}}]}
   'clojure.core/remove
   {:t :fn :arities [{:params [t/any] :ret transducer-type}
                     {:params [t/any t/any] :ret (t/prim :seq)
                      :deferred-call {:op :filter-collection :operator 'clojure.core/remove}}]}
   'clojure.core/filterv
   {:t :fn :arities [{:params [t/any t/any] :ret (t/prim :vector)
                     :deferred-call {:op :filter-collection :operator 'clojure.core/filterv}}]}
   'clojure.core/mapv
   {:t :fn :arities [{:params [t/any t/any] :rest t/any :ret (t/prim :vector)
                     :deferred-call {:op :mapv}}]}
   'clojure.core/vec
   {:t :fn :arities [{:params [t/any] :ret (t/prim :vector) :deferred-call {:op :vec}}]}
   'clojure.core/vector
   {:t :fn :arities [{:params [] :rest t/any :ret (t/prim :vector)
                     :deferred-call {:op :vector-constructor}}]}
   'clojure.core/key (entry-reader-type 'clojure.core/key)
   'clojure.core/val (entry-reader-type 'clojure.core/val)}))
