(ns typespec.check.proofs
  "Resolve callable names and check the dependencies of built-in type rules."
  (:require [typespec.env :as env]
            [typespec.types :as t]))

(defn operator-head
  "Resolve the operator without interpreting annotations on the call itself."
  [ctx node]
  (let [file (:file ctx)]
    (when-let [source-head (env/head file node)]
      (let [env (:env ctx)
            raw (:val (first (:children node)))]
        (when-not (or (contains? (:locals ctx) raw)
                      (contains? (get (:ns-defs env) (:ns file)) source-head))
          (let [head (if (and (simple-symbol? raw) (= raw source-head))
                       (or (t/core-name file raw) source-head)
                       source-head)
                core-sym (if (namespace head) head (symbol "clojure.core" (name head)))]
            (when-not (= :extern (:source (get (:vars env) core-sym)))
              head)))))))

(defn builtin-head [ctx node]
  (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
    (operator-head ctx node)))

(defn guard-symbol [ctx node]
  (when (and (= :sym (:op node)) (not (contains? (:locals ctx) (:val node))))
    (let [file (:file ctx)
          env (:env ctx)
          resolved (env/resolve-sym file (:val node))
          sym (if (namespace resolved)
                resolved
                (let [ns-sym (:ns file)
                      local (symbol (str ns-sym) (name resolved))]
                  (if (or (get (:vars env) local)
                          (contains? (get (:ns-defs env) ns-sym) resolved))
                    local
                    (env/referred-core-var file resolved))))]
      (when (and sym
                 (not (and (or (= "clojure.core" (namespace sym)) (= 'clojure.spec.alpha/valid? sym))
                           (= :extern (:source (get (:vars env) sym))))))
        sym))))

(defn stable-proof-var? [env sym]
  (let [{:keys [dynamic? root-may-change? root-rebound?]} (get (:var-declarations env) sym)]
    (not (or dynamic? root-may-change? root-rebound?))))

(defn stable-collection-callable? [ctx sym]
  (let [env (:env ctx)]
    ;; with-redefs names its Vars in source. A binding map can be opaque.
    (and (not (:typespec.check/opaque-root-redefs? ctx)) (stable-proof-var? env sym)
         (case sym
           (clojure.core/sort clojure.core/sort-by)
           (every? #(stable-proof-var? env %)
                   '[clojure.core/sort clojure.core/seq clojure.core/to-array clojure.core/with-meta])
           clojure.core/take-last (every? #(stable-proof-var? env %) '[clojure.core/drop clojure.core/seq clojure.core/next])
           clojure.core/drop-last (and (stable-proof-var? env 'clojure.core/drop) (stable-proof-var? env 'clojure.core/map))
           (clojure.core/split-at clojure.core/splitv-at)
           (and (stable-proof-var? env 'clojure.core/take) (stable-proof-var? env 'clojure.core/drop)
                (or (= sym 'clojure.core/split-at) (stable-proof-var? env 'clojure.core/into)))
           clojure.core/vary-meta
           (every? #(stable-proof-var? env %)
                   '[clojure.core/meta clojure.core/with-meta clojure.core/apply])
           (clojure.core/doall clojure.core/dorun)
           (every? #(stable-proof-var? env %)
                   '[clojure.core/dorun clojure.core/seq clojure.core/next clojure.core/pos? clojure.core/dec])
           clojure.core/ffirst (stable-proof-var? env 'clojure.core/first)
           clojure.core/nnext (stable-proof-var? env 'clojure.core/next)
           (clojure.core/second clojure.core/nfirst clojure.core/fnext clojure.core/last)
           (and (stable-proof-var? env 'clojure.core/first)
                (stable-proof-var? env 'clojure.core/next))
           clojure.core/assoc-in (and (stable-proof-var? env 'clojure.core/get)
                                      (stable-proof-var? env 'clojure.core/assoc))
           clojure.core/replace (every? #(stable-proof-var? env %)
                                         '[clojure.core/find clojure.core/val clojure.core/map clojure.core/vector?
                                           clojure.core/assoc clojure.core/nth clojure.core/range clojure.core/count])
           clojure.core/dedupe (every? #(stable-proof-var? env %)
                                        '[clojure.core/sequence clojure.core/volatile! clojure.core/deref
                                          clojure.core/vreset! clojure.core/=])
           clojure.core/distinct? (every? #(stable-proof-var? env %)
                                           '[clojure.core/= clojure.core/not= clojure.core/contains? clojure.core/conj])
           clojure.core/distinct (every? #(stable-proof-var? env %)
                                          '[clojure.core/nth clojure.core/seq clojure.core/contains?
                                            clojure.core/rest clojure.core/cons clojure.core/conj])
           clojure.core/flatten (and (stable-collection-callable? ctx 'clojure.core/filter)
                                     (every? #(stable-proof-var? env %)
                                             '[clojure.core/tree-seq clojure.core/sequential? clojure.core/seq
                                               clojure.core/complement clojure.core/rest clojure.core/mapcat clojure.core/cons]))
           clojure.core/partition-by
           (every? #(stable-proof-var? env %)
                   '[clojure.core/seq clojure.core/first clojure.core/next clojure.core/cons
                     clojure.core/take-while clojure.core/drop clojure.core/count clojure.core/=])
           clojure.core/memoize
           (every? #(stable-proof-var? env %)
                   '[clojure.core/atom clojure.core/find clojure.core/deref clojure.core/val
                     clojure.core/apply clojure.core/swap! clojure.core/assoc])
           clojure.core/not-empty (stable-proof-var? env 'clojure.core/seq)
           clojure.core/filter (every? #(stable-proof-var? env %)
                                        '[clojure.core/seq clojure.core/first clojure.core/rest clojure.core/cons
                                          clojure.core/chunked-seq? clojure.core/chunk-first clojure.core/chunk-rest
                                          clojure.core/chunk-buffer clojure.core/chunk-append clojure.core/chunk-cons
                                          clojure.core/chunk clojure.core/count clojure.core/long clojure.core/<
                                          clojure.core/unchecked-inc])
           clojure.core/remove (and (stable-collection-callable? ctx 'clojure.core/filter)
                                     (stable-proof-var? env 'clojure.core/complement)
                                     (stable-proof-var? env 'clojure.core/not))
           clojure.core/filterv (every? #(stable-proof-var? env %)
                                        '[clojure.core/reduce clojure.core.protocols/coll-reduce
                                          clojure.core/transient clojure.core/conj! clojure.core/persistent!])
           clojure.core/zipmap (every? #(stable-proof-var? env %)
                                       '[clojure.core/transient clojure.core/seq clojure.core/assoc! clojure.core/assoc
                                         clojure.core/first clojure.core/next clojure.core/persistent!])
           (clojure.core/update-keys clojure.core/update-vals)
           (every? #(stable-proof-var? env %)
                   '[clojure.core/reduce-kv clojure.core.protocols/kv-reduce
                     clojure.core/transient clojure.core/assoc! clojure.core/persistent!])
           clojure.core/reduce-kv (stable-proof-var? env 'clojure.core.protocols/kv-reduce)
           clojure.core/transduce (stable-proof-var? env 'clojure.core.protocols/coll-reduce)
           clojure.core/reductions (every? #(stable-proof-var? env %)
                                           '[clojure.core/cons clojure.core/seq clojure.core/first
                                             clojure.core/rest clojure.core/list clojure.core/deref])
           true))))

(defn stable-map? [ctx]
  (every? #(stable-collection-callable? ctx %)
          '[clojure.core/map clojure.core/seq clojure.core/first clojure.core/rest
            clojure.core/cons clojure.core/chunked-seq? clojure.core/chunk-first
            clojure.core/chunk-rest clojure.core/count clojure.core/int
            clojure.core/chunk-buffer clojure.core/chunk-append clojure.core/chunk-cons
            clojure.core/chunk clojure.core/< clojure.core/long clojure.core/unchecked-inc
            clojure.core/apply clojure.core/conj clojure.core/every? clojure.core/identity]))

(defn stable-pmap? [ctx]
  (and (stable-map? ctx)
       (every? #(stable-collection-callable? ctx %)
               '[clojure.core/pmap clojure.core/future-call clojure.core/deref clojure.core/drop])))

(defn stable-mapcat? [ctx]
  (and (stable-collection-callable? ctx 'clojure.core/mapcat)
       (stable-collection-callable? ctx 'clojure.core/concat)
       (stable-map? ctx)))

(defn stable-mapv? [ctx]
  (every? #(stable-collection-callable? ctx %)
          '[clojure.core/mapv clojure.core/reduce clojure.core/transient clojure.core/conj!
            clojure.core/persistent! clojure.core/into clojure.core/map clojure.core/apply]))

(defn stable-mapping? [ctx op]
  (case op
    :pmap (stable-pmap? ctx)
    :map (stable-map? ctx)
    :mapcat (stable-mapcat? ctx)
    :mapv (stable-mapv? ctx)))

(defn stable-proof-head [ctx node]
  (let [operator (first (:children node))]
    (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node))
               (empty? (:directives operator)) (not (env/tag-node operator)))
      (when-let [head (guard-symbol ctx operator)]
        (when (stable-proof-var? (:env ctx) head)
          head)))))
