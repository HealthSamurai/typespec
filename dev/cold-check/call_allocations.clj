;; Run with clojure.main on each packaged JAR. Compare stdout with cmp.
(require '[typespec.check :as check]
         '[typespec.types :as t])

(def nodes (mapv (fn [col] {:op :sym :val 'x :pos {:row 1 :col col}}) [4 6]))
(def values [t/unknown t/any t/nil-t (t/lit 1) (t/lit false) (t/lit "1")
             (t/prim :double) (t/union t/nil-t (t/prim :int))
             (t/union t/nil-t (t/prim :string)) (t/prim :number)])
(def domains (mapv t/prim [:int :string :number :boolean]))
(def signatures (vec (for [a domains b domains] {:params [a b] :ret b})))

(defn contracts [sizes]
  (vec (for [i (range (count signatures)), n sizes]
         {:t :fn :arities (vec (take n (drop i (cycle signatures))))})))

(def allocation-bean (java.lang.management.ManagementFactory/getThreadMXBean))

(defn allocated []
  (let [bytes (.getCurrentThreadAllocatedBytes ^com.sun.management.ThreadMXBean allocation-bean)]
    (when (neg? bytes)
      (throw (ex-info "Thread allocation counters disabled" {})))
    bytes))

(defn exercise [cases emit?]
  (let [diags (atom [])
        start (allocated)]
    (binding [check/*diags* diags]
      (doseq [strict? [false true], contract cases, a values, b values]
        (reset! diags [])
        (let [ctx {:env {:strict-nil strict?} :file {:file "test.clj"} :opts {:strict-nil strict?}}
              result (#'check/call-fn ctx (first nodes) 'f contract nodes [a b])]
          (when emit? (prn result @diags)))))
    (- (allocated) start)))

(let [mixed (contracts [1 2 4 8])
      single (contracts [1])]
  ;; Emit the reference stream once, outside the measured iterations.
  (exercise mixed true)
  (binding [*out* *err*]
    (dotimes [_ 3]
      (println "single bytes" (exercise single false) "mixed bytes" (exercise mixed false)))))
