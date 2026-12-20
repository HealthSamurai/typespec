(ns typespec.check.return-waits
  "Coordinate parallel workers inferring the same function return."
  (:require [typespec.timings :as timings])
  (:import [java.util IdentityHashMap]
           [java.util.concurrent CountDownLatch]
           [java.util.concurrent.atomic AtomicReference LongAdder]))

(defn- begin-return-wait! [^IdentityHashMap waits current owner]
  (locking waits
    (loop [thread owner]
      (cond
        (identical? current thread) false
        thread (recur (.get waits thread))
        :else (do (.put waits current owner) true)))))

(defn- await-return! [^IdentityHashMap waits current owner ^CountDownLatch ready stats]
  (when (begin-return-wait! waits current owner)
    (let [start (when stats (System/nanoTime))]
      (try
        (timings/measured :return-wait (.await ready))
        (finally
          (locking waits (.remove waits current))
          (when start
            (.increment ^LongAdder (:waits stats))
            (.add ^LongAdder (:wait-nanos stats) (- (System/nanoTime) start))))))))

(defn coalesce!
  "Share an in-flight return calculation when the wait graph stays acyclic.
  The caller validates the cached value in its own context after every wait."
  [waits stats ^AtomicReference pending entry env mode read-entry]
  (let [current (Thread/currentThread)]
    (loop []
      (if-let [[owner ^CountDownLatch ready owner-env owner-mode] (.get pending)]
        (do
          ;; The wait graph prevents mutually recursive workers from blocking
          ;; each other. The memo still validates the completed return trace.
          (when (and (identical? env owner-env) (= mode owner-mode))
            (await-return! waits current owner ready stats))
          (read-entry))
        (if (some? @entry)
          (read-entry)
          (let [ready (CountDownLatch. 1)]
            (if (.compareAndSet pending nil [current ready env mode])
              (try
                (read-entry)
                (finally
                  (.set pending nil)
                  (.countDown ready)))
              (recur))))))))
