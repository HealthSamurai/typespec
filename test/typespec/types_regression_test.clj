(ns typespec.types-regression-test
  (:require [clojure.test :refer [deftest is testing]]
            [typespec.contract-sources :as contract-sources]
            [typespec.types :as t])
  (:import [java.net URL URLClassLoader]))

(def string-t (t/prim :string))
(def number-t (t/prim :number))
(def int-t (t/prim :int))
(defn ar [ps ret] {:params ps :ret ret})
(defn ft [& ars] {:t :fn :arities (vec ars)})
(defn rest-ar [ps rest-t ret] (assoc (ar ps ret) :rest rest-t))

(deftest callable-interfaces-leave-signatures-unchecked
  (let [target (ft (ar [int-t] int-t))]
    (doseq [source [(t/class-type "clojure.lang.IFn")
                    (t/class-type "clojure.lang.Fn")
                    (assoc (t/class-type "clojure.lang.IPending") :interfaces ["clojure.lang.IFn"])]]
      (is (= {:status :inconclusive :reasons #{:unsupported-function}}
             (t/sub-result {} source target))))
    (is (= :mismatch (:status (t/sub-result {} (ft (ar [] int-t)) target))))
    (is (= :mismatch (:status (t/sub-result {} (t/class-type "java.lang.Thread") target))))))

(deftest completeness-follows-nested-aliases-within-the-proof-budget
  (let [env {:specs {:proof/text {:type string-t}
                    :proof/alias {:type (t/ref-t :proof/text)}
                    :proof/loop {:type (t/ref-t :proof/loop)}}}
        shape {:t :map :req {:name (t/ref-t :proof/alias)}}]
    (is (false? (contract-sources/incomplete-type? env shape)))
    (is (true? (contract-sources/incomplete-type? env (assoc-in shape [:req :name] (t/ref-t :proof/missing)))))
    (is (true? (contract-sources/incomplete-type? env (t/union int-t (t/ref-t :proof/loop)))))
    (is (false? (contract-sources/incomplete-type? env {:t :tuple :items (vec (repeat 511 int-t))})))
    (is (true? (contract-sources/incomplete-type? env {:t :tuple :items (vec (repeat 512 int-t))})))
    (is (= {:status :equal}
           (contract-sources/compare-types env shape (assoc-in shape [:req :name] string-t))))))

(deftest core-name-respects-source-namespace-rules
  (let [ctx {:refer-clojure '{:only [inc dec] :exclude [dec] :rename {inc bump}}
             :refers '{qualified clojure.core/map}
             :aliases '{core clojure.core library other.core}}]
    (is (= '[inc nil nil nil map map map nil]
           (mapv #(t/core-name ctx %) '[bump inc dec map qualified clojure.core/map core/map library/map])))
    (is (= '[inc nil] (mapv #(t/core-name {} %) '[inc other.core/inc])))
    (is (nil? (t/core-name '{:refer-clojure {:only []}} 'inc)))
    (is (nil? (t/core-name '{:refer-clojure {:only nil}} 'inc)))
    (is (= 'inc (t/core-name '{:refer-clojure {:exclude #{dec} :only (inc dec)}} 'inc)))
    (is (nil? (t/core-name '{:refer-clojure {:exclude #{dec} :only (inc dec)}} 'dec)))
    (is (nil? (t/core-name {:locals {'inc t/unknown}} 'inc)))
    (is (nil? (t/core-name {:defined-symbols '#{inc}} 'inc)))))

(deftest safe-unknown
  (is (false? (t/sub? {} t/unknown string-t)))
  (is (true? (t/sub? {} string-t t/unknown)))
  (is (true? (t/sub? {} t/unknown t/unknown)))
  (is (true? (t/sub? {} t/any string-t)))
  (is (true? (t/sub? {} string-t t/any)))
  (is (true? (t/sub? {} t/never string-t)))
  (is (false? (t/sub? {} (t/ref-t :missing) string-t)))
  (is (false? (t/sub? {:specs {:cycle {:type (t/ref-t :cycle)}}}
                          (t/ref-t :cycle) string-t)))
  (is (false? (t/sub? {} {:t :coll :of t/unknown} {:t :coll :of string-t})))
  (is (false? (t/sub? {} (t/union t/unknown string-t) string-t))))

(deftest sub-result-isolates-its-reasons-from-the-caller
  (let [outer (atom #{:prior})]
    (binding [t/*inconclusive* outer]
      (is (= {:status :inconclusive :reasons #{:unknown}}
             (t/sub-result {} t/unknown string-t)))
      (is (= #{:prior} @outer))
      (is (identical? outer t/*inconclusive*)))))

(deftest top-targets-preserve-evidence-and-proof-limits
  (let [tracked {::t/track-bypasses? true}
        proved {:status :proved :reasons #{}}
        unknown {:status :inconclusive :reasons #{:unknown}}]
    (doseq [target [t/unknown t/any]]
      (is (= proved (t/sub-result tracked (t/with-assumption t/any :cast) target)))
      (is (= proved (t/sub-result tracked t/unknown target)))
      (is (= :mismatch (:status (t/sub-result tracked t/nil-t (assoc target :non-nil? true)))))
      (is (= unknown (t/contract-sub-result t/unknown target)))
      (binding [t/*depth* 13]
        (is (= {:status :inconclusive :reasons #{:depth}} (t/sub-result tracked int-t target)))))
    (is (= unknown (t/sub-result tracked t/unknown int-t)))
    (is (= #{:cast} (:assumptions (t/sub-result tracked (t/with-assumption t/any :cast) int-t))))))

(deftest plain-primitive-proofs-respect-constraints-and-trust
  (let [env {::t/track-bypasses? true}
        proved {:status :proved :reasons #{}}
        mismatch {:status :mismatch :reasons #{}}]
    (is (= proved (t/sub-result env int-t number-t)))
    (is (= mismatch (t/sub-result env (t/lit "x") int-t)))
    (is (= proved (t/sub-result env (assoc t/unknown :upper-bound int-t) number-t)))
    (is (= #{:integer-range} (:reasons (t/sub-result env int-t (t/fixed-int-range 0 10)))))
    (is (= #{:string-length} (:reasons (t/sub-result env string-t (assoc string-t :min-count 2)))))
    (is (= mismatch (t/sub-result (assoc env :strict-nil true) (assoc int-t :platform true) number-t)))
    (is (= #{:custom} (:reasons (t/contract-sub-result (assoc t/unknown :contract-reason :custom) int-t))))
    (is (= #{:cast} (:assumptions (t/sub-result env (t/with-assumption t/any :cast) number-t))))
    (binding [t/*depth* 13]
      (is (= #{:depth} (:reasons (t/sub-result env int-t number-t)))))))

(deftest singleton-union-keeps-facts-and-normalizes-its-type
  (let [assumed (t/with-assumption (assoc string-t :platform true) :hint)
        unknown (assoc (t/unknown-from :missing-extern) :upper-bound string-t :non-nil? true :platform true)
        normalized (t/union unknown)]
    (is (= assumed (t/union assumed)))
    (is (= :hint (t/assumption (t/union assumed))))
    (is (= (dissoc unknown :platform) normalized))
    (is (= #{:missing-extern} (t/unknown-origins normalized)))
    (is (= (assoc int-t :platform true)
           (t/union {:t :union :types [t/never int-t int-t] :platform true}))))
  (is (= t/never (t/union))))

(deftest normalized-unions-keep-top-type-and-nullability-precedence
  (let [guarded {:non-nil? true ::t/truthy? true}
        opaque (assoc (t/unknown-from :missing-extern) :non-nil? true ::t/truthy? true)
        known (merge int-t guarded)
        nullable {:t :union :types [known] :platform true}]
    (doseq [type [(t/union opaque known) (t/union known opaque)]]
      (is (= (merge t/unknown guarded) type))
      (is (= #{:missing-extern} (t/unknown-origins type))))
    (is (= t/unknown (t/union opaque int-t)))
    (is (= t/unknown (t/union opaque nullable)))
    (is (= t/any (t/union opaque known t/any)))
    (is (= t/any (t/union t/any known opaque)))
    (is (= #{:missing-extern} (t/unknown-origins (t/union known opaque t/any))))))

(deftest duplicate-primitive-members-preserve-platform-evidence
  (let [duplicate (into {} int-t)
        platform (assoc duplicate :platform true)
        plain (t/union int-t duplicate)
        nullable (t/union int-t platform)]
    (is (identical? int-t plain))
    (is (false? (t/nilable? {:strict-nil true} plain)))
    (is (= platform nullable))
    (is (true? (t/nilable? {:strict-nil true} nullable)))))

(deftest reading-types-preserves-alternatives-and-rigid-bounds
  (let [plain (t/with-assumption string-t :cast)
        platform (assoc string-t :platform true)
        bound (t/union int-t t/nil-t)
        rigid {:t :rigid :bound bound}
        unbounded (assoc rigid :bound t/unknown)
        non-nil (assoc rigid :non-nil? true)
        ref (t/ref-t :fixture/maybe-int)
        env {:specs {:fixture/maybe-int {:type bound}}}
        shape {:t :map :req {:id int-t} :plain-map? true}
        row (t/row-edit (assoc rigid :bound shape) [[:assoc :label string-t]])]
    (is (identical? plain (first (t/read-members {} plain))))
    (is (false? (t/nilable? {} plain)))
    (is (true? (t/nilable? {} t/nil-t)))
    (is (false? (t/nilable? {} platform)))
    (is (true? (t/nilable? {:strict-nil true} platform)))
    (is (true? (t/nilable? env ref)))
    (is (= [rigid] (t/members {} rigid)))
    (is (= [int-t t/nil-t] (t/read-members {} rigid)))
    (is (= [unbounded] (t/read-members {} unbounded)))
    (is (= [int-t] (t/read-members {} non-nil)))
    (is (false? (t/nilable? {} non-nil)))
    (is (= [string-t int-t] (t/read-members {} (t/union string-t non-nil))))
    (is (= {:id int-t :label string-t} (:req (first (t/read-members {} row)))))))

(deftest union-alternatives-expand-only-where-needed
  (let [plain (t/with-assumption string-t :cast)
        flat (t/union plain int-t)
        origin {:reason :unresolved-type :symbol :fixture/missing}
        unresolved (t/with-unknown-source (t/ref-t :fixture/missing) origin)
        with-ref (assoc flat :types [plain unresolved])
        platform-int (assoc int-t :platform true)
        platform-member (assoc flat :types [plain platform-int])
        platform-union (assoc flat :platform true)
        strict {:strict-nil true}]
    (doseq [alternatives [t/members t/read-members]]
      (let [result (alternatives {} flat)]
        (is (= [plain int-t] result))
        (is (= :cast (t/assumption (first result))))
        (let [visited (volatile! [])]
          (first (map #(vswap! visited conj %) result))
          (is (= [plain] @visited))))
      (let [result (alternatives {} with-ref)]
        (is (= [plain t/unknown] result))
        (is (= origin (t/unknown-source (second result)))))
      (is (= [plain platform-int] (alternatives {} platform-member)))
      (is (= [plain int-t t/nil-t] (alternatives strict platform-member)))
      (is (= [plain int-t t/nil-t] (alternatives strict platform-union))))))

(deftest union-branches-retains-the-right-branch-evidence-after-any
  (let [left (t/with-assumption t/any :any)
        right (with-meta (t/union int-t string-t)
                {::t/assumption :cast ::t/unknown-origins #{:missing-extern} ::t/unchecked-contract true})
        result (t/union-branches left right)]
    (is (= t/any result))
    (is (= :any (t/assumption result)))
    (is (= #{:missing-extern} (t/unknown-origins result)))
    (is (true? (::t/unchecked-contract (meta result))))))

(deftest bottom-requires-evidence-even-with-a-type-escape
  (let [tracked {::t/track-bypasses? true}
        explicit (t/with-assumption t/any :any)]
    (is (= :mismatch (:status (t/sub-result tracked explicit t/never))))
    (is (= {:status :inconclusive :reasons #{:unknown}} (t/sub-result tracked t/unknown t/never)))
    (is (= #{:any} (:assumptions (t/sub-result tracked explicit string-t))))
    (is (= #{:any-contract}
           (:assumptions (t/sub-result tracked {:t :coll :of t/any} {:t :coll :of string-t}))))
    (is (nil? (:assumptions (t/sub-result tracked explicit t/unknown))))))

(deftest literal-brand-bases-round-trip
  (let [ctx {:brands true :fail #(throw (ex-info "Unexpected invalid brand" {:form %}))}
        source '(t/brand #{"staff"} :domain/id)
        type (t/parse-type ctx source)]
    (is (= source (read-string (t/show type))))
    (is (= type (t/parse-type ctx (read-string (t/show type)))))))

(deftest finite-proof-budget
  (is (false? (binding [t/*depth* 13] (t/sub? {} string-t string-t))))
  (let [nest (fn [x] (nth (iterate #(hash-map :t :coll :of %) x) 20))]
    (is (false? (t/sub? {} (nest int-t) (nest string-t))))
    ;; A compatible but unproved deep comparison is conservative, too.
    (is (false? (t/sub? {} (nest int-t) (nest number-t)))))
  (let [nest #(nth (iterate (fn [x] {:t :coll :of x}) %) 20)]
    (is (= {:status :inconclusive :reasons #{:depth}}
           (t/sub-result {} (nest int-t) (nest number-t)))))
  (is (= {:status :inconclusive :reasons #{:unknown}}
         (t/sub-result {} t/unknown string-t)))
  (is (= :mismatch (:status (t/sub-result {} int-t string-t))))
  (is (= :proved (:status (t/sub-result {} int-t number-t))))
  (binding [t/*depth* 12]
    (is (= :proved (:status (t/sub-result {} int-t number-t))))
    (is (= {:status :inconclusive :reasons #{:depth}}
           (t/sub-result {} int-t (assoc t/unknown :non-nil? true))))
    (is (= {:status :inconclusive :reasons #{:unknown}}
           (t/sub-result {} (assoc t/unknown :upper-bound int-t) number-t)))))

(deftest function-variance
  (is (true? (t/sub? {} (ft (ar [number-t] int-t)) (ft (ar [int-t] number-t)))))
  (is (false? (t/sub? {} (ft (ar [int-t] int-t)) (ft (ar [number-t] number-t)))))
  (is (false? (t/sub? {} (ft (ar [number-t] number-t)) (ft (ar [int-t] int-t)))))
  (is (false? (t/sub? {} (ft (ar [string-t] t/unknown)) (ft (ar [string-t] string-t)))))
  (is (true? (t/sub? {} (ft (ar [t/unknown] string-t)) (ft (ar [string-t] string-t)))))
  (is (false? (t/sub? {} (ft (ar [string-t] string-t)) (ft (ar [t/unknown] string-t)))))
  (is (true? (t/sub? {} (ft (ar [] int-t)) (t/prim :fn))))
  (is (false? (t/sub? {} (t/prim :fn) (ft (ar [] int-t)))))
  (is (false? (t/sub? {} (ft (ar [] int-t)) (t/class-type "java.lang.String"))))
  (is (true? (t/sub? {} (ft (ar [] int-t)) (t/class-type "clojure.lang.IFn")))))

(deftest arities-and-rest
  (is (false? (t/sub? {} (ft (ar [] int-t)) (ft (ar [int-t] int-t)))))
  (is (true? (t/sub? {} (ft (ar [] int-t) (ar [number-t] int-t))
                         (ft (ar [] number-t) (ar [int-t] number-t)))))
  (is (false? (t/sub? {} (ft (ar [] int-t))
                          (ft (ar [] number-t) (ar [int-t] number-t)))))
  (is (true? (t/sub? {} (ft (rest-ar [] number-t int-t))
                         (ft (ar [int-t int-t] number-t)))))
  (is (false? (t/sub? {} (ft (ar [int-t] int-t))
                          (ft (rest-ar [int-t] int-t int-t)))))
  (is (true? (t/sub? {} (ft (rest-ar [number-t] number-t int-t))
                         (ft (rest-ar [int-t int-t] int-t number-t)))))
  (is (false? (t/sub? {} (ft (rest-ar [int-t int-t] number-t int-t))
                          (ft (rest-ar [int-t] int-t number-t)))))
  (is (false? (t/sub? {} (ft (rest-ar [] int-t int-t))
                          (ft (rest-ar [] number-t number-t)))))
  (testing "overlapping dispatch and keyword arguments are not guessed"
    (is (false? (t/sub? {} (ft (ar [int-t] string-t) (rest-ar [] int-t int-t))
                            (ft (ar [int-t] int-t)))))
    (is (false? (t/sub? {} (ft (assoc (ar [] int-t) :kwargs {:t :map :req {} :opt {}}))
                            (ft (ar [] number-t)))))))
(deftest opaque-function-contracts
  (let [f (ft (assoc (ar [] t/unknown) :kwargs {:t :map :req {} :opt {}}))]
    (is (true? (t/sub? {} f f)))
    (is (= :proved (:status (t/sub-result {} f f))))
    (is (= {:status :inconclusive :reasons #{:unsupported-function}}
           (t/sub-result {} f (ft (ar [] string-t)))))))

(deftest class-resolution-cache-is-local-to-each-loader
  (let [thread (Thread/currentThread)
        original (.getContextClassLoader thread)
        class-name "clojure.lang.RT"]
    (with-open [isolated (URLClassLoader. (make-array URL 0) nil)]
      (binding [t/*class-resolutions* (atom {})]
        (try
          (.setContextClassLoader thread isolated)
          (let [missing (t/load-class-info class-name)]
            (is (= {:reason :class-not-found} missing))
            (is (identical? missing (t/load-class-info class-name)))
            (.setContextClassLoader thread (.getClassLoader clojure.lang.RT))
            (let [resolved (t/load-class-info class-name)]
              (is (= {:class clojure.lang.RT} resolved))
              (is (identical? resolved (t/load-class-info class-name))))
            (.setContextClassLoader thread isolated)
            (is (identical? missing (t/load-class-info class-name))))
          (.setContextClassLoader thread nil)
          (let [bootstrap (t/load-class-info "java.lang.String")]
            (is (= {:class String} bootstrap))
            (is (identical? bootstrap (t/load-class-info "java.lang.String"))))
          (finally (.setContextClassLoader thread original)))))))

(deftest repeated-union-fields-retain-their-invariant-proof
  (let [rows (fn [payload]
               (apply t/union (map (fn [tag]
                                     {:t :map :req (array-map :payload payload :kind (t/lit tag)) :opt {}})
                                   [:a :b :c :d])))
        target (rows (t/union number-t string-t))
        valid (rows (t/union int-t string-t))
        invalid (rows (t/union (t/prim :keyword) string-t))]
    (binding [t/*class-resolutions* (atom {})]
      (is (true? (t/sub-preserving-map-keys? {} valid target)))
      (is (false? (t/sub-preserving-map-keys? {} invalid target)))
      (binding [t/*depth* 12]
        (is (false? (t/sub-preserving-map-keys? {} valid target)))))))


(deftest singleton-unions-keep-evidence-when-growing-an-index
  (let [location {:reason :untyped-parameter :symbol "value" :file "union.clj" :pos {:row 3 :col 4}}
        bound (assoc t/unknown :upper-bound string-t :non-nil? true ::t/truthy? true)
        located (t/with-unknown-source bound location)
        boxed (t/lit (int 3))
        integer (t/lit (long 3))
        keyword (t/lit :sample)
        union (t/union boxed string-t keyword integer string-t)]
    (let [collapsed (t/union located t/never located)]
      (is (= bound collapsed))
      (is (= location (t/unknown-source collapsed))))
    (is (= t/unknown (t/union (assoc {:t :union :types [located]} :platform true))))
    (is (= [boxed string-t keyword] (mapv t/strip (:types union))))
    (is (true? (:ambiguous-number-box? (first (:types union)))))
    (is (= :proved (:status (t/sub-result {} keyword union))))
    (is (= :mismatch (:status (t/sub-result {} (t/lit :other) union))))))

(deftest indexed-unions-keep-colliding-shapes-and-merge-equal-numbers
  (let [a (t/lit "Aa")
        b (t/lit "BB")
        prefix (t/with-assumption (t/union a b) :cast)
        result (t/union prefix (t/lit (int 7)) (t/lit 7N) (t/union b a))]
    (is (= (hash a) (hash b)))
    (is (= ["Aa" "BB" 7] (mapv :val (:types result))))
    (is (:ambiguous-number-box? (peek (:types result))))
    (is (= :cast (t/assumption result)))
    (is (= [a b] (:types (t/union prefix))))
    (is (= [a b] (:types (t/union a b (t/union b a)))))))

(deftest wide-unions-preserve-order-and-merge-member-evidence
  (let [prefix (t/with-assumption (apply t/union (map t/lit (range 8))) :cast)
        suffix (assoc (apply t/union (map t/lit (range 7 40))) :platform true)
        result (t/union prefix t/never suffix (t/lit (int 0)) (t/lit (int 17)))
        members (:types result)
        opaque (t/union result (t/unknown-from :missing-extern))]
    (is (= (vec (range 40)) (mapv :val members)))
    (is (true? (:ambiguous-number-box? (nth members 0))))
    (is (true? (:ambiguous-number-box? (nth members 17))))
    (is (true? (:platform result)))
    (is (= :cast (t/assumption result)))
    (is (= t/unknown opaque))
    (is (= #{:missing-extern} (t/unknown-origins opaque)))
    (is (= :cast (t/assumption opaque)))))

(deftest source-and-assumption-assignments-preserve-type-evidence
  (let [origin {:reason :untyped-parameter :symbol "item" :file "sample.clj" :pos {:row 2 :col 1}}
        previous (assoc-in origin [:pos :row] 1)
        before (t/with-unknown-source (t/unknown-from :untyped-parameter) previous)
        with-assumption (t/with-assumption before :cast)
        result (t/with-unknown-source with-assumption origin)]
    (is (= t/unknown result))
    (is (= previous (t/unknown-source before)))
    (is (= origin (t/unknown-source result)))
    (is (= #{:untyped-parameter} (t/unknown-origins result)))
    (is (= :cast (t/assumption result)))
    (is (identical? result (t/with-assumption result nil)))))

(deftest flat-pairs-match-general-normalization-including-evidence
  (let [origin {:reason :untyped-parameter :symbol "x"}
        inputs [t/never (t/with-assumption t/never :cast) t/nil-t t/any
                t/unknown (t/with-unknown-source t/unknown origin)
                (t/unknown-from :missing-extern) (assoc t/unknown :non-nil? true)
                (t/lit (int 2)) (t/lit 2) (t/lit 2N)
                int-t (assoc int-t :platform true)
                (vary-meta string-t assoc ::t/unchecked-contract :external)
                (t/union int-t string-t)]]
    (binding [*print-meta* true]
      (doseq [left inputs right inputs]
        (is (= (pr-str (#'t/normalize-union [left right]))
               (pr-str (t/union left right))) (pr-str [left right]))))))

(deftest a-concrete-union-does-not-hide-a-single-unknown-source
  (let [source {:reason :untyped-parameter :symbol "x"}
        x (t/with-unknown-source t/unknown source)
        y (t/with-unknown-source t/unknown (assoc source :symbol "y"))
        known (t/union int-t string-t)]
    (doseq [join [(t/union x known) (t/union known x) (t/union x known x)]]
      (is (= t/unknown join))
      (is (= source (t/unknown-source join))))
    (doseq [other [y t/unknown (t/union known (t/ref-t :missing/key))
                   {:t :union :types [int-t y]} {:t :union :types [int-t t/unknown]}]]
      (is (nil? (t/unknown-source (t/union known x other)))))))

(deftest plain-unions-merge-evidence-inside-equal-shapes
  (let [shape (fn [n origin]
                {:t :map
                 :req {:numbers {:t :coll :kind :vector :of (t/lit n)}}
                 :opt {:source (t/with-unknown-source (t/unknown-from origin) {:reason origin})}})
        a (shape (int 42) :missing-extern)
        b (shape 42N :untyped-parameter)]
    (doseq [result [(t/union a b) (t/union b a)
                    (second (:types (t/union t/nil-t a b)))]]
      (is (true? (get-in result [:req :numbers :of :ambiguous-number-box?])))
      (is (= #{:missing-extern :untyped-parameter} (t/unknown-origins (get-in result [:opt :source]))))
      (is (nil? (t/unknown-source (get-in result [:opt :source])))))
    (is (:platform (t/union (assoc a :platform true) b)))
    (is (nil? (t/map-key-presence-source (t/union (t/with-map-key-presence-source a :source {:row 1}) b) :source)))))

(deftest unknown-comparisons-preserve-proof-reasons
  (doseq [env [{} {:strict-nil true ::t/track-bypasses? true}]
          source [t/unknown (t/unknown-from :missing-contract)
                  (assoc t/unknown :non-nil? true) (assoc t/unknown :upper-bound int-t)
                  (assoc t/unknown :platform true)]
          target [t/nil-t t/never t/some-t int-t (t/lit 1) (t/class-type "java.lang.String")
                  {:t :coll :kind :vector :of int-t} {:t :map :req {} :opt {}}
                  {:t :map-of :k string-t :v int-t} (ft (ar [] int-t))
                  {:t :brand :id 'user/id :base int-t} (t/union t/nil-t int-t)]]
    (is (= (#'t/ordinary-proof-result env source target) (t/sub-result env source target))
        (pr-str [source target env])))
  (binding [t/*depth* 13]
    (is (= #{:depth} (:reasons (t/sub-result {} t/unknown int-t))))))
