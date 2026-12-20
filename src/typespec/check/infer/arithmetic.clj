(in-ns 'typespec.check)

(defn- fixed-literal? [type]
  (and (= :lit (:t type)) (int? (:val type)) (not (:ambiguous-number-box? type))))

(defn- fixed-long-bounds? [[lo hi]]
  (<= Long/MIN_VALUE lo hi Long/MAX_VALUE))

(defn- fixed-integer-interval [member]
  (if-let [[lo end] (:int-range member)]
    [lo (dec' end)]
    (when (fixed-literal? member)
      [(:val member) (:val member)])))

(defn- fixed-integer-bounds
  ([ctx type] (fixed-integer-bounds ctx type false))
  ([ctx type require-range?]
   (let [members (t/members (:env ctx) (eff ctx type))]
     (when (or (not require-range?) (some :int-range members))
       (let [bounds (mapv fixed-integer-interval members)]
         (when (and (seq bounds) (every? #(and % (fixed-long-bounds? %)) bounds))
           [(apply min (map first bounds)) (apply max (map second bounds))]))))))

(defn- promoting-unary-bounds [operator [lo hi :as bounds]]
  (case operator
    clojure.core/inc' [(inc' lo) (inc' hi)]
    clojure.core/dec' [(dec' lo) (dec' hi)]
    clojure.core/-' [(-' hi) (-' lo)]
    bounds))

(defn- promoting-binary-bounds [operator [lo hi] [other-lo other-hi]]
  ;; A hash-based case on these three symbols emits a 6,151-slot tableswitch.
  (condp = operator
    'clojure.core/+' [(+' lo other-lo) (+' hi other-hi)]
    'clojure.core/-' [(-' lo other-hi) (-' hi other-lo)]
    'clojure.core/*' (let [products [(*' lo other-lo) (*' lo other-hi)
                                     (*' hi other-lo) (*' hi other-hi)]]
                      [(apply min products) (apply max products)])))

(defn- promoting-range-result [ctx operator inputs]
  (let [[first-bounds & remaining :as bounds] (mapv #(fixed-integer-bounds ctx %) inputs)]
    (when (and first-bounds (every? some? bounds))
      (let [result (if (seq remaining)
                     (reduce (fn [current next-bounds]
                               (let [next-result (promoting-binary-bounds operator current next-bounds)]
                                 (if (fixed-long-bounds? next-result) next-result (reduced nil))))
                             first-bounds remaining)
                     (promoting-unary-bounds operator first-bounds))]
        (when (and result (fixed-long-bounds? result))
          (let [[lo hi] result]
            (t/fixed-int-range lo (inc' hi))))))))

(defn- with-floating-facts [result n]
  (if (number? n)
    (assoc result :floating-kind (guards/floating-kind n)
                  :floating-sign (cond (zero? n) 'zero? (pos? n) 'pos? (neg? n) 'neg? :else :nan))
    result))

(defn- floating-cast-result [ctx operator [input :as inputs] fallback]
  (when (and (= 1 (count inputs)) (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) operator))
    (let [single? (#{'clojure.core/float 'clojure.core/unchecked-float} operator)
          result (if single? (t/class-type "java.lang.Float") (assoc fallback :java-boxed-class "java.lang.Double"))
          value (when (t/literal-number-class input)
                  ((if single? unchecked-float double) (:val input)))]
      (t/with-assumption (with-floating-facts result value) (t/assumption input)))))

(defn- floating-arithmetic-result [ctx operator inputs fallback]
  (let [env (:env ctx)]
    (when (and (builtins/arithmetic-operators operator)
               (not (:guards-disabled? ctx)) (proofs/stable-proof-var? env operator))
      (let [floating? #(or (#{"java.lang.Double" "java.lang.Float"} (:java-boxed-class %))
                           (guards/proves? env % t/floating-type))]
        (if (and (= 1 (count inputs)) (#{'clojure.core/+ 'clojure.core/+' 'clojure.core/* 'clojure.core/*'} operator))
          (when (floating? (first inputs)) (first inputs))
          (when (and (= (t/prim :number) fallback) (some floating? inputs))
            (let [result (assoc (t/prim :double) :java-boxed-class "java.lang.Double")
                  value (when (and (= 1 (count inputs)) (float? (:val (first inputs)))
                                   (not (:ambiguous-number-box? (first inputs)))
                                   (not= 'clojure.core// operator))
                          ((builtins/arithmetic-operators operator) (:val (first inputs))))]
              (t/with-assumption (with-floating-facts result value) (some t/assumption inputs)))))))))

(defn- small-rational? [n]
  (if (ratio? n)
    (and (small-rational? (numerator n)) (small-rational? (denominator n)))
    (and (integer? n) (<= (.bitLength (biginteger n)) 256))))

(defn- big-integer-cast-result [ctx node operator [input :as inputs]]
  (let [value (:val input)]
    (when (and (= 1 (count inputs)) (= :lit (:t input)) (not (:ambiguous-number-box? input))
               (not (:guards-disabled? ctx))
               (every? #(proofs/stable-proof-var? (:env ctx) %)
                       [operator 'clojure.core/decimal? 'clojure.core/float? 'clojure.core/ratio?
                        'clojure.core/number? 'clojure.core/long])
               ;; A short decimal literal can expand to an enormous integer.
               (or (small-rational? value) (float? value)
                   (and (string? value) (<= (count value) 256))
                   (and (decimal? value) (<= -256 (.scale ^java.math.BigDecimal value) 256)
                        (<= (.precision ^java.math.BigDecimal value) 256))))
      (try
        (let [convert (if (= 'clojure.core/bigint operator) bigint biginteger)]
          ;; A bare BigInteger prints like a Long. Keep the JVM class in
          ;; the displayed contract and use the literal for calculations.
          (t/with-assumption (cond-> (t/lit (convert value))
                               (= 'clojure.core/biginteger operator) (assoc :as "java.math.BigInteger"))
                             (t/assumption input)))
        (catch NumberFormatException _
          (report! ctx node "TSP2345" (str (name operator) " cannot convert " (t/show input) " to an integer"))
          t/never)))))

(defn- exact-rational-input? [input]
  (and (= :lit (:t input)) (not (:ambiguous-number-box? input))
       (small-rational? (:val input))))

(defn- arithmetic-result [ctx node operator inputs fallback]
  (when (and (not (:guards-disabled? ctx)) (not (::representative-spread? ctx))
             (proofs/stable-collection-callable? ctx operator) (<= (count inputs) map-path-budget))
    (let [range-op (if (builtins/checked-operators operator)
                     (symbol "clojure.core" (str (name operator) "'"))
                     operator)
          result (cond
                   (and (= 1 (count inputs)) (#{'clojure.core/+' 'clojure.core/*'} range-op))
                   (first inputs)

                   (every? exact-rational-input? inputs)
                   ;; Check every intermediate result. Inlined unchecked math
                   ;; can wrap where a checked call would throw.
                   (try (literal-type (apply (builtins/arithmetic-operators operator) (map :val inputs)))
                        (catch ArithmeticException _
                          (when (and (builtins/checked-operators operator)
                                     (not= operator (proofs/guard-symbol ctx (first (:children node)))))
                            (report! ctx node "TSP2345" (str (name operator) " overflows a long"))
                            t/never)))

                   :else (or (floating-arithmetic-result ctx operator inputs fallback)
                             (when-let [bounded (promoting-range-result ctx range-op inputs)]
                               (cond-> bounded
                                 (builtins/checked-operators operator) (assoc :java-boxed-class "java.lang.Long")))))]
      (when result (t/with-assumption result (some t/assumption inputs))))))

(defn- fixed-abs-result [ctx [input :as inputs]]
  (when (and (= 1 (count inputs)) (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) 'clojure.core/abs))
    (when-let [[lo hi] (fixed-integer-bounds ctx input)]
      ;; abs promotes smaller fixed integers to long. Long/MIN_VALUE
      ;; alone stays negative, outside the image of the other inputs.
      (let [minimum? (= lo Long/MIN_VALUE)
            left (if minimum? (inc Long/MIN_VALUE) (long lo))
            right (long hi)
            magnitude (when (<= left right)
                        (let [lower (max 0 left (- right))
                              upper (max (abs left) (abs right))]
                          (if (= lower upper)
                            (t/lit lower)
                            (assoc (t/fixed-int-range lower (inc' upper)) :java-boxed-class "java.lang.Long"))))]
        (t/with-assumption (if minimum? (t/union (t/lit Long/MIN_VALUE) (or magnitude t/never)) magnitude)
                           (t/assumption input))))))

(defn- fixed-long-input-bounds [ctx input]
  (or (fixed-integer-bounds ctx input)
      (when (= :proved (:status (t/contract-sub-result (:env ctx) (eff ctx input) t/fixed-integer-type)))
        [Long/MIN_VALUE Long/MAX_VALUE])))

(defn- unchecked-fixed-result [ctx operator inputs]
  (let [[promoting arity] (builtins/unchecked-fixed-operators operator)]
    (when (and (= arity (count inputs)) (not (:guards-disabled? ctx))
               (proofs/stable-proof-var? (:env ctx) operator))
      (let [[left right :as bounds] (mapv #(fixed-long-input-bounds ctx %) inputs)]
        (when (every? some? bounds)
          (let [[lo hi :as result-bounds] (if (= 1 arity)
                                          (promoting-unary-bounds promoting left)
                                          (promoting-binary-bounds promoting left right))
                result (if (= lo hi)
                         (t/lit (unchecked-long lo))
                         (assoc (if (and (fixed-long-bounds? result-bounds)
                                         (not= [Long/MIN_VALUE Long/MAX_VALUE] result-bounds))
                                  (t/fixed-int-range lo (inc' hi))
                                  t/fixed-integer-type)
                                :java-boxed-class "java.lang.Long"))]
            (t/with-assumption result (some t/assumption inputs))))))))

(defn- fixed-division-result-bounds [operator [lo hi] [divisor-lo divisor-hi]]
  (case operator
    clojure.core/quot
    (let [divisors (cond-> [divisor-lo divisor-hi]
                     (<= divisor-lo -1 divisor-hi) (conj -1)
                     (<= divisor-lo 1 divisor-hi) (conj 1))
          results (for [value [lo hi], divisor (remove zero? divisors)]
                    (quot (bigint value) (bigint divisor)))]
      [(apply min results) (apply max results)])

    clojure.core/rem
    (let [maximum (dec' (max (abs (bigint divisor-lo)) (abs (bigint divisor-hi))))]
      [(max (-' maximum) (min lo 0)) (min maximum (max hi 0))])

    clojure.core/mod
    [(if (neg? divisor-lo) (inc' divisor-lo) 0)
     (if (pos? divisor-hi) (dec' divisor-hi) 0)]))

(defn- zero-divisor? [ctx input]
  (or (= 'zero? (:floating-sign input))
      (and (= :lit (:t input)) (number? (:val input)) (zero? (:val input)))
      (= [0 0] (fixed-integer-bounds ctx input))))

(defn- division-by-zero [ctx node operator]
  (report! ctx node "TSP2345" (str (name operator) " divisor cannot be zero"))
  t/never)

(defn- exact-division-result [ctx node inputs]
  (when (and (seq inputs) (not (::representative-spread? ctx)) (<= (count inputs) map-path-budget)
             (not (:guards-disabled? ctx)) (proofs/stable-proof-var? (:env ctx) 'clojure.core//))
    (let [unary? (= 1 (count inputs))
          divisors (if unary? inputs (rest inputs))
          index (first (keep-indexed (fn [i ty] (when (zero-divisor? ctx ty) i)) divisors))]
      (cond
        ;; Direct division can inline JVM floating point operations.
        ;; Invoking / as a function always checks for a zero divisor.
        (and index
             (or unary? (not= 'clojure.core// (proofs/guard-symbol ctx (first (:children node))))
                 (every? #(or (and (number? (:val %)) (not (float? (:val %))))
                              (= :proved (:status (t/contract-sub-result (:env ctx) % t/integer-type))))
                         (take (+ 2 index) inputs))))
        (division-by-zero ctx node 'clojure.core//)

        (and (nil? index)
             (every? exact-rational-input? inputs))
        (t/with-assumption (t/lit (apply / (map :val inputs))) (some t/assumption inputs))))))

(defn- rational-result [ctx node operator [input :as inputs]]
  (when (and (= 1 (count inputs)) (not (:guards-disabled? ctx)) (proofs/stable-proof-var? (:env ctx) operator))
    (let [n (:val input)
          result (case operator
                   clojure.core/num input
                   clojure.core/numerator (when (ratio? n) (t/lit (numerator n)))
                   clojure.core/denominator (when (ratio? n) (t/lit (denominator n)))
                   clojure.core/rationalize
                   (cond
                     (or (= :nil (:t input)) (integer? n) (ratio? n)) input
                     (and (float? n) (not (Double/isFinite (double n))))
                     (do (report! ctx node "TSP2345" "rationalize requires a finite number") t/never)
                     ;; Limit decimal expansion for literals with large exponents.
                     (or (float? n) (and (decimal? n) (<= -256 (.scale ^java.math.BigDecimal n) 256)))
                     (t/lit (rationalize n))
                     (t/sub? (:env ctx) input t/integer-type) input
                     (or (t/sub? (:env ctx) input (t/prim :double))
                         (#{"java.math.BigDecimal" "clojure.lang.Ratio"} (:name input)))
                     (t/union t/integer-type (t/class-type "clojure.lang.Ratio"))))]
      (when result (t/with-assumption result (t/assumption input))))))

(defn- fixed-division-result [ctx node operator [numerator denominator :as inputs]]
  (when (and (= 2 (count inputs)) (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) operator))
    (let [left (fixed-long-input-bounds ctx numerator)
          right (fixed-long-input-bounds ctx denominator)]
      (if (zero-divisor? ctx denominator)
        (division-by-zero ctx node operator)
        (when (and left right)
          (let [[lo hi :as bounds]
                (if (and (apply = left) (apply = right)
                         (not (and (= (first left) Long/MIN_VALUE) (= (first right) -1))))
                  (let [value ((builtins/fixed-division-operators operator) (first left) (first right))]
                    [value value])
                  (fixed-division-result-bounds operator left right))]
            (when (fixed-long-bounds? bounds)
              (t/with-assumption (if (= lo hi) (t/lit (long lo)) (t/fixed-int-range lo (inc' hi)))
                                 (some t/assumption inputs)))))))))

(defn- fixed-extremum-result [ctx operator inputs]
  (when (and (<= 2 (count inputs) map-path-budget) (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) operator))
    (let [bounds (mapv #(fixed-long-input-bounds ctx %) inputs)]
      (when (every? some? bounds)
        (let [extremum (builtins/fixed-extremum-operators operator)
              lo (apply extremum (map first bounds))
              hi (apply extremum (map second bounds))]
          (when-not (and (= lo Long/MIN_VALUE) (= hi Long/MAX_VALUE))
            (t/with-assumption (t/fixed-int-range lo (inc' hi)) (some t/assumption inputs))))))))

(defn- comparison-facts [ctx operator inputs]
  (when (and (<= 1 (count inputs) map-path-budget)
             (not (:guards-disabled? ctx)) (not (::representative-spread? ctx))
             (proofs/stable-collection-callable? ctx operator))
    (comparison/analyze
     (symbol (name operator))
     (map (fn [input]
            (let [type (eff ctx input)]
              {:bounds (fixed-long-input-bounds ctx type)
               :literal (when (and (= :lit (:t type)) (not (:ambiguous-number-box? type)))
                          (:val type))}))
          inputs))))

(defn- compared-arguments [ctx {operator ::arithmetic-operator captured :captured-args deferred :deferred-call} args]
  ;; Argument expressions have already been checked eagerly. Only the numeric
  ;; requirement stops after the first definitely false comparison.
  (let [operator (or operator (when (= :arithmetic (:op deferred)) (:operator deferred)))]
    (or (when (and operator (builtins/fixed-order-operators operator)
                   (> (+ (count captured) (count args)) 2))
          (let [inputs (if captured (into captured args) args)]
            (when-not (some t/assumption inputs)
              (when-let [n (:checked (comparison-facts ctx operator inputs))]
                (take (- n (count captured)) args)))))
        args)))

(defn- fixed-order-result [ctx operator inputs]
  (let [result (:result (comparison-facts ctx operator inputs))]
    (when (some? result)
      (t/with-assumption (t/lit result) (some t/assumption inputs)))))

(defn- fixed-bitwise-result-bounds [operator [[lo hi] [distance-lo distance-hi] :as bounds]]
  (case operator
    clojure.core/bit-and
    (when-let [masks (seq (keep (fn [[lower upper]] (when (<= 0 lower) upper)) bounds))]
      [0 (apply min masks)])

    clojure.core/bit-not
    [(bit-not (long hi)) (bit-not (long lo))]

    (clojure.core/bit-shift-right clojure.core/unsigned-bit-shift-right)
    (when (= distance-lo distance-hi)
      (let [distance (bit-and (long distance-lo) 63)
            shift (builtins/fixed-bitwise-operators operator)]
        (if (and (= 'clojure.core/unsigned-bit-shift-right operator) (pos? distance) (neg? lo) (<= 0 hi))
          [0 (shift -1 distance)]
          [(shift (long lo) distance) (shift (long hi) distance)])))

    nil))

(defn- fixed-bitwise-result [ctx operator inputs]
  (let [arity (count inputs)]
    (when (and (not (:guards-disabled? ctx))
               (proofs/stable-proof-var? (:env ctx) operator)
               (case operator
                 clojure.core/bit-not (= 1 arity)
                 (clojure.core/bit-and clojure.core/bit-or clojure.core/bit-xor clojure.core/bit-and-not)
                 (<= 2 arity map-path-budget)
                 (= 2 arity)))
      (let [bounds (mapv #(fixed-long-input-bounds ctx %) inputs)]
        (when (every? some? bounds)
          (when-let [result (if (every? #(apply = %) bounds)
                              (t/lit (apply (builtins/fixed-bitwise-operators operator) (map #(long (first %)) bounds)))
                              (when-let [[lo hi] (fixed-bitwise-result-bounds operator bounds)]
                                (cond
                                  (= lo hi) (t/lit (long lo))
                                  (not (and (= lo Long/MIN_VALUE) (= hi Long/MAX_VALUE)))
                                  (t/fixed-int-range lo (inc' hi)))))]
            (t/with-assumption result (some t/assumption inputs))))))))

(defn- integral-cast-result [ctx operator [input :as inputs]]
  (when (and (= 1 (count inputs)) (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) operator))
    (let [[minimum maximum :as target-bounds] (builtins/integral-cast-bounds operator)
          [input-lo input-hi :as input-bounds] (or (t/character-bounds input) (fixed-long-input-bounds ctx input))
          ;; Narrowing casts may inline unchecked conversions. Both paths agree
          ;; on fixed integers that already fit the target.
          [lo hi] (if (and input-bounds (<= minimum input-lo input-hi maximum)) input-bounds target-bounds)
          result (if (and (= lo Long/MIN_VALUE) (= hi Long/MAX_VALUE))
                   t/fixed-integer-type
                   (t/fixed-int-range lo (inc' hi)))
          ^Class box (primitive-boxes (symbol (name operator)))]
      (t/with-assumption (assoc result :java-boxed-class (.getName box)) (t/assumption input)))))

(defn- checked-cast-result [ctx node operator [input :as inputs] at]
  (let [value (or (when-not (= 'clojure.core/float operator) (t/character-value input))
                  (when (t/literal-number-class input) (:val input)))
        direct? (= operator (proofs/guard-symbol ctx (first (:children node))))]
    (when (and (= 1 (count inputs)) (some? value) (not (:guards-disabled? ctx))
               (proofs/stable-proof-var? (:env ctx) operator)
               (or (char? value) (small-rational? value) (float? value)
                   (and (decimal? value) (<= -256 (.scale ^java.math.BigDecimal value) 256)
                        (<= (.precision ^java.math.BigDecimal value) 256))))
      (let [cast (case operator
                   clojure.core/char char clojure.core/unchecked-char unchecked-char
                   clojure.core/byte byte clojure.core/short short
                   clojure.core/int int clojure.core/long long clojure.core/float float)
            converted (try (cast value)
                           (catch ArithmeticException _ nil)
                           (catch IllegalArgumentException _ nil))]
        (cond
          (char? converted) (t/with-assumption (t/character-literal converted) (t/assumption input))
          (some? converted)
          (when (integer? converted)
            (t/with-assumption
             (assoc (t/fixed-int-range (long converted) (inc' (long converted)))
                    :java-boxed-class (.getName (class converted)))
             (t/assumption input)))
          ;; The compiler may inline unchecked byte, short, int and float
          ;; conversions. longCast is always checked, even when inlined.
          (or (not direct?) (= 'clojure.core/long operator))
          (do (report! ctx (or at node) "TSP2345"
                       (str (name operator) " cannot represent " (pr-str value)))
              t/never))))))

(defn- unchecked-cast-result [ctx operator [input :as inputs] fallback]
  (when (and (= 1 (count inputs)) (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) operator))
    (let [target (builtins/unchecked-casts operator)
          box (.getName ^Class (primitive-boxes target))
          cast (case target byte unchecked-byte short unchecked-short int unchecked-int long unchecked-long nil)
          result (cond
                   (and cast (t/character-value input)) (t/lit (cast (t/character-value input)))
                   (and (= 'int target) (t/character-bounds input))
                   (let [[lo hi] (t/character-bounds input)] (t/fixed-int-range lo (inc hi)))
                   (and cast (= :lit (:t input)) (number? (:val input)) (not (:ambiguous-number-box? input)))
                   (t/lit (cast (:val input)))
                   cast
                   (integral-cast-result ctx (symbol "clojure.core" (name target)) inputs)
                   :else fallback)]
      (t/with-assumption (assoc (or result fallback) :java-boxed-class box) (t/assumption input)))))

(defn- int-operand-bounds [ctx input]
  ;; The -int arithmetic functions check the conversion before wrapping the result.
  (cond
    (and (= :lit (:t input)) (number? (:val input)) (not (:ambiguous-number-box? input)))
    (try (let [n (int (:val input))] [n n])
         (catch ArithmeticException _ :overflow)
         (catch IllegalArgumentException _ :overflow))
    :else
    (let [[lo hi] (or (fixed-long-input-bounds ctx input) [Integer/MIN_VALUE Integer/MAX_VALUE])]
      (if (or (> lo Integer/MAX_VALUE) (< hi Integer/MIN_VALUE))
        :overflow
        [(max Integer/MIN_VALUE lo) (min Integer/MAX_VALUE hi)]))))

(defn- unchecked-int-result [ctx node operator inputs]
  (when (and (not (:guards-disabled? ctx)) (proofs/stable-proof-var? (:env ctx) operator)
             (= (count inputs) (count (get-in core/table [operator :arities 0 :params]))))
    (let [op (builtins/unchecked-int-operators operator)
          [left right :as bounds] (mapv #(int-operand-bounds ctx %) inputs)]
      (cond
        (some #{:overflow} bounds)
        (do (report! ctx node "TSP2345" (str (name operator) " operand is outside the int range")) t/never)
        (and (builtins/fixed-division-operators op) (= [0 0] right))
        (division-by-zero ctx node operator)
        :else
        (let [[lo hi] (cond
                        (not right) (promoting-unary-bounds op left)
                        (and (builtins/fixed-division-operators op) (every? #(apply = %) bounds))
                        (let [n ((builtins/fixed-division-operators op) (long (first left)) (long (first right)))] [n n])
                        (builtins/fixed-division-operators op) (fixed-division-result-bounds op left right)
                        :else (promoting-binary-bounds op left right))
              result (cond
                       (= lo hi) (t/lit (unchecked-int lo))
                       (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE) (t/fixed-int-range lo (inc' hi))
                       :else (t/fixed-int-range Integer/MIN_VALUE (inc' Integer/MAX_VALUE)))]
          (t/with-assumption (assoc result :java-boxed-class "java.lang.Integer") (some t/assumption inputs)))))))
