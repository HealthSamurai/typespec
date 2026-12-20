(ns typespec.case-narrowing-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]))

(def ^:private specs
  "(ns example.events (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
   (s/def :text/kind #{:text :markdown})
   (s/def :text/payload string?)
   (s/def :count/kind #{:count})
   (s/def :count/payload int?)
   (s/def ::text (s/keys :req-un [:text/kind :text/payload]))
   (s/def ::count (s/keys :req-un [:count/kind :count/payload]))
   (s/def ::event (s/or :string ::text :number ::count))
   (s/fdef render :args (s/cat :event ::event) :ret string?)\n")

(deftest boolean-identity-predicates-refine-literals-and-stable-bindings
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::value (s/or :on true? :off false? :label string? :absent nil?))
(s/fdef on-label :args (s/cat :value true?) :ret string?)
(defn on-label [_] \"on\")
(s/fdef off-label :args (s/cat :value false?) :ret string?)
(defn off-label [_] \"off\")
(defn off? [value] (false? value))")
        client (parse/parse-string "client.clj" "(ns client (:require [clojure.spec.alpha :as s] [api :as a]))
(s/fdef label :args (s/cat :value ::a/value) :ret string?)
(defn label [value]
  (let [off? (false? value)]
    (cond off? (a/off-label value)
          (true? value) (a/on-label value)
          (nil? value) \"missing\"
          :else (subs value 0))))
(s/fdef named :args (s/cat :value ::a/value) :ret string?)
(defn named [value] (if (a/off? value) (a/off-label value) \"other\"))
(s/fdef wrong :args (s/cat :value ::a/value) :ret string?)
(defn wrong [value] (if (true? value) (a/off-label value) \"other\"))
(s/fdef boxed :args (s/cat :value boolean?) :ret string?)
(defn boxed [value] (if (false? value) \"off\" (a/on-label value)))
(if (false? (Boolean. false)) (inc \"unreachable\") :ok)
(if (true? true) :ok (inc \"unreachable\"))
(if (false? nil) (inc \"unreachable\") :ok)
(let [false? (constantly true)] (when (false? 1) (inc \"bad\")))")
        result (check/check-files [api client] {})
        issues (:diagnostics result)]
    (is (= [["client.clj" 12 "TSP2345"] ["client.clj" 14 "TSP2345"] ["client.clj" 18 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [boxed (Boolean. false)]
    (is (boolean? boxed))
    (is (= false boxed))
    (is (not (false? boxed)))
    (is (not (true? boxed)))))

(deftest identity-checks-narrow-keyword-sentinels-and-nil
  (let [file (parse/parse-string "selection.clj" "(ns selection (:require [clojure.spec.alpha :as s]))
(defn choose [^long n] (if (neg? n) :found n))
(defn matched [^long n]
  (let [value (choose n)] (if (identical? value :found) 0 (inc value))))
(defn reversed [^long n]
  (let [value (choose n)] (if (identical? :found value) 0 (inc value))))
(defn wrong-sentinel [^long n]
  (let [value (choose n)] (if (identical? value :other) 0 (inc value))))
(defn wrong-branch [^long n]
  (let [value (choose n)] (if (identical? value :found) (inc value) 0)))
(defn opaque-keyword {:t/sig '[(t/or keyword? int?) :-> number?]} [value]
  (if (identical? value :found) 0 (inc value)))
(defn nil-or-int {:t/sig '[(s/nilable int?) :-> int?]} [value]
  (if (identical? value nil) 0 (inc value)))
(defn shadowed [^long n]
  (let [value (choose n) identical? (constantly false)] (if (identical? value :found) 0 (inc value))))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[8 "TSP2345"] [10 "TSP2345"] [12 "TSP2345"] [16 "TSP2345"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues)))))
  (let [choose #(if (neg? %) :found %)]
    (is (= [0 3] (mapv #(let [value (choose %)] (if (identical? value :found) 0 (inc value))) [-1 2])))
    (is (thrown? ClassCastException
                 (let [value (choose -1)] (if (identical? value :other) 0 (inc value)))))))

(deftest equality-correlates-nullable-locals-across-branches
  (let [contracts (parse/parse-string "contracts.clj"
                    "(ns contracts (:require [clojure.spec.alpha :as s]))
(s/def ::label (s/nilable string?))
(s/def ::flag (s/nilable boolean?))
(s/fdef text :args (s/cat :value string?) :ret string?)
(defn text [value] (subs value 0))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [clojure.spec.alpha :as s] [contracts :as c]))
(s/fdef changed :args (s/cat :before ::c/label :after ::c/label))
(defn changed [before after]
  (when (not= before after)
    (cond
      (and (nil? after) before) (c/text before)
      (and after (nil? before)) (c/text after)
      :else (str (c/text before) (c/text after)))))
(s/fdef equal :args (s/cat :a ::c/label :b ::c/label))
(defn equal [a b]
  (when (= a b) (if (some? a) (c/text b) (c/text b))))
(s/fdef unguarded :args (s/cat :a ::c/label :b ::c/label))
(defn unguarded [a b] (when (nil? a) (c/text b)))
(s/fdef shadowed :args (s/cat :a ::c/label :b ::c/label :c ::c/label))
(defn shadowed [a b c]
  (when (not= a b) (let [a c] (when (nil? a) (c/text b)))))
(s/fdef false-value :args (s/cat :text ::c/label :flag ::c/flag))
(defn false-value [text flag]
  (when (not= text flag)
    (cond (and (nil? text) flag) :done
          :else (c/text text))))
(s/fdef custom-equality :args (s/cat :a (s/nilable Object) :b ::c/label))
(defn custom-equality [a b]
  (when (= a b) (when (and (nil? b) (some? a)) (c/text 42))))")
        issues (:diagnostics (check/check-files [client contracts] {}))]
    (is (= [["client.clj" 11 50 "TSP2531"] ["client.clj" 13 46 "TSP2531"]
            ["client.clj" 16 54 "TSP2531"] ["client.clj" 21 25 "TSP2531"]
            ["client.clj" 24 56 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) issues))
        (pr-str issues)))
  (let [equals-nil (proxy [Object] [] (equals [value] (nil? value)))]
    (is (= equals-nil nil))
    (is (not (= nil equals-nil)))))

(deftest equality-with-class-refines-the-value-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef text :args (s/cat :value string?) :ret string?)
(defn text [value] (str/trim value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(defn render [value] (when (= (class value) String) (a/text value)))
(s/fdef choose :args (s/cat :value (s/or :text string? :number int?)) :ret any?)
(defn choose [value] (if (= String (class value)) (a/text value) (inc value)))
(defn wrong [value] (when (= (class value) String) (inc value)))
(s/fdef inherited :args (s/cat :value java.util.Date) :ret number?)
(defn inherited [value] (if (= (class value) java.util.Date) 0 (inc value)))
(defn metadata-type [value] (when (= (type value) String) (a/text value)))
(defn covariant [^\"[Ljava.lang.String;\" values]
  (if (not= (class values) Object/1) (inc values) 0))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP210-01"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [date (java.sql.Date. 0)
        strings (into-array String ["x"])
        tagged (with-meta 'metadata {:type String})]
    (is (instance? java.util.Date date))
    (is (not= java.util.Date (class date)))
    (is (instance? (class (object-array 0)) strings))
    (is (not= (class (object-array 0)) (class strings)))
    (is (= String (type tagged)))
    (is (not= String (class tagged)))))

(deftest equality-with-quoted-symbol-refines-a-spec-variant
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def :text/kind '#{label})
(s/def :text/value string?)
(s/def :count/kind '#{count})
(s/def :count/value int?)
(s/def ::text (s/keys :req-un [:text/kind :text/value]))
(s/def ::count (s/keys :req-un [:count/kind :count/value]))
(s/def ::event (s/or :text ::text :count ::count))
(s/fdef render :args (s/cat :event ::event) :ret string?)
(defn render [{:keys [kind value]}]
  (if (= kind 'label) (subs value 0) (str (inc value))))
(s/fdef render-again :args (s/cat :event ::event) :ret string?)
(defn render-again [event]
  (if (not= (quote label) (:kind event))
    (str (inc (:value event)))
    (subs (:value event) 0)))
(s/fdef wrong :args (s/cat :event ::event) :ret any?)
(defn wrong [{:keys [kind value]}] (when (= kind 'label) (inc value)))
(s/fdef conditional :args (s/cat :event ::event :label symbol?) :ret any?)
(defn conditional [{:keys [kind value]} label]
  (if (= kind label) (inc value) 0))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render {:kind 'label :value \"hello\"})
(a/render-again {:kind 'count :value 1})
(a/render {:kind 'label :value 1})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 18 "TSP2345"] ["api.clj" 21 "TSP2345"]
            ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(defn- checked [source]
  (check/check-files [(parse/parse-string "events.clj" (str specs source))] {:strict true :strict-nil true}))

(defn- diagnostics [source]
  (:diagnostics (checked source)))

(deftest case-reads-variant-types-from-spec
  (doseq [source ["(defn render [event]
                    (case (:kind event)
                      (:text :markdown) (str/upper-case (:payload event))
                      :count (str (inc (:payload event)))))"
                  "(defn render [{:keys [kind payload]}]
                    (case kind
                      (:text :markdown) (str/upper-case payload)
                      (str (inc payload))))"
                  "(defn render [event]
                    (let [{tag :kind :keys [payload]} event]
                      (case tag
                        (:text :markdown) (str/upper-case (:payload event))
                        (str (inc payload)))))"
                  "(defn render [{:keys [payload] :as event}]
                    (case (:kind event)
                      :count (str (inc payload))
                      (str/upper-case payload)))"
                  "(defn render [event]
                    (case (:kind event)
                      :count (str (inc (:payload event)))
                      (let [{:keys [payload]} event] (str/upper-case payload))))"
                  "(defn- render-if-valid ^String [event]
                    (if (s/valid? ::event event)
                      (let [{:keys [kind payload]} event]
                        (case kind
                          (:text :markdown) (str/upper-case payload)
                          :count (str (inc payload))))
                      \"invalid\"))"]]
    (is (empty? (diagnostics source)) source)))

(deftest case-diagnoses-wrong-payload-and-missing-tags
  (let [ds (diagnostics "(defn render [event]
                            (case (:kind event)
                              :text (str (inc (:payload event)))
                              :wrong (str/trim 1)
                              :count (str (inc (:payload event)))))")]
    (is (= ["TSP8001" "TSP2345" "TSP2678"] (mapv :code ds)) (pr-str ds))
    (is (str/includes? (:message (first ds)) ":markdown"))
    (is (str/includes? (:message (last ds)) ":wrong"))))

(deftest case-keeps-all-variants-sharing-a-tag
  (let [ds (diagnostics
            "(s/def :number/kind #{:text})
             (s/def ::number-text (s/keys :req-un [:number/kind :count/payload]))
             (s/def ::event (s/or :string ::text :number ::number-text))
             (defn render [event]
               (case (:kind event)
                 :text (str/trim (:payload event))
                 (str/trim (:payload event))))")]
    (is (= ["TSP2345"] (mapv :code ds)) (pr-str ds))))

(deftest case-narrows-tag-values-and-leaves-other-scopes-alone
  (let [source "(defn render [{:keys [kind payload] :as event}]
                  (case kind
                    :text (name (:kind event))
                    :markdown (str/upper-case payload)
                    :count (str (inc payload))))"
        res (checked source)
        line (nth (str/split-lines source) 2)
        row (+ (count (str/split-lines specs)) 3)
        col (inc (str/index-of line "(:kind event)"))]
    (is (empty? (:diagnostics res)))
    (is (= ":text" (main/type-at res "events.clj" row col))))
  (testing "a new binding with the same name keeps its own type"
    (let [ds (diagnostics "(defn render [{:keys [kind payload] :as event}]
                              (let [payload 1 event {:payload 1}]
                                (case kind
                                  (:text :markdown) (str/trim payload)
                                  (str/trim (:payload event)))))")]
      (is (= ["TSP2345" "TSP2345"] (mapv :code ds)) (pr-str ds))))
  (testing "narrowing is local to the case branch"
    (let [ds (diagnostics "(defn render [{:keys [kind payload]}]
                              (case kind (:text :markdown) (str/trim payload) (str (inc payload)))
                              (str/trim payload))")]
      (is (= ["TSP2345"] (mapv :code ds)) (pr-str ds)))))

(deftest case-only-correlates-required-finite-tags
  (doseq [event ["(s/or :string ::text :number (s/keys :req-un [:count/payload] :opt-un [:count/kind]))"
                 "(s/or :string ::text :number (s/keys :req-un [:open/kind :count/payload]))"
                 "(s/nilable ::text)"]]
    (let [ds (diagnostics (str "(s/def :open/kind keyword?) (s/def ::event " event ")
                               (defn render [event] (case (:kind event) :text (str/trim (:payload event)) \"other\"))"))]
      (is (= [(if (= "(s/nilable ::text)" event) "TSP2531" "TSP2345")] (mapv :code ds)) (pr-str ds)))))

(deftest case-supports-nil-and-integer-tag-domains
  (is (empty? (diagnostics "(s/def :text/kind (s/nilable #{:text}))
                            (defn render [event]
                              (case (:kind event)
                                (nil :text) (str/upper-case (:payload event))
                                :count (str (inc (:payload event)))))")))
  (is (empty? (diagnostics "(s/def :text/kind #{-1}) (s/def :count/kind #{1})
                            (defn render [event]
                              (case (:kind event)
                                -1 (str/upper-case (:payload event))
                                1 (str (inc (:payload event)))))")))
  (testing "hash case can miss a numerically equal value, so the default can still run"
    (let [ds (diagnostics "(s/def :text/kind #{1.0M}) (s/def ::event ::text)
                            (defn render [event]
                              (case (:kind event) 1.0M \"matched\" (str/trim 42)))")]
      (is (= ["TSP2345"] (mapv :code ds)) (pr-str ds)))))

(deftest case-reports-impossible-tags-including-non-text-domains
  (testing "nil is a possible tag and the typo suggestion uses the textual alternative"
    (let [ds (diagnostics "(s/def :text/kind (s/nilable #{:text})) (s/def ::event ::text)
                            (defn render [event]
                              (case (:kind event) nil \"none\" :tex \"text\" \"other\"))")]
      (is (= ["TSP2678"] (mapv :code ds)) (pr-str ds))
      (is (str/ends-with? (:message (first ds)) "Did you mean :text?"))))
  (testing "invalid tags still get diagnostics for boolean and integer alternatives"
    (doseq [[domain body] [["boolean?" "true \"yes\" false \"no\" :unknown \"other\""]
                           ["#{0 1}" "0 \"off\" 1 \"on\" 2 \"other\""]]]
      (let [ds (diagnostics (str "(s/def ::event " domain ") (defn render [event] (case event " body "))"))]
        (is (= ["TSP2678"] (mapv :code ds)) (pr-str ds))
        (is (not (str/includes? (:message (first ds)) "Did you mean"))))))
  (testing "a valid nil tag still participates in exhaustiveness"
    (is (empty? (diagnostics "(s/def :text/kind (s/nilable #{:text})) (s/def ::event ::text)
                               (defn render [event] (case (:kind event) nil \"none\" :text \"text\"))")))))

(deftest local-callback-case-labels-reflect-all-checked-invocations
  (let [file (parse/parse-string "dispatch.clj" "(ns dispatch)
(let [choose (fn [tag] (case tag :read (inc \"bad\") :write 2 :typo 3))]
  [(choose :read) (choose :write)])
(letfn [(use-it [] (choose :read)) (choose [tag] (case tag :read 1 :write 2))]
  [(use-it) (choose :write)])
(defn with-unknown [tag]
  (let [choose (fn [key] (case key :read 1 :write 2))]
    [(choose :read) (choose tag)]))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= ["TSP2345" "TSP2678"] (mapv :code issues)) (pr-str issues))
    (is (str/includes? (:message (second issues)) ":typo"))))

(deftest equality-refines-both-branches-and-cond-residue
  (doseq [body ["(if (= :count (:kind event))
                    (str (inc (:payload event)))
                    (str/upper-case (:payload event)))"
                "(let [{:keys [kind payload]} event]
                    (cond (= kind :text) (str/upper-case payload)
                          (= :markdown kind) (str/upper-case payload)
                          (= kind :count) (str (inc payload))))"
                "(if (or (= (:kind event) :text) (= (:kind event) :markdown))
                    (str/upper-case (:payload event))
                    (str (inc (:payload event))))"
                "(if (and (not (= (:kind event) :text)) (not= :other :count)
                           (not (= (:kind event) :markdown)))
                    (str (inc (:payload event)))
                    (str/upper-case (:payload event)))"
                "(let [numeric (= (:kind event) :count)]
                    (if numeric (str (inc (:payload event))) (str/upper-case (:payload event))))"]]
    (let [ds (diagnostics (str "(defn render [event] " body ")"))]
      (is (empty? ds) (pr-str {:body body :diagnostics ds}))))
  (testing "a reachable cond fallthrough returns nil"
    (let [ds (diagnostics "(defn render [{:keys [kind payload]}]
                             (cond (= kind :text) (str/upper-case payload)
                                   (= kind :count) (str (inc payload))))")]
      (is (= ["TSP2322"] (mapv :code ds)) (pr-str ds)))))

(deftest nested-tag-paths-and-aliases
  (doseq [body ["(if (= :count (get-in event [:meta :kind]))
                    (str (inc (get-in event [:meta :payload])))
                    (str/upper-case (:payload (:meta event))))"
                "(let [meta (get event :meta) tag (:kind meta)]
                    (case tag
                      :count (str (inc (:payload meta)))
                      (str/upper-case (get-in event [:meta :payload]))))"
                "(let [{{:keys [kind payload]} :meta} event]
                    (if (= kind :count) (str (inc payload)) (str/upper-case payload)))"
                "(case (:kind (:meta event))
                    (:text :markdown) (str/upper-case (:payload (:meta event)))
                    :count (str (inc (:payload (:meta event)))))"]]
    (let [ds (diagnostics (str "(s/def :envelope/meta ::event)
                                (s/def ::envelope (s/keys :req-un [:envelope/meta]))
                                (s/fdef render :args (s/cat :event ::envelope) :ret string?)
                                (defn render [event] " body ")"))]
      (is (empty? ds) (pr-str {:body body :diagnostics ds})))))

(deftest predicate-combinations-refine-both-branches
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::value (s/or :string string? :keyword keyword? :integer int?))
(s/fdef render :args (s/cat :value ::value) :ret string?)
(defn render [value]
  (let [named? ((some-fn string? keyword?) value)]
    (if named? (name value) (str (inc value)))))
(s/fdef wrong :args (s/cat :value ::value) :ret string?)
(defn wrong [value]
  (if ((every-pred some? string?) value) (str (inc value)) \"ok\"))
(s/fdef shadowed :args (s/cat :value ::value :some-fn any?) :ret string?)
(defn shadowed [value some-fn]
  (if ((some-fn string? keyword?) value) (name value) \"ok\"))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render \"text\")
(a/render :label)
(a/render 9)
(a/render nil)")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 9 "TSP2345"] ["api.clj" 12 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (str/includes? (:message (first issues)) "string?"))))

(deftest numeric-class-predicates-refine-calls-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef scale :args (s/cat :value decimal?) :ret int?)
(defn scale [^java.math.BigDecimal value] (.scale value))
(s/fdef ratio-value :args (s/cat :value ratio?) :ret ratio?)
(defn ratio-value [value] value)
(s/fdef rational-value :args (s/cat :value rational?) :ret rational?)
(defn rational-value [value] value)")
        client (parse/parse-string "client.clj"
                  "(ns client (:require [clojure.spec.alpha :as s] [api :as a]))
(s/fdef scale :args (s/cat :value number?))
(defn scale [value]
  (let [decimal-value? (decimal? value)]
    (when decimal-value? (a/scale value))))
(s/fdef narrow :args (s/cat :value number?))
(defn narrow [value]
  (when (ratio? value) (a/ratio-value value))
  (when (rational? value) (a/rational-value value)))
(s/fdef wrong :args (s/cat :value number?))
(defn wrong [value] (when (decimal? value) (a/ratio-value value)))
(s/fdef floating :args (s/cat :value double?))
(defn floating [value] (when (rational? value) (a/ratio-value \"unreachable\")))
(s/fdef shadow :args (s/cat :value number?))
(defn shadow [value] (let [ratio? (constantly true)] (when (ratio? value) (a/ratio-value value))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 11 "TSP2345"] ["client.clj" 15 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest integer-predicate-narrows-ordinary-and-arbitrary-precision-values
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [clojure.spec.alpha :as s]))
(s/def :payload/value (s/or :integer integer? :text string?))
(s/def ::input (s/keys :req-un [:payload/value]))
(s/fdef render :args (s/cat :input ::input) :ret string?)
(defn render [{:keys [value] :as input}]
  (let [whole? (integer? value)]
    (if whole? (str (inc (:value input))) (subs (:value input) 0))))
(defn canonical [value] (when (integer? value) (int value)))
(s/fdef wrong :args (s/cat :input ::input) :ret any?)
(defn wrong [input] (when (integer? (:value input)) (subs (:value input) 0)))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render {:value (java.math.BigInteger. \"17\")})
(a/render {:value \"label\"})
(a/render {:value 1.5})
(a/canonical (clojure.lang.BigInt/fromLong 17))")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 10 "TSP2345"] ["client.clj" 4 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest integer-predicate-keeps-possible-collection-overlap
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef size :args (s/cat :value vector?) :ret string?)
(defn size [value] (if (integer? value) (str (inc \"defect\")) \"vector\"))
(s/fdef string-size :args (s/cat :value string?) :ret string?)
(defn string-size [value] (if (integer? value) (str (inc \"unreachable\")) value))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/size [:value])
(a/string-size \"text\")
(a/size 1.5)")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [number-vector (proxy [java.math.BigInteger clojure.lang.IPersistentVector] ["3"]
                        (count [] 1))]
    (is (integer? number-vector))
    (is (vector? number-vector))
    (is (= 1 (count number-vector)))))

(deftest literal-set-guards-refine-only-truthy-members
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::kind #{:query :native})
(s/fdef normalized :args (s/cat :value (s/nilable keyword?)) :ret (s/nilable ::kind))
(defn normalized [value] (when (#{:query :native} value) value))
(s/fdef safe :args (s/cat :value (s/or :kind ::kind :flag boolean? :absent nil?))
  :ret (s/nilable ::kind))
(defn safe [value]
  (let [recognized (#{:query :native false nil} value)]
    (when recognized value)))
(s/fdef inverse :args (s/cat :value (s/or :kind ::kind :number int?)) :ret number?)
(defn inverse [value] (if (#{:query :native} value) 0 (inc value)))
(s/fdef wrong :args (s/cat :value (s/or :kind ::kind :number int?)) :ret number?)
(defn wrong [value] (if (#{:query :native} value) (inc value) 0))
(def chosen 2)
(s/fdef computed :args (s/cat :value int?) :ret number?)
(defn computed [value] (if (#{chosen :query} value) (inc \"reachable\") value))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/normalized :query)
(a/normalized nil)
(a/safe false)
(a/safe :native)
(a/safe :unknown)
(a/inverse 2)")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 13 "TSP2345"] ["api.clj" 16 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= [:query nil nil nil]
         (mapv #(when (#{:query false nil} %) %) [:query false nil :unknown]))))

(deftest case-on-count-refines-branches-and-the-default-length
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::many (s/coll-of string? :kind sequential? :min-count 2))
(s/fdef combine :args (s/cat :items ::many) :ret string?)
(defn combine [items] (subs (nth items 0) 0))
(s/def ::input (s/nilable (s/coll-of string? :kind vector?)))
(s/fdef render :args (s/cat :items ::input) :ret string?)
(defn render [items]
  (case (count items) 0 \"none\" 1 (subs (nth items 0) 0) (combine items)))
(s/fdef grouped :args (s/cat :items ::input) :ret string?)
(defn grouped [items] (case (count items) (0 1) \"few\" (combine items)))
(s/fdef wrong :args (s/cat :items ::input) :ret any?)
(defn wrong [items] (case (count items) 0 nil 1 (nth items 1) :many))
(s/fdef finite :args (s/cat :items (s/or :empty (s/coll-of int? :kind vector? :count 0)
                                        :one (s/tuple string?))) :ret string?)
(defn finite [items] (case (count items) 0 \"\" 1 (subs (nth items 0) 0)))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render nil)
(a/render [\"item\"])
(a/render [\"first\" \"second\"])
(a/grouped [\"first\" \"second\"])
(a/render [7])
(a/finite [\"one\"])")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 12 "TSP330-02"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= :empty (case (count nil) 0N :empty :other)))
  (is (thrown? IndexOutOfBoundsException
               (case (count ["one"]) 1 (nth ["one"] 1) nil))))

(deftest equality-refines-fixed-integers-by-value-across-representations
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::small (s/int-in 0 7))
(s/fdef render :args (s/cat :x int?) :ret number?)
(defn render [x] (if (= x 5N) (inc \"defect\") 0))
(s/fdef bounded :args (s/cat :x ::small) :ret number?)
(defn bounded [x] (if (= 5N x) (inc \"defect\") 0))
(s/fdef unreachable :args (s/cat :x int?) :ret number?)
(defn unreachable [x] (if (= x 9223372036854775808N) (inc \"unreachable\") 0))
(s/fdef identity-five :args (s/cat :x #{5}) :ret #{5})
(defn identity-five [x] x)
(s/fdef fixed :args (s/cat :x int?) :ret int?)
(defn fixed [x] x)
(s/fdef match-five :args (s/cat :x int?) :ret #{0 5})
(defn match-five [x] (if (= x 5N) (identity-five x) 0))
(defn five? [x] (= x 5N))
(s/fdef via-guard :args (s/cat :x int?) :ret int?)
(defn via-guard [x] (if (five? x) (fixed x) 0))
(s/fdef wrong-guard :args (s/cat :x int?) :ret number?)
(defn wrong-guard [x] (if (five? x) (inc \"defect\") 0))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render 0)
(a/bounded 3)
(a/unreachable 5)
(a/match-five 5)
(a/match-five 5N)
(a/via-guard 5)")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 4 "TSP2345"] ["api.clj" 6 "TSP2345"] ["api.clj" 19 "TSP2345"]
            ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= (short 5) 5N))
  (is (not (= Long/MAX_VALUE 9223372036854775808N))))

(deftest int-predicate-keeps-only-possible-jvm-representations
  (let [source (parse/parse-string "api.clj"
                 "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef keep-fixed :args (s/cat :n int?) :ret int?)
(defn keep-fixed [n] (if (int? n) n (subs n 0)))
(defn literal-big [] (if (int? 5N) (inc \"unreachable\") 0))
(defn class-big [] (let [n (java.math.BigInteger. \"5\")] (if (int? n) (inc \"unreachable\") 0)))
(defn uncertain [flag] (let [n (if flag 5 5N)] (if (int? n) (inc \"reachable\") 0)))
(defn fixed? [n] (int? n))
(s/fdef guard-fixed :args (s/cat :n int?) :ret int?)
(defn guard-fixed [n] (if (fixed? n) n (subs n 0)))
(s/fdef guarded-branch :args (s/cat :n (s/or :fixed int? :big java.math.BigInteger)) :ret int?)
(defn guarded-branch [n] (if (fixed? n) n 0))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/keep-fixed 5)
(a/keep-fixed 5N)
(a/guard-fixed 7)
(a/guarded-branch (java.math.BigInteger. \"5\"))")
        issues (:diagnostics (check/check-files [client source] {}))]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (int? (byte 5)))
  (is (not (int? 5N)))
  (is (not (int? (biginteger 5)))))

(deftest condp-refines-and-checks-coverage
  (is (empty? (diagnostics "(defn render [event]
                            (condp = (:kind event)
                              :text (str/upper-case (:payload event))
                              :markdown (str/upper-case (:payload event))
                              :count :>> (fn [matched] (if matched (str (inc (:payload event))) \"\"))))")))
  (let [ds (diagnostics "(defn render [event]
                            (condp = (:kind event) :count (str (inc (:payload event)))))")]
    (is (= ["TSP8001"] (mapv :code ds)) (pr-str ds))
    (is (str/includes? (:message (first ds)) ":markdown")))
  (is (empty? (diagnostics "(defn render [event]
                            (condp = (:kind event)
                              :count (str (inc (:payload event)))
                              (str/upper-case (:payload event))))"))))

(deftest condp-refines-and-checks-quoted-symbols
  (let [api (parse/parse-string "api.clj"
              "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::status '#{ready waiting})
(s/fdef render :args (s/cat :status ::status) :ret string?)
(defn render [status]
  (condp = status 'ready \"ready\" (quote waiting) :>> (fn [matched] (if matched \"waiting\" 0))))
(s/fdef incomplete :args (s/cat :status ::status) :ret string?)
(defn incomplete [status] (condp = status 'ready \"ready\"))
(s/fdef fallback :args (s/cat :status ::status) :ret '#{waiting})
(defn fallback [status] (condp = status 'ready 'waiting status))
(s/fdef computed :args (s/cat :status ::status :label symbol?) :ret ::status)
(defn computed [status label] (condp = status label status))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [api :as a]))
(a/render 'ready)
(a/fallback 'waiting)
(a/render 'missing)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 7 "TSP8001"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (str/includes? (:message (first issues)) "waiting"))))

(deftest contains-preserves-present-nil
  (doseq [[field sources] [["string?" ["(if (contains? event :note) (str/upper-case (:note event)) \"missing\")"
                                      "(let [{:keys [note]} event]
                                         (if (contains? event :note) (str/upper-case note) \"missing\"))"]]
                           ["(s/nilable string?)" ["(if (and (contains? event :note) (some? (:note event)))
                                                       (str/upper-case (:note event)) \"missing\")"]]]
          source sources]
    (let [ds (diagnostics (str "(s/def :event/note " field ")
                                (s/def ::event (s/keys :opt-un [:event/note]))
                                (defn render [event] " source ")"))]
      (is (empty? ds) (pr-str ds))))
  (let [ds (diagnostics "(s/def :event/note (s/nilable string?))
                        (s/def ::event (s/keys :opt-un [:event/note]))
                        (defn render [event]
                          (if (contains? event :note) (str/upper-case (:note event)) \"missing\"))")]
    (is (= ["TSP2531"] (mapv :code ds)) (pr-str ds))))

(deftest conditional-facts-respect-bindings-and-predicate-identity
  (doseq [source ["(defn render [event]
                    (let [= (fn [_ _] true)]
                      (if (= (:kind event) :count) (str (inc (:payload event))) \"other\")))"
                  "(s/fdef current :args (s/cat :event ::event) :ret ::event)
                   (defn current [event] event)
                   (defn render [event]
                     (if (= (:kind (current event)) :count)
                       (str (inc (:payload (current event)))) \"other\"))"
                  "(defn render [event]
                     (let [tag (:kind event) numeric (= tag :count) tag :count]
                       (if numeric (str (inc (:payload event))) \"other\")))"]]
    (let [ds (diagnostics source)]
      (is (= ["TSP2345"] (mapv :code ds)) (pr-str ds))))
  (is (empty? (diagnostics "(s/def ::event (s/nilable string?))
                            (defn render [event]
                              (let [present (some? event)]
                                (if present (str/upper-case event) \"missing\")))"))))

(deftest case-checks-symbol-enum-coverage
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::state '#{ready running})
(s/fdef incomplete :args (s/cat :state ::state) :ret keyword?)
(defn incomplete [state] (case state ready :ready))
(s/fdef complete :args (s/cat :state ::state) :ret keyword?)
(defn complete [state] (case state ready :ready running :running typo :bad))
(s/def ::marker '#{quote ready})
(s/fdef grouped :args (s/cat :marker ::marker) :ret string?)
(defn grouped [marker] (case marker 'ready \"match\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/complete 'running)
(subs (a/grouped 'quote) 0)
(subs (a/grouped 'ready) 0)")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 4 "TSP8001"] ["api.clj" 6 "TSP2678"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds)))
  (is (= :match (case 'quote 'ready :match :other)))
  (is (= :match (case 'alias/work alias/work :match :other))))

(deftest new-spec-variant-updates-coverage
  (let [source "(s/def :reset/kind #{:reset})
                (s/def ::reset (s/keys :req-un [:reset/kind]))
                (s/def ::event (s/or :string ::text :number ::count :reset ::reset))
                (defn render [event]
                  (case (:kind event) (:text :markdown) \"text\" :count \"count\""
        ds (diagnostics (str source "))"))]
    (is (= ["TSP8001"] (mapv :code ds)) (pr-str ds))
    (is (str/includes? (:message (first ds)) ":reset"))
    (is (empty? (diagnostics (str source " :reset \"reset\"))"))))))

(deftest runtime-predicates-retain-safe-residue
  (is (empty? (diagnostics "(s/def ::event (s/or :text string? :count int?))
                            (defn render [event]
                              (if (string? event) (str/upper-case event) (str (inc event))))")))
  (let [ds (diagnostics "(s/def ::event #{1})
                        (defn render [event]
                          (if (instance? Long event) \"long\" (str/trim 1)))")]
    (is (= ["TSP2345"] (mapv :code ds)) (pr-str ds)))
  (let [ds (diagnostics "(s/def ::event t/unknown)
                        (defn render [event]
                          (if (instance? Object event) (str/trim event) \"nil\"))")]
    (is (= ["TSP210-01"] (mapv :code ds)) (pr-str ds)))
  (let [ds (diagnostics "(defn render [event]
                          (if (= (:kind event) :count)
                            (let [tag (:kind event)
                                  event (assoc event :kind :other :payload \"changed\")]
                              (if (= tag :count) (str (inc (:payload event))) \"\"))
                            \"\"))")]
    (is (= ["TSP2345"] (mapv :code ds)) (pr-str ds))))

(deftest keyword-case-preserves-the-source-variant
  (is (empty? (diagnostics "(defn render [event]
    (case (keyword (:kind event))
      :count (str (inc (:payload event)))
      (str/upper-case (:payload event))))")))
  (is (= ["TSP8001" "TSP2345"]
         (mapv :code (diagnostics "(defn render [event]
    (case (keyword (:kind event))
      :text (str (inc (:payload event)))
      :count (str (inc (:payload event)))))"))))
  (is (some #(= "TSP2345" (:code %))
            (diagnostics "(defn render [event]
    (let [keyword (constantly :count)]
      (case (keyword (:kind event))
        :count (str (inc (:payload event)))
        \"\")))"))))

(deftest keyword-case-retains-the-absent-tag-branch
  (let [source "(s/def ::maybe-text (s/keys :opt-un [:text/kind] :req-un [:text/payload]))
(s/fdef display :args (s/cat :event (s/or :text ::maybe-text :number ::count)) :ret string?)
(defn display [event]
  (case (keyword (:kind event))
    :count (str (inc (:payload event)))
    (:text :markdown) (str/upper-case (:payload event))))"
        issues (diagnostics source)]
    (is (= ["TSP8001"] (mapv :code issues)) (pr-str issues))
    (is (str/includes? (:message (first issues)) "nil"))))

(deftest keyword-equality-refines-both-sides-of-the-branch
  (doseq [test ["(= (keyword (:kind event)) :count)" "(not (not= :count (keyword (:kind event))))"]]
    (is (empty? (diagnostics (str "(defn render [event] (if " test "
          (str (inc (:payload event)))
          (str/upper-case (:payload event))))")))))
  (let [issues (diagnostics "(s/def :text/kind #{\"count\"})
(defn render [event]
  (if (= (keyword (:kind event)) :count)
    (str (inc (:payload event)))
    \"\"))")]
    (is (some #(= "TSP2345" (:code %)) issues) (pr-str issues))))

(deftest duplicate-case-constants-point-to-the-first-occurrence
  (let [source (parse/parse-string "tags.clj" "(ns tags)
(defn tag [x]
  (case x (:a :b) :first
          :b :second :other)
  (case x (nil false) :empty nil :none :other)
  (case x (1 1N) :number :other)
  (case x ::one 1 :tags/one 2 0)
  (case x [1 :x] :first [1 :x] :second 0)
  (case x \\a :a \\a :again 0)
  (case x :a 1 :b 2 :a)
  (case x :a :first \"a\" :string a :symbol 0)
  (case x #\"x\" :first #\"x\" :second 0)
  (let [case (fn [& args] args)] (case x :a 1 :a 2)))")
        issues (filterv #(= "TSP8003" (:code %)) (:diagnostics (check/check-files [source] {})))]
    (is (= [4 5 6 7 8 9] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [3 5 6 7 8 9] (mapv #(get-in % [:related 0 :pos :row]) issues)))
    (is (= "tags.clj" (get-in issues [0 :related 0 :file])))
    (is (re-find #":b" (or (:message (first issues)) ""))))
  (is (thrown? clojure.lang.Compiler$CompilerException
               (macroexpand-1 '(case x (:a :b) :first :b :second :other)))))

(deftest mixed-case-labels-handle-nonnegative-int-keys
  (let [file (parse/parse-string "mixed.clj" "(ns mixed (:require [clojure.spec.alpha :as s]))
(defn missing {:t/sig '[#{0 1 :unknown} :-> any?]} [x] (case x :unknown nil 0 :zero))
(defn no-nil {:t/sig '[(s/nilable #{1 2}) :-> any?]} [x] (case x nil :none 2 :two))
(defn impossible {:t/sig '[#{0 1 :unknown} :-> any?]} [x] (case x (0 1) :ok :unknown nil 2 :other))
(defn default {:t/sig '[#{0 1 :unknown} :-> any?]} [x] (case x (0 1) :ok :unknown nil (inc \"unreachable\")))
(defn negative {:t/sig '[#{-1 :unknown} :-> any?]} [x] (case x -1 :ok :unknown nil (inc \"possible\")))
(defn decimal {:t/sig '[#{1M :unknown} :-> any?]} [x] (case x 1M :ok :unknown nil (inc \"possible\")))")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[2 "TSP8001"] [3 "TSP8001"] [4 "TSP2678"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))
    (is (= [["1"] ["1"]] (mapv :missing-cases (take 2 ds)))))
  (doseq [v [1 (int 1) (byte 1) (short 1) 1N (biginteger 1)]]
    (is (= :ok (case v :unknown nil 1 :ok :other))))
  (is (= :other (case (int -1) :unknown nil -1 :ok :other))))

(deftest condp-checks-finite-expressions-once
  (let [file (parse/parse-string "state.clj"
               "(ns state (:require [clojure.spec.alpha :as s]))
(s/fdef read-mode :args (s/cat) :ret (s/nilable #{:ready :waiting}))
(defn read-mode [] nil)
(condp = (read-mode) :ready 1 :waiting 2)
(condp clojure.core/= (read-mode) nil 0 :ready :>> identity)
(condp = (odd? 1) true 1 false 0)
(condp = (read-mode) :ready 1 nil 0 :waiting 2)
(condp = (read-mode) :ready 1 0)
(defn dynamic-label [label] (condp = (read-mode) label 1))
(defn shadow [=] (condp = (read-mode) :ready 1))
(defn open [x] (condp = x :ready 1))
(defn flag [x] (condp = (if x false nil) nil 0))
(s/fdef describe :args (s/cat) :ret string?)
(defn describe []
  (condp = (read-mode)
    :impossible (inc nil)
    nil \"missing\"
    nil :>> (fn [_] (inc nil))
    :ready \"ok\"
    :waiting \"later\"
    42))
(condp = (read-mode) :ready (inc nil) 0)")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[4 "TSP8001" ["nil"]] [5 "TSP8001" [":waiting"]] [12 "TSP8001" ["false"]]
            [22 "TSP2345" nil]]
           (mapv (juxt (comp :row :pos) :code :missing-cases) ds)) (pr-str ds))
    (is (seq (:related (first ds)))))
  (let [file (parse/parse-string "rebound.clj"
               "(ns rebound)
(with-redefs [clojure.core/= (constantly true)]
  (let [mode :ready] (condp = mode :waiting 1)))")]
    (is (empty? (:diagnostics (check/check-files [file] {}))))))
