(ns typespec.destructuring-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]))

(defn- diagnostics [source]
  (:diagnostics
   (check/check-files [(parse/parse-string "client.clj"
                                         (str "(ns client (:require [clojure.spec.alpha :as s]))\n" source))]
                      {})))

(defn- locations [issues]
  (mapv (juxt (comp :row :pos) :code) issues))

(deftest binding-syntax-is-checked-against-the-selected-clojure-dialect
  (let [file (parse/parse-string "bindings.clj" "(ns bindings)
(let [{:keys! [x]} {:x \"ok\"}] (subs x 0))
(let [[x & more x] [1 2]] x)
(let [{:as []} {}] :invalid)
(let [{:keys [:x]} {:x \"ok\"}] (subs x 0))")
        codes (fn [version]
                (->> (check/check-files [file] {:clojure version}) :diagnostics
                     (filter #(= "TSP113-01" (:code %))) (mapv (comp :row :pos))))]
    (is (= [2 3 4] (codes "1.12.4")))
    (is (= [3 4] (codes "1.13.0-alpha11")))))

(deftest alpha-defaults-use-the-outer-lexical-scope
  (let [file (parse/parse-string "bindings.clj" "(ns bindings)
(let [x \"outer\"
      {:keys [x y] :or {y (subs x 0)}} {:x 42}]
  y)")]
    (is (= [[3 "TSP2345"]] (locations (:diagnostics (check/check-files [file] {:clojure "1.12.4"})))))
    (is (empty? (:diagnostics (check/check-files [file] {:clojure "1.13.0-alpha11"}))))))

(deftest missing-required-key-facts-preserve-present-nil-and-binding-identity
  (let [file (parse/parse-string "bindings.clj" "(ns bindings)
(let [{:keys! [x] :missing missing} {:x nil}]
  (if (nil? missing) (subs x 0) \"missing\"))
(let [{:keys! [x] :missing missing} {:x \"ok\"}]
  (let [x nil] (if missing \"missing\" (subs x 0))))")]
    (doseq [opts [{} {:clojure "1.13.0-alpha11"}]]
      (let [issues (:diagnostics (check/check-files [file] opts))]
        (is (= [[3 "TSP2531"] [5 "TSP2531"]] (locations issues)) (pr-str issues))))))

(deftest alpha-map-aliases-project-keys-and-preserve-absent-and-nil-values
  (let [file (parse/parse-string "bindings.clj" "(ns bindings)
(let [{:keys [x & :y] :or {x \"default\"} :select selected :all all :excess extra} {:y 7 :z \"other\"}]
  [(subs (:x selected) 0) (inc (:y selected)) (subs (:z extra) 0) (subs (:x all) 0)])
(let [{:keys [x] :or {:x \"default\"} :select selected} nil] (subs (:x selected) 0))
(defn label {:t/sig '[(t/keys-str {} :opt {\"label\" string?} :closed true) :-> string?]} [row]
  (let [{:req! {label \"label\"} :missing absent} row]
    (if absent \"\" (subs label 0))))
(let [{:strs! [x] :missing absent} {\"x\" nil}]
  (when (nil? absent) (subs x 0)))
(let [{:keys! [x] :or {x 7}} {:x 0}] x)
(let [{{:keys [x]} :inner :select selected} {:inner {:x 1}}] selected)")
        result (check/check-files [file] {:clojure "1.13.0-alpha11" ::check/coverage true
                                         :levels {'TSP113-02 :warning}})
        issues (:diagnostics result)]
    (is (= [[9 "TSP2531"] [10 "TSP113-01"] [11 "TSP113-02"]]
           (locations issues)) (pr-str issues))
    (is (= "1.13.0-alpha11" (get-in result [:coverage :options :clojure])))
    (is (some #(= :alpha-binding-summary (:reason %)) (get-in result [:coverage :gaps])))))

(deftest homogeneous-even-iseq-destructuring-proves-the-result-is-a-map
  (let [file (parse/parse-string "bindings.clj" "(ns bindings (:require [clojure.spec.alpha :as s]))
(s/fdef pairs :args (s/cat) :ret (s/coll-of (s/or :pair map? :label string?) :kind seq? :min-count 2 :max-count 2))
(let [{:as row} (pairs)] #_(t/satisfies map?) row)")
        result (check/check-files [file] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (str/starts-with? (main/type-at result "bindings.clj" 3 47) "(s/map-of")))
  (is (= {"key" {:x 1}} (let [{:as row} (list "key" {:x 1})] row))))

(deftest diagnostics-keep-the-path-of-nested-destructured-values
  (let [file (parse/parse-string "bindings.clj" "(ns bindings (:require [clojure.spec.alpha :as s]))
(s/def :account/name (s/nilable string?))
(s/def :account/profile (s/keys :req-un [:account/name]))
(s/def ::row (s/keys :req-un [:account/profile]))
(defn full-name {:t/sig '[::row :-> string?]} [{{:keys [name]} :profile}] (subs name 0))")
        issue (first (:diagnostics (check/check-files [file] {})))]
    (is (= "TSP2531" (:code issue)))
    (is (= "bound from [:profile :name]" (get-in issue [:related 0 :message])))
    (is (= [":profile" ":name"] (:binding-path (main/diag->json issue))))))

(deftest nullable-java-operands-link-to-bindings
  (let [file (parse/parse-string "sample.clj" "(ns sample (:require [clojure.string :as str]))
(defn field {:t/sig '[string? :-> any?]} [text]
  (let [[_ x] (str/split text #\",\" 2)] (.length x)))
(defn hinted [^String text] (.length text))
(defn param [^Long n] (Long/toString n))
(defn safe [^String text ^Long n]
  (when text (let [[_ x] (str/split text #\",\" 2)] (when x (.length x))))
  (when n (Long/toString n)))
(defn shadow [^String text] (let [text (parse-long \"a\")] (.toString text)))")
        issues (fn [strict?]
                 (filterv #(= "TSP2531" (:code %))
                          (:diagnostics (check/check-files [file] {:strict-nil strict?}))))
        [field hinted param shadow :as strict] (issues true)]
    (is (= [3 9] (mapv (comp :row :pos) (issues false))))
    (is (= [3 4 5 9] (mapv (comp :row :pos) strict)))
    (is (= [1] (:binding-path field)))
    (is (= [[3 12] [4 23] [5 20]]
           (mapv #(get-in (main/diag->json %) [:related 0 :range :start]) [field hinted param])))
    (doseq [issue [hinted param]]
      (is (= "a Java type hint does not exclude nil" (get-in issue [:related 0 :message]))))
    (is (= [9 40] (get-in (main/diag->json shadow) [:related 0 :range :start])))))

(deftest nullable-sequence-bindings-keep-zero-based-index-and-location
  (let [file (parse/parse-string "sample.clj" "(ns sample (:require [clojure.string :as str]))
(defn field {:t/sig '[string? :-> any?]} [text]
  (let [[_ second-field] (str/split text #\",\" 2)]
    (re-matches #\"x\" second-field)))
(defn safe {:t/sig '[string? :-> any?]} [text]
  (let [[_ second-field] (str/split text #\",\" 2)]
    (when second-field (re-matches #\"x\" second-field))))
(defn shadow {:t/sig '[string? :-> any?]} [text]
  (let [[_ x] (str/split text #\",\" 2) x (parse-long text)] (inc x)))")]
    (doseq [strict? [false true]]
      (let [issues (mapv main/diag->json (:diagnostics (check/check-files [file] {:strict-nil strict?})))
            [field shadow] issues]
        (is (= ["TSP2531" "TSP2531"] (mapv :code issues)) (pr-str issues))
        (is (= [1] (:binding-path field)))
        (is (= [{:file "sample.clj" :range {:start [3 12] :end [3 24]}
                 :message "destructured from sequence index 1"}] (:related field)))
        (is (nil? (:binding-path shadow)))
        (is (= [9 41] (get-in shadow [:related 0 :range :start])))))))

(deftest sequence-binding-location-survives-a-join-of-failed-guards
  (let [file (parse/parse-string "branch.clj" "(ns branch (:require [clojure.string :as str]))
(defn parse-time {:t/sig '[string? :-> any?]} [text]
  (let [[a b c] (str/split text #\",\" 3)]
    (cond
      (and (= a \"0\") (= b \"0\") (= c \"*\")) :zero
      (and (= a \"0\") (re-matches #\"x\" b)) :hour
      (and (= a \"0\") (some? b) (re-matches #\"x\" b)) :safe)))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[6 "TSP2531" [1]]] (mapv (juxt (comp :row :pos) :code :binding-path) issues)))
    (is (= {:row 3 :col 12 :end-row 3 :end-col 13} (get-in issues [0 :related 0 :pos])))))

(deftest alpha-nested-required-bindings-use-the-parent-missing-handler
  (let [file (parse/parse-string "bindings.clj" "(ns bindings)
(let [{{:keys! [x]} :inner :missing absent} {}] [x absent])")
        issues (:diagnostics (check/check-files [file] {:clojure "1.13.0-alpha11"}))]
    (is (empty? issues) (pr-str issues))))

(deftest constructed-map-diagnostics-name-the-incompatible-field
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::retries int?)
(s/fdef render :args (s/cat :opts (s/keys :req-un [::label] :opt-un [::retries])) :ret string?)
(defn render [{:keys [label retries]}] (str label retries))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render (hash-map :label \"ready\" :retries 3))
(a/render (hash-map :label 42))
(a/render (array-map :label \"ready\" :retries \"3\"))
(a/render (apply hash-map [:label 42]))
(a/render (hash-map :label 42 :label \"ready\"))
(a/render (array-map :label \"ready\" :label 42))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2322" ":label"] ["client.clj" 4 "TSP2322" ":retries"]
            ["client.clj" 5 "TSP2322" ":label"] ["client.clj" 7 "TSP2322" ":label"]]
           (mapv (fn [{:keys [file pos code message]}]
                   [file (:row pos) code (second (re-find #"^value of (:[a-z]+)" message))])
                 issues))
        (pr-str issues))))

(deftest renamed-core-calls-preserve-collection-shapes-and-callback-context
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/fdef consume :args (s/cat :opts (s/keys :req-un [::label]) :entry (s/tuple string? int?)) :ret string?)
(defn consume [{:keys [label]} [name count]] (str label name count))")
        client (parse/parse-string "client.clj" "(ns client
  (:refer-clojure :rename {array-map row vector tuple mapv transform})
  (:require [api :as a] [clojure.spec.alpha :as s]))
(a/consume (row :label \"ready\") (tuple \"root\" 7))
(a/consume (row :label 42) (tuple \"root\" 7))
(a/consume (row :label \"ready\") (tuple 42 7))
(let [row (fn [_ _] {:label 42})]
  (a/consume (row :label \"ready\") (tuple \"root\" 7)))
(s/fdef strip :args (s/cat :input (s/coll-of string? :kind vector?)) :ret vector?)
(defn strip [input] (transform #(subs % 1) input))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2322"] ["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest mapping-over-maps-passes-typed-entries-to-the-callback
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::labels (s/map-of keyword? string?))
(s/fdef render :args (s/cat :labels ::labels) :ret vector?)
(defn render [labels]
  (mapv (fn [[key value]] (str (name key) \"=\" (subs value 1))) labels))
(s/fdef trim-value :args (s/cat :entry (s/tuple keyword? string?)) :ret string?)
(defn trim-value [[_ value]] (subs value 1))
(s/fdef spread :args (s/cat :labels ::labels) :ret (s/coll-of string? :kind seq?))
(defn spread [labels]
  (apply map trim-value [labels]))
(s/fdef bad :args (s/cat :labels ::labels) :ret (s/coll-of int? :kind seq?))
(defn bad [labels]
  (map (fn [[_ value]] (inc value)) labels))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render {:status \"ready\"})
(a/render {:status 42})
(a/spread {:status \"done\"})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 13 "TSP2322"] ["api.clj" 13 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest inferred-optional-options-accept-nil-across-namespaces
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/fdef strict-label :args (s/cat :opts (s/keys :opt [::label])) :ret string?)
(defn strict-label [{:keys [::label] :or {label \"default\"}}] label)
(defn label [{:keys [::label] :or {label \"default\"} :as ignored}] label)
(defn bounded
  ([] (bounded nil))
  ([{:keys [max] :or {max 10}}] max))
(defn checked [{:keys [max] :as opts}]
  {:pre [(map? opts)]}
  max)
(s/fdef consume :args (s/cat :value map?) :ret map?)
(defn consume [value] value)
(defn pass-options [{:keys [max] :as whole}] (consume whole))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a]))
(subs (a/label nil) 0)
(subs (a/label {}) 0)
(a/label {::a/label 42})
(a/strict-label nil)
(a/checked nil)
(a/bounded)
(a/pass-options {:max 3})
(a/pass-options nil)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest direct-arity-delegation-admits-nil-and-checks-aliased-options
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn render
  ([value] (render value nil))
  ([value {:keys [mode] :as opts}] (get opts :mode value)))
(s/fdef require-map :args (s/cat :options map?) :ret map?)
(defn require-map [opts] {:pre [(map? opts)]} opts)
(defn broken
  ([] (broken nil))
  ([{:keys [mode] :as opts}] (require-map opts)))
(s/fdef declared :args (s/alt :short (s/cat) :long (s/cat :options map?)))
(defn declared ([] (declared nil)) ([{:keys [mode] :as opts}] opts))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render :default)
(a/render :default nil)
(a/render :default {:mode :custom})
(a/declared nil)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 9 "TSP2531"] ["api.clj" 11 "TSP2345"] ["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest broad-maps-satisfy-unconstrained-inferred-options-across-namespaces
  (let [api (parse/parse-string
             "api.clj"
             "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::limit int?)
(defn stages [{:keys [stages]}] stages)
(defn inferred-limit [{:keys [::limit]}] limit)
(s/fdef checked-limit :args (s/cat :opts (s/keys :opt-un [::limit])) :ret (s/nilable int?))
(defn checked-limit [{:keys [limit]}] limit)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef checked-stages :args (s/cat :opts map?))
(defn checked-stages [opts] (a/stages opts))
(defn hinted-stages [^clojure.lang.IPersistentMap opts] (a/stages opts))
(s/fdef checked-by-spec :args (s/cat :opts map?))
(defn checked-by-spec [opts] (a/checked-limit opts))
(defn checked-by-field [^clojure.lang.IPersistentMap opts] (a/inferred-limit opts))
(a/checked-limit {})
(a/checked-limit {:limit \"bad\"})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP210-01"] ["client.clj" 7 "TSP210-01"] ["client.clj" 9 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= [#{:map-entries} #{:map-entries}] (mapv :reasons (take 2 issues))))))

(deftest java-map-string-destructuring-preserves-the-value-type
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn environment [] (System/getenv))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef render :args (s/cat) :ret string?)
(defn render []
  (let [{:strs [PATH] :or {PATH \"\"}} (a/environment)] (subs PATH 0)))
(s/fdef wrong :args (s/cat) :ret (s/nilable number?))
(defn wrong []
  (let [{:strs [PATH]} (a/environment)] (when-some [value PATH] (inc value))))
(s/fdef required :args (s/cat) :ret string?)
(defn required []
  (let [{:strs [TYPESPEC_TEST_ABSENT]} (a/environment)] TYPESPEC_TEST_ABSENT))
(render)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 10 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"may return nil" (:message (second issues))))))

(deftest java-map-computed-destructuring-preserves-the-value-type
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn environment [] (System/getenv))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef render :args (s/cat :key string?) :ret string?)
(defn render [key]
  (let [{text key :or {text \"\"}} (a/environment)] (subs text 0)))
(s/fdef wrong :args (s/cat :key string?) :ret (s/nilable number?))
(defn wrong [key]
  (let [{text key} (a/environment)] (when-some [value text] (inc value))))
(s/fdef required :args (s/cat :key string?) :ret string?)
(defn required [key] (let [{text key} (a/environment)] text))
(render \"PATH\")
(render 42)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2322"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"may return nil" (:message (second issues))))))

(deftest conditional-forms-preserve-aborting-destructuring-branches
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::input (s/keys :req-un [::label]))
(s/fdef if-let-halt :args (s/cat :input (s/nilable ::input)) :ret int?)
(defn if-let-halt [input]
  (if-let [{:keys [label] :or {label (throw (Exception. \"if-let default stopped\"))}} input]
    :wrong
    1))
(s/fdef when-let-halt :args (s/cat :input (s/nilable ::input)) :ret nil?)
(defn when-let-halt [input]
  (when-let [{:keys [label] :or {label (throw (Exception. \"when-let default stopped\"))}} input]
    :wrong))
(s/fdef if-some-halt :args (s/cat :input (s/nilable ::input)) :ret int?)
(defn if-some-halt [input]
  (if-some [{:keys [label] :or {label (throw (Exception. \"if-some default stopped\"))}} input]
    :wrong
    2))
(s/fdef when-some-halt :args (s/cat :input (s/nilable ::input)) :ret nil?)
(defn when-some-halt [input]
  (when-some [{:keys [label] :or {label (throw (Exception. \"when-some default stopped\"))}} input]
    :wrong))
(s/fdef tail :args (s/cat :input (s/nilable ::input)) :ret nil?)
(defn tail [input]
  (when-some [{:keys [label] :or {label (throw (Exception. \"tail default stopped\"))}} input]
    :unreachable)
  input)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/if-let-halt nil))
(a/when-let-halt nil)
(inc (a/if-some-halt nil))
(a/when-some-halt nil)
(a/if-let-halt {:label 42})
(a/tail nil)")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 6 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["1" "nil?" "2" "nil?" "nil?"]
           (mapv #(main/type-at result "api.clj" % 3) [6 11 15 20 26])))))

(deftest function-results-preserve-aborting-parameter-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::input (s/keys :req-un [::label]))
(s/fdef halt :args (s/cat :input ::input) :ret int?)
(defn halt [{:keys [label] :or {label (throw (Exception. \"default stopped\"))}}]
  :wrong)
(s/fdef nested-halt :args (s/cat :input (s/tuple ::input int?)) :ret int?)
(defn nested-halt [[{:keys [label] :or {label (throw (Exception. \"nested default stopped\"))}} n]]
  :wrong)
(s/fdef label-of :args (s/cat :input ::input) :ret string?)
(defn label-of [{:keys [label] :or {label \"fallback\"}}] label)
(s/fdef halt-inline :args (s/cat :input ::input) :ret int?)
(defn halt-inline [input]
  (if ((fn [{:keys [label] :or {label (throw (Exception. \"callback default stopped\"))}}] :wrong)
       input)
    :wrong
    1))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/halt {:label \"ok\"}))
(inc (a/nested-halt [{:label \"ok\"} 4]))
(subs (a/label-of {:label \"ok\"}) 0)
(a/label-of {:label 42})
(inc (a/halt-inline {:label \"ok\"}))")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/never" (main/type-at result "api.clj" 14 3)))))

(deftest loop-preserves-aborting-destructuring-at-entry
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::input (s/keys :req-un [::label]))
(s/fdef halt :args (s/cat :input ::input) :ret int?)
(defn halt [input]
  (loop [{:keys [label] :or {label (throw (Exception. \"loop default stopped\"))}} input]
    :wrong))
(s/fdef label-of :args (s/cat :input ::input) :ret string?)
(defn label-of [input]
  (loop [{:keys [label] :or {label \"fallback\"}} input]
    label))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/halt {:label \"ok\"}))
(subs (a/label-of {:label \"ok\"}) 0)
(a/label-of {:label 42})")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/never" (main/type-at result "api.clj" 6 3)))))

(deftest let-preserves-aborting-map-destructuring-expressions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::input (s/keys :req-un [::label]))
(s/fdef halt :args (s/cat :input ::input) :ret int?)
(defn halt [input]
  (let [{:keys [label] :or {label (throw (Exception. \"default stopped\"))}} input]
    :wrong))
(s/fdef nested-halt :args (s/cat :input (s/tuple ::input int?)) :ret int?)
(defn nested-halt [input]
  (let [[{:keys [label] :or {label (throw (Exception. \"nested default stopped\"))}} n] input]
    :wrong))
(s/fdef label-of :args (s/cat :input ::input) :ret string?)
(defn label-of [input]
  (let [{:keys [label] :or {label \"fallback\"}} input]
    label))
(s/fdef halt-selector :args (s/cat :input ::input) :ret int?)
(defn halt-selector [input]
  (let [{label (throw (Exception. \"selector stopped\"))} input]
    :wrong))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/halt {:label \"ok\"}))
(inc (a/nested-halt [{:label \"ok\"} 4]))
(subs (a/label-of {:label \"ok\"}) 0)
(a/label-of {:label 42})
(inc (a/halt-selector {:label \"ok\"}))")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= (repeat 3 "t/never")
           (mapv #(main/type-at result "api.clj" % 3) [6 10 18])))))

(deftest comprehension-guards-can-prove-the-body-unreachable
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::items (s/coll-of int? :kind vector? :min-count 1))
(s/def ::empty (s/coll-of int? :kind seq? :count 0))
(s/fdef disabled :args (s/cat :xs ::items) :ret ::empty)
(defn disabled [xs] (for [n xs :when false] (subs n 0)))
(s/fdef stopped :args (s/cat :xs ::items) :ret ::empty)
(defn stopped [xs] (for [n xs :while (nil? n)] (subs n 0)))
(s/fdef select :args (s/cat :enabled? boolean? :xs ::items) :ret seq?)
(defn select [enabled? xs] (for [n xs :when enabled?] (subs n 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(doseq [n [1] :while nil x 42] (subs n 0))
(doseq [n [1] :when true] (subs n 0))
(a/disabled [1])
(a/stopped [1])
(a/disabled [\"bad\"])
(inc (first (for [x [1] :when false] x)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 9 "TSP2345"] ["client.clj" 3 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest comprehension-guards-narrow-saved-map-lookups-and-their-keys
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(def models {:card :model/Card :other false})
(s/def ::entity #{:card :other :unknown})
(s/fdef lookup :args (s/cat :model keyword? :entity #{:card}) :ret any?)
(defn lookup [model entity] [model entity])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(s/fdef checked :args (s/cat :entities (s/coll-of :api/entity)) :ret any?)
(defn checked [entities]
  (for [entity entities :let [model (a/models entity)] :when model
        :let [rows [(a/lookup model entity)]] row rows] row))
(s/fdef unchecked :args (s/cat :entities (s/coll-of :api/entity)) :ret any?)
(defn unchecked [entities]
  (for [entity entities :let [model (a/models entity)] :when (= entity :unknown)]
    (a/lookup model :card)))
(s/fdef false-branch :args (s/cat :entity :api/entity) :ret any?)
(defn false-branch [entity]
  (let [model (a/models entity)] (when-not model (a/lookup model :card))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [[9 "TSP2345"] [12 "TSP2345"]] (locations issues)) (pr-str issues))))

(deftest comprehension-guards-refine-saved-conditional-results
  (let [source (parse/parse-string "flow.clj" "(ns flow (:require [clojure.spec.alpha :as s]))
(s/def ::sources (s/coll-of (s/nilable string?)))
(defn accept {:t/sig '[(t/or string? vector?) :-> any?]} [value] value)
(s/fdef checked :args (s/cat :items ::sources :flag boolean?) :ret any?)
(defn checked [items flag]
  (for [item items :let [out (cond flag [item] :else item)] :when item] (accept out)))
(s/fdef unchecked :args (s/cat :items ::sources :flag boolean?) :ret any?)
(defn unchecked [items flag]
  (for [item items :let [out (cond flag [item] :else item)] :when (some? flag)] (accept out)))
(s/fdef shadowed :args (s/cat :items ::sources :flag boolean?) :ret any?)
(defn shadowed [items flag]
  (for [item items :let [out (if flag [item] item)
                        item \"new\"] :when item] (accept out)))
(s/fdef omitted :args (s/cat :items ::sources :flag boolean?) :ret any?)
(defn omitted [items flag]
  (for [item items :let [out (cond flag item)] :when item] (accept out)))
(s/fdef wrong :args (s/cat :items ::sources :flag boolean?) :ret any?)
(defn wrong [items flag]
  (for [item items :let [out (if flag 42 item)] :when item] (accept out)))")]
    (doseq [opts [{} {:strict-nil true}]]
      (let [diagnostics (:diagnostics (check/check-files [source] opts))]
        (is (= [[9 "TSP2531"] [13 "TSP2531"] [16 "TSP2531"] [19 "TSP2345"]]
               (locations diagnostics))
            (pr-str diagnostics))))))

(deftest comprehensions-reject-proven-non-seqable-sources
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef source :args (s/cat :text? boolean?) :ret (s/or :values (s/coll-of string? :kind vector?) :invalid boolean?))
(defn source [text?] (if text? [\"ok\"] false))
(defn tag [] :bad)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.spec.alpha :as s]))
(for [n 42] (inc n))
(doseq [flag false] (str flag))
(for [x (a/tag)] (name x))
(for [c \"abc\"] (str c))
(for [n (int-array [1 2])] (inc n))
(for [row nil] (inc row))
(s/fdef conditional :args (s/cat :flag boolean?) :ret (s/coll-of string? :kind seq?))
(defn conditional [flag] (for [x (a/source flag)] (subs x 0)))
(s/fdef invalid-body :args (s/cat :flag boolean?) :ret any?)
(defn invalid-body [flag] (for [x (a/source flag)] (inc x)))
(s/fdef numeric-source :args (s/cat :value number?) :ret seq?)
(defn numeric-source [value] (for [x value] x))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector % "TSP2345") [2 3 4 9 11 11]) (locations issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))
    (is (= "string? is not assignable to number?" (:message (last issues))))))

(deftest empty-comprehension-inputs-keep-bottom-through-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::empty (s/map-of string? int? :count 0))
(s/fdef empty-index :args (s/cat) :ret ::empty)
(defn empty-index [] {})
(s/fdef numbers :args (s/cat) :ret (s/map-of string? int? :min-count 1))
(defn numbers [] {\"x\" 42})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(for [[_ n] (a/empty-index)] (subs n 0))
(for [[_ n] {}] (subs n 0))
(for [{:keys [n]} []] (subs n 0))
(doseq [[_ n] []] (inc n))
(doseq [{:keys [n]} []] (inc n))
(for [c \"\"] (subs c 0))
(doseq [[_ n] (a/numbers)] (subs n 0))
(for [[_ n] {\"x\" 42}] (inc n))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [[8 "TSP2345"]] (locations issues)) (pr-str issues))
    (is (= "client.clj" (:file (first issues))))))

(deftest map-comprehensions-destructure-typed-entries
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int? :min-count 1))
(s/fdef counts :args (s/cat) :ret ::counts)
(defn counts [] {\"a\" 2 \"b\" 3})
(s/fdef report :args (s/cat :counts ::counts) :ret (s/coll-of string? :kind seq?))
(defn report [counts] (for [[label n] counts :when (pos? n)] (str (subs label 0) (inc n))))
(defn mixed [^String key] {:fixed 42 key 1})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(doseq [[label n] (a/counts)] (subs label 0) (inc n))
(doseq [[_ n] (a/counts)] (subs n 0))
(for [[_ n] {\"wrong\" \"text\"}] (inc n))
(a/report {\"a\" 1})
(a/report {\"a\" \"bad\"})
(doseq [[_ n] (a/mixed \"x\")] (inc n))
(doseq [[_ n] (a/mixed \"x\")] (subs n 0))
(mapv #(subs % 0) (a/report (a/counts)))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= (mapv #(vector % "TSP2345") [3 4 6 8]) (locations issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))))

(deftest destructured-parameters-accept-extra-literal-keys-across-namespaces
  (let [api (parse/parse-string
             "storage.clj"
             "(ns storage (:require [clojure.spec.alpha :as s]))
(s/def ::_account string?)
(s/def ::bucket string?)
(defn upload [{:keys [_account upload-threads storage/bucket] :as options}]
  options)
(s/fdef declared :args (s/cat :options (s/keys :req-un [::_account])) :ret map?)
(defn declared [options] options)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [storage :as store]))
(store/upload {:account \"north\" :storage/bucket \"uploads\"})
(store/upload {:_account \"north\" :upload-threads 4})
(store/upload {:storage/bucket 42})
(store/declared {:_account \"north\"})
(store/declared {:_account \"north\" :account \"typo\"})
(store/declared {})")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2322"]
            ["client.clj" 6 "TSP2353"]
            ["client.clj" 7 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest namespaced-map-keys-are-qualified-after-reader-conditionals
  (let [schema (parse/parse-string "catalog/schema.clj" "(ns catalog.schema (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::mode #{:ready})
(s/def ::entry (s/keys :req [::id] :opt [::mode]))
(s/fdef sample :args (s/cat) :ret ::entry)
(defn sample [] #::{:id (inc 1)})")
        api (parse/parse-string "api.clj" "(ns api (:require [catalog.schema :as d] [clojure.spec.alpha :as s]))
(s/fdef render :args (s/cat :item ::d/entry) :ret int?)
(defn render [{::d/keys [id]}] (inc id))")
        client (parse/parse-string "client.cljc" "(ns client (:require [api :as a] [catalog.schema :as-alias d]))
(a/render #::d{:id 2})
(a/render #:catalog.schema{:id 2})
(a/render #::d{:id \"bad\"})
(a/render #::d{:_/id 2})
(a/render #::d{:catalog.schema/id 2})
(a/render #::d{#?(:clj :id :cljs :not-id) 2})
(a/render #::d{#?@(:clj [:id 2])})
(a/render #::d{#?(:cljs :ignored) :id 2 :mode :ready})
(a/render #::d{#?@(:clj [:_/id 2])})")
        issues (:diagnostics (check/check-files [api client schema] {}))]
    (is (= [["client.cljc" 4 "TSP2322"] ["client.cljc" 5 "TSP2741"] ["client.cljc" 10 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [source "#:catalog.schema{#?(:cljs :ignored) :mode :ready
                                 #?@(:clj [:_/id 2 bare 3])}"
        checked (parse/node->data (first (:forms (parse/parse-string "demo.cljc" source))))]
    (is (= {:catalog.schema/mode :ready :id 2 'catalog.schema/bare 3}
           (read-string {:read-cond :allow} source)
           checked))))

(deftest quoted-collections-check-keys-tuples-and-local-bindings
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::tag symbol?)
(s/def ::row (s/keys :req-un [::id ::tag]))
(s/fdef render :args (s/cat :row ::row) :ret string?)
(defn render [{:keys [id tag]}] (str (inc id) tag))
(s/fdef summarize :args (s/cat :pair (s/tuple string? int?)) :ret int?)
(defn summarize [[_ n]] (inc n))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render '{:id 1 :tag active})
(a/render (quote {:id 1 :tag active}))
(a/render '{:id \"1\" :tag active})
(a/render '{:tag active})
(a/summarize '[\"ok\" 1])
(a/summarize (quote [\"ok\" 1]))
(a/summarize '[\"bad\" missing-var])
(a/summarize '[\"short\"])
(let [{:keys [id]} '{:id 2}] (inc id))
(let [{:keys [id]} '{:id \"bad\"}] (inc id))
(let [{:syms [path]} '{path \"good\"}] (subs path 1))
(let [[label value] '[\"ok\" false]] (inc value))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [[4 "TSP2345"] [5 "TSP2741"] [8 "TSP2345"] [9 "TSP330-01"]
            [11 "TSP2345"] [13 "TSP2345"]]
           (locations issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues)))
  (let [{:syms [path]} '{path "good"}]
    (is (= "ood" (subs path 1)))))

(deftest map-of-supplies-types-for-string-and-symbol-bindings
  (let [api "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::counts (s/map-of string? int?))
(s/def ::symbols (s/map-of symbol? string?))
(s/fdef count-one :args (s/cat :m ::counts) :ret int?)
(defn count-one [{:strs [n] :or {n 0}}] (inc n))
(s/fdef print-one :args (s/cat :m ::symbols) :ret string?)
(defn print-one [{:syms [name] :or {name \"missing\"}}] name)
(s/fdef broken :args (s/cat :m ::counts) :ret string?)
(defn broken [{:strs [n] :or {n 0}}] n)"
        client "(ns client (:require [api :as api]))
(api/count-one {\"n\" 2})
(api/count-one {:n 2})
(api/count-one {\"n\" \"two\"})
(api/print-one {'name \"file\"})
(api/print-one {\"name\" \"file\"})"
        issues (:diagnostics
                (check/check-files [(parse/parse-string "client.clj" client)
                                    (parse/parse-string "api.clj" api)] {}))]
    (is (= [["api.clj" 9 "TSP2322"]
            ["client.clj" 3 "TSP2345"]
            ["client.clj" 4 "TSP2345"]
            ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nil-accepting-preconditions-still-check-present-fields
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn absent [{:keys [label]}] {:pre [(nil? label)]} label)
(defn absent-or-string [{:keys [label]}] {:pre [(or (nil? label) (string? label))]} label)
(defn explicit-nil [{:keys [label] :or {label \"fallback\"}}] {:pre [(nil? label)]} label)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/absent {})
(a/absent {:label nil})
(a/absent {:label \"wrong\"})
(a/absent-or-string {:label \"ok\"})
(a/absent-or-string {:label 42})
(a/explicit-nil {:label nil})
(a/explicit-nil {})")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2322"] ["client.clj" 6 "TSP2322"] ["client.clj" 8 "TSP2741"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [absent (fn [{:keys [label]}] {:pre [(nil? label)]} label)
        explicit (fn [{:keys [label] :or {label "fallback"}}] {:pre [(nil? label)]} label)]
    (is (nil? (absent {})))
    (is (nil? (explicit {:label nil})))
    (is (thrown? AssertionError (explicit {})))))

(deftest preconditions-check-supplied-fields-with-defaults
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn with-default [{:keys [label] :or {label \"fallback\"}}] {:pre [(string? label)]} label)
(defn must-provide [{:keys [size] :or {size :missing}}] {:pre [(int? size)]} size)
(defn computed [fallback {:keys [label] :or {label fallback}}] {:pre [(string? label)]} label)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/with-default {}) 0)
(a/with-default {:label 1})
(a/with-default {:label nil})
(inc (a/must-provide {:size 2}))
(a/must-provide {})
(subs (a/computed \"default\" {}) 0)
(a/computed \"default\" {:label false})")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 4 "TSP2322"] ["client.clj" 6 "TSP2741"]
            ["client.clj" 8 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [with-default (fn [{:keys [label] :or {label "fallback"}}] {:pre [(string? label)]} label)
        must-provide (fn [{:keys [size] :or {size :missing}}] {:pre [(int? size)]} size)]
    (is (= "fallback" (with-default {})))
    (is (thrown? AssertionError (with-default {:label nil})))
    (is (thrown? AssertionError (must-provide {})))))

(deftest preconditions-narrow-map-alias-projections-across-files
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/fdef display :args (s/cat :settings (s/keys :opt-un [::label])))
(defn display [{:keys [label] :as settings}] {:pre [(some? label)]} (:label settings))
(s/fdef defaulted :args (s/cat :settings (s/keys :opt-un [::label])))
(defn defaulted [{:keys [label] :as settings :or {label \"fallback\"}}]
  {:pre [(some? label)]} (:label settings))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/display {:label \"ok\"}) 0)
(inc (a/display {:label \"ok\"}))
(subs (a/defaulted {}) 0)")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [display (fn [{:keys [label] :as m}] {:pre [(some? label)]} (:label m))
        defaulted (fn [{:keys [label] :as m :or {label "fallback"}}] {:pre [(some? label)]} (:label m))]
    (is (= "ok" (display {:label "ok"})))
    (is (nil? (defaulted {})))))

(deftest preconditions-require-fields-of-unannotated-map-parameters
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defn display [{:keys [label]}] {:pre [(string? label)]} (subs label 0))
(defn with-default [{:keys [label] :or {label \"fallback\"}}] {:pre [(string? label)]} label)
(defn flagged [{:keys [ready]}] {:pre [(some? ready)]} ready)
(s/def ::name (s/nilable string?))
(defn named [{:api/keys [name]}] {:pre [(some? name)]} name)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/display {:label \"ok\"}) 0)
(a/display {})
(a/display {:label 4})
(a/display {:label nil})
(subs (a/with-default {}) 0)
(a/flagged {:ready false})
(a/flagged {})
(a/named {:api/name \"ok\"})
(a/named {:api/name nil})")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 3 "TSP2741"] ["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2322"]
            ["client.clj" 8 "TSP2741"] ["client.clj" 10 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [display (fn [{:keys [label]}] {:pre [(string? label)]} label)
        flagged (fn [{:keys [ready]}] {:pre [(some? ready)]} ready)]
    (is (thrown? AssertionError (display {})))
    (is (false? (flagged {:ready false})))))

(deftest preconditions-narrow-destructured-locals-and-export-result-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/fdef label :args (s/cat :options (s/keys :opt-un [::label])) :ret string?)
(defn label [{:keys [label]}] {:pre [(some? label)]} (subs label 0))
(defn display [{:keys [label]}] {:pre [(string? label)]} label)
(defn broken [{:keys [label]}] {:pre [(string? label)]} (inc label))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (a/label {:label \"name\"}) 0)
(subs (a/display {:label \"name\"}) 0)
(inc (a/display {:label \"name\"}))")
        result (check/check-files [api client] {})]
    (is (= [["api.clj" 6 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [render (fn [{:keys [label]}] {:pre [(string? label)]} (subs label 0))]
    (is (= "name" (render {:label "name"})))
    (is (thrown? AssertionError (render {})))))

(deftest guarded-map-aliases-accept-nil-across-files
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn index-stage [{:keys [aggregation order-by] :as stage}]
  (if (and aggregation order-by) (update stage :order-by reverse) stage))
(defn guarded-size [{:keys [aggregation] :as stage}]
  (when aggregation (.size ^java.util.Map stage)))
(defn force-size [{:keys [aggregation] :as stage}] (.size ^java.util.Map stage))
(defn default-size [{:keys [aggregation] :as stage :or {aggregation true}}]
  (if aggregation (.size ^java.util.Map stage) stage))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/index-stage nil)
(a/index-stage {:aggregation [1] :order-by [1 2]})
(a/index-stage :not-a-map)
(a/guarded-size nil)
(a/force-size nil)
(a/default-size nil)")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [index-stage (fn [{:keys [aggregation order-by] :as stage}]
                      (if (and aggregation order-by) (update stage :order-by reverse) stage))]
    (is (nil? (index-stage nil)))
    (is (= {:aggregation [1] :order-by '(2 1)} (index-stage {:aggregation [1] :order-by [1 2]})))))

(deftest map-alias-nil-is-allowed-for-resolved-lookup-receivers
  (let [provider (parse/parse-string "options.clj"
                   "(ns options (:refer-clojure :rename {get lookup}))
(defn field-default [{:keys [fallback] :or {fallback \"none\"} :as options}]
  (lookup options :label fallback))
(defn keyword-default [{:keys [fallback] :or {fallback \"none\"} :as options}]
  (:label options fallback))
(defn fully-qualified [{:keys [label] :as options}]
  (let [lookup (constantly :ignored)] (clojure.core/get options :label)))
(defn shadowed [{:keys [label] :as options}]
  (let [{:keys [reader/lookup]} {:reader/lookup (fn [x _] (.toString x))}]
    (lookup options :label)))
(defn invoked [{:keys [label] :as options}] (options :label))
(defn empty-path [{:keys [label] :as options}] (get-in options []))
(defmacro wrapper [body] body)
(defn opaque [{:keys [label] :as options}] (wrapper (lookup options :label)))")
        client (parse/parse-string "client.clj"
                 "(ns client (:require [options :as o]))
(o/field-default nil)
(o/keyword-default nil)
(o/fully-qualified nil)
(o/field-default 1)
(o/shadowed nil)
(o/invoked nil)
(o/empty-path nil)
(o/opaque nil)")
        result (check/check-files [client provider] {})
        issues (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= (mapv #(vector "client.clj" % "TSP2345") (range 5 10))
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str (:diagnostics result)))))

(deftest conditional-threading-allows-nil-options-when-its-field-skips-the-use
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef attach :args (s/cat :value any? :opts map?) :ret map?)
(defn attach [value opts] {:pre [(map? opts)]} {:value value :opts opts})
(s/fdef attach-last :args (s/cat :opts map? :value any?) :ret map?)
(defn attach-last [opts value] {:pre [(map? opts)]} {:value value :opts opts})
(defn decorate [{:keys [decorate?] :as opts}]
  (cond-> {:base true}
    false (assoc :unused true)
    decorate? (attach opts)))
(defn decorate-last [{:keys [decorate? note] :as opts}]
  (cond->> {:base true}
    (and decorate? note) (attach-last opts)))
(defn unconditional [{:keys [decorate?] :as opts}]
  (cond-> {:base true} true (attach opts)))
(defn defaults [{:keys [decorate?] :or {decorate? true} :as opts}]
  (cond-> {:base true} decorate? (attach opts)))
(defn separate-control [enabled? {:keys [decorate?] :as opts}]
  (cond-> {} enabled? (attach opts)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/decorate nil)
(a/decorate {:decorate? true})
(a/decorate-last nil)
(a/decorate-last {:decorate? true :note :add})
(a/unconditional nil)
(a/defaults nil)
(a/separate-control true nil)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [attach (fn [value opts] {:pre [(map? opts)]} {:value value :opts opts})
        decorate (fn [{:keys [decorate?] :as opts}]
                   (cond-> {:base true} decorate? (attach opts)))
        unconditional (fn [{:keys [decorate?] :as opts}]
                        (cond-> {:base true} true (attach opts)))]
    (is (= {:base true} (decorate nil)))
    (is (= {:value {:base true} :opts {:decorate? true}} (decorate {:decorate? true})))
    (is (thrown? AssertionError (unconditional nil)))))

(deftest destructuring-defaults-run-for-absent-keys-and-preserve-stored-nil
  (let [source "(let [{n :count :or {n 7}} {}] (inc n))
(let [{n \"count\" :or {n 7}} nil] (inc n))
(let [{n 'count :or {n 7}} {'count 3}] (inc n))
(let [{:strs [n] :or {n 7}} {:n nil}] (inc n))
(let [{:syms [n] :or {n 7}} {\"n\" nil}] (inc n))
(let [{:strs [n] :or {n 7}} {\"n\" nil}] (inc n))
(let [{n :count :or {n 7}} {:count nil}] (inc n))
(let [{:keys [n] :or {n (.substring 3 1)}} {:n 2}] (inc n))
(let [{:keys [n] :or {n (inc (:seed m))} :as m} {:seed 2}] (inc n))"
        issues (diagnostics source)]
    (is (= [[7 "TSP2531"] [8 "TSP2531"] [9 "TSP2339"]] (locations issues))
        (pr-str issues))
    (is (every? #(str/includes? (:message %) ":or applies only when the key is absent")
                (take 2 issues)))))

(deftest literal-map-types-survive-destructuring-and-narrowing
  (let [source "(let [{n \"fixture/n\"} {\"fixture/n\" 1}] (inc n))
(let [{:fixture/syms [n]} {'fixture/n 1}] (inc n))
(let [{:syms [fixture/n]} {'fixture/n 1}] (inc n))
(let [{{:strs [n]} 'outer} {'outer {\"n\" 1}}] (inc n))
(let [{:strs [n] :or {n \"missing\"}} {\"n\" 1}] (inc n))
(let [{:syms [n]} {'n 1}] (.substring n 1))
(defn branch [flag]
  (let [{:strs [tag value]} (if flag {\"tag\" :left \"value\" 1}
                                     {\"tag\" :right \"value\" \"text\"})]
    (case tag
      :left (inc value)
      :right (.substring value 1))))"
        issues (diagnostics source)]
    (is (= [[7 "TSP2339"] [13 "TSP7023"]] (locations issues)) (pr-str issues))
    (is (str/includes? (:message (second issues)) "value is known to be String"))))

(deftest type-hints-are-checked-against-the-selected-field
  (let [issues (diagnostics "(let [{:strs [^String label]} {\"label\" \"text\"}] (.substring label 1))
(let [{:strs [^String label]} {\"label\" 7}] (.substring label 1))")]
    (is (= [[3 "TSP2322"]] (locations issues)) (pr-str issues))))

(deftest map-alias-type-hints-are-checked-and-used-for-interop
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/fdef options-size :args (s/cat :opts (s/keys :req-un [::label])) :ret int?)
(defn options-size [{:keys [label] :as ^java.util.Map opts}]
  (.size opts))
(defn invalid-hint []
  (let [{:as ^String opts} {:label \"hello\"}]
    (.length opts)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/options-size {:label \"hello\"})
(a/options-size {:label 42})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 7 "TSP2322"] ["client.clj" 3 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (str/includes? (:message (first issues)) "hint String contradicts the type"))))

(deftest vector-destructuring-checks-the-input-operation
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef head :args (s/cat :value (s/tuple string? int?)) :ret string?)
(defn head [[label _]] label)
(s/fdef invalid-head :args (s/cat :value int?) :ret any?)
(defn invalid-head [[x]] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/head [\"good\" 1])
(a/head [1 \"wrong\"])
(let [[x] {:a 1}] x)
(let [[x] #{1}] x)
(let [[x & xs] {:a 1}] x)
(let [[x & xs] #{1}] x)
(let [[& xs] 42] xs)
(let [[:as x] 42] x)
(let [[] 42] :ok)
(let [[x] \"a\"] x)
(let [[x] nil] x)
(let [[x] (int-array [3])] x)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP2345"] ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP2345"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (str/includes? (:message (nth issues 2)) "uses nth"))
    (is (str/includes? (:message (last issues)) "uses seq")))
  (is (= [:a 1] (let [[x & xs] {:a 1}] x)))
  (is (= 42 (let [[:as x] 42] x)))
  (is (thrown? UnsupportedOperationException (let [[x] {:a 1}] x)))
  (is (thrown? IllegalArgumentException (let [[& xs] 42] xs))))

(deftest vector-destructuring-with-rest-types-map-entries
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef first-value :args (s/cat :index (s/map-of string? int?)) :ret int?)
(defn first-value [[[k v] & more :as values]] (if-some [n v] (inc n) 0))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/first-value {\"one\" 1})
(a/first-value {})
(a/first-value {\"one\" \"wrong\"})
(let [[[k v] & tail] {\"name\" 42}] (inc v))
(let [[[k v] & tail] {\"name\" \"bad\"}] (inc v))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (str/includes? (:message (last issues)) "\"bad\" is not assignable")))
  (is (= ["name" 42] (let [[[k v] & tail] {"name" 42}] [k v]))))

(deftest computed-selectors-check-the-expression-and-bind-the-selected-field
  (let [issues (diagnostics "(let [key :n {n key} {:n 2}] (inc n))
(let [key \"n\" {n key} {\"n\" \"bad\"}] (inc n))
(let [key :missing {n key :or {n 7}} {:n nil}] (inc n))
(let [key :n {n key :or {n 7}} {:n nil}] (inc n))
(let [key :outer {{:strs [n]} key} {:outer {\"n\" 2}}] (inc n))
(let [{n (:selector m) :as m} {:selector :n :n 2}] (inc n))
(let [{n (inc \"bad\")} {:n 2}] n)")]
    (is (= [[3 "TSP2345"] [5 "TSP2531"] [8 "TSP2345"]] (locations issues))
        (pr-str issues))
    (is (str/includes? (:message (second issues)) ":or applies only when the key is absent"))))

(deftest computed-selectors-use-map-of-contracts-across-namespaces
  (let [api (parse/parse-string
             "lookup.clj"
             "(ns lookup (:require [clojure.spec.alpha :as s]))
(s/fdef read-at :args (s/cat :selector string? :values (s/map-of string? int?)) :ret int?)
(defn read-at [selector {value selector :or {value 0}}] (inc value))
(s/fdef nilable-at :args (s/cat :selector string? :values (s/map-of string? (s/nilable int?))) :ret int?)
(defn nilable-at [selector {value selector :or {value 0}}] (inc value))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [lookup :as l]))
(l/read-at \"n\" {\"n\" 2})
(l/read-at \"missing\" {\"n\" 2})
(l/read-at \"n\" {\"n\" \"bad\"})")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["lookup.clj" 5 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (str/includes? (:message (second issues)) "value selected by selector is (s/nilable int?)"))))

(deftest finite-selectors-preserve-types-presence-and-defaults
  (let [issues (diagnostics "(defn present [flag] (let [key (if flag :n \"n\") {n key :or {n :unused}} {:n 1 \"n\" 2}] (inc n)))
(defn fallback [flag] (let [key (if flag :left :right) {n key :or {n 0}} {:left 1}] (inc n)))
(defn missing [flag] (let [key (if flag :left :right) {n key} {:left 1}] (inc n)))
(defn stored-nil [flag] (let [key (if flag :left :right) {n key :or {n 0}} {:left 1 :right nil}] (inc n)))
(defn nested [flag] (let [key (if flag :left :right) {{:strs [n]} key} {:left {\"n\" 1} :right {\"n\" 2}}] (inc n)))
(defn checked-default [flag] (let [key (if flag :left :right) {n key :or {n (inc \"bad\")}} {:left 1 :right 2}] n))")]
    (is (= [[4 "TSP2531"] [5 "TSP2531"] [7 "TSP2345"]] (locations issues))
        (pr-str issues))
    (is (str/includes? (:message (second issues)) ":or applies only when the key is absent"))))

(deftest finite-selectors-use-specs-from-another-namespace
  (let [api (parse/parse-string
             "sides.clj"
             "(ns sides (:require [clojure.spec.alpha :as s]))
(s/def ::side #{:left :right})
(s/def ::left int?)
(s/def ::right int?)
(s/fdef choose :args (s/cat :left? boolean?) :ret ::side)
(defn choose [left?] (if left? :left :right))
(s/fdef numbers :args (s/cat) :ret (s/keys :req-un [::left ::right]))
(defn numbers [] {:left 1 :right 2})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [sides :as sides] [clojure.spec.alpha :as s]))
(s/fdef positive :args (s/cat :left? boolean?) :ret int?)
(defn positive [left?] (let [key (sides/choose left?) {n key} (sides/numbers)] (inc n)))
(s/fdef wrong :args (s/cat :left? boolean?) :ret any?)
(defn wrong [left?] (let [key (sides/choose left?) {n key} {:left 1 :right \"bad\"}] (inc n)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-destructuring-normalizes-known-sequences
  (let [issues (diagnostics "(let [{:keys [n]} (list :n \"first\" :n 2)] (inc n))
(let [{:keys [n]} (list :n \"first\" {:n 2})] (inc n))
(let [{:strs [n]} (list \"n\" 2)] (inc n))
(let [{:keys [n]} (list {:n 2})] (inc n))
(let [{:keys [n] :or {n 0}} (list)] (inc n))
(let [{:keys [n] :or {n 0}} (list nil)] (inc n))
(let [[{:keys [n]}] [(seq [:n 2])]] (inc n))
(let [{:keys [n]} (list :n 2 :n \"bad\")] (inc n))
(let [{:keys [n] :or {n 0}} (list :n 2 {:n nil})] (inc n))
(s/fdef vector-as :args (s/cat) :ret (s/tuple #{:n} int?))
(defn vector-as [] (let [{:as raw} [:n 2]] raw))")]
    (is (= [[9 "TSP2345"] [10 "TSP2531"]] (locations issues)) (pr-str issues))))

(deftest map-destructuring-normalizes-a-tuple-contract-from-another-namespace
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef good :args (s/cat) :ret (s/tuple #{:n} int?))
(defn good [] [:n 2])
(s/fdef bad :args (s/cat) :ret (s/tuple #{:n} string?))
(defn bad [] [:n \"bad\"])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/fdef read-options :args (s/cat) :ret (s/keys :req-un [::n]))
(defn read-options [] (let [{:keys [n] :as m} (seq (options/good))] (inc n) m))
(let [{:keys [n]} (seq (options/bad))] (inc n))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest named-map-bindings-follow-the-expanded-map-order
  (let [issues (diagnostics "(let [i \"outer\" {:keys [a b c d e f g h i] :or {a (inc i)}} {:i 2}] a)
(let [a \"outer\" {:keys [a b c d e f g h i] :or {i (inc a)}} {:a 2}] i)
(let [i :outer {n i :keys [a b c d e f g h i]} {:i :value :outer \"bad\" :value 3}] (inc n))
(let [i \"outer\" {a :a b :b c :c d :d e :e f :f g :g h :h i :i :or {a (inc i)}} {:i 2}] a)
(let [{n (inc \"unused\") :keys [n]} {:n 7}] (inc n))
(let [{:keys [n] :strs [n]} {:n 2 \"n\" \"right\"}] (subs n 0))
(let [{^String n :unused :keys [n]} {:n \"kept\"}] (.substring n 0))
(let [{^String n :unused :keys [n]} {:n 1}] (.substring n 0))")]
    (is (= [[3 "TSP2345"] [9 "TSP2322"]] (locations issues)) (pr-str issues))))

(deftest binding-order-preserves-the-spec-contract-across-namespaces
  (let [api (parse/parse-string
             "rows.clj"
             "(ns rows (:require [clojure.spec.alpha :as s]))
(s/def ::a int?)
(s/def ::b int?)
(s/def ::c int?)
(s/def ::d int?)
(s/def ::e int?)
(s/def ::f int?)
(s/def ::g int?)
(s/def ::h int?)
(s/def ::i int?)
(s/fdef default-a :args (s/cat :row (s/keys :req-un [::i] :opt-un [::a ::b ::c ::d ::e ::f ::g ::h])) :ret int?)
(defn default-a [row]
  (let [i \"outer\" {:keys [a b c d e f g h i] :or {a (inc i)}} row] a))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [rows :as rows]))
(rows/default-a {:i 2})
(rows/default-a {:i \"bad\"})")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest nested-map-and-vector-bindings-follow-the-expanded-map-order
  (let [issues (diagnostics "(let [i :outer {{:keys [n]} i :keys [a b c d e f g h i]} {:i :value :outer {:n \"bad\"} :value {:n 3}}] (inc n))
(let [i :outer {[amount] i :keys [a b c d e f g h i]} {:i :value :outer [\"bad\"] :value [3]}] (inc amount))
(let [i :outer {[amount] i :keys [a b c d e f g h i]} {:i :value :outer [3] :value [\"bad\"]}] (inc amount))
(let [i :outer {[n] i :keys [a b c d e f g h i]} {:i :value :outer [3] :value [\"bad\"]}] (inc n))")]
    (is (= [[4 "TSP2345"]] (locations issues)) (pr-str issues))))

(deftest nested-binding-order-uses-specs-from-another-namespace
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/def :outer/n string?)
(s/fdef data :args (s/cat)
  :ret (s/tuple #{:i} #{:value} #{:value} (s/keys :req-un [::n]) #{:outer} (s/keys :req-un [:outer/n])))
(defn data [] [:i :value :value {:n 3} :outer {:n \"bad\"}])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef read-value :args (s/cat) :ret int?)
(defn read-value []
  (let [i :outer {{:keys [n]} i :keys [a b c d e f g h i]} (seq (options/data))] (inc n)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (empty? issues) (pr-str issues))))

(deftest map-destructuring-keeps-quoted-list-positions
  (let [issues (diagnostics "(let [{:keys [port]} '(:port 5432)] (inc port))
(let [{:syms [port]} '(port 5432)] (inc port))
(let [{:keys [port]} '({:port 5432})] (inc port))
(let [{:keys [port] :or {port 0}} (quote ())] (inc port))
(let [{[port] :ports} '(:ports [5432])] (inc port))
(let [{:keys [expression]} '(:expression (inc \"data\"))] (first expression))
(let [{:keys [port]} '(:port 5432 :port \"bad\")] (inc port))
(let [{:keys [port] :or {port 0}} '(:port 5432 {:port nil})] (inc port))")]
    (is (= [[8 "TSP2345"] [9 "TSP2531"]] (locations issues)) (pr-str issues))))

(deftest quoted-list-destructuring-supports-spec-contracts-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::port int?)
(s/fdef configured :args (s/cat) :ret (s/keys :req-un [::port]))
(defn configured [] (let [{:keys [port] :as m} (quote (:port 5432))] (inc port) m))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options]))
(inc (:port (options/configured)))
(subs (:port (options/configured)) 0)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest sequence-pairs-preserve-map-choices-and-last-writes
  (let [issues (diagnostics "(defn fallback [flag] (let [{:keys [n] :or {n 0}} (list (if flag :n :other) 7)] (inc n)))
(defn suffix [flag] (let [{:keys [n]} (list :n \"old\" (if flag :n :other) \"bad\" {:n 2})] (inc n)))
(defn wrong [flag] (let [{:keys [n]} (list :n 2 (if flag :n :other) \"bad\")] (inc n)))
(defn stored-nil [flag] (let [{:keys [n] :or {n 0}} (list (if flag :n :other) nil)] (inc n)))
(s/def ::left int?)
(s/def ::right int?)
(s/fdef pick :args (s/cat :flag boolean?) :ret (s/or :left (s/keys :req-un [::left]) :right (s/keys :req-un [::right])))
(defn pick [flag] (let [{:as m} (list (if flag :left :right) 1)] m))")]
    (is (= [[4 "TSP2345"] [5 "TSP2531"]] (locations issues)) (pr-str issues)))
  (let [issues (diagnostics (str "(defn many [flag] (let [key (if flag :n :other) "
                                 "{:keys [n]} (list " (apply str (repeat 9 "key 1 ")) ":n 10)] (inc n)))"))]
    (is (= [[2 "TSP210-01"]] (locations issues)) (pr-str issues))))

(deftest sequence-pairs-use-selector-and-tuple-specs-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::selector #{:n :other})
(s/fdef key-for :args (s/cat :flag boolean?) :ret ::selector)
(defn key-for [flag] (if flag :n :other))
(s/fdef entries :args (s/cat :flag boolean?) :ret (s/tuple ::selector int?))
(defn entries [flag] [(key-for flag) 7])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef read-value :args (s/cat :flag boolean?) :ret int?)
(defn read-value [flag] (let [{:keys [n] :or {n 0}} (seq (options/entries flag))] (inc n)))
(s/fdef wrong :args (s/cat :flag boolean?) :ret any?)
(defn wrong [flag] (let [{:keys [n]} (list :n 2 (options/key-for flag) \"bad\")] (inc n)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 5 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest odd-sequence-tails-follow-map-conj-rules
  (let [issues (diagnostics "(let [{:keys [n]} (list :n \"old\" [:n 3])] (inc n))
(let [{:keys [n]} (list :n 2 \"\")] (inc n))
(let [{:as m} (list :n 2 (seq {:n 4}))] m)
(let [{:as singleton} (list 42)] singleton)
(let [{:as m} (list :n 2 42)] m)
(let [{:as m} (list :n 2 \"bad\")] m)
(let [{:as m} (list :n 2 [:n])] m)
(let [{:keys [n]} (list :n 2 [:n \"bad\"])] (inc n))
(defn maybe-tail [flag] (let [{:keys [n]} (list :n 2 (if flag 42 {:n 3}))] (inc n)))
(defn unknown-key [k] (let [{:as m} (list k 2 42)] m))")]
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2345"] [10 "TSP2345"] [11 "TSP2345"]]
           (locations issues))
        (pr-str issues))
    (is (str/includes? (:message (first issues)) "cannot append 42 as map entries"))
    (is (= "map destructuring tail expects a two-element vector, got length 1"
           (:message (nth issues 2))))))

(deftest odd-sequence-tails-use-tuple-specs-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef good :args (s/cat) :ret (s/tuple #{:n} int? (s/tuple #{:n} int?)))
(defn good [] [:n 2 [:n 3]])
(s/fdef bad :args (s/cat) :ret (s/tuple #{:n} int? int?))
(defn bad [] [:n 2 42])")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef amount :args (s/cat) :ret int?)
(defn amount [] (let [{:keys [n]} (seq (options/good))] (inc n)))
(let [{:as m} (seq (options/bad))] m)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"]] (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest find-entries-preserve-presence-and-the-selected-value
  (let [issues (diagnostics "(let [{:keys [n]} (list :n \"old\" (find {:n 4} :n))] (inc n))
(let [{:keys [n]} (list :n 2 (find {} :n))] (inc n))
(let [{:keys [n]} (list :n 2 (find nil :n))] (inc n))
(let [{:keys [n] :or {n 0}} (list :n 2 (find {:n nil} :n))] (inc n))
(let [{:strs [n]} (list \"n\" 2 (find {\"n\" \"bad\"} \"n\"))] (inc n))
(s/fdef entry-key :args (s/cat) :ret #{:n})
(defn entry-key [] (key (find {:n 4} :n)))
(s/fdef from-map :args (s/cat :values (s/map-of string? int?)) :ret int?)
(defn from-map [values] (let [{:strs [n]} (list \"n\" 2 (find values \"n\"))] (inc n)))
(let [{:syms [n]} (list :unused \"old\" (find {'n 4} 'n))] (inc n))
(find {} :n :extra)")]
    (is (= [[5 "TSP2531"] [6 "TSP2345"] [12 "TSP2554"]] (locations issues)) (pr-str issues))))

(deftest find-entries-preserve-field-contracts-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/def :text/n string?)
(s/fdef numbers :args (s/cat) :ret (s/keys :req-un [::n]))
(defn numbers [] {:n 4})
(s/fdef texts :args (s/cat) :ret (s/keys :req-un [:text/n]))
(defn texts [] {:n \"bad\"})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef amount :args (s/cat) :ret int?)
(defn amount [] (let [{:keys [n]} (list :n \"old\" (find (options/numbers) :n))] (inc n)))
(let [{:keys [n]} (list :n 2 (find (options/texts) :n))] (inc n))
(s/fdef entry-value :args (s/cat) :ret int?)
(defn entry-value [] (val (find (options/numbers) :n)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 4 "TSP2345"]] (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest bounded-iseq-destructuring-retains-singleton-and-map-results
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::short (s/coll-of keyword? :kind list? :max-count 1))
(s/def ::more (s/coll-of keyword? :kind list? :min-count 1 :max-count 4))
(s/fdef bind-short :args (s/cat :items ::short))
(defn bind-short [{:as value}] value)
(s/fdef bind-more :args (s/cat :items ::more))
(defn bind-more [{:as value}] value)
(s/fdef limit :args (s/cat :items (s/coll-of int? :kind list? :max-count 1)) :ret int?)
(defn limit [{:keys [n] :or {n 9}}] (inc n))
(s/fdef returns-map :args (s/cat :items ::short) :ret map?)
(defn returns-map [{:as value}] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(inc (a/limit (list)))
(inc (a/limit (list 7)))
(let [value (a/bind-short (list :ready))] (if (keyword? value) (name value) (count value)))
(let [value (a/bind-more (list :n :ready))] (if (keyword? value) (name value) (count value)))
(a/limit (list 1 2))
(find (a/bind-short (list :ready)) :n)
(find (a/bind-more (list :ready)) :n)")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 11 "TSP2322"]
            ["client.clj" 6 "TSP330-01"] ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest singleton-iseq-binds-its-element-and-reads-fields-from-it
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef single :args (s/cat :args (s/coll-of keyword? :kind list? :min-count 1 :max-count 1)))
(defn single [{:as value}] value)
(s/fdef odd-tail :args (s/cat :args (s/coll-of keyword? :kind list? :min-count 3 :max-count 3)))
(defn odd-tail [{:as value}] value)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(name (a/single (list :ready)))
(subs (a/single (list :ready)) 0)
(a/single (list :label :ready))
(let [{:as value} (list :ready)] (subs value 0))
(let [{:keys [label]} (list :ready)] (inc label))
(let [{:keys [label] :or {label 9}} (list :ready)] (inc label))
(let [{value 0 :as vector :keys [label] :or {label 9}} (list [23])] [(inc value) (inc (nth vector 0)) (inc label)])
(let [{value :ready :or {value 12}} (list #{:ready})] (inc value))
(let [{:keys [label]} (list (list :label \"inner\"))] (inc label))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 5 "TSP2345"]
            ["client.clj" 3 "TSP2345"] ["client.clj" 4 "TSP330-01"]
            ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2531"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= [:ready 9] (let [{:as value :keys [label] :or {label 9}} (list :ready)] [value label])))
  (is (= [23 [23] 9]
         (let [{value 0 :as vector :keys [label] :or {label 9}} (list [23])] [value vector label]))))

(deftest homogeneous-iseq-contracts-type-map-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::args (s/coll-of keyword? :kind list? :min-count 2 :max-count 2))
(s/def ::odd-args (s/coll-of keyword? :kind list? :min-count 3 :max-count 3))
(s/fdef label :args (s/cat :args ::args) :ret (s/tuple string? (s/map-of keyword? keyword?)))
(defn label [args]
  (let [{:keys [label] :as all :or {label :default}} args]
    [(name label) all]))
(s/fdef broken :args (s/cat :args ::args))
(defn broken [args] (let [{:keys [label] :or {label :default}} args] (inc label)))
(s/fdef odd-form :args (s/cat :args ::odd-args))
(defn odd-form [args] (let [{:keys [label]} args] label))
(s/fdef one-map :args (s/cat :args (s/coll-of (s/map-of keyword? string?) :kind list? :min-count 1 :max-count 1)) :ret string?)
(defn one-map [args] (let [{:keys [label] :or {label \"default\"}} args] (subs label 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/label (list :label :ready))
(a/label (list :other :ready))
(a/label (list :label 42))
(a/one-map (list {:label \"ready\"}))")
        diagnostics (:diagnostics (check/check-files [api client] {}))]
    (is (= [["api.clj" 9 "TSP2345"] ["api.clj" 11 "TSP2345"] ["client.clj" 4 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= [:ready {:label :ready}]
         (let [{:keys [label] :as all} (list :label :ready)] [label all])))
  (is (= "ready" (let [{:keys [label]} (list {:label "ready"})] label)))
  (is (thrown? IllegalArgumentException
               (let [{:keys [label]} (list :label :ready :odd)] label))))

(deftest odd-sequence-tails-check-map-entry-positions
  (let [issues (diagnostics "(let [{:keys [n]} (list :n \"old\" (list (find {:n 4} :n)))] (inc n))
(let [{:keys [n]} (list :n 2 (list))] (inc n))
(let [{:keys [n]} (list :n 2 (find {} :n))] (inc n))
(let [{:keys [n] :or {n 0}} (list :n 2 (list (find {:n nil} :n)))] (inc n))
(let [{:as m} (list :n 2 (list (find {} :n)))] m)
(let [{:as m} (list :n 2 (list (find {:n 4} :n) 42))] m)
(s/fdef maybe-entry :args (s/cat :values (s/map-of keyword? int?)) :ret int?)
(defn maybe-entry [values] (let [{:keys [n]} (list :n 2 (list (find values :n)))] (inc n)))")]
    (is (= [[5 "TSP2531"] [6 "TSP2531"] [7 "TSP2345"] [9 "TSP2531"]]
           (locations issues))
        (pr-str issues))
    (is (= ["map destructuring tail entry at index 0 may be nil"
            "map destructuring tail entry at index 1 must be a Map.Entry, got 42"
            "map destructuring tail entry at index 0 may be nil"]
           (mapv :message (rest issues))))))

(deftest odd-sequence-tails-apply-map-entries-in-order-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/def :text/n string?)
(s/fdef numbers :args (s/cat) :ret (s/keys :req-un [::n]))
(defn numbers [] {:n 4})
(s/fdef texts :args (s/cat) :ret (s/keys :req-un [:text/n]))
(defn texts [] {:n \"bad\"})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef amount :args (s/cat) :ret int?)
(defn amount []
  (let [{:keys [n]} (list :n \"old\" (list (find (options/texts) :n) (find (options/numbers) :n)))]
    (inc n)))
(let [{:keys [n]} (list :n 2 (list (find (options/numbers) :n) (find (options/texts) :n)))]
  (inc n))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP2345"]] (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest positional-destructuring-checks-final-jvm-sources
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]) (:import [java.time Instant]))
(s/fdef head :args (s/cat :value (partial instance? Instant)))
(defn head [value] (let [[x] value] x))
(s/fdef rest-of :args (s/cat :value (partial instance? Instant)))
(defn rest-of [value] (let [[& xs] value] xs))
(s/fdef unchanged :args (s/cat :value (partial instance? Instant)) :ret (partial instance? Instant))
(defn unchanged [value] (let [[:as original] value] original))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]) (:import [java.time Instant]))
(a/unchanged Instant/EPOCH)
(nth Instant/EPOCH 0 :fallback)
(nth Instant/EPOCH -1 :fallback)
(let [[c] (StringBuilder. \"abc\")] c)
(let [[a & xs] (StringBuffer. \"abc\")] [a xs])")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 3 "TSP2345"] ["api.clj" 5 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest final-java-character-sequences-preserve-positional-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef letter :args (s/cat :x char?) :ret char?)
(defn letter [x] x)
(s/def ::text (s/or :builder (partial instance? StringBuilder) :buffer (partial instance? StringBuffer)))
(s/fdef read-head :args (s/cat :text ::text))
(defn read-head [text] (let [[x] text] x))
(s/fdef wrong :args (s/cat :text ::text))
(defn wrong [text] (let [[x] text] (when (some? x) (inc x))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(when-some [x (a/read-head (StringBuilder. \"abc\"))] (a/letter x))
(when-some [x (a/read-head (StringBuilder. \"abc\"))] (subs x 0))
(a/letter (nth (StringBuffer. \"abc\") 1))
(a/letter (let [[first-letter & _] (StringBuffer. \"abc\")] first-letter))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 8 "TSP2345"] ["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest odd-sequence-tails-use-the-source-map-of-seq
  (let [issues (diagnostics "(let [{:keys [n]} (list :n \"old\" (seq {:n 4 :other 3}))] (inc n))
(let [{:keys [n]} (list :n 2 (seq {:other \"unrelated\"}))] (inc n))
(let [{:keys [n]} (list :n 2 (seq (seq {})))] (inc n))
(let [{:keys [n]} (list :n 2 (next (seq {:n \"removed\"})))] (inc n))
(let [{:keys [n]} (list :n 2 (rest (seq {:n \"removed\"})))] (inc n))
(let [{:keys [n]} (list :n 2 (seq {:n \"bad\"}))] (inc n))
(let [{:keys [n] :or {n 0}} (list :n 2 (seq {:n nil}))] (inc n))
(let [{:keys [n]} (list :n \"old\" (conj (seq {:other 2}) (find {:n 4} :n)))] (inc n))
(let [{:keys [n]} (seq {:n \"bad\" :other 4})] (inc n))")]
    (is (= [[7 "TSP2345"] [8 "TSP2531"] [9 "TSP210-01"] [10 "TSP2531"]]
           (locations issues))
        (pr-str issues))))

(deftest odd-sequence-tails-use-open-map-contracts-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/def ::amount int?)
(s/def :text/n string?)
(s/fdef numbers :args (s/cat) :ret (s/keys :req-un [::n] :opt-un [::amount]))
(defn numbers [] {:n 4})
(s/fdef texts :args (s/cat) :ret (s/keys :req-un [:text/n]))
(defn texts [] {:n \"bad\" :extra \"text\"})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef amount :args (s/cat) :ret int?)
(defn amount []
  (let [entries (seq (options/numbers))
        {:keys [n amount]} (list :n \"old\" :amount 2 (seq entries))]
    (+ n amount)))
(let [{:keys [n]} (list :n 2 (seq (options/texts)))] (inc n))
(let [{:keys [extra]} (list :n 2 :extra 0 (seq (options/texts)))] (inc extra))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest odd-sequence-tails-use-enumerated-map-of-keys-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/def ::number-key #{:n :limit})
(s/fdef numbers :args (s/cat) :ret (s/map-of ::number-key int?))
(defn numbers [] {:n 4})
(s/fdef nullable :args (s/cat) :ret (s/map-of #{:n} (s/nilable int?)))
(defn nullable [] {:n nil})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef amount :args (s/cat) :ret int?)
(defn amount []
  (let [entries (seq (options/numbers))
        {:keys [n limit] :or {limit 0} :as all} (list :n 2 entries)]
    (+ n limit (get all :limit 0))))
(let [{:keys [n] :or {n 0}} (list :n 2 (options/nullable))] (inc n))
(let [{:keys [limit]} (list :n 2 (seq (options/numbers)))] (inc limit))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 7 "TSP2531"] ["client.clj" 8 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest odd-sequence-tails-with-broad-map-of-keys-check-overwrites
  (let [issues (diagnostics "(s/fdef strings :args (s/cat) :ret (s/map-of string? string?))
(defn strings [] {\"n\" \"replacement\"})
(let [{:keys [n] :as all} (list :n 2 (seq (strings)))] (+ n (get all :n)))
(let [{:strs [n]} (list \"n\" 2 (seq (strings)))] (inc n))
(let [{:strs [n]} (list \"n\" \"old\" (strings))] (.length n))")]
    (is (= [[5 "TSP2345"]] (locations issues))
        (pr-str issues))))

(deftest odd-sequence-tails-retain-broad-map-of-values-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef counts :args (s/cat) :ret (s/map-of string? int?))
(defn counts [] {\"amount\" 4})
(s/fdef texts :args (s/cat) :ret (s/map-of string? string?))
(defn texts [] {\"amount\" \"bad\"})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef amount :args (s/cat :key string?) :ret int?)
(defn amount [key]
  (let [{:strs [amount] :or {amount 0} :as all} (list :tag :count (seq (options/counts)))]
    (+ amount (get all \"amount\" 0) (get all key 0) (get-in all [key] 0))))
(let [{:strs [amount] :or {amount 0}} (list :tag :count (options/texts))] (inc amount))
(let [{:strs [amount]} (list :tag :count (options/counts))] (inc amount))
(let [{:as all} (list :tag :count (seq (options/texts)))] (inc (get all \"amount\" 0)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2531"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-of-tails-check-additional-entries-at-contract-boundaries
  (let [issues (diagnostics "(s/def ::amount int?)
(s/fdef accept-keys :args (s/cat :values (s/keys :opt-un [::amount])) :ret any?)
(defn accept-keys [values] values)
(s/fdef accept-counts :args (s/cat :values (s/map-of keyword? int?)) :ret any?)
(defn accept-counts [values] values)
(s/fdef counts :args (s/cat) :ret (s/map-of keyword? int?))
(defn counts [] {:amount 4})
(s/fdef texts :args (s/cat) :ret (s/map-of keyword? string?))
(defn texts [] {:amount \"bad\"})
(let [{:as all} (list :seed 2 (counts))]
  (accept-counts all)
  (accept-keys all))
(let [{:as all} (list :seed 2 (texts))]
  (accept-counts all)
  (accept-keys all)
  (accept-keys (assoc all :amount 4))
  (accept-keys (dissoc all :amount))
  (inc (get (dissoc all :amount) :amount 0))
  (inc (get (into all [[:amount 4]]) :amount 0)))")]
    (is (= [[15 "TSP2345"] [16 "TSP2345"]] (locations issues))
        (pr-str issues))))

(deftest contains-refines-map-of-tails-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef counts :args (s/cat) :ret (s/map-of string? int?))
(defn counts [] {\"n\" 4})
(s/fdef keyword-counts :args (s/cat) :ret (s/map-of keyword? int?))
(defn keyword-counts [] {:n 4})
(s/fdef nullable :args (s/cat) :ret (s/map-of string? (s/nilable int?)))
(defn nullable [] {\"n\" nil})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef amount :args (s/cat) :ret int?)
(defn amount []
  (let [{:strs [n] :as all} (list :tag :count (seq (options/counts)))]
    (if (contains? all \"n\") (+ n (get all \"n\")) 0)))
(let [{:keys [n] :as all} (list :tag :count (options/keyword-counts))]
  (if (contains? all :n) (inc n) (get all :n 0)))
(let [{:strs [n] :as all} (list :tag :count (options/nullable))]
  (if (contains? all \"n\") (inc n) 0))
(let [{:strs [n] :as all} (list :tag :count (options/nullable))]
  (if (and (contains? all \"n\") (some? (get-in all [\"n\"]))) (+ n (get all \"n\")) 0))
(let [{:as all} (list :tag :count (seq (options/counts)))]
  (if (contains? all :unexpected) (inc \"unreachable\") 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2531"]] (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "n may be nil" (:message (first issues))))))

(deftest contains-refines-absence-of-an-indexed-tail-key
  (let [issues (diagnostics "(s/fdef counts :args (s/cat) :ret (s/map-of string? int?))
(defn counts [] {})
(let [{:strs [n] :as all} (list :tag :count (seq (counts)))]
  (if (contains? all \"n\") (inc n) (if (nil? n) 0 (inc \"unreachable\"))))
(let [{:strs [n] :as all} (list :tag :count (counts))]
  (when-not (contains? all \"n\") (inc n)))")]
    (is (= [[7 "TSP2531"]] (locations issues)) (pr-str issues))))

(deftest some-refines-fields-from-map-of-tails-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef nullable :args (s/cat) :ret (s/map-of string? (s/nilable int?)))
(defn nullable [] {\"n\" nil})
(s/def ::n int?)
(s/fdef nested :args (s/cat) :ret (s/map-of string? (s/keys :req-un [::n])))
(defn nested [] {\"value\" {:n 4}})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef total :args (s/cat) :ret int?)
(defn total []
  (let [{:strs [n] :as all} (list :tag :count (seq (options/nullable)))]
    (if (some? (get all \"n\")) (+ n (get all \"n\")) 0)))
(let [{:strs [n] :as all} (list :tag :count (options/nullable))]
  (if (some? n) (inc (get all \"n\")) 0))
(let [{{:keys [n]} \"value\" :as all} (list :tag :count (seq (options/nested)))]
  (if (some? (get-in all [\"value\" :n])) (+ n (get-in all [\"value\" :n])) 0))
(let [{:as all} (list :tag :count (options/nullable))]
  (if (nil? (get all \"n\")) (inc (get all \"n\" 0)) 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest map-of-tail-value-guards-distinguish-absence-and-false
  (let [issues (diagnostics "(s/fdef counts :args (s/cat) :ret (s/map-of string? int?))
(defn counts [] {})
(let [{:as all} (list :tag :count (seq (counts)))]
  (if (nil? (get all \"n\")) (inc (get all \"n\" 0)) (inc (get all \"n\"))))
(s/fdef flags :args (s/cat) :ret (s/map-of string? false?))
(defn flags [] {\"enabled\" false})
(let [{:as all} (list :tag :flags (flags))]
  (if (some? (get all \"enabled\")) (inc (get all \"enabled\")) 0))")]
    (is (= [[9 "TSP2345"]] (locations issues)) (pr-str issues))))

(deftest some-bindings-refine-map-of-tails-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef counts :args (s/cat) :ret (s/map-of string? int?))
(defn counts [] {\"n\" 4})
(s/fdef nullable :args (s/cat) :ret (s/map-of string? (s/nilable int?)))
(defn nullable [] {\"n\" nil})
(s/fdef flags :args (s/cat) :ret (s/map-of keyword? false?))
(defn flags [] {:enabled false})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef total :args (s/cat) :ret int?)
(defn total []
  (let [{:strs [n] :as all} (list :tag :count (seq (options/counts)))]
    (if-some [value (get all \"n\")] (+ value n (get all \"n\")) (inc (get all \"n\" 0)))))
(let [{:strs [n] :as all} (list :tag :count (options/nullable))]
  (when-some [value n] (+ value (get all \"n\"))))
(let [{:as all} (list :tag :count (options/nullable))]
  (if-some [value (get all \"n\")] (inc value) (inc (get all \"n\" 0))))
(let [{:keys [enabled] :as all} (list :tag :flags (options/flags))]
  (when-some [value (get all :enabled)] (inc enabled)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2531"] ["client.clj" 11 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "false is not assignable to number?" (:message (second issues))))))

(deftest some-binding-with-a-default-does-not-prove-key-presence
  (let [issues (diagnostics "(s/fdef counts :args (s/cat) :ret (s/map-of string? int?))
(defn counts [] {})
(let [{:as all} (list :tag :count (counts))]
  (if-some [n (get all \"n\" 0)] (inc (get all \"n\")) (inc \"unreachable\")))")]
    (is (= [[5 "TSP2531"]] (locations issues)) (pr-str issues))))

(deftest truth-bindings-refine-map-of-tails-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef counts :args (s/cat) :ret (s/map-of string? (s/or :count int? :disabled false?)))
(defn counts [] {\"n\" 4})
(s/fdef nullable :args (s/cat) :ret (s/map-of string? (s/nilable int?)))
(defn nullable [] {\"n\" nil})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef total :args (s/cat) :ret int?)
(defn total []
  (let [{:strs [n] :as all} (list :tag :count (seq (options/counts)))]
    (if-let [value (get all \"n\")] (+ value n (get all \"n\")) 0)))
(let [{:strs [n] :as all} (list :tag :count (options/counts))]
  (when-let [value n] (+ value (get all \"n\"))))
(let [{:as all} (list :tag :count (options/counts))]
  (if-let [value (get all \"n\")] (inc value) (inc (get all \"n\" 0))))
(let [{:as all} (list :tag :count (options/nullable))]
  (if-let [value (get all \"n\")] (inc value) (inc (get all \"n\" 0))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2345"] ["client.clj" 11 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (str/includes? (:message (first issues)) "false"))))

(deftest truth-binding-with-a-default-does-not-prove-key-presence
  (let [issues (diagnostics "(s/fdef counts :args (s/cat) :ret (s/map-of string? int?))
(defn counts [] {})
(let [{:as all} (list :tag :count (counts))]
  (when-let [n (get all \"n\" 0)] (inc (get all \"n\"))))")]
    (is (= [[5 "TSP2531"]] (locations issues)) (pr-str issues))))

(deftest conditional-bindings-share-field-narrowing-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef values :args (s/cat) :ret (s/map-of string? (s/or :text string? :count int?)))
(defn values [] {\"n\" \"word\"})
(s/fdef size-of :args (s/cat :text string?) :ret int?)
(defn size-of [^String text] (.length text))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef total :args (s/cat) :ret int?)
(defn total []
  (let [{:strs [n] :as all} (list :tag :count (seq (options/values)))]
    (if-some [value (get all \"n\")]
      (if (string? value) (+ (options/size-of n) (options/size-of (get all \"n\"))) (inc n))
      0)))
(let [{:strs [n] :as all} (list :tag :count (options/values))]
  (when-some [value n] (when (string? value) (options/size-of (get all \"n\")))))
(let [{:strs [n] :as all} (list :tag :count (options/values))]
  (if-let [value (get all \"n\")] (if (string? value) (options/size-of n) (inc n)) 0))
(let [{:strs [n] :as all} (list :tag :count (options/values))]
  (when-let [value n] (when (string? value) (options/size-of (get all \"n\")))))
(let [{:as all} (list :tag :count (options/values))]
  (when-some [value (get all \"n\")] (when (string? value) (inc (get all \"n\")))))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 15 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (= "string? is not assignable to number?" (:message (first issues))))))

(deftest conditional-bindings-keep-proofs-about-the-bound-value
  (let [issues (diagnostics "(s/def ::n int?)
(s/def ::flag boolean?)
(s/fdef open-options :args (s/cat) :ret (s/keys :opt-un [::flag]))
(defn open-options [] {})
(let [opts (open-options)]
  (if-some [n (::n opts)] (if (contains? opts :flag) (inc n) 0) 0))
(s/fdef counts :args (s/cat) :ret (s/map-of string? int?))
(defn counts [] {})
(let [{:strs [n] :as all} (list :tag :count (counts))]
  (when-some [value (get all \"n\" 0)] (when (int? value) (inc n))))")]
    (is (= [[11 "TSP2531"]] (locations issues)) (pr-str issues))))

(deftest quoted-symbol-keys-share-field-narrowing-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef values :args (s/cat) :ret (s/map-of symbol? (s/or :text string? :count int?)))
(defn values [] {'n \"word\"})
(s/fdef counts :args (s/cat) :ret (s/map-of symbol? int?))
(defn counts [] {'fixture/n 4})
(s/fdef nullable :args (s/cat) :ret (s/map-of symbol? (s/nilable int?)))
(defn nullable [] {'n nil})
(s/fdef size-of :args (s/cat :text string?) :ret int?)
(defn size-of [^String text] (.length text))")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef total :args (s/cat) :ret int?)
(defn total []
  (let [{:syms [n] :as all} (list :tag :count (seq (options/values)))]
    (if-some [value (get all 'n)]
      (if (string? value) (+ (options/size-of n) (options/size-of (get-in all ['n]))) (inc n))
      0)))
(let [{:syms [fixture/n] :as all} (list :tag :count (options/counts))]
  (if (contains? all (quote fixture/n)) (+ n (get all 'fixture/n)) 0))
(let [{:syms [fixture/n] :as all} (list :tag :count (seq (options/counts)))]
  (if-some [value (get-in all [(quote fixture/n)])] (+ n value (get all 'fixture/n)) 0))
(let [{:as all} (list :tag :count (options/nullable))]
  (inc (get all 'n 0)))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 13 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest quoted-symbol-reads-distinguish-key-kind-and-namespace
  (let [issues (diagnostics "(inc (get {'n 4 :n \"keyword\" \"n\" nil} 'n))
(inc (get {\"n\" nil} 'n 0))
(inc (get-in {'fixture/n {'n 4}} [(quote fixture/n) 'n]))
(inc (get {'n 4 'fixture/n \"bad\"} 'fixture/n))")]
    (is (= [[5 "TSP2345"]] (locations issues)) (pr-str issues))))

(deftest quoted-symbol-map-edits-retain-shapes-across-namespaces
  (let [api (parse/parse-string
             "options.clj"
             "(ns options (:require [clojure.spec.alpha :as s]))
(s/fdef stamp :args (s/cat :options map?) :ret map?)
(defn stamp [options] (assoc options 'fixture/n 4))
(s/fdef discard :args (s/cat :options map?) :ret map?)
(defn discard [options] (-> options (dissoc (quote fixture/n))))
(s/fdef counts :args (s/cat) :ret (s/map-of symbol? int?))
(defn counts [] {'fixture/n 4})")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [options :as options] [clojure.spec.alpha :as s]))
(s/fdef total :args (s/cat) :ret int?)
(defn total []
  (let [{:syms [fixture/n] :as all} (options/stamp {'fixture/n \"old\" 'n 2})]
    (+ n (get all 'n))))
(inc (get (options/discard {'fixture/n nil 'n 4}) 'fixture/n 0))
(let [{:as all} (list :tag :count (options/counts))
      {:syms [fixture/n]} (assoc all 'fixture/n \"bad\")]
  (inc n))
(inc (get (assoc {'n 1} (quote fixture/n) nil) 'fixture/n 0))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))))

(deftest quoted-symbol-map-edits-distinguish-missing-and-stored-values
  (let [issues (diagnostics "(s/fdef words :args (s/cat) :ret (s/map-of symbol? string?))
(defn words [] {'fixture/n \"old\"})
(let [{:as all} (list :tag :count (seq (words)))]
  (inc (get (dissoc all (quote fixture/n)) 'fixture/n 0)))
(inc (get (assoc {'n nil} 'n \"old\" (quote n) 4) 'n))
(inc (get (dissoc {'n 1 \"n\" \"bad\"} 'n) \"n\"))")]
    (is (= [[7 "TSP2345"]] (locations issues)) (pr-str issues))))

(deftest clojure-1-12-destructuring-runtime-cases
  (is (= [7 nil 3 1 3 4]
         (let [{absent :count :or {absent 7}} nil
               {:strs [n] :or {n 7}} {"n" nil}
               {present 'count :or {present 7}} {'count 3}
               {a "fixture/a"} {"fixture/a" 1}
               {:fixture/syms [c]} {'fixture/c 3}
               {:syms [fixture/d]} {'fixture/d 4}]
           [absent n present a c d])))
  (is (= [2 1]
         (let [calls (atom 0)
               selector (fn [] (swap! calls inc) :n)
               {value (selector)} {:n 2}]
           [value @calls]))))

(deftest inferred-map-parameters-normalize-known-sequence-arguments
  (let [lib (parse/parse-string "lib.clj" "(ns lib (:require [clojure.spec.alpha :as s]))
(defn read-id [{:keys [id]}] id)
(defn defaulted [{:keys [id] :or {id 1}}] id)
(defn extract [{:keys [id]}] (str id))
(defn tagged [_ {:keys [id]}] id)
(s/fdef declared :args (s/cat :m map?) :ret any?)
(defn declared [{:keys [id]}] id)
(defn signed {:t/sig '[map? :-> any?]} [{:keys [id]}] id)")
        app (parse/parse-string "app.clj" "(ns app (:require [lib :as l]))
(inc (l/read-id (list :id 1)))
(inc (l/read-id (list :id \"s\")))
(inc (l/read-id (list {:id 1})))
(inc (l/read-id (list {:id \"s\"})))
(inc (l/read-id (seq [:id 1])))
(inc (l/read-id (seq [:id \"s\"])))
(inc (l/read-id (list :id \"s\" :id 1)))
(inc (l/read-id (list :id 1 :id \"s\")))
(inc (l/read-id (list :id \"s\" {:id 1})))
(inc (l/read-id (list :id 1 {:id \"s\"})))
(inc (l/defaulted (list)))
(inc (l/defaulted (list :id nil)))
(inc (apply l/read-id [(list :id 1)]))
(inc (apply l/read-id [(list :id \"s\")]))
(inc ((partial l/tagged :ok) (list :id 1)))
(inc ((partial l/tagged :ok) (list :id \"s\")))
(inc ((partial l/read-id (list :id 1))))
(inc ((partial l/read-id (list :id \"s\"))))
(inc ((comp l/read-id identity) (list :id 1)))
(inc ((comp l/read-id identity) (list :id \"s\")))
(l/extract (list :id 1))
(l/read-id (list :id 1 2))
(l/declared {:id 1})
(l/declared (list :id 1))
(l/signed {:id 1})
(l/signed (list :id 1))")]
    (doseq [strict? [false true] version ["1.12" "1.13.0-alpha11"]]
      (let [issues (:diagnostics (check/check-files [app lib] {:strict-nil strict? :clojure version}))]
        (is (= (mapv #(vector "app.clj" % (if (= 13 %) "TSP2531" "TSP2345")) (range 3 28 2))
               (mapv (juxt :file (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (some #(re-find #"map destructuring cannot append 2" (:message %)) issues))))))

(deftest nullable-initializer-locations-follow-aliases-and-shadowing
  (let [file (parse/parse-string "count.clj" "(ns count-test)
(defn parse-count {:t/sig '[string? :-> any?]} [s]
  (let [parsed (parse-long s)
        size parsed]
    (inc parsed)
    (inc size)
    (dec size)
    (when size (inc size))
    (let [size (parse-long s)] (inc size))
    (.toString size)
    (let [size 3] (inc size))))")]
    (doseq [strict? [false true]]
      (let [issues (mapv main/diag->json (:diagnostics (check/check-files [file] {:strict-nil strict?})))]
        (is (= (repeat 5 "TSP2531") (map :code issues)) (pr-str issues))
        (is (= [5 6 7 9 10] (mapv #(get-in % [:range :start 0]) issues)))
        (is (= [[3 16] [3 16] [3 16] [9 16] [3 16]]
               (mapv #(get-in % [:related 0 :range :start]) issues)))
        (is (every? #(= "this expression can produce nil" (get-in % [:related 0 :message])) issues))))))

(deftest defaults-preserve-binding-locations-without-refining-the-map
  (let [issues (diagnostics "(let [{{:keys [limit] :or {limit 10}} :params} {:params {:limit nil}}] (inc limit))
(let [{:keys [n] :or {n 1} :as m} {}] (when n (inc (:n m))))
(let [{:keys [n] :or {n nil}} {}] (inc n))")
        [stored lookup absent] issues]
    (is (= [[2 "TSP2531"] [3 "TSP2531"] [4 "TSP2531"]] (locations issues)) (pr-str issues))
    (is (= [:params :limit] (:binding-path stored)))
    (is (= [2 16] ((juxt :row :col) (get-in stored [:related 0 :pos]))))
    (is (str/includes? (:message stored) ":or applies only when the key is absent"))
    (is (nil? (:binding-path lookup)))
    (is (= [:n] (:binding-path absent)))
    (is (str/includes? (:message absent) "the :or default for :n can be nil"))
    (is (nil? (let [{:keys [limit] :or {limit 10}} {:limit nil}] limit)))))

(deftest sequential-inputs-retain-binding-sites-without-stable-projections
  (let [file (parse/parse-string "rows.clj" "(ns rows)
(defn parse-row {:t/sig '[(s/coll-of (t/or int? string?) :kind sequential?) :-> any?]} [[x]]
  (inc x))
(defn parse-grid {:t/sig '[(t/or (s/coll-of (s/coll-of boolean? :kind sequential?) :kind sequential?) (s/coll-of int? :kind vector?)) :-> any?]} [grid]
  (let [[x _] grid] (inc x)))
(defn read-field {:t/sig '[(s/coll-of int? :kind sequential?) :-> any?]} [[_ n]]
  (inc n))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[3 "TSP2345"] [5 "TSP2345"] [7 "TSP2531"]] (locations issues)) (pr-str issues))
    (is (= [[0] [0] [1]] (mapv :binding-path issues)))
    (is (= [2 5 6] (mapv #(get-in % [:related 0 :pos :row]) issues)))
    (is (= "destructured from sequence index 0" (get-in issues [1 :related 0 :message])))))

(deftest destructuring-nil-reasons-keep-defaults-separate
  (let [issues (diagnostics "(let [{:keys [n] :or {n 3}} {:n nil}] (inc n))
(let [{:keys [n] :or {n nil}} {}] (inc n))
(let [{:keys [n] :or {n nil}} {:n 2}] (inc n))
(let [{:keys [n] :or {n 3}} {}] (inc n))
(let [{:keys [n] :or {n 3}} {:n nil} n nil] (inc n))
(let [{:keys [n] :or {n nil}} {:n nil}] (inc n))")]
    (is (= [[2 "TSP2531"] [3 "TSP2531"] [6 "TSP2531"] [7 "TSP2531"]] (locations issues)) (pr-str issues))
    (is (= [#{:stored-nil} #{:nullable-default} nil #{:stored-nil}] (mapv :reasons issues)))))

(deftest lookup-defaults-preserve-explicit-nil
  (let [issues (diagnostics "(inc (get {:n nil} :n 0))
(inc (:n {:n nil} 0))
(inc (get-in {:a {:n nil}} [:a :n] 0))
(inc (get-in {:a nil} [:a :n] 0))
(inc (get {} :n 0))
(inc (:n {} 0))
(inc (get-in nil [] 0))
(let [n (get {:n nil} :n 0)] (inc n))
(let [get (fn [m k fallback] nil)] (inc (get {} :n 0)))
(inc (get {:n nil} :n nil))")]
    (is (= [2 3 4 8 9 10 11] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [#{:stored-nil} #{:stored-nil} #{:stored-nil} nil #{:stored-nil} nil nil]
           (mapv :reasons issues)))
    (is (every? #(str/includes? (:message %) "stored nil") (take 3 issues))))
  (is (nil? (get-in {:a {:n nil}} [:a :n] 0)))
  (is (= 0 (get-in {:a nil} [:a :n] 0))))

(deftest sequence-reasons-distinguish-missing-and-present-nil
  (let [source "(ns sample (:require [clojure.string :as str] [clojure.spec.alpha :as s]))
(defn minute [s] (let [[sec m] (str/split s #\" +\")] (and (= sec \"0\") (re-matches #\"[0-9]+\" m))))
(let [[_ x] [1]] (inc x))
(let [[_ x] [1 nil]] (inc x))
(defn mixed [flag] (let [[_ x] (if flag [1] [1 nil])] (inc x)))
(defn present {:t/sig '[(s/coll-of (s/nilable int?) :min-count 1) :-> any?]} [[x]] (inc x))
(defn safe [s] (let [[_ x] (str/split s #\" +\")] (when x (subs x 0))))
(defn hidden [s] (let [[_ x] (str/split s #\" +\") x nil] (inc x)))"
        file (parse/parse-string "sample.clj" source)
        issues (filterv #(= "TSP2531" (:code %)) (:diagnostics (check/check-files [file] {})))]
    (is (= [2 3 4 5 6 8] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [#{:short-sequence} #{:short-sequence} #{:nil-element} nil #{:nil-element} nil]
           (mapv :reasons issues))))
  (is (thrown? NullPointerException
               (let [[_ minutes] (str/split "0" #" +")] (re-matches #"[0-9]+" minutes)))))

(deftest split-destructuring-can-run-out-of-fields
  (let [file (parse/parse-string "split.clj" "(ns fields (:require [clojure.string :as str]))
(defn direct [s] (let [[_ x] (str/split s #\",\")] (subs x 0)))
(defn lines [s] (let [[_ x] (str/split-lines s)] (subs x 0)))
(defn first-token [s] (let [[x] (str/split s #\",\" 0)] (subs x 0)))
(defn safe [s] (let [[_ x] (str/split s #\",\")] (when x (subs x 0))))
(defn bounded [s] (let [[x] (str/split s #\",\" -1)] (subs x 0)))
(let [[_ x] (str/split \"x y\" #\"\\s+\")] (subs x 0))
(let [[_ x] (str/split \"x\" #\"\\s+\")] (subs x 0))
(defn ordinary {:t/sig '[(s/coll-of string? :kind vector?) :-> any?]} [[_ x]] (subs x 0))")
        issues (filterv #(= "TSP2531" (:code %)) (:diagnostics (check/check-files [file] {})))]
    (is (= [2 3 4 8] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= #{:short-sequence} (:reasons %)) issues)))
  (is (= [] (str/split "," #",")))
  (is (= [] (str/split-lines "\n")))
  (is (= ["" ""] (str/split "," #"," -1))))

(deftest nullable-lookups-without-defaults
  (let [issues (filterv #(= "TSP2531" (:code %))
                        (diagnostics "(s/def ::scores (s/map-of keyword? int?))
(defn score {:t/sig '[::scores keyword? :-> int?]} [m k] (inc (get m k)))
(defn stored {:t/sig '[::scores keyword? :-> int?]} [m k] (let [v (get m k) y v] (inc y)))
(defn nested {:t/sig '[::scores :-> int?]} [m] (inc (get-in {:scores m} [:scores :id])))
(defn safe {:t/sig '[::scores keyword? :-> int?]} [m k] (inc (get m k 0)))
(inc (get {:x nil} :x 0))
(inc (get-in nil []))
(let [get (fn [_ _] nil)] (inc (get {} :x)))
(inc (get [1 2] 2))"))]
    (is (= [3 4 5 7 8 9 10] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [#{:nullable-lookup} #{:nullable-lookup} #{:nullable-lookup}
            #{:stored-nil} nil nil #{:nullable-lookup}] (mapv :reasons issues)))
    (is (= [3 4 5] (mapv (comp :row :pos last :related) (take 3 issues))))
    (is (every? #(str/includes? (:message (last (:related %))) "not found") (take 3 issues)))))

(deftest present-lookups-can-still-store-nil
  (let [issues (filterv #(= "TSP2531" (:code %))
                        (diagnostics "(inc (get {:x nil} :x))
(inc (:x {:x nil}))
(inc (get-in {:a {:x nil}} [:a :x]))
(inc (get-in {:a nil} [:a :x]))
(inc (get [nil] 0))
(inc (get [nil] 1))
(s/def ::scores (s/map-of keyword? (s/nilable int?)))
(defn score {:t/sig '[::scores keyword? :-> any?]} [m k]
  (when (contains? m k) (inc (get m k)))
  (inc (get m k))
  (when-some [n (get m k)] (inc n)))
(let [n (:x {:x nil})] (inc n))"))]
    (is (= [2 3 4 5 6 7 10 11 13] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [:stored-nil :stored-nil :stored-nil :nullable-lookup :stored-nil
            :nullable-lookup :stored-nil :nullable-lookup :stored-nil]
           (mapv (comp first :reasons) issues)))
    (is (every? #(str/includes? (get-in % [:related 0 :message] "") "present") (take 3 issues)))))

(deftest lookup-exception-contracts
  (let [file (parse/parse-string "index_test.clj" "(ns index-test (:require [clojure.test :as t]))
(t/is (thrown? IndexOutOfBoundsException (nth [1] 1)))
(t/is (thrown? Exception (nth [] -1)))
(t/is (thrown? StringIndexOutOfBoundsException (nth \"😀\" 2)))
(t/is (thrown? ArithmeticException (nth [] 4294967296 :fallback)))
(t/is (thrown? IndexOutOfBoundsException (get [1] 1)))
(t/is (thrown? Exception (nth [1] 0)))
(t/is (thrown? Exception (nth [1] 100 nil)))
(t/is (thrown? Exception (nth nil -1)))
(t/is (thrown? Exception (get \"abc\" 4294967296)))
(t/is (thrown? Exception (get {:a 1} :b 0)))
(t/is (thrown? Exception (get-in {:a [1]} [:a 2])))
(t/is (thrown? StringIndexOutOfBoundsException (nth [1] 2)))
(t/is (thrown? ArithmeticException (nth \"\" 0)))
(t/is (thrown? Exception (nth [(throw (Exception.))] 0)))
(t/is (thrown? Exception (get [] 1 (throw (Exception.)))))
(t/is (thrown? Exception (get-in {} 1)))
(let [nth (fn [_ _] (throw (Exception.)))] (t/is (thrown? Exception (nth [] 0))))
(t/deftest handles
  (try (nth [] 2) (catch IndexOutOfBoundsException e :ok))
  (try (nth [] 2) (catch IndexOutOfBoundsException e (throw e)))
  (try (nth \"\" 2) (catch IndexOutOfBoundsException e :ok))
  (try (nth [] 4294967296) (catch ArithmeticException e :ok)))")
        ds (filterv #(= :error (:severity %)) (:diagnostics (check/check-files [file] {})))]
    (is (= [6 7 8 9 10 11 12] (mapv (comp :row :pos) (filter #(= "TSP420-05" (:code %)) ds))) (pr-str ds))
    (is (= [13 14 21] (mapv (comp :row :pos) (filter #(= "TSP330-02" (:code %)) ds)))))
  (is (nil? (nth nil -1)))
  (is (= 1 (get [1] 4294967296)))
  (is (thrown? ArithmeticException (nth [] 4294967296 :fallback))))

(deftest invalid-lookup-arguments-in-negative-tests
  (let [file (parse/parse-string "index.clj" "(ns index (:require [clojure.test :as t]))
(t/is (thrown? NullPointerException (nth [] nil)))
(t/is (thrown? ClassCastException (nth [1] :bad)))
(t/is (thrown? IllegalArgumentException (get-in {} :bad)))
(t/is (thrown? UnsupportedOperationException (nth {} 0)))
(t/is (thrown? Exception (nth {} -1 :fallback)))
(t/is (thrown? NullPointerException (nth [1] :bad)))
(t/is (thrown? ClassCastException (get-in {} :bad)))
(t/is (thrown? IndexOutOfBoundsException (nth {} 0)))
(t/deftest handles
  (try (nth {} 0) (catch UnsupportedOperationException e :ok))
  (try (get-in {} 1) (catch IllegalArgumentException e :ok))
  (try (nth [] nil) (catch NullPointerException e :ok))
  (try (nth [] :bad) (catch ClassCastException e :ok)))
(try (nth [] :bad) (catch ClassCastException e :ok))")
        ds (filterv #(= :error (:severity %)) (:diagnostics (check/check-files [file] {})))]
    (is (= [6 7 8 9 15] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (= "TSP420-05" (:code (first ds)))))
  (is (= :fallback (nth {} -1 :fallback)))
  (is (thrown? UnsupportedOperationException (nth {} 0)))
  (is (thrown? ClassCastException (nth [] :bad)))
  (is (thrown? IllegalArgumentException (get-in {} :bad))))
