(ns typespec.protocol-contracts-test
  (:require [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.project-contracts :as project-contracts]))

(def ^:private provider
  "(ns catalog.display (:require [clojure.spec.alpha :as s]))
(defprotocol Display
  (render [this] [this prefix]))
(s/fdef render :args (s/cat :this any? :prefix (s/? string?)) :ret string?)")

(defn- checked [consumer]
  (check/check-files [(parse/parse-string "client.clj" (str "(ns client (:require [catalog.display :as api]))\n" consumer))
                      (parse/parse-string "display.clj" provider)]
                     {:track-uses true}))

(deftest native-method-qualifiers-do-not-affect-protocol-dispatch
  (let [implementation (parse/parse-string
                        "display.clj"
                        (str provider "
(defn object [] (reify Display (not-an-alias/render [_] \"ok\") (render [_ prefix] prefix)))
(deftype Row [] Display (catalog.display/render [_] \"ok\") (render [_ prefix] prefix))
(defrecord Item [] Display (catalog.display/render [_] \"ok\") (render [_ prefix] prefix))
(reify Display (catalog.display/render [_] 42) (render [_ prefix] prefix))
(reify Display (catalog.display/render [_] \"ok\") (render [_] \"again\") (render [_ prefix] prefix))
(reify Display (catalog.display/render [_] \"ok\") (render [_ prefix] prefix) (catalog.display/toString [_] :bad))"))
        client (parse/parse-string "client.clj" "(ns client (:require [catalog.display :as api]))
(subs (api/render (api/object)) 0)
(subs (api/render (api/->Row)) 0)
(subs (api/render (api/->Item)) 0)")
        ds (:diagnostics (check/check-files [client implementation] {}))]
    (is (= [["display.clj" 8 "TSP2322"] ["display.clj" 9 "TSP430-01"] ["display.clj" 10 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))
    (is (re-find #"duplicate implementation" (:message (second ds) "")))))

(deftest native-types-check-object-methods-next-to-protocol-methods
  (let [file (parse/parse-string "object-overrides.clj"
                                "(ns object-overrides (:require [clojure.spec.alpha :as s]))
(defprotocol Display (render [this]))
(s/fdef render :args (s/cat :this any?) :ret string?)
(reify Display (render [_] \"ok\") (toString [_] \"row\"))
(reify Display (render [_] \"ok\") (toString [_] :bad))
(reify Display (render [_] \"ok\") (toString [_ extra] \"row\"))
(reify Display (render [_] \"ok\") (getClass [_] Object))
(reify Display (render [_] \"ok\") (clone [_] (inc \"bad\")))
(extend-type String Display (render [x] x) (toString [_] \"row\"))
(reify Display (render [_] 42) (toString [_] \"row\"))
(deftype Row [] Display (render [_] \"ok\") (toString [_] \"row\"))
(deftype Bad [] Display (render [_] \"ok\") (toString [_] :bad))
(defrecord Data [] Display (render [_] \"ok\") (toString [_] \"row\"))
(defrecord Duplicate [] Display (render [_] \"ok\") (hashCode [_] 1))
(defn describe [_] \"typed row\")
(deftype Attached [] Display (render [_] \"ok\") (toString [this] (describe this)))
(s/fdef describe :args (s/cat :row object_overrides.Attached) :ret string?)")
        diagnostics (:diagnostics (check/check-files [file] {}))]
    (is (= [[5 "TSP2322"] [6 "TSP430-01"] [7 "TSP430-01"]
            [8 "TSP2345"] [9 "TSP430-01"] [10 "TSP2322"]
            [12 "TSP2322"] [14 "TSP430-01"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (re-find #"Object\.toString" (:message (first diagnostics) "")))))

(deftest potemkin-protocols-use-method-arities-and-spec
  (let [api (parse/parse-string
             "api.cljc"
             "(ns api (:require [potemkin :as p] [clojure.spec.alpha :as s]))
(#?(:clj p/defprotocol+ :cljs defprotocol) Display
  (render [this] [this prefix])
  (ready? [this]))
(s/fdef render :args (s/cat :this any? :prefix (s/? string?)) :ret string?)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [api :as a]))
(def display (reify a/Display
  (render [_] \"ready\")
  (render [_ prefix] (str prefix \"ready\"))
  (ready? [_] true)))
(subs (a/render display \"prefix\") 0)
(a/render display 42)
(a/ready? display)
(a/ready? display 42)
(reify a/Display
  (render [_] 42)
  (render [_ prefix] (str prefix \"ready\"))
  (ready? [_] true))")
        ds (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP430-03"] ["client.clj" 7 "TSP2345"] ["client.clj" 9 "TSP2554"]
            ["client.clj" 11 "TSP2322"] ["client.clj" 13 "TSP430-03"]]
           (mapv (juxt :file (comp :row :pos) :code) ds))
        (pr-str ds))))

(deftest native-protocol-interface-is-available-without-loading-source
  (let [api (parse/parse-string "api.cljc" "(ns source-protocol.api (:require [clojure.spec.alpha :as s]))
(defprotocol Display-Label (display-label [this]))
(s/fdef display-label :args (s/cat :this any?) :ret string?)
(defn display-label? [x]
  (#?(:clj instance? :cljs implements?) source_protocol.api.Display_Label x))
(let [value (reify Display-Label (display-label [_] \"label\"))]
  (subs (if (satisfies? Display-Label value) \"ok\" 42) 0))
(deftype Fixed [] Display-Label (display-label [_] \"label\"))
(s/fdef ->Fixed :ret #(instance? source_protocol.api.Display_Label %))")
        client (parse/parse-string "client.clj" "(ns client (:require [source-protocol.api :as api]))
(instance? source_protocol.api.Display_Label nil)")
        {:keys [diagnostics env sigs]} (check/check-files [client api] {})
        imports (:source-class-imports env)]
    (is (empty? diagnostics) (pr-str diagnostics))
    (is (= "source_protocol.api.Display_Label" (get-in imports [:qualified 'source_protocol.api.Display_Label])))
    (is (nil? (get-in imports [:local 'source-protocol.api 'Display-Label])))
    (is (nil? (get-in imports [:constructors "source_protocol.api.Display_Label"])))
    (is (= #{"source_protocol.api.Fixed"} (:source-class-names env)))
    (is (= "source_protocol.api.Display_Label"
           (get-in sigs ['source-protocol.api/->Fixed :arities 0 :ret :name])))))

(deftest satisfies-proves-direct-native-class-implementations-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display (render [this]))
(defprotocol Other (other [this]))
(s/fdef render :args (s/cat :this any?) :ret string?)
(s/fdef other :args (s/cat :this any?) :ret keyword?)")
        implementation (parse/parse-string "impl.clj" "(ns impl (:require [api :as a] [clojure.spec.alpha :as s]))
(defrecord Row [label] a/Display (render [_] (str label)))
(deftype Fixed [] a/Other (other [_] :fixed))
(defn plain [] (dissoc (->Row \"label\") :label))
(s/fdef maybe :args (s/cat :value (s/nilable Row)) :ret (s/nilable Row))
(defn maybe [value] value)
(defn hinted [^Row value] (if (satisfies? a/Display value) \"ok\" 42))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [impl :as p]))
(subs (if (satisfies? a/Display (p/->Row \"x\")) \"ok\" 42) 0)
(subs (if (satisfies? a/Other (p/->Fixed)) \"ok\" 42) 0)
(subs (if (satisfies? a/Display (p/plain)) \"ok\" 42) 0)
(subs (if (satisfies? a/Display (p/maybe nil)) \"ok\" 42) 0)
(subs (p/hinted nil) 0)")
        diagnostics (:diagnostics (check/check-files [client implementation api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest satisfies-proves-direct-reify-implementations-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display :extend-via-metadata true (render [this]))
(defprotocol Other (other [this]))
(s/fdef render :args (s/cat :this any?) :ret string?)
(s/fdef other :args (s/cat :this any?) :ret keyword?)
(defn object [] (reify Display (render [_] \"direct\")))
(defn both [] (reify Display (render [_] \"direct\") Other (other [_] :other)))
(defn mixed [] (reify Display (render [_] \"direct\") Runnable (run [_] nil)))
(defn metadata-object [] (with-meta {} {`render (fn [_] \"metadata\")}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(subs (if (satisfies? a/Display (a/object)) \"ok\" 42) 0)
(subs (if (satisfies? a/Other (a/both)) \"ok\" 42) 0)
(subs (if (satisfies? a/Display (a/mixed)) \"ok\" 42) 0)
(subs (if (satisfies? a/Other (a/object)) \"ok\" 42) 0)
(subs (if (satisfies? a/Display (a/metadata-object)) \"ok\" 42) 0)
(let [protocol a/Other] (subs (if (satisfies? protocol (a/object)) \"ok\" 42) 0))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest direct-method-coverage-and-metadata-dispatch-are-tracked-separately
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display :extend-via-metadata true
  (render [this] [this suffix]))
(s/fdef render :args (s/cat :this any? :suffix (s/? string?)) :ret string?)
(defn partial-display []
  (reify Display
    (render [this] (if (satisfies? Display this) \"direct\" 42))))
(defn metadata-display []
  (with-meta {} {`render (fn [_ suffix] suffix)}))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/render (a/partial-display))
(a/render (a/partial-display) \"suffix\")
(a/render (a/metadata-display) \"suffix\")
(a/render 42 \"suffix\")
(defn describe [use-protocol?]
  (let [value (if use-protocol? (a/partial-display) \"ordinary\")]
    (if (satisfies? a/Display value) \"protocol\" (subs value 0))))")
        r (check/check-files [client api] {:levels {'TSP430-03 :warning} ::check/coverage true})
        issues (:diagnostics r)
        missing-call (first (filter #(= "client.clj" (:file %)) issues))]
    (is (= [["api.clj" 6 "TSP430-02"] ["client.clj" 3 "TSP430-02"] ["client.clj" 5 "TSP430-03"]]
           (mapv (juxt :file (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= [["api.clj" 3]]
           (mapv (juxt :file (comp :row :pos)) (:related missing-call))))
    (is (some #(and (= "client.clj" (:file %)) (= :protocol-dispatch (:reason %)))
              (get-in r [:coverage :gaps])))))

(deftest dynamic-extension-and-malformed-protocol-forms-have-source-evidence
  (let [file (parse/parse-string "protocols.clj" "(ns example (:require [clojure.spec.alpha :as s]))
(defprotocol Display (label [this]))
(s/fdef label :args (s/cat :this any?) :ret string?)
(defn install [cls methods] (extend cls Display methods))
(defn install-string [methods] (extend String Display methods))
(extend String Display)
(defprotocol Broken (bad [this]) (bad [this arg]) (empty []))")
        r (check/check-files [file] {:levels {'TSP430-03 :warning} ::check/coverage true})
        issues (:diagnostics r)]
    (is (= [[4 "TSP430-03"] [5 "TSP430-03"] [6 "TSP2554"] [7 "TSP430-01"] [7 "TSP430-01"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= [#{:unknown-extension-target} #{:computed-protocol-extension}]
           (mapv :reasons (take 2 issues))))
    (is (= 7 (get-in (nth issues 3) [:related 0 :pos :row])))))

(deftest extends-recursive-and-reader-functions-with-method-parameter-types
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display (render [this suffix]))
(s/fdef render :args (s/cat :this any? :suffix string?) :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(extend String a/Display
  {:render (fn render-self [this suffix]
             (if (empty? suffix) (subs this 0) (render-self this (subs suffix 1))))})
(extend Long a/Display {:render #(subs %2 0)})
(extend Boolean a/Display {:render (fn wrong [_ suffix] (str (inc suffix)))})
(subs (a/render \"here\" \"!?\") 0)
(subs (a/render 3 \"there\") 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest with-meta-preserves-vector-positions-and-set-members
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display :extend-via-metadata true (render [this]))
(s/fdef render :args (s/cat :this any?) :ret string?)
(s/fdef accept :args (s/cat :value (s/tuple int? string?)) :ret int?)
(defn accept [[n _]] n)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn good [] (with-meta [7 \"name\"] {`a/render (fn [[n label]] (str (inc n) label))}))
(defn bad [] (with-meta [7 \"name\"] {`a/render (fn [[_ label]] (str (inc label)))}))
(defn tags [] (with-meta #{:ready} {`a/render (fn [this] (name (get this :ready)))}))
(inc (a/accept (good)))
(a/accept (with-meta [\"wrong\" \"name\"] {`a/render (fn [_] \"ok\")}))
(subs (a/render (good)) 0)
(subs (a/render (tags)) 0)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [[3 "TSP2345"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest literal-with-meta-checks-protocol-methods
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display \"Literal extensions\" :extend-via-metadata true (render [this suffix]))
(s/fdef render :args (s/cat :this any? :suffix string?) :ret string?)
(defprotocol Plain (plain [this]))
(s/fdef plain :args (s/cat :this any?) :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defn ready [] (with-meta {:name \"Ada\"} {`a/render (fn [this suffix] (str (subs (:name this) 0) suffix))}))
(defn bad [] (with-meta {} {'api/render (fn [_ _] 17)}))
(defn invalid-input [] (with-meta {} {`a/render (fn [_ suffix] (str (inc suffix)))}))
(defn disabled [] (with-meta {} {`a/plain (fn [_] 17)}))
(defn arbitrary-data [] (with-meta {} {'a/render (fn [_ _] 17)}))
(subs (a/render (ready) \"!\") 0)
(subs (:name (ready)) 0)")
        {:keys [diagnostics uses]} (check/check-files [client api] {:track-uses true})]
    (is (= [[3 "TSP2322"] [4 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [2 3 4]
           (mapv (comp :row :pos) (filter #(and (= :implementation (:kind %)) (= 'api/render (:var %))) uses))))))

(deftest extend-checks-named-method-values-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display (render [this text]) (summary [this]))
(s/fdef render :args (s/cat :this any? :text string?) :ret string?)
(s/fdef summary :args (s/cat :this any?) :ret string?)")
        adapters (parse/parse-string "adapters.clj" "(ns adapters (:require [clojure.spec.alpha :as s]))
(s/fdef good :args (s/cat :this string? :text string?) :ret string?)
(defn good [this text] (str this text))
(s/fdef wrong-input :args (s/cat :this int? :text int?) :ret string?)
(defn wrong-input [_ text] (str (inc text)))
(s/fdef wrong-return :args (s/cat :this keyword? :text string?) :ret int?)
(defn wrong-return [_ text] (count text))
(defn zero [] \"unused\")")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [adapters :as adapt]))
(extend String a/Display {:render adapt/good :summary (fn [this] this)})
(extend Long a/Display {:render adapt/wrong-input})
(extend clojure.lang.Keyword a/Display {:render adapt/wrong-return :summary (fn [_] 17)})
(extend Boolean a/Display {:render adapt/zero})
(subs (a/render \"a\" \"b\") 0)
(subs (a/summary \"a\") 0)")
        {:keys [diagnostics uses]} (check/check-files [client adapters api] {:track-uses true})]
    (is (= [[3 "TSP2345"] [4 "TSP2345"] [4 "TSP2322"] [5 "TSP430-01"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= [2 3 4 5]
           (mapv (comp :row :pos) (filter #(and (= :implementation (:kind %)) (= 'api/render (:var %))) uses))))))

(deftest checks-literal-extend-methods-including-a-forname-array
  (let [r (checked "(extend String api/Display
  {:render (fn ([this] this) ([this prefix] (str prefix this)))})
(extend (Class/forName \"[B\") api/Display
  {:render (fn [body] (alength body))})
(extend nil api/Display {:render (fn [_] \"nil\")})")]
    (is (= [[5 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= [3 5 6] (mapv (comp :row :pos) (filter #(and (= :implementation (:kind %))
                                                          (= 'catalog.display/render (:var %))) (:uses r)))))))

(deftest checks-reify-and-extensions-against-the-same-method-spec
  (let [r (checked "(let [captured 42]
  (reify api/Display
    (render [_] \"ok\")
    (render [_ prefix] captured)))
(extend-type String
  api/Display
  (render ([this] this) ([this prefix] (subs prefix 1))))
(api/render nil 42)
(reify java.util.Comparator (compare [_ a b] \"invalid Java result\"))")]
    (is (= [[5 "TSP2322"] [9 "TSP2345"] [10 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (= 'catalog.display/Display (get-in r [:env :vars 'catalog.display/render :protocol])))
    (is (= [[:implementation 4] [:implementation 5] [:implementation 8] [:call 9]]
           (mapv (juxt :kind (comp :row :pos)) (:uses r))))
    (is (= ["catalog.display/render" "catalog.display/Display"]
           ((juxt :var :protocol) (first (project-contracts/index r identity)))))))

(deftest extension-bodies-see-the-class-of-the-receiver
  (let [r (checked "(extend-type Long
  api/Display
  (render ([this] this) ([this prefix] prefix)))")]
    (is (= ["TSP2322"] (mapv :code (:diagnostics r))) (pr-str (:diagnostics r)))
    (is (re-find #"int\?" (get-in r [:diagnostics 0 :message])))))

(deftest native-extensions-supply-jvm-receiver-hints
  (let [r (checked "(extend-type String
  api/Display
  (render ([^Long this] (.trim this))
          ([this prefix] (.concat this prefix))))
(extend-protocol api/Display
  java.time.Period
  (render [period] (str (.getYears period))))
(extend java.time.Period api/Display
  {:render (fn [period] (str (.getYears period)))})
(defprotocol Unspecified (years [this]))
(extend-protocol Unspecified
  java.time.Period
  (years [period] (.getYears period)))")]
    (is (= [[10 "TSP7023"] [14 "TSP430-03"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest native-extension-jvm-hint-survives-receiver-narrowing
  (let [file "extension-overloads.clj"
        source "(ns extension-overloads (:require [clojure.spec.alpha :as s]))
(defprotocol Operations (remove-value [this]) (reserve [this]))
(s/fdef remove-value :ret boolean?)
(s/fdef reserve :ret nil?)
(extend-protocol Operations
  java.util.Collection
  (remove-value [values]
    (if (instance? java.util.ArrayList values)
      (.remove values (int 0))
      false))
  (reserve [values]
    (when (instance? java.util.ArrayList values)
      (.ensureCapacity values (int 2)))))"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (= [[13 "TSP7023"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "boolean" (main/type-at result file 9 7)))))

(deftest return-only-protocol-spec-applies-to-each-arity
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defprotocol Display (describe [this] [this prefix]))
(s/fdef describe :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(def good
  (reify a/Display
    (describe [this] \"ready\")
    (describe [this prefix] (str prefix \"ready\"))))
(def wrong
  (reify a/Display
    (describe [this] 42)
    (describe [this prefix] (str prefix \"ready\"))))
(str/upper-case (a/describe good))
(inc (a/describe good \"current: \"))
(extend-type Long a/Display
  (describe ([this] (str this)) ([this prefix] this)))")
        diagnostics (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 8 "TSP2322"] ["client.clj" 11 "TSP2345"] ["client.clj" 13 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest extend-protocol-checks-each-receiver-and-the-shared-spec
  (let [r (checked "(clojure.core/extend-protocol api/Display
  String
  (api/render [this prefix] (str (subs this 1) (inc prefix)))
  java.time.LocalDate
  (catalog.display/render [this] (subs this 1))
  nil
  (render [this] (if (nil? this) \"empty\" 42))
  Long
  (render [this] this))")]
    (is (= [[4 "TSP2345"] [6 "TSP2345"] [10 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))
    (is (= ["nil?" "nil?"]
           [(main/type-at r "client.clj" 2 1) (main/type-at r "client.clj" 8 12)]))
    (is (= (mapv #(vector 'catalog.display/render :implementation %) [4 6 8 10])
           (mapv (juxt :var :kind (comp :row :pos)) (:uses r))))))

(deftest extend-protocol-checks-method-identities-and-arities-per-class
  (let [r (checked "(extend-protocol api/Display
  String
  (api/render ([this] this) ([this prefix] prefix))
  (render [this] this)
  (render [this x y] this)
  (other [this] this)
  Long
  (render [this prefix] prefix))")]
    (is (= [[5 "TSP430-01"] [6 "TSP430-01"] [7 "TSP430-01"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))

(deftest diagnoses-missing-duplicate-and-unknown-method-arities
  (let [r (checked "(reify api/Display
  (render [_] \"ok\")
  (render [_] \"duplicate\")
  (render [_ prefix suffix] \"bad arity\")
  (other [_] \"unknown method\"))")]
    (is (= ["TSP430-02" "TSP430-01" "TSP430-01" "TSP430-01"]
           (mapv :code (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest untyped-protocol-methods-still-have-declared-arities
  (let [f (parse/parse-string "untyped.clj" "(ns untyped)
(defprotocol P (call-it [this]))
(reify P (call-it [_] 42))
(call-it nil 1)")
        r (check/check-files [f] {})]
    (is (= ["TSP430-03" "TSP2554"] (mapv :code (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest rejects-a-method-spec-that-invents-an-arity
  (let [f (parse/parse-string "wrong.clj" "(ns wrong (:require [clojure.spec.alpha :as s]))
(defprotocol P (call-it [this]))
(s/fdef call-it :args (s/cat :this any? :extra int?) :ret int?)
(call-it nil 1)")
        r (check/check-files [f] {})]
    (is (= [["wrong.clj" "TSP430-01"] ["wrong.clj" "TSP2554"]]
           (mapv (juxt :file :code) (:diagnostics r))) (pr-str (:diagnostics r)))))

(deftest potemkin-interfaces-expose-hinted-method-wrappers
  (let [api (parse/parse-string "api.clj" "(ns api (:require [potemkin :as p] [potemkin.types :as pt]
  [clojure.spec.alpha :as s]))
(p/definterface+ IBuffer
  (render ^String [this] ^String [this ^String prefix] \"Render buffer\"))
(defn buffer [] (reify IBuffer (render [_] \"ready\") (render [_ prefix] (str prefix \"ready\"))))
(pt/definterface+ ICounter (size [this]) (advance [this amount]))
(defn counter [] (reify ICounter (size [_] 1) (advance [_ amount] amount)))
(s/fdef size :ret int?)
(s/fdef advance :args (s/cat :this any? :amount int?) :ret int?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a :refer [render]]))
(subs (render (a/buffer)) 0)
(subs (a/render (a/buffer) \"label\") 0)
(a/render (a/buffer) 42)
(a/render)
(inc (a/size (a/counter)))
(inc (a/advance (a/counter) 1))
(a/advance (a/counter) \"bad\")")
        result (check/check-files [client api] {})]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2554"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest private-protocol-implementations-can-use-the-registered-receiver
  (let [file (parse/parse-string "extensions.clj" "(ns extensions)
(defprotocol Rendering (render [x]) (other [x]) (unsafe [x]))
(defn- only-rendered [x] (.isArray (class x)))
(defn- escapes [x] (.isArray (class x)))
(defn- accepts-nil [x] (.isArray (class x)))
(extend Object Rendering {:render only-rendered :other escapes})
(extend nil Rendering {:unsafe accepts-nil})
(escapes nil)")
        external (parse/parse-string "external.clj" "(ns external (:require [extensions :as x]))
(#'x/only-rendered nil)")
        resolved (parse/parse-string "resolved.clj" "(ns resolved)
((ns-resolve 'extensions 'only-rendered) nil)")
        errors (fn [files]
                 (->> (:diagnostics (check/check-files files {:strict-nil true}))
                      (filter #(and (= "extensions.clj" (:file %)) (= :error (:severity %))))
                      (mapv (juxt (comp :row :pos) :code))))
        expected [[4 "TSP2531"] [5 "TSP2531"]]]
    (is (= expected (errors [file])))
    (doseq [client [external resolved]]
      (is (= (into [[3 "TSP2531"]] expected) (errors [client file]))))))


(deftest private-functions-use-non-nil-arguments-on-guarded-terminal-paths
  (let [file (parse/parse-string "guards.clj" "(ns guards)
(defn- covered [x] (.isArray (class x)))
(defn- mismatched [x] (.isArray (class x)))
(defn- alternate [x] (.isArray (class x)))
(defn dispatch [x y]
  (cond
    (nil? x) nil
    (vector? x) (seq x)
    :else (covered x)))
(defn passes-other [x y]
  (cond (nil? x) nil :else (mismatched y)))
(defn passes-same [x y]
  (cond (nil? x) nil :else (alternate x)))
(alternate nil)")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[3 "TSP2531"] [4 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) issues)))
        (pr-str issues))))

(deftest metadata-edits-preserve-values-and-check-the-metadata-map
  (let [ok (checked "(inc (:id (with-meta {:id 1} {:note \"id\"})))
(subs (second (with-meta [1 \"x\"] nil)) 0)
(inc (first (vary-meta [1] assoc :id 2)))
(subs (-> {:name \"a\"} (vary-meta #(assoc % :note true)) :name) 0)
(inc (:id ((partial with-meta {:id 1}) {})))
(inc (first (apply vary-meta [[1] assoc :k true])))
(inc ((with-meta inc {}) 1))")
        bad (checked "(inc (:id (with-meta {:id \"s\"} {})))
(subs (second (with-meta [1 2] nil)) 0)
(inc (first (vary-meta [\"s\"] assoc :id 2)))
(with-meta :bad {})
(with-meta nil {})
(with-meta [] \"bad\")
(with-meta [1])
(vary-meta [] 42)
(vary-meta [] (fn [x] 1))
(vary-meta [] (fn [x y] x))
(inc (:id ((partial with-meta {:id \"s\"}) {})))
(inc (first (apply vary-meta [[\"s\"] assoc :k true])))")]
    (is (empty? (:diagnostics ok)) (pr-str (:diagnostics ok)))
    (is (= (mapv (fn [row] [row (if (#{8 11} row) "TSP2554" "TSP2345")]) (range 2 14))
           (mapv (juxt (comp :row :pos) :code) (:diagnostics bad)))
        (pr-str (:diagnostics bad)))))

(deftest replacing-metadata-forgets-previous-methods
  (let [file (parse/parse-string "display.clj" "(ns display (:require [clojure.spec.alpha :as s]))
(defprotocol Display :extend-via-metadata true (render [this]))
(s/fdef render :args (s/cat :this any?) :ret string?)
(let [x (with-meta {:id 1} {`render (fn [_] \"ok\")})]
  (render x)
  (render (with-meta x {}))
  (render (vary-meta x (constantly nil)))
  (inc (:id (with-meta x nil))))")
        r (check/check-files [file] {:levels {'TSP430-03 :warning}})]
    (is (= [[6 "TSP430-03"] [7 "TSP430-03"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics r)))
        (pr-str (:diagnostics r)))))
