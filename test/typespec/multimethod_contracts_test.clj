(ns typespec.multimethod-contracts-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.project-contracts :as contracts]))

(defn- locations [result]
  (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))

(deftest checks-finite-dispatch-coverage-and-repeated-registrations-in-a-source-snapshot
  (let [provider (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::kind #{:one :two :three})
(s/def ::request (s/keys :req-un [::kind]))
(s/fdef render :args (s/cat :request ::request) :ret string?)
(defmulti render :kind)")
        first-method (parse/parse-string "a.clj" "(ns a (:require [api :as api]))
(defmethod api/render :one [_] \"one\")")
        duplicate (parse/parse-string "z.clj" "(ns z (:require [api :as api]))
(do (defmethod api/render :one [_] \"redefined\"))")
        opts {:levels {'TSP440-01 :warning 'TSP440-02 :warning} ::check/coverage true}
        result (check/check-files [duplicate first-method provider] opts)
        [missing conflict] (:diagnostics result)]
    (is (= [["api.clj" 5 "TSP440-01"] ["z.clj" 2 "TSP440-02"]] (locations result))
        (pr-str (:diagnostics result)))
    (is (str/includes? (:message missing) ":three, :two"))
    (is (= "api.clj" (get-in missing [:related 0 :file])))
    (is (= "a.clj" (get-in conflict [:related 0 :file])))
    (is (= [[":one" "a.clj"] [":one" "z.clj"]]
           (mapv (juxt :dispatch :file) (get-in (first (contracts/index result identity)) [:multimethod :registrations]))))
    (is (= (:diagnostics result) (:diagnostics (check/check-files [provider first-method duplicate] opts))))
    (is (empty? (:diagnostics (check/check-files [duplicate first-method provider] {}))))))

(deftest default-and-computed-registrations-keep-different-coverage-evidence
  (let [file (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef log :args (s/cat :kind #{\"a\" \"b\"}) :ret string?)
(defmulti log identity :default \"fallback\")
(defmethod log \"fallback\" [_] \"default\")
(s/fdef render :args (s/cat :kind #{:a :b}) :ret string?)
(defmulti render identity)
(defmethod render (keyword \"a\") [_] \"computed\")
(defmulti custom identity :hierarchy (atom (make-hierarchy)))
(defmethod custom :a [_] \"custom\")")
        opts {:levels {'TSP440-01 :warning 'TSP440-04 :warning} ::check/coverage true}
        result (check/check-files [file] opts)]
    (is (= [["api.clj" 7 "TSP440-04"] ["api.clj" 8 "TSP440-04"]] (locations result))
        (pr-str (:diagnostics result)))
    (is (= [#{:computed-multimethod-key} #{:custom-multimethod-hierarchy}]
           (mapv :reasons (:diagnostics result))))))

(deftest checks-methods-and-call-sites-against-the-same-spec
  (let [provider (parse/parse-string "display.clj"
                                    "(ns catalog.display (:require [clojure.spec.alpha :as s]))
(s/def ::title string?)
(s/def ::entry (s/keys :req-un [::title]))
(s/fdef render :args (s/cat :format keyword? :entry ::entry) :ret string?)
(defmulti render (fn [format _] format))
(defmethod render :default [_ {:keys [title]}] title)")
        client (parse/parse-string "client.clj"
                                  "(ns client (:require [catalog.display :as api]))
(defmethod api/render :text [_ {:keys [title]}] (subs title 1))
(defmethod api/render :invalid [_ {:keys [title]}] {:title title})
(api/render :text {:title \"ok\"})
(api/render :text 7)")
        extension (parse/parse-string "extension.clj"
                                     "(ns extension (:require [catalog.display :refer [render] :rename {render display}]))
(defmethod display :local [_ {:keys [title]}] title)")
        opts {:track-uses true}
        result (check/check-files [client extension provider] opts)
        index (contracts/index result identity)]
    (is (= [["client.clj" 3 "TSP2322"] ["client.clj" 5 "TSP2345"]]
           (locations result)) (pr-str (:diagnostics result)))
    (is (str/includes? (get-in result [:diagnostics 0 :message])
                       "returns {:title :catalog.display/title}, but the signature says string? (defmethod catalog.display/render :invalid, s/fdef)"))
    (is (= (:diagnostics result)
           (:diagnostics (check/check-files [provider extension client] opts))))
    (is (= [[:implementation "client.clj" 2]
            [:implementation "client.clj" 3]
            [:call "client.clj" 4]
            [:call "client.clj" 5]
            [:implementation "display.clj" 6]
            [:implementation "extension.clj" 2]]
           (mapv (juxt :kind :file (comp :row :pos)) (:uses (first index)))))))

(deftest dispatch-can-route-different-arities-to-different-methods
  (let [file (parse/parse-string "demo.clj"
                                "(ns demo (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/cat :text string? :number (s/? int?)) :ret string?)
(defmulti render (fn [& args] (count args)))
(defmethod render 1 [text] (subs text 1))
(defmethod render 2 [text n] (str (inc n) text))
(defmethod render :other
  ([text] text)
  ([text n] n))
(defmethod render 3 [_ _ _] {:outside \"the Spec arities\"})")
        result (check/check-files [file] {})]
    (is (= [["demo.clj" 8 "TSP2322"]] (locations result)) (pr-str (:diagnostics result)))
    (is (str/includes? (get-in result [:diagnostics 0 :message]) "returns int?"))))

(deftest return-only-spec-checks-fixed-and-variadic-method-bodies
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defmulti stringify (fn [tag & _] tag))
(s/fdef stringify :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(defmethod a/stringify :single [_ ^String value] (str/upper-case value))
(defmethod a/stringify :variadic [_ & values] (str (count values)))
(defmethod a/stringify :bad [_ ^String value] (.length value))
(defmethod a/stringify :bad-rest [_ & {:keys [label]}] {:label label})
(str/upper-case (a/stringify :single \"a\"))
(str/upper-case (a/stringify :variadic 1 2 3))
(inc (a/stringify :single \"a\"))")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2322"] ["client.clj" 5 "TSP2322"] ["client.clj" 8 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))
    (is (str/includes? (get-in result [:diagnostics 0 :message]) "(defmethod api/stringify :bad, s/fdef)"))))

(deftest untyped-method-parameters-explain-unknown-uses
  (let [provider (str "(ns api (:require [clojure.spec.alpha :as s]))\n"
                      "(defmulti score (fn [kind _] kind))\n")
        client (str "(ns client (:require [api :as a]))\n"
                    "(defmethod a/score :value [_ value]\n"
                    "  (inc value)\n"
                    "  (inc value)\n"
                    "  0)")
        check (fn [client spec]
                (:diagnostics (check/check-files [(parse/parse-string "api.clj" (str provider spec))
                                                  (parse/parse-string "client.clj" client)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        origin {:reason :untyped-parameter :symbol "value" :file "client.clj"
                :pos {:row 2 :col 30 :end-row 2 :end-col 35}}]
    (doseq [spec ["" "(s/fdef score :ret int?)"]]
      (let [diagnostics (check client spec)]
        (is (= [["TSP210-01" #{:unknown} 3] ["TSP210-01" #{:unknown} 4]]
               (mapv (juxt :code :reasons (comp :row :pos)) diagnostics)))
        (is (= [origin origin] (mapv :unknown-origin diagnostics)))))
    (is (empty? (check client "(s/fdef score :args (s/cat :kind keyword? :value int?) :ret int?)")))
    (is (empty? (check (str/replace client "[_ value]" "[_ ^long value]") "(s/fdef score :ret int?)")))
    (let [diagnostics (check client "(s/fdef score :args (s/cat :kind keyword? :value t/unknown) :ret int?)")]
      (is (= ["TSP210-01" "TSP210-01"] (mapv :code diagnostics)))
      (is (= [nil nil] (mapv :unknown-origin diagnostics))))))

(deftest a-variadic-method-knows-its-rest-is-a-sequence-or-nil
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defmulti stringify (fn [tag & _] tag))
(s/fdef stringify :ret string?)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defmethod a/stringify :values [_ & values] (apply str values))
(defmethod a/stringify :empty [_ & values] (if (nil? values) \"empty\" (apply str values)))
(defmethod a/stringify :invalid [_ & values] (str (inc values)))
(a/stringify :values)
(a/stringify :empty \"valid\" 42)")
        result (check/check-files [api client] {})]
    (is (= [["client.clj" 4 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(def ^:private request-spec
  "
(s/def :render.text/method #{\"text\" \"plain\"})
(s/def :render.text/payload string?)
(s/def :render.count/method #{\"count\"})
(s/def :render.count/payload int?)
(s/def ::text (s/keys :req-un [:render.text/method :render.text/payload]))
(s/def ::count (s/keys :req-un [:render.count/method :render.count/payload]))
(s/def ::request (s/or :text ::text :count ::count))\n")

(deftest unqualified-keyword-dispatch-narrows-required-spec-fields
  (let [provider (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def :text/kind #{:text})
(s/def :count/kind #{:count})
(s/def :text/message string?)
(s/def :count/message int?)
(s/def ::text (s/keys :req-un [:text/kind :text/message]))
(s/def ::count (s/keys :req-un [:count/kind :count/message]))
(s/def ::request (s/or :text ::text :count ::count))
(s/fdef render :args (s/cat :request ::request) :ret string?)
(defmulti render :kind)
(s/fdef custom :args (s/cat :request ::request) :ret string?)
(def tree (derive (make-hierarchy) :count :text))
(defmulti custom :kind :hierarchy #'tree)
(s/def :qualified-text/kind #{::text})
(s/def :qualified-count/kind #{::count})
(s/def ::qualified-text (s/keys :req-un [:qualified-text/kind :text/message]))
(s/def ::qualified-count (s/keys :req-un [:qualified-count/kind :count/message]))
(s/def ::qualified (s/or :text ::qualified-text :count ::qualified-count))
(s/fdef qualified :args (s/cat :request ::qualified) :ret string?)
(defmulti qualified :kind)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(defmethod a/render :text [{:keys [message]}] (subs message 1))
(defmethod a/render :count [{:keys [message]}] (str (inc message)))
(defmethod a/render :default [{:keys [message]}] (subs message 1))
(defmethod a/custom :text [{:keys [message]}] (subs message 1))
(defmethod a/qualified :api/text [{:keys [message]}] (subs message 1))
(a/render {:kind :text :message \"ready\"})
(a/render {:kind :count :message 4})
(a/render {:kind :text :message 4})")
        result (check/check-files [client provider] {})]
    (is (= (mapv #(vector "client.clj" % "TSP2345") [4 5 6 9])
           (locations result))
        (pr-str (:diagnostics result))))
  (is (thrown? AssertionError (derive ::child :unqualified-parent)))
  (is (isa? (derive (make-hierarchy) :child :unqualified-parent) :child :unqualified-parent)))

(deftest dispatch-can-use-literal-tuple-positions
  (let [provider (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::row (s/or :text (s/tuple #{:text} string?)
                        :count (s/tuple #{:count} int?)))
(s/def ::reverse-row (s/or :text (s/tuple string? #{:text})
                                :count (s/tuple int? #{:count})))
(s/fdef by-first :args (s/cat :value ::row) :ret string?)
(defmulti by-first first)
(s/fdef by-nth :args (s/cat :value ::row) :ret string?)
(defmulti by-nth #(nth % 0))
(s/fdef by-second :args (s/cat :value ::reverse-row) :ret string?)
(defmulti by-second (fn [value] (second value)))")
        extension (parse/parse-string "extension.clj" "(ns extension (:require [api :as a]))
(defmethod a/by-first :text [[_ value]] (subs value 1))
(defmethod a/by-first :count [[_ value]] (str (inc value)))
(defmethod a/by-nth :text [[_ value]] (subs value 1))
(defmethod a/by-second :count [[value]] (str (inc value)))
(defmethod a/by-first :default [[_ value]] (subs value 1))
(a/by-first [:text \"ready\"])
(a/by-first [:count 4])
(a/by-first [:text 4])
(a/by-nth [:text \"ready\"])
(a/by-second [4 :count])")
        result (check/check-files [extension provider] {})]
    (is (= [["extension.clj" 6 "TSP2345"] ["extension.clj" 9 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest dispatch-can-project-literal-get-paths
  (let [provider (parse/parse-string "api.clj" "(ns api
  (:refer-clojure :rename {get-in lookup})
  (:require [clojure.spec.alpha :as s]))
(s/def :view.text/kind #{:text})
(s/def :view.item/kind #{:item})
(s/def :view.text/payload string?)
(s/def :view.item/payload keyword?)
(s/def :view.text/details (s/keys :req-un [:view.text/kind :view.text/payload]))
(s/def :view.item/details (s/keys :req-un [:view.item/kind :view.item/payload]))
(s/def ::text (s/keys :req-un [:view.text/details]))
(s/def ::item (s/keys :req-un [:view.item/details]))
(s/def ::request (s/or :text ::text :item ::item))
(s/fdef nested :args (s/cat :value ::request) :ret string?)
(defmulti nested #(lookup % [:details :kind]))
(s/fdef by-class :args (s/cat :value ::request) :ret string?)
(defmulti by-class (fn [value] (class (lookup value [:details :payload]))))
(s/def ::direct (s/or :text :view.text/details :item :view.item/details))
(s/fdef at-key :args (s/cat :value ::direct) :ret string?)
(defmulti at-key (fn [value] (get value :kind)))
(s/fdef with-default :args (s/cat :value ::request) :ret string?)
(defmulti with-default #(lookup % [:details :kind] :text))")
        extension (parse/parse-string "extension.clj" "(ns extension (:require [api :as a]))
(defmethod a/nested :text [value] (subs (get-in value [:details :payload]) 1))
(defmethod a/by-class String [value] (subs (get-in value [:details :payload]) 1))
(defmethod a/at-key :text [{:keys [payload]}] (subs payload 1))
(defmethod a/with-default :text [value] (subs (get-in value [:details :payload]) 1))
(a/nested {:details {:kind :text :payload \"ready\"}})
(a/nested {:details {:kind :text :payload :bad}})
(a/at-key {:kind :text :payload \"ready\"})")
        result (check/check-files [extension provider] {})]
    (is (= [["extension.clj" 5 "TSP2345"] ["extension.clj" 7 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest dispatch-can-return-an-unchanged-argument
  (let [provider (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/alt :text (s/cat :mode #{:text} :payload string?)
                           :count (s/cat :mode #{:count} :payload int?))
        :ret string?)
(defmulti render (fn [mode _] mode))
(s/fdef direct :args (s/cat :mode #{:text :count}) :ret string?)
(defmulti direct identity)
(s/fdef reader :args (s/cat :mode #{:text :count}) :ret string?)
(defmulti reader #(identity %))
(s/fdef shadowed :args (s/alt :text (s/cat :f ifn? :mode #{:text} :payload string?)
                             :count (s/cat :f ifn? :mode #{:count} :payload int?))
        :ret string?)
(defmulti shadowed (fn [identity mode _] (identity mode)))")
        extension (parse/parse-string "extension.clj" "(ns extension (:require [api :as a]))
(defmethod a/render :text [_ payload] (subs payload 1))
(defmethod a/render :count [_ payload] (str (inc payload)))
(defmethod a/direct :text [mode] (if (= mode :text) \"ready\" 42))
(defmethod a/reader :text [mode] (if (= mode :text) \"ready\" 42))
(defmethod a/shadowed :text [_ _ payload] (subs payload 1))
(a/render :text \"ready\")
(a/render :count 4)
(a/render :text 7)")
        result (check/check-files [extension provider] {})]
    (is (= [["extension.clj" 6 "TSP2345"] ["extension.clj" 9 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest dispatch-preserves-correlated-spec-arity-alternatives
  (let [provider (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def :display.text/kind #{:text})
(s/def :display.count/kind #{:count})
(s/def ::text (s/keys :req-un [:display.text/kind]))
(s/def ::count (s/keys :req-un [:display.count/kind]))
(s/fdef display :args (s/alt :text (s/cat :options ::text :payload string?)
                            :count (s/cat :options ::count :payload int?))
        :ret string?)
(defmulti display (fn [options _] (:kind options)))
(s/def ::optional (s/keys :opt-un [:display.text/kind]))
(s/fdef mixed :args (s/alt :text (s/cat :options ::text :payload string?)
                          :unknown (s/cat :options ::optional :payload int?))
        :ret string?)
(defmulti mixed (fn [options _] (:kind options)))")
        consumer (parse/parse-string "consumer.clj" "(ns consumer (:require [api :as a]))
(defmethod a/display :text [_ payload] (subs payload 1))
(defmethod a/display :count [_ payload] (str (inc payload)))
(defmethod a/display :default [_ payload] (subs payload 1))
(defmethod a/mixed :text [_ payload] (subs payload 1))
(a/display {:kind :text} \"ready\")
(a/display {:kind :count} 4)
(a/display {:kind :text} 7)")
        result (check/check-files [consumer provider] {})]
    (is (= (mapv #(vector "consumer.clj" % "TSP2345") [4 5 8])
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest string-dispatch-narrows-the-selected-spec-argument
  (let [provider (parse/parse-string "display.clj"
                                    (str "(ns catalog.display (:require [clojure.spec.alpha :as s]))"
                                         request-spec
                                         "(s/fdef render :args (s/cat :context any? :request ::request) :ret string?)
(defmulti render \"Render a request.\" (fn [ctx request] (:method request)))"))
        client (parse/parse-string "client.clj"
                                  "(ns client (:require [catalog.display :as api]))
(defmethod api/render \"text\" [_ {:keys [method payload]}] (if (= method \"text\") (subs payload 1) 42))
(defmethod api/render \"plain\" [_ request] (str (inc (:payload request))))
(defmethod api/render \"count\" [_ {:keys [payload]}] (str (inc payload)))
(defmethod api/render :default [_ {:keys [payload]}] (subs payload 1))
(defmethod api/render \"other\" [_ {:keys [payload]}] (subs payload 1))
(api/render nil {:method \"text\" :payload 7})")
        result (check/check-files [client provider] {})]
    (is (= [["client.clj" 3 "TSP2345"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))
    (is (= (:diagnostics result) (:diagnostics (check/check-files [provider client] {}))))))

(deftest string-dispatch-uses-the-shared-contract-when-narrowing-is-uncertain
  (let [source (str "(ns demo (:require [clojure.spec.alpha :as s]))"
                    request-spec
                    "(s/fdef by-key :args (s/cat :request ::request) :ret string?)
(defmulti by-key :method)
(defmethod by-key \"text\" [{:keys [payload]}] (subs payload 1))
(s/fdef by-default :args (s/cat :request ::request) :ret string?)
(defmulti by-default :method :default \"text\")
(defmethod by-default \"text\" [{:keys [payload]}] (subs payload 1))
(defmethod by-default \"count\" [{:keys [payload]}] (str (inc payload)))
(s/fdef by-hierarchy :args (s/cat :request ::request) :ret string?)
(defmulti by-hierarchy :method :hierarchy #'custom)
(defmethod by-hierarchy \"text\" [{:keys [payload]}] (subs payload 1))
(s/fdef by-computation :args (s/cat :request ::request) :ret string?)
(defmulti by-computation (fn [request] (str (:method request))))
(defmethod by-computation \"text\" [{:keys [payload]}] (subs payload 1))
(s/fdef redefined :args (s/cat :request ::request) :ret string?)
(defmulti redefined :method)
(defmulti redefined (fn [request] (str (:method request))))
(defmethod redefined \"text\" [{:keys [payload]}] (subs payload 1))
(s/def ::optional-text (s/keys :req-un [:render.text/payload] :opt-un [:render.text/method]))
(s/def ::optional-request (s/or :text ::optional-text :count ::count))
(s/fdef optional-tag :args (s/cat :request ::optional-request) :ret string?)
(defmulti optional-tag :method)
(defmethod optional-tag \"text\" [{:keys [payload]}] (subs payload 1))")
        result (check/check-files [(parse/parse-string "demo.clj" source)] {})]
    (is (= (mapv #(vector "demo.clj" % "TSP2345") [14 18 21 25 30])
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest class-dispatch-refines-spec-arguments-and-projected-keys
  (let [provider (parse/parse-string "render.clj"
                                    "(ns catalog.render (:require [clojure.spec.alpha :as s]))
(s/def ::body (s/nilable (s/or :text string? :file (partial instance? java.io.File)
                              :stream (partial instance? java.io.ByteArrayInputStream))))
(s/def ::request (s/keys :opt-un [::body]))
(s/fdef render :args (s/cat :request ::request) :ret (s/nilable string?))
(defmulti render (comp class :body))
(s/fdef render-body :args (s/cat :body ::body) :ret (s/nilable string?))
(defmulti render-body class)")
        client (parse/parse-string "extension.clj"
                                  "(ns extension (:require [catalog.render :as api] [clojure.spec.alpha :as s])
  (:import [java.io InputStream]))
(s/fdef consume :args (s/cat :stream (partial instance? InputStream)) :ret string?)
(defn consume [stream] \"read\")
(defmethod api/render String [{:keys [body]}] (subs body 1))
(defmethod api/render InputStream [request] (consume (:body request)))
(defmethod api/render nil [request] (:body request))
(defmethod api/render-body String [body] (subs body 1))
(defmethod api/render-body :default [body] (subs body 1))
(defmethod api/render java.io.File [request] (consume (:body request)))")
        result (check/check-files [client provider] {})]
    (is (= [["extension.clj" 9 "TSP2345"] ["extension.clj" 10 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))
    (is (= (:diagnostics result) (:diagnostics (check/check-files [provider client] {}))))))

(deftest class-dispatch-refines-methods-with-return-only-contracts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defmulti measured class)
(s/fdef measured :ret int?)
(defmulti bad class)
(s/fdef bad :ret any?)
(def custom (make-hierarchy))
(defmulti custom-measured class :hierarchy #'custom)
(s/fdef custom-measured :ret int?)")
        extension (parse/parse-string "extension.clj" "(ns extension (:require [api :as a]))
(defmethod a/measured java.lang.CharSequence [value] (count value))
(defmethod a/measured java.lang.Number [value] (int value))
(defmethod a/measured nil [value] (count value))
(defmethod a/measured :default [value] (count value))
(defmethod a/bad String [value] (inc value))
(defmethod a/custom-measured String [value] (count value))
(inc (a/measured (StringBuilder. \"abc\")))
(inc (a/measured nil))")
        result (check/check-files [extension api] {})]
    (is (= [["extension.clj" 5 "TSP210-01"] ["extension.clj" 6 "TSP2345"] ["extension.clj" 7 "TSP210-01"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest fixed-class-dispatch-functions-narrow-the-selected-argument-and-field
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defmulti render (fn [_ value] (class value)))
(s/fdef render :ret string?)
(s/def ::body (s/or :text string? :count int?))
(s/def ::request (s/keys :req-un [::body]))
(defmulti by-field (fn [request] (class (:body request))))
(s/fdef by-field :args (s/cat :request ::request) :ret string?)
(defmulti computed (fn [class value] (class value)))
(s/fdef computed :ret string?)")
        extension (parse/parse-string "extension.clj" "(ns extension (:require [api :as a] [clojure.string :as str]))
(defmethod a/render java.lang.CharSequence [_ value] (str/trim value))
(defmethod a/render String [_ value] (do (inc value) \"invalid\"))
(defmethod a/by-field String [{:keys [body]}] (str/trim body))
(defmethod a/by-field java.lang.Number [{:keys [body]}] (str (inc body)))
(defmethod a/computed String [_ value] (str/trim value))
(str/trim (a/render :context (StringBuilder. \"ok\")))
(a/by-field {:body \"ok\"})
(a/by-field {:body 1})")
        result (check/check-files [extension api] {})]
    (is (= [["extension.clj" 3 "TSP2345"] ["extension.clj" 6 "TSP210-01"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest reader-dispatch-functions-resolve-positional-arguments
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(defmulti render #(class %2))
(s/fdef render :ret string?)
(s/def ::body (s/or :text string? :count int?))
(s/def ::request (s/keys :req-un [::body]))
(defmulti by-field #(clojure.core/class (:body %)))
(s/fdef by-field :args (s/cat :request ::request) :ret string?)
(defmulti computed #(class (identity %)))
(s/fdef computed :ret string?)
(s/def :api.get/method #{\"get\"})
(s/def :api.get/body string?)
(s/def :api.post/method #{\"post\"})
(s/def :api.post/body int?)
(s/def ::route (s/or :get (s/keys :req-un [:api.get/method :api.get/body])
                    :post (s/keys :req-un [:api.post/method :api.post/body])))
(defmulti handle #(:method %2))
(s/fdef handle :args (s/cat :context keyword? :request ::route) :ret string?)")
        extension (parse/parse-string "extension.clj" "(ns extension (:require [api :as a] [clojure.string :as str]))
(defmethod a/render java.lang.CharSequence [_ value] (str/trim value))
(defmethod a/render String [_ value] (do (inc value) \"invalid\"))
(defmethod a/by-field String [{:keys [body]}] (str/trim body))
(defmethod a/by-field java.lang.Number [{:keys [body]}] (str (inc body)))
(defmethod a/computed String [value] (str/trim value))
(str/trim (a/render :context (StringBuilder. \" ok \")))
(a/by-field {:body \"ok\"})
(a/by-field {:body 1})
(defmethod a/handle \"get\" [_ {:keys [body]}] (str/trim body))
(defmethod a/handle \"post\" [_ {:keys [body]}] (str (inc body)))
(a/handle :context {:method \"get\" :body \"good\"})")
        result (check/check-files [extension api] {})]
    (is (= [["extension.clj" 3 "TSP2345"] ["extension.clj" 6 "TSP210-01"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest class-dispatch-keeps-the-contract-for-custom-hierarchies-and-functions
  (let [file (parse/parse-string "demo.clj" "(ns demo (:refer-clojure :exclude [class])
  (:require [clojure.spec.alpha :as s]))
(defn class [_] String)
(s/def ::body (s/or :text string? :file (partial instance? java.io.File)))
(s/fdef shadowed :args (s/cat :body ::body) :ret string?)
(defmulti shadowed class)
(defmethod shadowed String [body] (subs body 1))
(s/fdef custom :args (s/cat :body ::body) :ret string?)
(defmulti custom clojure.core/class :hierarchy #'hierarchy)
(defmethod custom String [body] (subs body 1))
(s/fdef default-nil :args (s/cat :body ::body) :ret string?)
(defmulti default-nil clojure.core/class :default nil)
(defmethod default-nil nil [body] (subs body 1))")
        result (check/check-files [file] {})]
    (is (= [["demo.clj" 7 "TSP2345"] ["demo.clj" 10 "TSP2345"] ["demo.clj" 13 "TSP2345"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest variadic-spec-also-checks-fixed-methods-and-their-rest-alternatives
  (let [file (parse/parse-string "demo.clj"
                                "(ns demo (:require [clojure.spec.alpha :as s]))
(s/fdef render :args (s/cat :format keyword? :numbers (s/* int?)) :ret string?)
(defmulti render (fn [fmt & _] fmt))
(defmethod render :fixed [_ n] n)
(defmethod render :many
  ([_] \"empty\")
  ([_ & [n]] (str (inc n))))
(defmethod render :nilable [_ & [n]] (str (inc n)))
(s/fdef head :args (s/cat :format keyword? :numbers (s/+ int?)) :ret int?)
(defmulti head (fn [fmt & _] fmt))
(defmethod head :first [_ & [n]] (inc n))")
        result (check/check-files [file] {})]
    (is (= [["demo.clj" 4 "TSP2322"] ["demo.clj" 8 "TSP2531"]]
           (locations result)) (pr-str (:diagnostics result)))
    (is (str/includes? (get-in result [:diagnostics 0 :message]) "returns int?"))))

(deftest methods-without-a-contract-still-check-body-and-hints
  (let [file (parse/parse-string "demo.clj"
                                "(ns demo (:require [clojure.spec.alpha :as s]))
(defmulti bare :kind)
(defmethod bare :a [^Long x] (.substring x 1))
(s/fdef render :args (s/cat :x int?) :ret int?)
(defmulti render :kind)
(let [render bare] (defmethod render :b [_] \"a local MultiFn\"))
(defmethod render :a [^String x] 1)")
        result (check/check-files [file] {})]
    (is (= [["demo.clj" 3 "TSP2339"] ["demo.clj" 7 "TSP2322"]]
           (locations result)) (pr-str (:diagnostics result)))
    (is (str/includes? (get-in result [:diagnostics 1 :message]) "contradicts the type"))))

(deftest class-dispatch-refines-methods-without-a-spec
  (let [api (parse/parse-string "api.clj" "(ns api)
(defmulti measure class)
(defmulti label #(class %2))
(defmulti bad class)
(defmulti ordinary class)
(defmulti fallback class :default nil)
(def hierarchy (make-hierarchy))
(defmulti custom class :hierarchy #'hierarchy)")
        extension (parse/parse-string "extension.clj" "(ns extension (:require [api :as a] [clojure.string :as str]))
(defmethod a/measure String [value] (subs value 1))
(defmethod a/measure StringBuilder [value] (.length value))
(defmethod a/measure nil [value] (or value \"missing\"))
(defmethod a/label java.lang.CharSequence [_ value] (str/trim value))
(defmethod a/bad String [value] (inc value))
(defmethod a/ordinary :default [value] (str/trim value))
(defmethod a/fallback nil [value] (str/trim value))
(defmethod a/custom String [value] (str/trim value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [extension]))
(a/measure \"abc\")
(a/measure (StringBuilder. \"abc\"))
(a/measure nil)
(a/label :context (StringBuilder. \" abc \"))")
        result (check/check-files [extension client api] {})]
    (is (= [["extension.clj" 3 "TSP7023"] ["extension.clj" 6 "TSP2345"]
            ["extension.clj" 7 "TSP210-01"] ["extension.clj" 8 "TSP210-01"]
            ["extension.clj" 9 "TSP210-01"]]
           (locations result))
        (pr-str (:diagnostics result)))))

(deftest strict-nil-checks-nested-method-results
  (let [file (parse/parse-string "demo.clj"
                                "(ns demo (:require [clojure.spec.alpha :as s]))
(s/def ::parent #(instance? java.io.File %))
(s/def ::result (s/keys :req-un [::parent]))
(s/fdef render :args (s/cat :kind keyword?) :ret ::result)
(defmulti render identity)
(defmethod render :unguarded [_] {:parent (.getParentFile (java.io.File. \"file\"))})
(defmethod render :guarded [_]
  (if-let [parent (.getParentFile (java.io.File. \"file\"))]
    {:parent parent}
    (throw (IllegalArgumentException.))))")
        strict (check/check-files [file] {:strict-nil true})]
    (is (empty? (:diagnostics (check/check-files [file] {}))))
    (is (= [["demo.clj" 6 "TSP2322"]] (locations strict)) (pr-str (:diagnostics strict)))
    (is (= [:parent] (get-in strict [:diagnostics 0 :type-path])))))

(deftest print-dup-accepts-a-writer-and-is-a-callable-multimethod
  (let [file (parse/parse-string "dup.clj" "(ns dup (:import [java.io StringWriter Writer]))
(defmethod print-dup ::example [value ^Writer writer] (.write writer (str value)))
(print-dup 1 (StringWriter.))
(print-dup 1 2)
(print-dup 1)
(fn? print-dup)
(ifn? print-dup)")
        result (check/check-files [file] {:strict-nil true})]
    (is (= [["dup.clj" 4 "TSP2345"] ["dup.clj" 5 "TSP2554"]] (locations result))
        (pr-str (:diagnostics result)))
    (is (= ["false" "true"] (mapv #(main/type-at result "dup.clj" % 1) [6 7])))))

(deftest print-method-shares-its-writer-contract-with-implementations
  (let [file (parse/parse-string "print.clj" "(ns print (:import [java.io StringWriter Writer]))
(defmethod print-method ::example [value ^Writer writer]
  (.write writer (str value)))
(print-method ^{:type ::example} {} (StringWriter.))
(print-method ^{:type ::example} {} nil)
(print-method ^{:type ::example} {} 1)")
        custom (parse/parse-string "custom-print.clj" "(ns custom-print (:refer-clojure :exclude [print-method]))
(defmulti print-method (fn [value _] value))
(defmethod print-method :own [value format] (str format value))
(print-method :own nil)")
        result (check/check-files [file custom] {:strict-nil true})
        errors (filter #(= :error (:severity %)) (:diagnostics result))]
    (is (= [["print.clj" 5 "TSP2345"] ["print.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) errors))
        (pr-str (:diagnostics result)))))
