(ns typespec.type-operators-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [typespec.check :as check]
            [typespec.externs :as externs]
            [typespec.parse :as parse]
            [typespec.type-operators :as operators]
            [typespec.types :as t])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private header "(ns app (:require [clojure.spec.alpha :as s] [vendor :as v]))\n")
(def ^:private specs
  "(s/def ::id int?)
   (s/def ::name string?)
   (s/def ::note (s/nilable string?))
   (s/def ::email string?)
   (s/def ::profile (s/keys :req-un [::email]))
   (s/def ::person (s/keys :req-un [::id ::name ::profile] :opt-un [::note]))\n")

(defn- check-source
  ([body] (check-source body {}))
  ([body contracts]
   (check/check-files [(parse/parse-string "app.clj" (str header body "\n" specs))]
                      {:strict-nil true :extern-contracts contracts})))

(defn- codes [res] (mapv :code (:diagnostics res)))
(defn- arity [res sym] (get-in res [:env :vars sym :type :arities 0]))

(deftest finite-string-templates-check-calls-and-preserve-literals
  (let [result (check-source
                "(defn accept {:t/sig '[(t/template (t/template \"user\" \"/\") ::action #{\"\" \"/retry\"}) :-> boolean?]}
                   [event] true)
                 (s/def ::action #{\"created\" \"deleted\"})
                 (accept \"user/created\")
                 (accept \"user/deleted/retry\")
                 (accept \"user/other\")
                 (accept :user/created)
                 (defn empty-string {:t/sig '[(t/template \"\") :-> boolean?]} [event] true)
                 (empty-string \"\")
                 (defn impossible {:t/sig '[(t/template \"user/\" t/never) :-> boolean?]} [event] true)
                 (impossible \"user/\")")
        ty #(first (:params (arity result %)))]
    (is (= ["TSP2345" "TSP2345" "TSP2345"] (codes result)) (pr-str (:diagnostics result)))
    (is (= #{"user/created" "user/created/retry" "user/deleted" "user/deleted/retry"}
           (into #{} (map :val) (t/members (:env result) (ty 'app/accept)))))
    (is (= (t/lit "") (ty 'app/empty-string)))
    (is (= t/never (ty 'app/impossible)))))

(deftest finite-string-templates-reject-unsupported-inputs-and-large-products
  (let [values (pr-str (into #{} (map str) (range 17)))]
    (doseq [[form code message]
            [["(t/template)" "TSP273-01" "at least one"]
             ["(t/template \"x\" string?)" "TSP273-02" "finite type"]
             ["(t/template \"x\" t/unknown)" "TSP273-02" "finite type"]
             ["(t/template #{\"x\" :keyword})" "TSP273-02" "expected a string"]
             ["(t/template ::missing)" "TSP273-02" "undefined type"]
             [(str "(t/template " values " \"/\" " values ")") "TSP273-03" "256 string combinations"]
             [(str "(t/template " (pr-str (apply str (repeat 4097 "x"))) ")") "TSP273-03" "4096"]]]
      (let [result (check-source (str "(defn verify {:t/sig '[\n    " form "\n    :-> boolean?]} [x] true)"))
            [d] (:diagnostics result)]
        (is (= [code] (codes result)) (pr-str (:diagnostics result)))
        (is (= [3 5] ((juxt :row :col) (:pos d))))
        (is (str/includes? (:message d) message))
        (is (false? (get-in result [:env :vars 'app/verify :complete?])))))))

(deftest finite-mapped-types-preserve-field-types-and-separate-absence-from-nil
  (let [result (check-source
                "(defn update-patch
                   {:t/sig '[(t/map-fields ::person
                              {:id :user-id :name [:label (s/nilable t/field)] :note [:from t/key]}
                              :presence :optional) :-> boolean?]}
                   [patch] true)
                 (update-patch {})
                 (update-patch {:user-id 1 :label nil :from :note})
                 (update-patch {:user-id nil})
                 (update-patch {:label 1})
                 (update-patch {:from :name})
                 (defn preserve
                   {:t/sig '[(t/map-fields ::person {:id :user-id :note :comment}) :-> boolean?]}
                   [patch] true)
                 (preserve {:user-id 1})
                 (preserve {})
                 (defn required
                   {:t/sig '[(t/map-fields ::person {:note :comment} :presence :required) :-> boolean?]}
                   [patch] true)
                 (required {:comment nil})
                 (required {})")
        param #(first (:params (arity result %)))]
    (is (= ["TSP2322" "TSP2322" "TSP2322" "TSP2741" "TSP2741"] (codes result))
        (pr-str (:diagnostics result)))
    (is (empty? (:req (param 'app/update-patch))))
    (is (= (t/ref-t :app/id) (get-in (param 'app/update-patch) [:opt :user-id])))
    (is (= (t/lit :note) (get-in (param 'app/update-patch) [:opt :from])))
    (is (= #{(t/prim :string) t/nil-t}
           (set (t/members (:env result) (get-in (param 'app/update-patch) [:opt :label])))))
    (is (= {:user-id (t/ref-t :app/id)} (:req (param 'app/preserve))))
    (is (= {:comment (t/ref-t :app/note)} (:opt (param 'app/preserve))))
    (is (= {:comment (t/ref-t :app/note)} (:req (param 'app/required))))))

(deftest finite-mapped-types-keep-union-branches-and-reject-ambiguous-shapes
  (let [result (check-source
                "(s/def :a/id int?)
                 (s/def :b/id string?)
                 (s/def ::left (s/keys :req-un [:a/id]))
                 (s/def ::right (s/keys :req-un [:b/id]))
                 (defn accept {:t/sig '[(t/map-fields (t/or ::left ::right) {:id :account-id}) :-> boolean?]}
                   [item] true)
                 (accept {:account-id 1})
                 (accept {:account-id \"one\"})
                 (accept {:account-id :other})")
        param (first (:params (arity result 'app/accept)))]
    (is (= 1 (count (codes result))) (pr-str (:diagnostics result)))
    (is (= #{{:account-id (t/ref-t :a/id)} {:account-id (t/ref-t :b/id)}}
           (set (map :req (t/members (:env result) param))))))
  (let [fields (into (sorted-map) (map (fn [n] [(keyword (str "a" n)) (keyword (str "b" n))])) (range 257))]
    (doseq [[form code message]
            [["(t/map-fields ::person {:id 1})" "TSP271-01" "target keys"]
             ["(t/map-fields ::person {:id :same :name :same})" "TSP271-02" "multiple fields"]
             ["(t/map-fields ::person {:missing :out})" "TSP271-02" "no declared source field"]
             ["(t/map-fields (t/or ::person string?) {:id :out})" "TSP271-02" "finite map shape"]
             ["(t/map-fields ::missing {:id :out})" "TSP271-02" "undefined type"]
             [(str "(t/map-fields ::person " (pr-str fields) ")") "TSP271-03" "256 field transformations"]]]
      (let [result (check-source (str "(defn verify {:t/sig '[\n    " form "\n    :-> boolean?]} [x] true)"))
            [d] (:diagnostics result)]
        (is (= [code] (codes result)) (pr-str (:diagnostics result)))
        (is (= [3 5] ((juxt :row :col) (:pos d))))
        (is (str/includes? (:message d) message))))))

(deftest closed-conditional-types-distinguish-containment-from-an-unchecked-match
  (let [result (check-source
                "(defn route {:t/sig '[(t/if-sub ::id number? #{:numeric} #{:other}) :-> boolean?]}
                   [tag] true)
                 (route :numeric)
                 (route :other)
                 (defn whole-union {:t/sig '[(t/if-sub (t/or int? string?) number? #{:numeric} #{:other}) :-> boolean?]}
                   [tag] true)
                 (whole-union :other)
                 (whole-union :numeric)
                 (defn empty-input {:t/sig '[(t/if-sub t/never int? #{:yes} #{:no}) :-> boolean?]}
                   [tag] true)
                 (empty-input :yes)
                 (empty-input :no)")
        parameter #(first (:params (arity result %)))]
    (is (= ["TSP2345" "TSP2345" "TSP2345"] (codes result)) (pr-str (:diagnostics result)))
    (is (= (t/lit :numeric) (parameter 'app/route)))
    (is (= (t/lit :other) (parameter 'app/whole-union)))
    (is (= (t/lit :yes) (parameter 'app/empty-input))))
  (let [names (mapv #(str ":app/conditional-link-" %) (range 260))
        chain (str/join "\n" (map #(str "(s/def " %1 " " %2 ")") names (concat (rest names) ["int?"])))]
    (doseq [[form code message]
            [["(t/if-sub int? number? boolean?)" "TSP272-01" "false type"]
             ["(t/if-sub t/unknown number? boolean? string?)" "TSP272-02" "unresolved operand"]
             ["(t/if-sub any? number? boolean? string?)" "TSP272-02" "unresolved operand"]
             ["(t/if-sub ::loop-a number? boolean? string?)" "TSP272-02" "cyclic reference"]
             ["(t/element-of vector?)" "TSP272-02" "known elements"]
             ["(t/return-of fn?)" "TSP272-02" "an explicit function signature"]
             [(str "(t/if-sub " (first names) " number? int? string?)") "TSP272-03" "resolution limit"]]]
      (let [prefix (cond
                     (str/includes? form "::loop-a") "(s/def ::loop-a (s/keys :opt [::loop-a]))\n"
                     (str/includes? form (first names)) (str chain "\n")
                     :else "")
            result (check-source (str prefix "(defn verify {:t/sig '[" form " :-> boolean?]} [x] true)"))
            [d] (:diagnostics result)]
        (is (= [code] (codes result)) (pr-str (:diagnostics result)))
        (is (str/includes? (:message d) message))
        (is (false? (get-in result [:env :vars 'app/verify :complete?])))))))

(deftest component-projections-preserve-collection-elements-and-overload-returns
  (let [result (check-source
                "(defn tuple-element {:t/sig '[(t/element-of (s/tuple int? string?)) :-> boolean?]} [x] true)
                 (tuple-element 1)
                 (tuple-element \"text\")
                 (tuple-element :x)
                 (defn projected {:t/sig '[(t/return-of (t/fn ([int? :-> int?] [int? int? :-> string?])))
                                           :-> boolean?]} [x] true)
                 (projected 2)
                 (projected \"two\")
                 (projected :two)
                 (defn bottom {:t/sig '[(t/element-of t/never) :-> boolean?]} [x] true)
                 (bottom 1)")
        parameter #(first (:params (arity result %)))]
    (is (= ["TSP2345" "TSP2345" "TSP2345"] (codes result)) (pr-str (:diagnostics result)))
    (doseq [target ['app/tuple-element 'app/projected]]
      (is (= #{(t/prim :int) (t/prim :string)} (set (map t/strip (t/members (:env result) (parameter target)))))))
    (is (= t/never (parameter 'app/bottom)))))

(deftest rank-one-conditional-results-are-checked-under-their-symbolic-premises
  (let [result (check-source
                "(defn keep-number
  {:t/sig '(t/all [(a :< number?)] [a :-> (t/if-sub a int? int? number?)])}
  [value] value)
(defn keep-int {:t/sig '[int? :-> int?]} [value] (keep-number value))
(defn incorrectly-int {:t/sig '[double? :-> int?]} [value] (keep-number value))
(defn incorrect-then
  {:t/sig '(t/all [(a :< number?)] [a :-> (t/if-sub a int? int? number?)])}
  [value] 0.5)
(defn bound-already-proves-test
  {:t/sig '(t/all [(a :< int?)] [a :-> (t/if-sub a number? int? t/never)])}
  [value] value)
(defn unknown-element
  {:t/sig '(t/all [a] [a :-> (t/if-sub a (s/coll-of int? :kind vector?) boolean? boolean?)])}
  [value] true)
(defn uncertain {:t/sig '[vector? :-> boolean?]} [items] (unknown-element items))
(defn unsupported-parameter
  {:t/sig '(t/all [a] [(t/if-sub a int? int? string?) a :-> boolean?])}
  [value witness] true)")
        diagnostics (:diagnostics result)]
    (is (= [[6 "TSP2322"] [9 "TSP2322"] [16 "TSP272-02"] [18 "TSP272-01"]]
           (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))
    (is (= :warning (:severity (nth diagnostics 2))))
    (is (= #{:deferred-conditional} (:reasons (nth diagnostics 2))))))

(deftest projections-check-real-bodies-and-forward-specs
  (let [res (check-source
             "(defn brief {:t/sig '[::person :-> (t/pick ::person :id :note :id)]}
                [person] (select-keys person [:id :note]))
              (defn pass-through {:t/sig '[::person :-> (t/omit ::person :id)]}
                [person] person)
              (defn empty-view {:t/sig '[::person :-> (t/pick ::person)]}
                [person] {})
              (defn unchanged {:t/sig '[::person :-> (t/omit ::person)]}
                [person] person)")
        brief (:ret (arity res 'app/brief))
        omit (:ret (arity res 'app/pass-through))]
    (is (empty? (codes res)) (pr-str (:diagnostics res)))
    (is (= {:id (t/ref-t :app/id)} (:req brief)))
    (is (= {:note (t/ref-t :app/note)} (:opt brief)))
    (is (= #{:name :profile} (set (keys (:req omit)))))
    (is (= {:t :map :req {} :opt {}} (:ret (arity res 'app/empty-view))))
    (is (= (get-in res [:env :specs :app/person :type]) (:ret (arity res 'app/unchanged))))))

(deftest partial-is-shallow-and-does-not-add-nil-to-values
  (let [res (check-source
             "(defn patch {:t/sig '[(t/partial (t/partial (t/omit ::person :id))) :-> boolean?]}
                [x] true)
              (patch {})
              (patch {:name \"New name\"})
              (patch {:note nil})
              (patch {:profile {:email \"a@b\"}})
              (patch {:name nil})
              (patch {:profile {}})
              (defn accept-view {:t/sig '[(t/omit ::person :id) :-> boolean?]} [x] true)
              (accept-view {:name \"A\"})")
        p (first (:params (arity res 'app/patch)))]
    (is (= ["TSP2322" "TSP2741" "TSP2741"] (codes res)) (pr-str (:diagnostics res)))
    (is (= [:profile :email] (:type-path (second (:diagnostics res)))))
    (is (= {} (:req p)))
    (is (= {:name (t/ref-t :app/name) :profile (t/ref-t :app/profile) :note (t/ref-t :app/note)} (:opt p)))))

(deftest key-operators-use-the-declared-shape-and-reading-semantics
  (let [res (check-source
             "(defn key? {:t/sig '[(t/keys-of ::person) :-> boolean?]} [k] true)
              (key? :id)
              (key? :note)
              (key? :app/id)
              (defn none {:t/sig '[(t/keys-of (t/pick ::person)) :-> boolean?]} [k] true)
              (none :id)
              (defn title {:t/sig '[::person :-> (t/get ::person :name)]} [p] (:name p))
              (defn maybe-title {:t/sig '[(t/partial ::person) :-> (t/get (t/partial ::person) :name)]}
                [p] (:name p))
              (defn note {:t/sig '[::person :-> (t/get ::person :note)]} [p] (:note p))")
        env (:env res)]
    (is (= ["TSP2345" "TSP2345"] (codes res)) (pr-str (:diagnostics res)))
    (is (= #{:id :name :note :profile} (set (map :val (t/members env (first (:params (arity res 'app/key?))))))))
    (is (= t/never (first (:params (arity res 'app/none)))))
    (is (= (t/ref-t :app/name) (:ret (arity res 'app/title))))
    (doseq [sym ['app/maybe-title 'app/note]]
      (is (= #{(t/prim :string) t/nil-t} (set (t/members env (:ret (arity res sym)))))))))

(deftest invalid-operator-forms-report-the-operator-position
  (doseq [[form code message]
          [["(t/partial)" "TSP270-01" "one map type"]
           ["(t/partial ::person :name)" "TSP270-01" "one map type"]
           ["(t/get ::person)" "TSP270-01" "one keyword literal"]
           ["(t/pick ::person k)" "TSP270-01" "keyword literals"]
           ["(t/get ::person :app/id)" "TSP270-02" "declared keys:"]
           ["(t/omit ::person :typo)" "TSP270-02" ":typo"]
           ["(t/pick ::person :app/email)" "TSP270-02" ":app/email"]]]
    (let [res (check-source (str "(defn verify {:t/sig '[\n    " form "\n    :-> boolean?]} [x] true)"))
          [d] (:diagnostics res)]
      (is (= [code] (codes res)) (pr-str (:diagnostics res)))
      (is (= [3 5] ((juxt :row :col) (:pos d))))
      (is (str/includes? (:message d) message)))))

(deftest resolver-rejects-unsupported-shapes-and-cycles
  (doseq [[input message]
          [["::missing" "undefined map type"]
           ["::loop-a" "cyclic map reference"]
           ["(s/nilable ::person)" "s/nilable"]
           ["(t/or ::person ::person)" "t/or"]
           ["(s/map-of keyword? string?)" "single s/keys shape"]
           ["(s/merge ::person ::person)" "single s/keys shape"]
           ["(t/and ::person ::person)" "t/and"]
           ["(t/exact string?)" "got string?"]
           ["::wrapped" "s/and"]
           ["(s/keys :req-un [::id] :opt-un [::id])" "conflicting declarations"]
           ["(s/keys :req-un [::id :other/id])" "conflicting declarations"]]]
    (let [cycle? (= "::loop-a" input)
          res (check-source (str (when cycle? "(s/def ::loop-a ::loop-b) (s/def ::loop-b ::loop-a)\n")
                                 "(s/def ::wrapped (s/and ::person map?))
                                  (defn verify {:t/sig '[(t/partial " input ") :-> boolean?]} [x] true)"))]
      (is (= (if cycle? ["TSP295-01" "TSP270-03"] ["TSP270-03"]) (codes res))
          (pr-str (:diagnostics res)))
      (is (str/includes? (:message (last (:diagnostics res))) message))))
  (let [r (check-source "(defn poly {:t/sig '(t/all [a] [(t/get a :id) :-> boolean?])} [x] true)")]
    (is (= ["TSP270-03"] (codes r)) (pr-str (:diagnostics r))))
  (let [names (mapv #(str ":app/link-" %) (range 260))
        chain (str/join "\n" (map #(str "(s/def " %1 " " %2 ")") names (concat (rest names) ["::person"])))
        res (check-source (str chain "\n(defn verify {:t/sig '[(t/partial " (first names) ") :-> boolean?]} [x] true)"))]
    (is (= ["TSP270-03"] (codes res)) (pr-str (:diagnostics res)))
    (is (str/includes? (get-in res [:diagnostics 0 :message]) "resolution limit"))))

(deftest operator-results-print-and-round-trip
  (let [res (check-source
             "(s/def ::child ::node)
              (s/def ::node (s/keys :req-un [::id] :opt-un [::child]))
              (defn node-view {:t/sig '[(t/partial ::node) :-> (t/get (t/pick ::node :child) :child)]}
                [x] (:child x))")
        ty (get-in res [:env :vars 'app/node-view :type])
        errors (atom [])
        lowered (operators/normalize (:env res)
                    (t/parse-type {:fail #(swap! errors conj %)
                                   :operator-error #(swap! errors conj [%1 %2 %3])}
                                  (read-string (t/show ty)))
                    #(swap! errors conj [%1 %2 %3]))]
    (is (empty? (codes res)) (pr-str (:diagnostics res)))
    (is (empty? @errors))
    (is (t/alpha-equivalent? ty lowered))
    (is (= (t/show ty) (t/show lowered)))))

(deftest cross-namespace-projections-agree-with-spec
  (let [client (parse/parse-string
                "client.clj"
                "(ns client (:require [clojure.spec.alpha :as s] [data :as d]))
                 (s/fdef name-of :args (s/cat :x (s/keys :req-un [::d/name])) :ret ::d/name)
                 (defn name-of {:t/sig '[(t/pick ::d/person :name) :-> (t/get ::d/person :name)]}
                   [x] (:name x))")
        data (parse/parse-string
              "data.clj"
              "(ns data (:require [clojure.spec.alpha :as s]))
               (s/def ::name string?) (s/def ::id int?)
               (s/def ::person (s/keys :req-un [::name ::id]))")
        res (check/check-files [client data] {})]
    (is (empty? (codes res)) (pr-str (:diagnostics res)))
    (is (= {:name (t/ref-t :data/name)} (get-in (arity res 'client/name-of) [:params 0 :req])))))

(deftest invalid-inner-operators-do-not-create-outer-errors
  (let [res (check-source "(defn verify {:t/sig '[(t/partial (t/omit ::person :absent)) :-> boolean?]}
                             [x] true)")]
    (is (= ["TSP270-02"] (codes res)) (pr-str (:diagnostics res)))
    (is (false? (get-in res [:env :vars 'app/verify :complete?]))))
  (let [res (check-source "(s/def ::bad (t/partial ::person))")]
    (is (= ["TSP9002"] (codes res)) (pr-str (:diagnostics res)))))

(deftest invalid-operator-recovery-is-found-in-deep-types
  (let [invalid (with-meta t/unknown {::t/invalid-operator true})
        nest (fn [leaf] (reduce (fn [child _] {:entry [child]}) leaf (range 5000)))
        unused-tail (lazy-seq (throw (Exception. "unused tail")))]
    (is (true? (operators/invalid? (nest invalid))))
    (is (false? (operators/invalid? (nest t/unknown))))
    (is (true? (operators/invalid? {[(with-meta 'key {::t/invalid-operator true})] :value})))
    (is (true? (operators/invalid? (lazy-seq (cons [invalid] unused-tail)))))))

(deftest externs-share-the-source-spec-environment
  (let [root (.toFile (Files/createTempDirectory "typespec-operators" (make-array FileAttribute 0)))
        file (io/file root "types.edn")]
    (try
      (spit file "{:vendor/patch (t/partial :app/person)
                    :vendor/view (t/pick :vendor/patch :name)
                    vendor/save [:vendor/patch :-> (t/get :app/person :name)]
                    vendor/broken [(t/get :app/person :nope) :-> boolean?]
                    vendor/malformed [(t/get :app/person) :-> boolean?]}")
      (let [contracts (externs/load-contracts root {:externs ["types.edn"]})
            res (check-source
                 "(defn maybe-name {:t/sig '[(t/partial :vendor/view) :-> (t/get :vendor/view :name)]}
                    [patch] (:name patch))
                  (v/save {})
                  (v/save {:name nil})" contracts)
            operator-error (first (filter #(= "TSP270-02" (:code %)) (:diagnostics res)))]
        (is (= #{"TSP270-01" "TSP270-02" "TSP2322"} (set (codes res))) (pr-str (:diagnostics res)))
        (is (= (t/ref-t :app/name) (:ret (arity res 'vendor/save))))
        (is (not-any? (get-in res [:env :vars]) ['vendor/broken 'vendor/malformed]))
        (is (= (str file) (:file operator-error))))
      (finally (.delete file) (.delete root)))))
