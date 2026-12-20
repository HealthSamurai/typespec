(ns typespec.diagnostic-json-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.check :as check]
            [typespec.check.diagnostics :as diagnostics]
            [typespec.edits :as edits]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.sarif :as sarif]))

(deftest text-diagnostics-show-related-declarations
  (let [specs (parse/parse-string "src/demo/contracts.clj"
                                 "(ns demo.contracts (:require [clojure.spec.alpha :as s]))\n(s/def ::age int?)")
        client (parse/parse-string "src/demo/client.clj"
                                  "(ns demo.client (:require [demo.contracts :as c]))\n(assoc {} ::c/age \"old\")")
        [diagnostic :as diagnostics] (:diagnostics (check/check-files [client specs] {}))
        primary (main/format-diag diagnostic)]
    (is (= ["TSP2322"] (mapv :code diagnostics)) (pr-str diagnostics))
    (is (= [primary "  note  src/demo/contracts.clj:2:8  key contract"]
           (str/split-lines (main/format-diagnostic diagnostic))))
    (is (= primary (main/format-diagnostic (dissoc diagnostic :related))))
    (is (= [primary "  note  schema.json (JSON pointer #/$defs/Age)  declaration"]
           (str/split-lines
            (main/format-diagnostic (assoc diagnostic :related [{:file "schema.json" :schema-pointer "/$defs/Age"
                                                                 :message "declaration"}])))))))

(deftest indirect-field-mismatches-link-to-the-leaf-spec
  (let [api (parse/parse-string "api.clj"
                                "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::user (s/keys :req-un [::id]))
(s/def ::state (s/keys :req-un [::user]))
(s/fdef save :args (s/cat :state ::state))
(defn save [state] state)")
        client "(ns client (:require [api :as a]))
(defn bad {:t/sig '[string? :-> ::a/state]} [id]
  (assoc-in {} [:user :id] id))
(defn bad-save {:t/sig '[string? :-> any?]} [id]
  (a/save (assoc-in {} [:user :id] id)))
(defn bad-swap {:t/sig '[(t/atom ::a/state) :-> any?]} [state]
  (swap! state assoc-in [:user :id] \"oops\"))"
        good (-> client (str/replace "string?" "int?") (str/replace "\"oops\"" "2"))
        check-client (fn [source opts]
                       (:diagnostics (check/check-files [api (parse/parse-string "client.clj" source)] opts)))]
    (doseq [opts [{} {:strict-nil true}]]
      (let [errors (check-client client opts)
            notes (mapv (comp first :related) errors)]
        (is (empty? (check-client good opts)))
        (is (= ["TSP2322" "TSP2345" "TSP2345"] (mapv :code errors)))
        (is (= (repeat 3 ["api.clj" 2 8])
               (map (juxt :file (comp :row :pos) (comp :col :pos)) notes)))
        (is (= (mapv #(str "at [:user :id]: " % " is not assignable to :api/id (int?)")
                     ["string?" "string?" "\"oops\""])
               (mapv :message notes)))))))

(deftest editor-queries-pin-safe-edits-to-the-checked-source
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-editor-" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file root "src/editor.clj")
        body (str/join "\r\n"
                       ["(ns editor)"
                        "(defn label [f] (when (instance? java.io.File f) (do \"Имя 😀\" (.getName f))))"
                        "(defn append [b] (when (instance? StringBuilder b) (.append b \"!\")))"
                        ""])]
    (try
      (io/make-parents file)
      (spit file body :encoding "UTF-8")
      (let [result (main/run-check (str root) nil {::main/capture-sources true})
            safe (first (filter #(some (fn [fix] (= "safe" (:risk fix))) (:fixes %)) (:diagnostics result)))
            review (first (filter #(some (fn [fix] (= "review" (:risk fix))) (:fixes %)) (:diagnostics result)))
            {:keys [id file_sha]} (main/diag->json safe)
            preview (main/run-fix (str root) nil id {})
            col (inc (str/index-of (second (str/split-lines body)) "(.getName"))
            info (main/type-info-at result "src/editor.clj" 2 col)]
        (is (= (edits/text-sha body) file_sha))
        (is (= {:file "src/editor.clj" :type "string?" :file_sha file_sha}
               (select-keys info [:file :type :file_sha])))
        (is (= [2 col] (get-in info [:range :start])))
        (is (= 1 (get-in info [:range :base])))
        (is (nil? (main/type-info-at result "src/editor.clj" 4 1)))
        (is (= :preview (:status preview)))
        (is (= file_sha (:file_sha preview)))
        (is (= :rejected (:status (main/run-fix (str root) nil id {:apply? true}))))
        (is (some? review))
        (is (= :review (:status (main/run-fix (str root) nil (:id review) {:apply? true :sha256 file_sha}))))
        (is (= body (slurp file :encoding "UTF-8")))
        (spit file ";; concurrent edit\r\n" :append true)
        (is (= :stale (:status (main/run-fix (str root) nil id {:apply? true :sha256 file_sha}))))
        (let [fresh (main/run-fix (str root) nil id {})]
          (is (= :applied (:status (main/run-fix (str root) nil id {:apply? true :sha256 (:file_sha fresh)}))))
          (is (= (str (str/replace body "(.getName f)" "(.getName ^java.io.File f)") ";; concurrent edit\r\n")
                 (slurp file :encoding "UTF-8")))
          (is (= :not-found (:status (main/run-fix (str root) nil id {}))))))
      (finally (doseq [item (reverse (file-seq root))] (.delete item))))))

(deftest source-edits-reject-ambiguous-and-invalid-ranges
  (let [text "a😀b\r\n"
        replacement (fn [start end] {:range {:start start :end end} :text "x"})]
    (is (= "axb\r\n" (edits/apply-edits text [(replacement [1 2] [1 4])])))
    (is (thrown? clojure.lang.ExceptionInfo (edits/apply-edits text [(replacement [1 3] [1 4])])))
    (is (thrown? clojure.lang.ExceptionInfo (edits/apply-edits text [(replacement [1 1] [1 4])
                                                                  (replacement [1 2] [1 5])])))
    (is (thrown? clojure.lang.ExceptionInfo (edits/apply-edits text [(replacement [3 1] [3 1])])))))

(deftest an-edit-can-resolve-a-strict-error-and-reject-concurrent-config-changes
  (doseq [config-path [nil "profiles/fix.edn"]]
    (let [root (.toFile (java.nio.file.Files/createTempDirectory
                        "typespec-scoped-edit-" (make-array java.nio.file.attribute.FileAttribute 0)))
          file (io/file root "src/scoped.clj")
          config (io/file root (or config-path "typespec.edn"))
          options (cond-> {} config-path (assoc :config-file config-path))
          program "(ns scoped {:typespec/strict :local})
  (defn label {:t/sig '[java.io.File :-> String]} [f] (.getName f))
  "
          policy "{:levels {TSP7023 :error}}"
          apply-edits edits/apply-edits]
      (try
        (io/make-parents file)
        (spit file program)
        (io/make-parents config)
        (spit config policy)
        (let [before (main/run-check root nil (assoc options ::main/capture-sources true))
              issue (first (:diagnostics before))
              args (assoc options :apply? true :sha256 (:file-sha issue))]
          (is (= [:checked] (mapv :status (:strict-namespaces before))))
          (is (= ["TSP7023" :error] ((juxt :code :severity) issue)))
          (with-redefs [edits/apply-edits (fn [text edits]
                                           (spit config "{}")
                                           (apply-edits text edits))]
            (is (= :stale (:status (main/run-fix root nil (:id issue) args)))))
          (is (= program (slurp file)))
          (spit config policy)
          (is (= :applied (:status (main/run-fix root nil (:id issue) args))))
          (is (= [:checked] (mapv :status (:strict-namespaces (main/run-check root nil options))))))
        (finally (doseq [item (reverse (file-seq root))] (.delete item)))))))

(deftest editor-refinements-identify-snapshots-branch-scope-and-trust
  (let [source "(ns evidence)
(defn clear {:t/sig '[(t/atom (s/nilable string?)) :-> nil?]} [state] (reset! state nil) nil)
(defn cached {:t/sig '[(t/atom (s/nilable string?)) :-> string?]} [state]
  (let [value @state
        alias value
        present? (string? value)]
    (if present?
      (do (clear state)
          (subs alias 0))
      \"\")))
(defn repeated {:t/sig '[(t/atom (s/nilable string?)) :-> string?]} [state]
  (if (string? @state) (subs @state 0) \"\"))
(defn shadow [x]
  (let [saved (string? x) x 42] (if saved (subs x 0) \"\")))
(defn merged {:t/sig '[(s/nilable string?) boolean? :-> string?]} [x flag]
  (if (or (string? x) flag) (subs x 0) \"\"))
(defn promise? {:t/guard '{:type string? :mode :trusted}} [x] (boolean x))
(defn trusted [x] (if (promise? x) (subs x 0) \"\"))"
        result (check/check-files [(parse/parse-string "evidence.clj" source)]
                                  {:strict-nil true ::check/capture-refinements true})
        lines (vec (str/split-lines source))
        at (fn [row text]
             (main/type-info-at result "evidence.clj" row (+ 6 (str/index-of (nth lines (dec row)) text))))
        cached (at 9 "subs ")
        shadow (at 14 "subs ")
        merged (at 16 "subs ")
        trusted (at 18 "subs ")]
    (is (= "string?" (:type cached)))
    (is (= [{:file "evidence.clj" :predicate "clojure.core/string?" :proof :checked :branch :truthy
             :type "string?" :path [] :range {:start [6 18] :end [6 33] :base 1}}]
           (:refinements cached)))
    (is (= "42" (:type shadow)))
    (is (empty? (:refinements shadow)))
    (is (empty? (:refinements merged)))
    (is (= {:predicate "evidence/promise?" :dependency "evidence/promise?" :proof :trusted}
           (select-keys (first (:refinements trusted)) [:predicate :dependency :proof])))
    (is (= [12 14 16] (mapv (comp :row :pos) (:diagnostics result))) (pr-str (:diagnostics result)))))

(deftest saved-refinements-follow-boolean-and-subject-aliases
  (let [source "(ns evidence)
(defn checked {:t/sig '[(t/or string? int?) :-> string?]} [x]
  (let [ok? (string? x)
        saved? ok?]
    (if saved? (subs x 0) \"\")))
(defn shadowed {:t/sig '[(t/or string? int?) :-> string?]} [x]
  (let [ok? (string? x)
        original x
        x 42]
    (if ok? (subs original 0) \"\")))
(defn new-binding {:t/sig '[(t/or string? int?) :-> string?]} [x]
  (let [original x ok? (string? x) x 42]
    (if ok? (do (subs original 0) (subs x 0)) \"\")))"
        result (check/check-files [(parse/parse-string "evidence.clj" source)]
                                  {::check/capture-refinements true})
        lines (vec (str/split-lines source))
        at (fn [row expression]
             (main/type-info-at result "evidence.clj" row
                                (+ 6 (str/index-of (nth lines (dec row)) expression))))
        narrowing (at 10 "subs original")
        shadow (at 13 "subs x")]
    (is (= [[13 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "string?" (:type narrowing)))
    (is (= ["clojure.core/string?"] (mapv :predicate (:refinements narrowing))))
    (is (= "42" (:type shadow)))
    (is (empty? (:refinements shadow)))))

(deftest incomplete-reasons-survive-json
  (let [d {:id "test" :code "TSP210-01" :severity :warning
           :file "src/demo.clj" :pos {:row 1 :col 1 :end-row 1 :end-col 2}
           :message "compatibility not checked" :reasons #{:unknown :depth}}
        result (json/read-str (json/write-str (main/diag->json d)) :key-fn keyword)]
    (is (= ["depth" "unknown"] (:reasons result)))
    (is (= {:reason "unknown"} (:unknown-origin result)))
    (is (= "warning" (:severity result)))
    (is (not (contains? (main/diag->json (dissoc d :reasons)) :reasons)))))

(deftest check-explains-and-groups-unknowns
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-unknown-origins" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file root "src/example.clj")
        source (str/join "\n" ["(ns example (:require [vendor.lib :as v] [clojure.string :as str]))"
                               "(defn from-param [x]"
                               "  (str/upper-case x)"
                               "  (let [copy x] (str/upper-case copy)))"
                               "(str/upper-case (v/fetch))"
                               "(defmacro opaque [x] x)"
                               "(str/upper-case (opaque \"ok\"))"
                               "(defn choose [flag x y] (str/upper-case (if flag x y)))"
                               "(inc #_(t/any \"fixture\") 42)"])
        run (fn [opts]
              (let [status (volatile! nil)
                    output (with-out-str (vreset! status (#'main/check-cli root ["src"] {:json true} opts nil)))]
                [@status (json/read-str output :key-fn keyword)]))
        at (fn [reason symbol row column width]
             {:reason reason :symbol symbol :file "src/example.clj"
              :range {:start [row column] :end [row (+ column width)]}})
        param (at "untyped-parameter" "x" 2 19 1)
        external (at "missing-extern" "vendor.lib/fetch" 5 18 7)
        macro (at "unsupported-macro" "example/opaque" 7 18 6)
        missing {:reason "unknown"}
        causes (fn [report] (into [] (keep :unknown-origin) (:diagnostics report)))
        promoted {:levels {'TSP210-01 :error}}]
    (try
      (io/make-parents file)
      (spit file source)
      (let [[status {:keys [unknown-summary diagnostics trust] :as report}] (run {})
            [filtered-status filtered] (run {:suppress-warnings {'TSP210-01 #{:unknown}}})]
        (is (= [0 0] [status filtered-status]))
        (is (= [param param external macro missing] (causes report)))
        (is (= (repeat 5 ["unknown"]) (keep #(when (:unknown-origin %) (:reasons %)) diagnostics)))
        (is (= {:diagnostics 5 :unlocated 1 :origins [(assoc param :count 2)
                                                     (assoc external :count 1) (assoc macro :count 1)]
                :by-reason [{:reason "untyped-parameter" :count 2 :origins 1}
                            {:reason "missing-extern" :count 1 :origins 1}
                            {:reason "unsupported-macro" :count 1 :origins 1}]}
               unknown-summary))
        (is (= {:cast 0 :any 1 :ignore 0} trust (:trust filtered)))
        (is (= ["TSP7031"] (mapv :code (:diagnostics filtered))))
        (is (= 5 (:suppressed-warnings filtered)))
        (is (nil? (:unknown-summary filtered)))
        (run {:incremental true})
        (let [[_ cached] (run {:incremental true})]
          (is (= {:checked 0 :reused 1} (:incremental cached)))
          (is (= report (dissoc cached :incremental)))))
      (spit (io/file root "vendor.edn") "{vendor.lib/fetch [:-> string?]}")
      (is (= [param param macro missing] (causes (second (run {:externs ["vendor.edn"]})))))
      (is (= [param param external missing]
             (causes (second (run '{:macro-contracts {example/opaque {:shape :expression-args :sig [string? :-> string?]}}})))))
      (spit file (str/replace source "from-param [x]" "from-param {:t/sig '[string? :-> string?]} [x]"))
      (is (= [external macro missing] (causes (second (run {})))))
      (spit file (str/replace source "(if flag x y)" "(if flag x x)"))
      (is (= (at "untyped-parameter" "x" 8 20 1) (last (causes (second (run {}))))))
      (spit file (str/replace source "(str/upper-case x)" "#_(t/ignore TSP210-01 \"fixture\") (str/upper-case x)"))
      (let [[_ report] (run {:audit-ignores true})]
        (is (= [param external macro missing] (causes report)))
        (is (= 1 (get-in report [:trust :ignore])))
        (is (= param (get-in report [:ignore-audit :suppressed 0 :diagnostic :unknown-origin])))
        (is (= 4 (get-in report [:unknown-summary :diagnostics]))))
      (spit file source)
      (spit (io/file root "baseline.edn") (pr-str (main/run-baseline root ["src"] promoted)))
      (let [opts (assoc promoted :baseline "baseline.edn")
            [status report] (run opts)]
        (is (= 0 status))
        (is (= 5 (get-in report [:baseline :known-errors])))
        (is (= [param param external macro missing] (causes report)))
        (spit file "\n(str/upper-case (v/other))" :append true)
        (let [[status report] (run opts)]
          (is (= 1 status))
          (is (= [(at "missing-extern" "vendor.lib/other" 10 18 7)]
                 (into [] (keep :unknown-origin) (get-in report [:baseline :new-errors]))))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest unknown-call-origins-use-the-source-name-or-resolved-alias
  (let [client (str "(ns client (:refer-clojure :exclude [missing])"
                    " (:require [provider :as p] [clojure.string :as str]))\n")
        provider "(ns provider)\n(def present 42)\n"
        definition "(defn missing [] \"ok\")\n"
        calls "(str/upper-case (missing))\n(str/upper-case (p/missing))"
        check (fn [client-def provider-def]
                (:diagnostics (check/check-files
                               [(parse/parse-string "client.clj" (str client client-def calls))
                                (parse/parse-string "provider.clj" (str provider provider-def))]
                               {::check/diagnostics-only true})))
        diagnostics (check "" "")]
    (is (= [["TSP210-01" :unresolved-call "missing"]
            ["TSP210-01" :missing-contract "provider/missing"]
            ["TSP2305" nil nil]]
           (mapv (fn [{:keys [code unknown-origin]}] [code (:reason unknown-origin) (:symbol unknown-origin)]) diagnostics)))
    (is (empty? (check definition definition)))))

(deftest unknown-external-var-reads-explain-downstream-checks
  (let [header "(ns example (:require [library.core :as lib :refer [amount]]))\n"
        source (str header
                    "(defn read-number [] (let [n lib/amount] (inc n) (inc n)) (inc amount))\n"
                    "(defn pipeline [] (comp inc lib/adjust) (partial lib/adjust 1))\n"
                    "(defn unknown-local [] (inc missing))")
        library (parse/parse-string "library.clj" (str "(ns library.core)\n(def amount 42)\n"
                                                       "(defn adjust {:t/sig '[int? :-> int?]} [x] (inc x))"))
        check (fn [text providers]
                (:diagnostics (check/check-files (into [(parse/parse-string "example.clj" text)] providers)
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source [])
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 6 "TSP210-01") (map :code diagnostics)))
    (is (= [:missing-extern-var :missing-extern-var :missing-extern-var :missing-extern-var :missing-extern-var :unresolved-value]
           (mapv :reason sites)))
    (is (= ["library.core/amount" "library.core/amount" "library.core/amount"
            "library.core/adjust" "library.core/adjust" "missing"] (mapv :symbol sites)))
    (is (= (first sites) (second sites)))
    (is (= 2 (get-in sites [0 :pos :row])))
    (is (= [(last diagnostics)] (check source [library])))
    (let [diagnostics (check (str header "(inc lib/missing)") [library])]
      (is (= ["TSP210-01" "TSP2305"] (mapv :code diagnostics)))
      (is (every? (comp nil? :unknown-origin) diagnostics)))))

(deftest java-results-explain-downstream-unknowns
  (let [source (str/join "\n" ["(ns example (:import [missing.jvm Tools]))"
                               "(defn receiver [x] (let [n (.length x)] (inc n) (dec n)))"
                               "(defn ambiguous [a b] (inc (Math/min a b)))"
                               "(defn field [x] (inc (.-value x)))"
                               "(defn chain [x] (inc (.. x getName length)))"
                               "(defn call [] (inc (Tools/capacity)))"
                               "(defn constructor [] (inc (Tools.)))"
                               "(defn static-field [] (inc Tools/COUNT))"
                               "(defn joined [p x y] (inc (.length (if p x y))))"])
        typed (-> source
                  (str/replace " (:import [missing.jvm Tools])" "")
                  (str/replace "receiver [x]" "receiver [^String x]")
                  (str/replace "ambiguous [a b]" "ambiguous [^long a ^long b]")
                  (str/replace "field [x] (inc (.-value x))" "field [^java.awt.Point x] (inc (.-x x))")
                  (str/replace "chain [x]" "chain [^Class x]")
                  (str/replace "(Tools/capacity)" "(Math/abs 7)")
                  (str/replace "(Tools.)" "(Long. 7)")
                  (str/replace "Tools/COUNT" "Integer/MAX_VALUE")
                  (str/replace "[p x y] (inc (.length (if p x y)))"
                               "[p ^String x ^String y] (inc (.length ^String (if p x y)))"))
        run (fn [text] (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                      {::check/diagnostics-only true})))
        diagnostics (run source)
        sites (into [] (keep :unknown-origin) diagnostics)]
    (is (= {"TSP210-01" 9 "TSP7020" 3} (frequencies (map :code diagnostics))))
    (is (= [[:untyped-parameter "x" 2 17]
            [:untyped-parameter "x" 2 17]
            [:ambiguous-java-return "java.lang.Math.min" 3 29]
            [:untyped-parameter "x" 4 14]
            [:untyped-parameter "x" 5 14]
            [:unresolved-java "missing.jvm.Tools" 6 21]
            [:unresolved-java "missing.jvm.Tools" 7 28]
            [:unresolved-java "missing.jvm.Tools" 8 28]
            [:unknown-java-receiver ".length" 9 28]]
           (mapv (fn [{:keys [reason symbol pos]}] [reason symbol (:row pos) (:col pos)]) sites)))
    (is (str/includes? (main/format-diagnostic (nth diagnostics 3))
                       "candidate overloads of java.lang.Math.min give different return types"))
    (is (empty? (run typed)))))

(deftest method-bodies-trace-unknown-input-bindings
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(defprotocol Measure (measure [this x]))\n"
                    "(deftype MeasureType [] Measure (measure [_ x] (inc x) (dec x)))\n"
                    "(defn measure-fn []\n"
                    "  (reify java.util.function.Function\n"
                    "    (apply [_ x] (inc x) (dec x))))")
        typed (-> source
                  (str/replace "(deftype"
                               "(s/fdef measure :args (s/cat :this any? :x int?) :ret int?)\n(deftype")
                  (str/replace "(apply [_ x] (inc x) (dec x))"
                               "(apply [_ x] (if (int? x) (dec x) 0))"))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (into [] (keep :unknown-origin) diagnostics)]
    (is (= ["TSP430-03" "TSP210-01" "TSP210-01" "TSP210-01" "TSP210-01"] (mapv :code diagnostics)))
    (is (= [:untyped-parameter :untyped-parameter :java-object-parameter :java-object-parameter]
           (mapv :reason sites)))
    (is (= (repeat 4 "x") (map :symbol sites)))
    (is (= [3 3 6 6] (mapv #(get-in % [:pos :row]) sites)))
    (is (= (nth sites 0) (nth sites 1)))
    (is (= (nth sites 2) (nth sites 3)))
    (is (empty? (check typed)))))

(deftest implementation-returns-trace-unknown-instance-fields
  (let [source (str "(ns example)\n"
                    "(definterface TextSource (^String readText []) (^String copyText []) (^long size []))\n"
                    "(deftype TypeSource [^String text ^long n] TextSource\n"
                    "  (readText [_] text)\n"
                    "  (copyText [_] (let [value text] value))\n"
                    "  (size [_] n))\n"
                    "(defrecord RecordSource [text] TextSource\n"
                    "  (readText [_] text)\n"
                    "  (copyText [_] (if (string? text) text \"\"))\n"
                    "  (size [_] 0))")
        typed (-> source
                  (str/replace "(readText [_] text)" "(readText [_] (if (string? text) text \"\"))")
                  (str/replace "(let [value text] value)"
                               "(let [value text] (if (string? value) value \"\"))"))
        check (fn [text]
                (check/check-files [(parse/parse-string "example.clj" text)]
                                   {::check/diagnostics-only true :strict-nil true}))
        diagnostics (:diagnostics (check source))
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 3 "TSP210-01") (map :code diagnostics)))
    (is (= (repeat 3 :unknown-instance-field) (map :reason sites)))
    (is (= (repeat 3 "text") (map :symbol sites)))
    (is (= [3 3 7] (mapv #(get-in % [:pos :row]) sites)))
    (is (= (first sites) (second sites)))
    (is (empty? (:diagnostics (check typed))))))

(deftest core-functions-without-value-signatures-have-a-located-origin
  (let [source (str "(ns example)\n"
                    "(defn aliased [] (let [f sequence] (partial f identity)))\n"
                    "(defn composed [] (comp count clojure.core/iteration))\n"
                    "(defn spread [] (partial tree-seq odd?))\n"
                    "(defn opaque [f] (partial f 1))\n"
                    "(defn unresolved [] (partial missing 1))")
        typed (str "(ns example)\n"
                   "(defn render {:t/sig '[int? :-> string?]} [x] (str x))\n"
                   "(defn combine {:t/sig '[int? int? :-> int?]} [x y] (+ x y))\n"
                   "(defn aliased [] (let [f combine] (partial f 1)))\n"
                   "(defn composed [] (comp count render))\n"
                   "(defn ordered [] (comp count clojure.core/sort))\n"
                   "(defn spread [] (partial apply =))\n"
                   "(defn opaque {:t/sig '[[int? :-> int?] :-> any?]} [f] (partial f 1))\n"
                   "(defn woven [] (let [f interleave] (partial f [1 2])))\n"
                   "(defn cycled [] (comp first clojure.core/cycle))\n"
                   "(defn direct [^long x] (mapv inc [x]))")
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= (concat (repeat 3 :missing-core-function-signature) [:untyped-parameter :unresolved-value]) (map :reason sites)))
    (is (= ["clojure.core/sequence" "clojure.core/iteration" "clojure.core/tree-seq" "f" "missing"] (mapv :symbol sites)))
    (is (= [2 3 4 5 6] (mapv #(get-in % [:pos :row]) sites)))
    (is (str/includes? (main/format-diagnostic (first diagnostics))
                       "the checker lacks a signature for clojure.core/sequence as a function value"))
    (is (empty? (check typed)))))

(deftest partial-results-retain-a-shared-unknown-origin
  (let [header "(ns example)\n(defn combine {:t/sig '[int? int? :-> int?]} [x y] (+ x y))\n"
        source (str "(defn invoke [x] (odd? ((partial combine x) 1)))\n"
                    "(defn shared [x] (odd? ((partial combine x x))))\n"
                    "(defn different [x y] (odd? ((partial combine x y))))\n"
                    "(defn chain [] (comp count (partial sequence identity)))\n"
                    "(defn bound [f] (comp count (partial f 1)))")
        typed (str "(defn render {:t/sig '[int? :-> string?]} [x] (str x))\n"
                   (-> source
                       (str/replace "[x]" "[^long x]")
                       (str/replace "[x y]" "[^long x ^long y]")
                       (str/replace "(partial sequence identity)" "(partial render 1)")
                       (str/replace "bound [f]" "bound {:t/sig '[[int? :-> string?] :-> any?]} [f]")))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" (str header text))]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        by-row (group-by #(get-in % [:pos :row]) diagnostics)
        origins (fn [row] (mapv :unknown-origin (by-row row)))
        symbols (fn [row] (mapv :symbol (origins row)))]
    (is (= (repeat 12 "TSP210-01") (map :code diagnostics)))
    (is (= ["x" "x"] (symbols 3)))
    (is (apply = (origins 3)))
    (is (= ["x" "x" "x"] (symbols 4)))
    (is (apply = (origins 4)))
    (is (= [nil "x" "y"] (symbols 5)))
    (is (= ["clojure.core/sequence" "clojure.core/sequence"] (symbols 6)))
    (is (apply = (origins 6)))
    (is (= ["f" "f"] (symbols 7)))
    (is (apply = (origins 7)))
    (is (empty? (check "(defn chain [] (comp count (partial keep identity)))")))
    (is (empty? (check typed)))))

(deftest unknown-source-var-values-and-calls-point-to-their-declarations
  (let [provider (str "(ns provider (:require [clojure.spec.alpha :as s]))\n"
                      "(def opaque (var-get #'identity))\n"
                      "(def hierarchy (make-hierarchy))\n"
                      "(defmulti route identity :hierarchy #'hierarchy)\n"
                      "(defmethod route :default [x] x)")
        client (str "(ns client (:require [provider :as p]))\n"
                    "(defn memoized [] (partial p/opaque 1))\n"
                    "(defn dispatch [] (partial p/route :start))\n"
                    "(defn again [] (partial p/route :stop))\n"
                    "(defn direct [] (name (p/route :start)))\n"
                    "(defn direct-opaque [] (inc (p/opaque 1)))")
        typed (-> provider
                  (str/replace "(def opaque (var-get #'identity))"
                               "(defn opaque {:t/sig '[int? :-> int?]} [x] x)")
                  (str/replace "(defmethod"
                               "(s/fdef route :args (s/cat :x keyword?) :ret keyword?)\n(defmethod"))
        check (fn [client-text provider-text]
                (:diagnostics (check/check-files [(parse/parse-string "client.clj" client-text)
                                                  (parse/parse-string "provider.clj" provider-text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check client provider)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= [:missing-source-var-type :missing-multimethod-signature :missing-multimethod-signature
            :missing-multimethod-signature :missing-source-var-type]
           (mapv :reason sites)))
    (is (= ["provider/opaque" "provider/route" "provider/route" "provider/route" "provider/opaque"]
           (mapv :symbol sites)))
    (is (= (repeat 5 "provider.clj") (map :file sites)))
    (is (= [2 4 4 4 2] (mapv #(get-in % [:pos :row]) sites)))
    (is (apply = (subvec sites 1 4)))
    (is (= (first sites) (peek sites)))
    (is (empty? (check client typed)))
    (let [unknown (check (str "(ns client (:require [provider :as p]))\n"
                              "(defn unknown [] (partial p/missing 1))") provider)]
      (is (= ["TSP210-01" "TSP2305"] (mapv :code unknown)))
      (is (every? (comp nil? :unknown-origin) unknown)))))

(deftest unknown-protocol-results-locate-missing-return-contracts
  (let [provider (str "(ns api (:require [clojure.spec.alpha :as s]))\n"
                      "(defprotocol Store\n"
                      "  (amount [this] [this item])\n"
                      "  (fee [this]))\n"
                      "(s/fdef amount :args (s/cat :this any?) :ret int?)\n"
                      "(defn store []\n"
                      "  (reify Store\n"
                      "    (amount [_] 4)\n"
                      "    (amount [_ _] 9)\n"
                      "    (fee [_] 7)))")
        typed (str (str/replace provider "(s/cat :this any?)" "(s/cat :this any? :item (s/? keyword?))")
                   "\n(s/fdef fee :args (s/cat :this any?) :ret int?)")
        client (str "(ns client (:require [api :as a]))\n"
                    "(defn complete [] (odd? (a/amount (a/store))))\n"
                    "(defn takes-item []\n"
                    "  (let [v (a/amount (a/store) :product)]\n"
                    "    (odd? v)\n"
                    "    (even? v)))\n"
                    "(defn extra-fee [] (odd? (a/fee (a/store))))")
        diagnose (fn [source]
                   (:diagnostics (check/check-files [(parse/parse-string "client.clj" client)
                                                     (parse/parse-string "api.clj" source)]
                                                    {::check/diagnostics-only true :strict-nil true})))
        diagnostics (diagnose provider)
        sites (mapv :unknown-origin (filter #(= "TSP210-01" (:code %)) diagnostics))]
    (is (= {"TSP430-03" 2 "TSP210-01" 3} (frequencies (map :code diagnostics))))
    (is (= (repeat 3 :missing-protocol-return-contract) (map :reason sites)))
    (is (= ["api/amount" "api/amount" "api/fee"] (mapv :symbol sites)))
    (is (= [["api.clj" 3 4] ["api.clj" 3 4] ["api.clj" 4 4]]
           (mapv #(vector (:file %) (get-in % [:pos :row]) (get-in % [:pos :col])) sites)))
    (is (empty? (diagnose typed)))))

(deftest inferred-returns-retain-parameter-origins-across-namespaces
  (let [library (parse/parse-string "library.clj" "(ns library)
(defn returned [item] item)
(defn mapped [items] (mapv identity items))
(defn produced [callback] (callback))
(defn enclosed [item] {:value item})
(defn rest-item [& xs] (first xs))
(defn competing [p left right] (if p (first left) (first right)))
(defn typed {:t/sig '[int? :-> int?]} [n] n)
(defn open-field [{:keys [amount]}] (identity amount))")
        client (parse/parse-string "client.clj" "(ns client (:require [library :as lib]))
(defn through [input] (inc (lib/returned input)))
(inc (first (lib/mapped [5])))
(inc (lib/produced (constantly 5)))
(defn boxed [x] (inc (:value (lib/enclosed x))))
(inc (lib/rest-item 5))
(inc (lib/competing true [3] [5]))
(inc (lib/typed 5))
(subs (lib/typed 5) 1)
(inc (lib/open-field {:amount 5}))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [library client] {::check/diagnostics-only true :strict-nil strict-nil})))
            origins (mapv :unknown-origin issues)]
        (is (= [[2 "TSP210-01"] [3 "TSP210-01"] [4 "TSP210-01"] [5 "TSP210-01"] [6 "TSP210-01"]
                [7 "TSP210-01"] [9 "TSP2345"] [10 "TSP210-01"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [[:untyped-parameter "input" [2 16]] [:untyped-parameter "items" [3 15]]
                [:untyped-parameter "callback" [4 17]] [:untyped-parameter "x" [5 14]]
                [:untyped-rest-element "xs" [6 20]] [:unresolved-inferred-return "library/competing" [7 17]]
                [nil nil nil]
                [:untyped-destructured-field "amount" [9 27]]]
               (mapv (juxt :reason :symbol #(get-in % [:range :start])) origins)))
        (is (= ["client.clj" "library.clj" "library.clj" "client.clj" "library.clj" "library.clj" "library.clj"]
               (keep :file origins)))))))

(deftest untyped-dynamic-var-reads-point-to-the-declaration-through-functions
  (let [provider (str "(ns api)\n"
                      "(def ^:private ^:dynamic *limit* nil)\n"
                      "(def ^:private ^:dynamic *offset* nil)\n"
                      "(defn limit [] *limit*)\n"
                      "(defn offset [] *offset*)")
        typed (str/replace provider "^:dynamic *" "^:dynamic ^Long *")
        client (str "(ns client (:require [api :as a]))\n"
                    "(defn limits []\n"
                    "  (when-some [n (a/limit)]\n"
                    "    (odd? n)\n"
                    "    (even? n)))\n"
                    "(defn offsets []\n"
                    "  (when-some [n (a/offset)] (odd? n)))\n"
                    "(defn choice [flag]\n"
                    "  (when-some [n (if flag (a/limit) (a/offset))] (odd? n)))")
        diagnose (fn [source]
                   (:diagnostics (check/check-files [(parse/parse-string "client.clj" client)
                                                     (parse/parse-string "api.clj" source)]
                                                    {::check/diagnostics-only true :strict-nil true})))
        diagnostics (diagnose provider)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 4 "TSP210-01") (map :code diagnostics)))
    (is (= [:untyped-dynamic-var :untyped-dynamic-var :untyped-dynamic-var nil] (mapv :reason sites)))
    (is (= ["api/*limit*" "api/*limit*" "api/*offset*" nil] (mapv :symbol sites)))
    (is (= [["api.clj" 2 1] ["api.clj" 2 1] ["api.clj" 3 1] [nil nil nil]]
           (mapv #(vector (:file %) (get-in % [:pos :row]) (get-in % [:pos :col])) sites)))
    (is (empty? (diagnose typed)))))

(deftest dynamic-var-objects-and-calls-can-locate-untyped-declarations
  (let [source (str "(ns example)\n"
                    "(def ^:dynamic *limit* nil)\n"
                    "(def ^:dynamic *offset* nil)\n"
                    "(def ^:dynamic ^Long *typed* 1)\n"
                    "(defn both []\n"
                    "  (odd? (var-get #'*limit*))\n"
                    "  (even? @#'*limit*))\n"
                    "(defn other [] (odd? (deref #'*offset*)))\n"
                    "(defn choice [flag] (odd? (var-get (if flag #'*limit* #'*offset*))))\n"
                    "(defn hinted [] (odd? (var-get #'*typed*)))\n"
                    "(def ^:dynamic *transform* identity)\n"
                    "(defn invoke [] (odd? (*transform* 2)))")
        typed (-> source
                  (str/replace "(def ^:dynamic *transform* identity)" "(defn *transform* [^long n] n)")
                  (str/replace "^:dynamic " "")
                  (str/replace " nil)" " 1)"))
        diagnose (fn [program]
                   (:diagnostics (check/check-files [(parse/parse-string "example.clj" program)]
                                                    {::check/diagnostics-only true :strict-nil true})))
        diagnostics (diagnose source)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 6 "TSP210-01") (map :code diagnostics)))
    (is (= [:untyped-dynamic-var :untyped-dynamic-var :untyped-dynamic-var nil nil :untyped-dynamic-var]
           (mapv :reason sites)))
    (is (= ["example/*limit*" "example/*limit*" "example/*offset*" nil nil "example/*transform*"]
           (mapv :symbol sites)))
    (is (= [2 2 3 nil nil 11] (mapv #(get-in % [:pos :row]) sites)))
    (is (empty? (diagnose typed)))))

(deftest downstream-unknowns-point-to-possibly-unbound-var-reads
  (let [source (str "(ns example)\n(declare amount fetch)\n"
                    "(defn use-value [] (let [x amount] (inc x) (dec x)))\n"
                    "(defn use-call [] (inc (fetch)))")
        typed (str/replace source "(declare amount fetch)" "(def amount 42)\n(defn fetch [] 17)")
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (into [] (keep :unknown-origin) diagnostics)]
    (is (= {"TSP721-01" 2 "TSP210-01" 3} (frequencies (map :code diagnostics))))
    (is (= (repeat 3 :possibly-unbound-var) (map :reason sites)))
    (is (= ["example/amount" "example/amount" "example/fetch"] (mapv :symbol sites)))
    (is (= (first sites) (second sites)))
    (is (= (set (map :pos sites))
           (into #{} (comp (filter #(= "TSP721-01" (:code %))) (map :pos)) diagnostics)))
    (is (empty? (check typed)))))

(deftest var-get-and-deref-retain-a-single-unknown-source
  (let [source (str "(ns example)\n"
                    "(declare late)\n"
                    "(def opaque (var-get #'identity))\n"
                    "(def other (var-get #'identity))\n"
                    "(defn via-get [] (inc (var-get #'late)))\n"
                    "(defn via-deref [] (inc @#'late))\n"
                    "(defn via-function [] (partial (var-get #'opaque) 1))\n"
                    "(defn ambiguous [p] (partial (var-get (if p #'opaque #'other)) 1))")
        typed (-> source
                  (str/replace "(declare late)" "(def late 41)")
                  (str/replace "(def opaque (var-get #'identity))" "(defn opaque {:t/sig '[int? :-> int?]} [x] x)")
                  (str/replace "(def other (var-get #'identity))" "(defn other {:t/sig '[int? :-> int?]} [x] x)"))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (mapv :unknown-origin (filter #(= "TSP210-01" (:code %)) diagnostics))]
    (is (= {"TSP210-01" 4 "TSP721-01" 2} (frequencies (map :code diagnostics))))
    (is (= [:possibly-unbound-var :possibly-unbound-var :missing-source-var-type nil]
           (mapv :reason sites)))
    (is (= ["example/late" "example/late" "example/opaque" nil] (mapv :symbol sites)))
    (is (= [5 6 3 nil] (mapv #(get-in % [:pos :row]) sites)))
    (is (= (mapv :pos (take 2 sites))
           (into [] (comp (filter #(= "TSP721-01" (:code %))) (map :pos)) diagnostics)))
    (is (empty? (check typed)))))

(deftest callers-locate-an-unresolved-arity-without-selecting-a-branch
  (let [provider (parse/parse-string "provider.clj" "(ns provider)
(defn choose
  ([p x y] (if p (first x) (first y)))
  ([p x] (if p 1 (identity x)))
  ([] 1))
(defn other [p x y] (if p (first x) (first y)))")
        client (parse/parse-string "client.clj" "(ns client (:require [provider :as p]))
(inc (p/choose true [1] [2]))
(dec (p/choose false [1] [2]))
(inc (p/choose false 1))
(inc (p/choose))
(subs (p/choose) 1)
(defn local [p x y] (inc (if p x y)))
(defn both [b] (inc (if b (p/choose true [1] [2]) (p/other true [1] [2]))))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [provider client]
                                                          {::check/diagnostics-only true :strict-nil strict-nil})))
            origins (mapv :unknown-origin issues)]
        (is (= [[2 "TSP210-01"] [3 "TSP210-01"] [4 "TSP210-01"] [6 "TSP2345"]
                [7 "TSP210-01"] [8 "TSP210-01"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues)) (pr-str issues))
        (is (= {:reason :unresolved-inferred-return :symbol "provider/choose" :file "provider.clj"
                :range {:start [3 4] :end [3 11]}}
               (first origins) (second origins)))
        (is (= [:untyped-parameter "x" [4 7]]
               ((juxt :reason :symbol #(get-in % [:range :start])) (origins 2))))
        (is (= [nil {:reason :unknown} {:reason :unknown}] (subvec origins 3)))))))

(deftest recursive-return-gaps-identify-the-called-arity
  (let [stage (parse/parse-string "stage.clj" "(ns stage)
(defn items
  ([xs] (items xs 1))
  ([xs n] (items xs)))
(defn self [x] (self x))
(defn cap {:t/sig '[any? :-> t/unknown]} [x] x)
(defn other [x] (first x))
(defn known [x] [x])")
        client (parse/parse-string "client.clj" "(ns client (:require [stage :as s]))
(inc (s/items nil))
(comp doall s/self)
(comp doall s/cap)
(comp doall s/other)
((comp doall s/other) [[1]])
(defn caller [xs] ((comp doall s/other) xs))
(comp doall s/known)")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [stage client] {::check/diagnostics-only true
                                                                           :strict-nil strict-nil})))]
        (is (= (repeat 4 "TSP210-01") (map :code issues)) (pr-str issues))
        ;; The direct first projection checks the composed input on invocation.
        (is (= [2 3 4 7] (mapv #(get-in % [:range :start 0]) issues)))
        (is (= [[:recursive-return "stage/items" [4 4]]
                [:recursive-return "stage/self" [5 12]]
                [:unknown-return-contract "stage/cap" [6 19]]
                [:untyped-parameter "x" [7 14]]]
               (mapv (comp (juxt :reason :symbol #(get-in % [:range :start])) :unknown-origin) issues)))
        (is (every? #(= "stage.clj" (get-in % [:unknown-origin :file])) issues))))))

(deftest composed-results-retain-the-outermost-opaque-call-origin
  (let [file (parse/parse-string "composed_origins.clj" "(ns composed-origins (:require [external.state :as ext]))
(defn from-parameter [emit]
  (inc (first (into [] (mapcat (comp emit vec)) [[1]]))))
(defn direct []
  (inc ((comp ext/emit vec) [1])))
(defn inner-unknown [emit]
  (inc ((comp vec emit) [1])))
(defn ambiguous [emit f p]
  (inc ((comp (if p emit f) vec) [1])))
(defn typed []
  (inc ((comp count vec) [1])))
(defn wrong []
  (subs ((comp count vec) [1]) 0))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))
            origin (fn [d] (select-keys (:unknown-origin d) [:reason :symbol]))]
        (is (= (concat (for [row [3 5 7 9], _ (range 2)] [row "TSP210-01"]) [[13 "TSP2345"]])
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [{:reason :untyped-parameter :symbol "emit"} {:reason :untyped-parameter :symbol "emit"}
                {:reason :missing-extern-var :symbol "external.state/emit"}
                {:reason :missing-extern-var :symbol "external.state/emit"}
                {:reason :unknown} {:reason :untyped-parameter :symbol "emit"}
                {:reason :unknown} {:reason :unknown} {}]
               (mapv origin issues)))
        (is (every? (fn [[a b]] (= (:unknown-origin a) (:unknown-origin b)))
                    (partition 2 (take 4 issues))))))))

(deftest higher-order-checks-explain-opaque-functions-and-composition-inputs
  (let [source (str/join "\n" ["(ns example)"
                               "(defn one {:t/sig '[int? :-> int?]} [x] (inc x))"
                               "(defn missing [f] (comp one f) (partial f 7))"
                               "(defn compose-output [x] (comp one (fn [_] x)))"
                               "(defn ambiguous [f g p] (comp one (if p f g)))"
                               "(defn bad [] (partial \"wrong\" 1))"])
        typed (-> source
                  (str/replace "missing [f]" "missing {:t/sig '[[int? :-> int?] :-> t/unknown]} [f]")
                  (str/replace "compose-output [x]" "compose-output [^long x]")
                  (str/replace "ambiguous [f g p]"
                               "ambiguous {:t/sig '[[int? :-> int?] [int? :-> int?] boolean? :-> t/unknown]} [f g p]"))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)]
    (is (= ["TSP210-01" "TSP210-01" "TSP210-01" "TSP210-01" "TSP2345"] (mapv :code diagnostics)))
    (is (= [["f" 3] ["f" 3] ["x" 4] nil nil]
           (mapv (fn [{:keys [unknown-origin]}]
                   (when unknown-origin [(:symbol unknown-origin) (get-in unknown-origin [:pos :row])]))
                 diagnostics)))
    (is (= [(last diagnostics)] (check typed)))
    (is (empty? (check (str/replace typed "\"wrong\"" "one"))))))

(deftest opaque-callback-results-retain-a-unique-unknown-origin
  (let [file (parse/parse-string "callback_origins.clj" "(ns callback-origins (:require [external.state :as ext]))
(defn mapped [f]
  (inc (first (map f [1]))))
(defn vector-mapped []
  (inc (first (mapv (ext/callback) [1]))))
(defn via-juxt [f]
  (inc (first ((juxt f identity) 1))))
(defn ambiguous [f g p]
  (inc (first (map (if p f g) [1]))))
(defn typed {:t/sig '[[int? :-> int?] :-> int?]} [f]
  (inc (first (mapv f [1]))))
(defn wrong {:t/sig '[[int? :-> string?] :-> any?]} [f]
  (inc (first (mapv f [1]))))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))]
        (is (= [[3 "TSP210-01"] [5 "TSP210-01"] [7 "TSP210-01"] [9 "TSP210-01"] [13 "TSP2345"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [[:untyped-parameter "f" [2 15]] [:missing-extern "external.state/callback" [5 22]]
                [:untyped-parameter "f" [6 17]] [:unknown nil nil] [nil nil nil]]
               (mapv (comp (juxt :reason :symbol #(get-in % [:range :start])) :unknown-origin) issues)))))))

(deftest opaque-transducer-warnings-retain-the-construction-origin
  (let [file (parse/parse-string "xf_origins.clj" "(ns xf-origins (:require [external.state :as ext]))
(defn local [xf]
  (into [] xf [1])
  (sequence xf [2]))
(defn external []
  (eduction (ext/transformer) [3]))
(defn ambiguous [p xf other]
  (into [] (if p xf other) [1]))
(defn typed [] (into [] (map inc) [1]))
(defn wrong [] (into [] (map inc) [\"bad\"]))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))]
        (is (= [[3 "TSP210-01"] [4 "TSP210-01"] [6 "TSP210-01"] [8 "TSP210-01"] [10 "TSP2345"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= (repeat 4 ["unsupported-function"]) (map :reasons (take 4 issues))))
        (is (= [[:untyped-parameter "xf" [2 14]] [:untyped-parameter "xf" [2 14]]
                [:missing-extern "external.state/transformer" [6 14]] [nil nil nil] [nil nil nil]]
               (mapv (comp (juxt :reason :symbol #(get-in % [:range :start])) :unknown-origin) issues)))))))

(deftest reader-function-parameters-point-to-the-literal
  (let [file (parse/parse-string "readers.clj" "(ns readers
  (:require [clojure.string :as str]))
(defn escaped []
  (let [f #(vector (inc %) (inc %1) (str/trim %2) (first (map inc %&)))] f))
(defn typed []
  (mapv #(+ % %1) [1 2]))
(defn wrong []
  (mapv #(+ % %1) [\"bad\"]))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))]
        (is (= [[[4 25] "TSP210-01"] [[4 33] "TSP210-01"] [[4 47] "TSP210-01"]
                [[4 63] "TSP210-01"] [[8 13] "TSP2345"] [[8 15] "TSP2345"]]
               (mapv (juxt #(get-in % [:range :start]) :code) issues))
            (pr-str issues))
        (is (= [[:untyped-parameter "%1"] [:untyped-parameter "%1"]
                [:untyped-parameter "%2"] [:untyped-rest-element "%&"]]
               (mapv (comp (juxt :reason :symbol) :unknown-origin) (take 4 issues))))
        (is (every? #(= {:start [4 11] :end [4 13]} (get-in % [:unknown-origin :range]))
                    (take 4 issues)))))))

(deftest absent-spec-bindings-explain-unknown-compatibility
  (let [file (parse/parse-string "sample.clj" "(ns sample (:require [clojure.spec.alpha :as s] [external.data :as ext]))
(s/def ::known int?)
(s/fdef checked :args (s/cat :x ::known) :ret int?)
(defn checked [x] (inc x))
(s/fdef missing :args (s/cat :x ::absent) :ret int?)
(defn missing [x] (inc x))
(s/fdef factory :args (s/cat) :ret ::absent)
(defn factory [] (ext/factory))
(defn bad-consumer [] (inc (factory)))
(s/fdef wrapped :args (s/cat :x ::absent) :ret any?)
(defn wrapped [x] (let [xs [x]] (inc (first xs))))
(defn plain [x] (inc x))
(s/def ::words string?)
(s/fdef wrong :args (s/cat :x ::words) :ret any?)
(defn wrong [x] (inc x))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))]
        (is (= [[6 "TSP210-01"] [6 "TSP210-01"] [9 "TSP210-01"] [11 "TSP210-01"]
                [12 "TSP210-01"] [15 "TSP2345"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [[:missing-spec-definition ":sample/absent" [6 16]]
                [:missing-spec-definition ":sample/absent" [6 16]]
                [:missing-spec-definition ":sample/absent" [7 36]]
                [:missing-spec-definition ":sample/absent" [11 16]]
                [:untyped-parameter "x" [12 14]]
                [nil nil nil]]
               (mapv (comp (juxt :reason :symbol #(get-in % [:range :start])) :unknown-origin) issues)))))))

(deftest missing-return-spec-points-to-the-declaration-across-namespaces
  (let [lib (parse/parse-string "src/library.clj" "(ns library (:require [clojure.spec.alpha :as s]))
(s/def ::known int?)
(s/fdef typed :args (s/cat) :ret ::known)
(defn typed [] 1)
(s/fdef factory :args (s/cat) :ret ::absent)
(defn factory [] 1)
(s/fdef alternate :args (s/cat) :ret ::known {:ret ::other})
(defn alternate [] 1)")
        client (parse/parse-string "src/client.clj" "(ns client (:require [library :as lib]))
(defn checked [] (inc (lib/typed)))
(defn repeated [] (vector (inc (lib/factory)) (inc (lib/factory))))
(defn alternate [] (inc (lib/alternate)))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [lib client] {::check/diagnostics-only true :strict-nil strict-nil})))]
        (is (= [[3 "TSP210-01"] [3 "TSP210-01"] [4 "TSP210-01"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [{:reason :missing-spec-definition :symbol ":library/absent"
                 :file "src/library.clj" :range {:start [5 36] :end [5 44]}}
                {:reason :missing-spec-definition :symbol ":library/absent"
                 :file "src/library.clj" :range {:start [5 36] :end [5 44]}}
                {:reason :missing-spec-definition :symbol ":library/other"
                 :file "src/library.clj" :range {:start [7 52] :end [7 59]}}]
               (mapv :unknown-origin issues)))))))

(deftest unknown-summary-groups-the-same-missing-external-declaration-across-files
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-external-summary-" (make-array java.nio.file.attribute.FileAttribute 0)))
        first-file (io/file root "src/first.clj")
        second-file (io/file root "src/second.clj")
        run (fn [format opts]
              (with-out-str (#'main/check-cli root ["src"] format opts nil)))
        read-report (fn [output] (json/read-str output :key-fn keyword))
        expected [{:symbol "vendor.lib/fetch" :count 3 :locations 2}]]
    (try
      (io/make-parents first-file)
      (spit first-file "(ns first (:require [vendor.lib :as v]))
(defn repeated [] (let [n (v/fetch)] (odd? n) (even? n)))
(defn single-location [] (let [n (v/once)] (odd? n) (even? n)))")
      (spit second-file "(ns second (:require [vendor.lib :as provider]))
(defn elsewhere [] (odd? (provider/fetch)))
(defn unrelated [fetch] (even? fetch))")
      (spit (io/file root "externs.edn") "{vendor.lib/fetch [:-> int?] vendor.lib/once [:-> int?]}")
      (let [summary (:unknown-summary (read-report (run {:json true} {})))
            sarif (read-report (run {:sarif true} {}))
            suppressed (read-report (run {:json true} {:suppress-warnings {'TSP210-01 #{:unknown}}}))
            declared (read-report (run {:json true} {:externs ["externs.edn"]}))]
        (is (= 6 (:diagnostics summary)))
        (is (= expected (:missing-external-declarations summary)))
        (is (= [{:reason "missing-extern" :count 5 :origins 3}
                {:reason "untyped-parameter" :count 1 :origins 1}]
               (:by-reason summary)
               (get-in sarif [:runs 0 :properties :unknown-summary :by-reason])))
        (is (str/includes? (run {} {}) "missing-extern  5 diagnostic(s) from 3 origin(s)."))
        (is (= [{:reason "untyped-parameter" :count 1 :origins 1}]
               (get-in declared [:unknown-summary :by-reason])))
        (is (= [{:file "src/first.clj" :count 2} {:file "src/second.clj" :count 1}]
               (into [] (comp (filter #(= "vendor.lib/fetch" (:symbol %)))
                              (map #(select-keys % [:file :count]))) (:origins summary))))
        (is (= expected (get-in sarif [:runs 0 :properties :unknown-summary :missing-external-declarations])))
        (is (str/includes? (run {} {}) "vendor.lib/fetch  3 diagnostic(s) at 2 location(s)."))
        (is (nil? (:unknown-summary suppressed)))
        (is (= 1 (get-in declared [:unknown-summary :diagnostics])))
        (is (nil? (get-in declared [:unknown-summary :missing-external-declarations]))))
      (finally (doseq [item (reverse (file-seq root))] (.delete item))))))

(deftest unknown-summary-groups-skipped-macros-across-files
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-macro-summary-" (make-array java.nio.file.attribute.FileAttribute 0)))
        labels (io/file root "src/labels.clj")
        run (fn [format opts]
              (with-out-str (#'main/check-cli root ["src"] format opts nil)))
        read-report (fn [output] (json/read-str output :key-fn keyword))
        expected [{:symbol "labels/label" :count 3 :locations 2}]]
    (try
      (io/make-parents labels)
      (spit labels "(ns labels)
(defmacro label [text] `(str ~text))
(defmacro once [text] `(str ~text))")
      (spit (io/file root "src/first.clj") "(ns first (:require [labels :as l]))
(defn repeated [] (let [text (l/label \"hello\")] (subs text 0) (subs text 1)))
(defn one-site [] (let [text (l/once \"hello\")] (subs text 0) (subs text 1)))")
      (spit (io/file root "src/second.clj") "(ns second (:require [labels :as translation]))
(defn elsewhere [] (subs (translation/label \"world\") 0))
(defn unrelated [label] (subs label 0))")
      (let [summary (:unknown-summary (read-report (run {:json true} {})))
            sarif (read-report (run {:sarif true} {}))
            suppressed (read-report (run {:json true} {:suppress-warnings {'TSP210-01 #{:unknown}}}))
            contract {:shape :expression-args :sig '[string? :-> string?]}
            declared (read-report (run {:json true} {:macro-contracts {'labels/label contract 'labels/once contract}}))]
        (is (= 6 (:diagnostics summary)))
        (is (= expected (:skipped-macros summary)))
        (is (= expected (get-in sarif [:runs 0 :properties :unknown-summary :skipped-macros])))
        (is (str/includes? (run {} {}) "labels/label  3 diagnostic(s) at 2 location(s)."))
        (is (nil? (:unknown-summary suppressed)))
        (is (= 1 (get-in declared [:unknown-summary :diagnostics])))
        (is (nil? (get-in declared [:unknown-summary :skipped-macros]))))
      (finally (doseq [item (reverse (file-seq root))] (.delete item))))))

(deftest map-rewrite-callbacks-explain-missing-key-and-value-types
  (let [source "(ns dictionaries
  (:require [clojure.spec.alpha :as s]
            [external.source :as ext]))
(defn untyped [m] (update-keys m name) (update-vals m inc))
(defn opaque-map {:t/sig '[map? :-> map?]} [m]
  (update-keys m name) (update-vals m inc))
(defn extern [] (update-keys (ext/rows) name))
(defn competing [p] (update-keys (if p (ext/rows) (ext/others)) name))
(defn typed {:t/sig '[(s/map-of keyword? int?) :-> map?]} [m]
  (update-keys m name) (update-vals m inc))
(defn wrong {:t/sig '[(s/map-of int? string?) :-> map?]} [m]
  (update-keys m name) (update-vals m inc))"
        file (parse/parse-string "dictionaries.clj" source)]
    (doseq [strict-nil [false true]]
      (let [result (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})
            issues (mapv main/diag->json (:diagnostics result))]
        (is (= [[4 "TSP210-01"] [4 "TSP210-01"] [6 "TSP210-01"] [6 "TSP210-01"]
                [7 "TSP210-01"] [8 "TSP210-01"] [12 "TSP2345"] [12 "TSP2345"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [[:untyped-parameter "m" 4] [:untyped-parameter "m" 4]
                [:missing-map-key-type "m" 6] [:missing-map-value-type "m" 6]
                [:missing-extern "external.source/rows" 7] [:unknown nil nil]]
               (mapv (juxt :reason :symbol #(get-in % [:range :start 0]))
                     (keep :unknown-origin issues))))
        (is (= (:unknown-origin (first issues)) (:unknown-origin (second issues))))
        (is (= {:cast 0 :any 0 :ignore 0} (:trust result)))))))

(deftest key-value-reduction-callbacks-explain-unknown-inputs
  (let [source "(ns kv-facts
  (:require [clojure.spec.alpha :as s]
            [external.source :as ext]))
(defn untyped [m]
  (reduce-kv (fn [acc k v] (str acc (name k) (inc v))) \"\" m))
(defn opaque-map {:t/sig '[map? :-> string?]} [m]
  (reduce-kv (fn [acc k v] (str acc (name k) (inc v))) \"\" m))
(defn extern []
  (reduce-kv (fn [acc k v] (str acc (name k) (inc v))) \"\" (ext/rows)))
(defn competing [p]
  (reduce-kv (fn [acc k v] (str acc (name k) (inc v))) \"\" (if p (ext/rows) (ext/others))))
(defn typed {:t/sig '[(s/map-of keyword? int?) :-> string?]} [m]
  (reduce-kv (fn [acc k v] (str acc (name k) (inc v))) \"\" m))
(defn wrong {:t/sig '[(s/map-of int? string?) :-> string?]} [m]
  (reduce-kv (fn [acc k v] (str acc (name k) (inc v))) \"\" m))"
        file (parse/parse-string "kv_facts.clj" source)]
    (doseq [strict-nil [false true]]
      (let [result (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})
            issues (mapv main/diag->json (:diagnostics result))
            origins (mapv :unknown-origin issues)]
        (is (= [[5 "TSP210-01"] [5 "TSP210-01"] [7 "TSP210-01"] [7 "TSP210-01"]
                [9 "TSP210-01"] [9 "TSP210-01"] [11 "TSP210-01"] [11 "TSP210-01"]
                [15 "TSP2345"] [15 "TSP2345"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [:untyped-parameter :untyped-parameter :missing-map-key-type :missing-map-value-type
                :missing-extern :missing-extern :unknown :unknown nil nil]
               (mapv :reason origins)))
        (is (= (origins 0) (origins 1)))
        (is (= (origins 4) (origins 5)))
        (is (= {:cast 0 :any 0 :ignore 0} (:trust result)))))))

(deftest accumulator-warnings-explain-the-failed-proof
  (let [source "(ns accumulator-proof
  (:require [clojure.spec.alpha :as s] [external.source :as ext]))
(s/def ::numbers (s/coll-of int? :kind vector?))
(s/def ::dictionary (s/map-of keyword? int?))
(defn exact {:t/sig '[::numbers :-> number?]} [xs]
  (reduce + 0 xs))
(defn exact-kv {:t/sig '[::dictionary :-> number?]} [m]
  (reduce-kv (fn [acc k v] (+ acc v)) 0 m))
(defn opaque {:t/sig '[::numbers :-> any?]} [xs]
  (reduce (fn [acc x] (ext/next-state acc x)) 0 xs))
(defn grows {:t/sig '[::numbers :-> any?]} [xs]
  (reduce (fn [acc x] {:prev acc :x x}) {} xs))
(defn opaque-kv {:t/sig '[::dictionary :-> any?]} [m]
  (reduce-kv (fn [acc k v] (ext/next-state acc k v)) 0 m))
(defn grows-kv {:t/sig '[::dictionary :-> any?]} [m]
  (reduce-kv (fn [acc k v] {:prev acc :k k :v v}) {} m))
(defn ordered-opaque {:t/sig '[:-> any?]} []
  (reduce (fn [acc x] (ext/next-state acc x)) 0 [1 :step]))"
        file (parse/parse-string "accumulator_proof.clj" source)
        notes (fn [issues] (mapcat :related issues))
        options {::check/diagnostics-only true :strict-nil true}
        ordinary (mapv main/diag->json (:diagnostics (check/check-files [file] options)))
        strict (mapv main/diag->json (:diagnostics (check/check-files [file] (assoc options :strict true))))
        unknown "the reducer's return type could not be established"
        budget "the accumulator type could not be proved stable within the analysis budget"]
    (is (= [10 12 14 16 18] (mapv #(get-in % [:range :start 0]) ordinary)) (pr-str ordinary))
    (is (= (repeat 5 ["TSP210-01" ["accumulator"] "warning"])
           (map (juxt :code :reasons :severity) ordinary)))
    (is (= (mapv #(assoc % :severity "error") ordinary) strict))
    (is (= [unknown budget unknown budget unknown] (mapv :message (notes ordinary))))
    (is (= [[10 24] [12 11] [14 29] [16 14] [18 24]]
           (mapv #(get-in % [:range :start]) (notes ordinary))))
    (is (= (repeat 5 "accumulator_proof.clj") (map :file (notes ordinary))))))

(deftest reduction-results-preserve-a-unique-failure-site
  (let [source "(ns reduction-sites (:require [clojure.spec.alpha :as s] [external.source :as ext]))
(defn total {:t/sig '[(s/coll-of int? :kind vector?) :-> number?]} [xs]
  (inc (reduce (fn [a x] (ext/add a x)) 0 xs)))
(defn kv {:t/sig '[(s/map-of keyword? int?) :-> number?]} [xs]
  (inc (reduce-kv (fn [a _ x] (ext/add a x)) 0 xs)))
(defn mixed [p]
  (inc (reduce (fn [a x] (if p (ext/add a x) (ext/sub a x))) 0 [1 2])))
(defn grow [xs]
  (inc (reduce (fn [acc x] {:prev acc :x x}) {} xs)))
(defn ordered []
  (inc (reduce (fn [a x] (ext/step a x)) 0 [1 :step])))
(defn two [p]
  (inc (reduce (fn [a x] (ext/step a x)) (ext/seed) p)))
(defn foreign [f xs]
  (inc (reduce f 0 xs)))
(defn checked-total {:t/sig '[(s/coll-of int? :kind vector?) :-> number?]} [xs]
  (inc (reduce + 0 xs)))
(defn checked-kv {:t/sig '[(s/map-of keyword? int?) :-> number?]} [xs]
  (inc (reduce-kv (fn [a _ x] (+ a x)) 0 xs)))"
        file (parse/parse-string "reduction_sites.clj" source)]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))
            origins (keep :unknown-origin issues)
            add [:missing-extern "external.source/add"]]
        (is (= (repeat 16 "TSP210-01") (map :code issues)) (pr-str issues))
        (is (= [3 5 7 9 11 13 15]
               (map #(get-in % [:range :start 0]) (filter #(= ["accumulator"] (:reasons %)) issues))))
        (is (= [(conj add [3 27]) (conj add [3 27]) (conj add [5 32]) (conj add [5 32])
                [:unknown nil nil] [:reduction-analysis-budget nil [9 16]]
                [:missing-extern "external.source/step" [11 27]] [:unknown nil nil]
                [:untyped-parameter "f" [14 16]]]
               (map (juxt :reason :symbol #(get-in % [:range :start])) origins)))))))

(deftest mutable-cell-operations-retain-unique-input-origins
  (let [source "(ns cell-origins (:require [external.state :as ext]))
(defn untyped [p]
  (let [counter (volatile! 0) alias (if p counter counter)]
    (vswap! alias inc)
    (inc @alias)))
(defn typed {:t/sig '[(t/volatile int?) :-> int?]} [counter]
  (vswap! counter inc)
  (inc @counter))
(defn wrong {:t/sig '[(t/volatile string?) :-> any?]} [counter]
  (inc @counter))
(defn parameter [cell] (inc @cell))
(defn external [] (inc @(ext/cell)))
(defn competing [p]
  (let [counter (if p (volatile! 0) (volatile! 2))]
    (vswap! counter inc)
    (inc @counter)))"
        file (parse/parse-string "cell_origins.clj" source)]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))
            origins (mapv :unknown-origin issues)]
        (is (= [[4 "TSP210-01"] [5 "TSP210-01"] [10 "TSP2345"] [11 "TSP210-01"]
                [12 "TSP210-01"] [15 "TSP210-01"] [16 "TSP210-01"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [[:untyped-volatile-content nil 3] [:untyped-volatile-content nil 3] [nil nil nil]
                [:untyped-parameter "cell" 11] [:missing-extern "external.state/cell" 12]
                [:unknown nil nil] [:unknown nil nil]]
               (mapv (juxt :reason :symbol #(get-in % [:range :start 0])) origins)))
        (is (= (first origins) (second origins)))))))

(deftest nil-seeded-atoms-locate-unchecked-reads-and-writes
  (let [file (parse/parse-string "atom_origins.clj" "(ns atom-origins (:require [external.state :as ext]))
(defonce shared (atom nil))
(defn aliased [p]
  (let [cell (atom nil) alias (if p cell cell)]
    (inc @alias)
    (swap! alias inc)))
(defn reads-shared [] (inc @shared))
(defn typed {:t/sig '[(t/atom int?) :-> int?]} [cell] (inc @cell))
(defn wrong {:t/sig '[(t/atom string?) :-> any?]} [cell] (inc @cell))
(defn from-parameter [arg] (let [cell (atom arg)] (inc @cell)))
(defn immediate [] (inc @(atom nil)))
(defn competing [p]
  (let [cell (if p (atom nil) (atom nil))] (inc @cell)))
(defn mixed [p]
  (let [cell (if p (atom nil) (atom (ext/seed)))] (inc @cell)))
(defn set-shared [] (reset! shared 3))
(defn typed-write {:t/sig '[(t/atom int?) :-> any?]} [cell] (reset! cell 3))
(defn wrong-write {:t/sig '[(t/atom int?) :-> any?]} [cell] (reset! cell \"bad\"))")]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))
            origins (mapv :unknown-origin issues)]
        (is (= [[5 "TSP210-01"] [6 "TSP210-01"] [7 "TSP210-01"] [9 "TSP2345"] [10 "TSP210-01"]
                [11 "TSP2531"] [13 "TSP210-01"] [15 "TSP210-01"] [16 "TSP210-01"] [18 "TSP2345"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues))
            (pr-str issues))
        (is (= [[:untyped-atom-content [4 14]] [:untyped-atom-content [4 14]] [:untyped-atom-content [2 17]]
                [nil nil] [:untyped-parameter [10 23]] [nil nil] [:unknown nil] [:unknown nil]
                [:untyped-atom-content [2 17]] [nil nil]]
               (mapv (juxt :reason #(get-in % [:range :start])) origins)))
        (is (= ["atom-content"] (:reasons (nth issues 8))))))))

(deftest unknown-map-reads-retain-the-receiver-origin
  (let [header "(ns example (:require [clojure.spec.alpha :as s]))\n"
        body (str/join "\n" ["(defn get-value [m] (inc (get m \"amount\" 0)))"
                             "(defn index-value [m] (inc (get-in m [:amount 0] 0)))"
                             "(defn path-value [m k] (inc (get-in m [k] 0)))"
                             "(defn fallback [m other] (inc (get m \"amount\" other)))"])
        contracts (str/join "\n" ["(s/fdef get-value :args (s/cat :m (s/map-of string? int?)) :ret int?)"
                                  "(s/fdef index-value :args (s/cat :m (s/map-of keyword? (s/coll-of int? :kind vector?))) :ret int?)"
                                  "(s/fdef path-value :args (s/cat :m (s/map-of keyword? int?) :key keyword?) :ret int?)"
                                  "(s/fdef fallback :args (s/cat :m (s/map-of string? int?) :other int?) :ret int?)"])
        check (fn [text]
                (->> (check/check-files [(parse/parse-string "example.clj" text)]
                                        {::check/diagnostics-only true :strict-nil true})
                     :diagnostics
                     (mapv main/diag->json)))
        origin (fn [row col]
                 {:reason :untyped-parameter :symbol "m" :file "example.clj"
                  :range {:start [row col] :end [row (inc col)]}})
        diagnostics (check (str header body))]
    (is (= (repeat 4 "TSP210-01") (map :code diagnostics)))
    (is (= [(origin 2 18) (origin 3 20) (origin 4 19) {:reason :unknown}]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (check (str header body "\n" contracts))))))

(deftest indirectly-called-keywords-retain-a-unique-input-origin
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(s/def ::id int?)\n"
                    "(s/def ::name string?)\n"
                    "(defn pair {:t/sig '[(s/tuple int? string?) :-> int?]} [xs] (count xs))\n"
                    "(defn dictionary {:t/sig '[(s/map-of int? string?) :-> int?]} [m] (count m))\n"
                    "(defn local [m] (let [f :id] (odd? (f m))))\n"
                    "(defn same [m] (let [f :id] (odd? (f m m))))\n"
                    "(defn fallback [m v] (let [f :id] (odd? (f m v))))\n"
                    "(defn composed [m] (pair ((juxt :id :name) m)))\n"
                    "(defn converted [m] (dictionary (into {} (map (juxt :id :name)) [m])))")
        typed (-> source
                  (str/replace #"(local|same|composed|converted) \[m\]"
                               "$1 {:t/sig '[(s/keys :req-un [::id ::name]) :-> any?]} [m]")
                  (str/replace "f m m" "f m 0")
                  (str/replace "fallback [m v]" "fallback {:t/sig '[(s/keys :req-un [::id]) int? :-> any?]} [m v]"))
        diagnose (fn [program]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "example.clj" program)]
                                                          {::check/diagnostics-only true :strict-nil true}))))
        origin (fn [row col]
                 {:reason :untyped-parameter :file "example.clj" :symbol "m"
                  :range {:start [row col] :end [row (inc col)]}})
        diagnostics (diagnose source)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= [(origin 6 14) (origin 7 13) {:reason :unknown} (origin 9 17) (origin 10 18)]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (diagnose typed)))))

(deftest keyword-mapping-locates-an-unknown-input-without-an-earlier-origin
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(s/def ::id int?)\n"
                    "(defn take-ids {:t/sig '[(s/coll-of int?) :-> int?]} [ids] (count ids))\n"
                    "(defn lazy-ids {:t/sig '[(s/coll-of t/unknown) :-> int?]} [rows]\n"
                    "  (let [ids (map :id rows)]\n"
                    "    (take-ids ids)\n"
                    "    (take-ids ids)))\n"
                    "(defn eager-ids {:t/sig '[(s/coll-of t/unknown) :-> int?]} [rows]\n"
                    "  (take-ids (mapv :id rows)))\n"
                    "(defn transduced-ids {:t/sig '[(s/coll-of t/unknown) :-> int?]} [rows]\n"
                    "  (take-ids (into [] (map :id) rows)))\n"
                    "(defn known-origin [m]\n"
                    "  (take-ids (map :id [m])))")
        typed (-> source
                  (str/replace "(s/coll-of t/unknown)" "(s/coll-of (s/keys :req-un [::id]))")
                  (str/replace "known-origin [m]" "known-origin {:t/sig '[(s/keys :req-un [::id]) :-> int?]} [m]"))
        diagnose (fn [program]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "example.clj" program)]
                                                          {::check/diagnostics-only true :strict-nil true}))))
        origin (fn [row col]
                 {:reason :unknown-keyword-receiver :file "example.clj" :symbol ":id"
                  :range {:start [row col] :end [row (+ col 3)]}})
        diagnostics (diagnose source)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= [(origin 5 18) (origin 5 18) (origin 9 19) (origin 11 27)
            {:reason :untyped-parameter :file "example.clj" :symbol "m"
             :range {:start [12 21] :end [12 22]}}]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (diagnose typed)))))

(deftest collection-elements-retain-a-known-unknown-origin
  (let [source (str/join "\n" ["(ns example (:require [clojure.spec.alpha :as s]))"
                               "(defn accept {:t/sig '[(s/coll-of int?) :-> int?]} [items] (count items))"
                               "(defn direct [items] (inc (first items)))"
                               "(defn callback [items] (mapv #(inc %) items))"
                               "(defn container [items] (accept (vec items)))"
                               "(defn ambiguous [items other flag] (accept (vec (if flag items other))))"
                               "(defn fixed [items] (accept [(first items)]))"])
        elements "(s/coll-of int? :kind vector? :min-count 1)"
        typed (-> source
                  (str/replace #"(direct|callback|container|fixed) \[items\]"
                               (fn [[_ name]] (str name " {:t/sig '[" elements " :-> t/unknown]} [items]")))
                  (str/replace "ambiguous [items other flag]"
                               (str "ambiguous {:t/sig '[" elements " " elements " boolean? :-> t/unknown]} [items other flag]")))
        diagnose (fn [text]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                          {::check/diagnostics-only true :strict-nil true}))))
        origin (fn [row col]
                 {:reason :untyped-parameter :file "example.clj" :symbol "items"
                  :range {:start [row col] :end [row (+ col 5)]}})
        diagnostics (diagnose source)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= (repeat 5 ["unknown"]) (map :reasons diagnostics)))
    (is (= [(origin 3 15) (origin 4 17) (origin 5 18) {:reason :unknown} (origin 7 14)]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (diagnose typed)))))

(deftest open-map-reads-identify-the-first-unknown-key
  (let [header "(ns example (:require [clojure.spec.alpha :as s]))\n"
        source (str "(defn amounts {:t/sig '[map? :-> int?]} [m]\n"
                    "  (let [n (:amount m)] (inc n) (dec n)))\n"
                    "(defn from-get {:t/sig '[map? :-> int?]} [m]\n"
                    "  (inc (get m :amount 0)))\n"
                    "(defn from-path {:t/sig '[map? :-> int?]} [m]\n"
                    "  (inc (get-in m [:price :amount] 0)))")
        typed (str "(s/def ::amount int?)\n(s/def ::price (s/keys :req-un [::amount]))\n"
                   (-> source
                       (str/replace "map?" "(s/keys :req-un [::amount])")
                       (str/replace "from-path {:t/sig '[(s/keys :req-un [::amount])"
                                    "from-path {:t/sig '[(s/keys :req-un [::price])")))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" (str header text))]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 7 "TSP210-01") (map :code diagnostics)))
    (is (= (repeat 7 :unknown-map-key) (map :reason sites)))
    (is (= [":amount" ":amount" ":amount" ":amount" ":amount" ":price" ":price"] (mapv :symbol sites)))
    (is (= [3 3 3 5 5 7 7] (mapv #(get-in % [:pos :row]) sites)))
    (is (apply = (take 3 sites)))
    (is (empty? (check typed)))
    (let [diagnostics (check "(defn fallback {:t/sig '[map? t/unknown :-> any?]} [m x] (inc (get m :amount x)))")]
      (is (= ["TSP210-01"] (mapv :code diagnostics)))
      (is (nil? (:unknown-origin (first diagnostics)))))))

(deftest open-map-get-identifies-non-keyword-keys
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(defn amount {:t/sig '[map? :-> any?]} [m]\n"
                    "  (odd? (get m \"amount\" 0)))\n"
                    "(defn numeric {:t/sig '[map? :-> any?]} [m]\n"
                    "  (odd? (get m 42 0)))\n"
                    "(defn fallback {:t/sig '[map? t/unknown :-> any?]} [m x]\n"
                    "  (odd? (get m \"amount\" x)))")
        typed (-> source
                  (str/replace "[map? :->" "[(s/map-of any? int?) :->")
                  (str/replace "[map? t/unknown" "[(s/map-of string? int?) int?"))
        diagnose (fn [program]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "example.clj" program)]
                                                          {::check/diagnostics-only true :strict-nil true}))))
        diagnostics (diagnose source)]
    (is (= (repeat 3 "TSP210-01") (map :code diagnostics)))
    (is (= [{:reason :unknown-map-key :file "example.clj" :symbol "\"amount\""
             :range {:start [3 16] :end [3 24]}}
            {:reason :unknown-map-key :file "example.clj" :symbol "42"
             :range {:start [5 16] :end [5 18]}}
            {:reason :unknown}]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (diagnose typed)))))

(deftest get-locates-unresolved-computed-map-keys
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(def limits {:small 10 :large 20})\n"
                    "(defn row {:t/sig '[keyword? :-> any?]} [role]\n"
                    "  (let [n (get limits role 0)]\n"
                    "    (odd? n)\n"
                    "    (even? n)))\n"
                    "(defn untyped-values {:t/sig '[map? keyword? :-> any?]} [m role]\n"
                    "  (odd? (get m role 0)))\n"
                    "(defn expression {:t/sig '[map? string? :-> any?]} [m name]\n"
                    "  (odd? (get m (keyword name) 0)))\n"
                    "(defn fallback {:t/sig '[keyword? t/unknown :-> any?]} [role default]\n"
                    "  (odd? (get limits role default)))\n"
                    "(defn opaque {:t/sig '[t/unknown keyword? :-> any?]} [m role]\n"
                    "  (odd? (get m role 0)))")
        typed (-> source
                  (str/replace "get limits role" "get limits :small")
                  (str/replace "map? keyword?" "(s/map-of keyword? int?) keyword?")
                  (str/replace "map? string?" "(s/map-of keyword? int?) string?")
                  (str/replace "t/unknown keyword?" "(s/map-of keyword? int?) keyword?")
                  (str/replace "keyword? t/unknown" "keyword? int?"))
        diagnose (fn [program]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "example.clj" program)]
                                                          {::check/diagnostics-only true :strict-nil true}))))
        key-origin (fn [row col]
                     {:reason :unresolved-map-path-key :file "example.clj" :symbol "role"
                      :range {:start [row col] :end [row (+ col 4)]}})
        expression-origin {:reason :unresolved-map-path-key :file "example.clj"
                           :range {:start [10 16] :end [10 30]}}
        diagnostics (diagnose source)]
    (is (= (repeat 4 "TSP210-01") (map :code diagnostics)))
    (is (= [(key-origin 8 16) expression-origin
            {:reason :unknown-parameter-contract :file "example.clj" :symbol "default"
             :range {:start [11 62] :end [11 69]}}
            {:reason :unknown-parameter-contract :file "example.clj" :symbol "m"
             :range {:start [13 55] :end [13 56]}}]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (diagnose typed)))))

(deftest numeric-map-paths-locate-the-first-unknown-key
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(defn amount {:t/sig '[map? :-> any?]} [m]\n"
                    "  (odd? (get-in m [42] 0)))\n"
                    "(defn nested {:t/sig '[map? :-> any?]} [m]\n"
                    "  (let [v (get-in {:items m} [:items 42 :amount] 0)]\n"
                    "    (odd? v)\n"
                    "    (even? v)))\n"
                    "(defn fallback {:t/sig '[map? t/unknown :-> any?]} [m v]\n"
                    "  (odd? (get-in m [42] v)))\n"
                    "(defn ambiguous [m v]\n"
                    "  (odd? (get-in m [42] v)))")
        typed (-> source
                  (str/replace "map?" "(s/map-of int? int?)")
                  (str/replace "[:items 42 :amount]" "[:items 42]")
                  (str/replace "t/unknown :->" "int? :->")
                  (str/replace "ambiguous [m v]" "ambiguous {:t/sig '[(s/map-of int? int?) int? :-> any?]} [m v]"))
        diagnose (fn [program]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "example.clj" program)]
                                                          {::check/diagnostics-only true :strict-nil true}))))
        origin (fn [row col]
                 {:reason :unknown-map-key :file "example.clj" :symbol "42"
                  :range {:start [row col] :end [row (+ col 2)]}})
        diagnostics (diagnose source)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= [(origin 3 20) (origin 5 38) (origin 5 38) {:reason :unknown} {:reason :unknown}]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (diagnose typed)))))

(deftest get-in-locates-unresolved-computed-map-keys
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(s/def ::limit int?)\n"
                    "(def models {\"a\" {:limit 4} \"b\" {:limit 8}})\n"
                    "(defn model-limit {:t/sig '[map? string? :-> any?]} [models model]\n"
                    "  (let [limit (get-in models [model :limit] 0)]\n"
                    "    (odd? limit)\n"
                    "    (even? limit)))\n"
                    "(defn computed {:t/sig '[map? string? :-> any?]} [models model]\n"
                    "  (odd? (get-in models [(str model) :limit] 0)))\n"
                    "(defn fallback {:t/sig '[string? t/unknown :-> any?]} [model default]\n"
                    "  (odd? (get-in models [model :limit] default)))\n"
                    "(defn opaque {:t/sig '[t/unknown string? :-> any?]} [source model]\n"
                    "  (odd? (get-in source [model :limit] 0)))")
        typed (-> source
                  (str/replace "map? string?" "(s/map-of string? (s/keys :req-un [::limit])) string?")
                  (str/replace "string? t/unknown" "string? int?")
                  (str/replace "[t/unknown string?" "[(s/map-of string? (s/keys :req-un [::limit])) string?"))
        diagnose (fn [program]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "example.clj" program)]
                                                          {::check/diagnostics-only true :strict-nil true}))))
        key-origin {:reason :unresolved-map-path-key :file "example.clj" :symbol "model"
                    :range {:start [5 31] :end [5 36]}}
        expression-origin {:reason :unresolved-map-path-key :file "example.clj"
                           :range {:start [9 25] :end [9 36]}}
        diagnostics (diagnose source)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= [key-origin key-origin expression-origin
            {:reason :unknown-parameter-contract :file "example.clj" :symbol "default"
             :range {:start [10 62] :end [10 69]}}
            {:reason :unknown-parameter-contract :file "example.clj" :symbol "source"
             :range {:start [12 54] :end [12 60]}}]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (diagnose typed)))))

(deftest get-in-locates-unresolved-computed-vector-indices
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(def grid [[1 2] [3 4]])\n"
                    "(defn across {:t/sig '[(s/tuple vector?) int? :-> any?]} [grid column]\n"
                    "  (let [cell (get-in grid [0 column] 0)]\n"
                    "    (odd? cell)\n"
                    "    (even? cell)))\n"
                    "(defn down {:t/sig '[vector? int? :-> any?]} [grid row]\n"
                    "  (odd? (get-in grid [(inc row)] 0)))\n"
                    "(defn fallback {:t/sig '[int? t/unknown :-> any?]} [column default]\n"
                    "  (odd? (get-in grid [0 column] default)))\n"
                    "(defn opaque {:t/sig '[t/unknown int? :-> any?]} [grid column]\n"
                    "  (odd? (get-in grid [0 column] 0)))")
        typed (-> source
                  (str/replace "(s/tuple vector?)" "(s/tuple (s/tuple int? int?))")
                  (str/replace "[vector? int?" "[(s/tuple int? int?) int?")
                  (str/replace "int? t/unknown" "int? int?")
                  (str/replace "t/unknown int?" "(s/tuple (s/tuple int? int?)) int?"))
        diagnose (fn [program]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "example.clj" program)]
                                                          {::check/diagnostics-only true :strict-nil true}))))
        index-origin {:reason :unresolved-vector-path-index :file "example.clj" :symbol "column"
                      :range {:start [4 30] :end [4 36]}}
        expression-origin {:reason :unresolved-vector-path-index :file "example.clj"
                           :range {:start [8 23] :end [8 32]}}
        diagnostics (diagnose source)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= [index-origin index-origin expression-origin
            {:reason :unknown-parameter-contract :file "example.clj" :symbol "default"
             :range {:start [9 60] :end [9 67]}}
            {:reason :unknown-parameter-contract :file "example.clj" :symbol "grid"
             :range {:start [11 51] :end [11 55]}}]
           (mapv :unknown-origin diagnostics)))
    (is (empty? (diagnose typed)))))

(deftest uncertain-arithmetic-results-require-one-unknown-source
  (let [source (str "(ns example)\n"
                    "(defn repeat-origin [x] (odd? (+ x x)))\n"
                    "(defn different [x y] (odd? (+ x y)))\n"
                    "(defn nested [x] (odd? (inc (dec x))))\n"
                    "(defn other-type [x] (odd? (+ x :bad)))\n"
                    "(defn declared {:t/sig '[t/unknown :-> boolean?]} [x] (odd? (inc x)))")
        typed (-> source
                  (str/replace "[x]" "[^long x]")
                  (str/replace "[x y]" "[^long x ^long y]")
                  (str/replace ":bad" "1")
                  (str/replace " {:t/sig '[t/unknown :-> boolean?]}" ""))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (group-by #(get-in % [:pos :row]) diagnostics)
        symbols (fn [row] (mapv #(get-in % [:unknown-origin :symbol]) (sites row)))]
    (is (= {"TSP210-01" 13 "TSP2345" 1} (frequencies (map :code diagnostics))))
    (is (= ["x" "x" "x"] (symbols 2)))
    (is (apply = (map :unknown-origin (sites 2))))
    (is (= [nil "x" "y"] (symbols 3)))
    (is (= ["x" "x" "x"] (symbols 4)))
    (is (apply = (map :unknown-origin (sites 4))))
    (is (= [nil "x" nil] (symbols 5)))
    (is (= ["x" "x"] (symbols 6)))
    (is (empty? (check typed)))))

(deftest whole-map-checks-trace-a-shared-field-origin
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(s/def ::amount int?)\n(s/def ::limit int?)\n"
                    "(defn take-map {:t/sig '[(s/keys :req-un [::amount ::limit]) :-> int?]} [m] (:amount m))\n"
                    "(defn take-values {:t/sig '[(s/map-of keyword? int?) :-> int?]} [m] (count m))\n"
                    "(defn one [x] (let [p {:amount x :limit 1}] (take-map p)))\n"
                    "(defn repeated [x] (let [p {:amount x :limit x}] (take-map p)))\n"
                    "(defn different [x y] (let [p {:amount x :limit y}] (take-map p)))\n"
                    "(defn incompatible [x] (let [p {:amount x :limit \"bad\"}] (take-map p)))\n"
                    "(defn unnamed {:t/sig '[t/unknown t/unknown :-> int?]} [x y]\n"
                    "  (let [p {:amount x :limit y}] (take-map p)))\n"
                    "(defn uniform [x] (take-values {:a x :b 1}))")
        typed (-> source
                  (str/replace "[x]" "[^long x]")
                  (str/replace "[x y]" "[^long x ^long y]")
                  (str/replace "\"bad\"" "1")
                  (str/replace " {:t/sig '[t/unknown t/unknown :-> int?]}" ""))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 6 "TSP210-01") (map :code diagnostics)))
    (is (= [:untyped-parameter :untyped-parameter nil nil nil :untyped-parameter] (mapv :reason sites)))
    (is (= [6 7 nil nil nil 12] (mapv #(get-in % [:pos :row]) sites)))
    (is (= ["x" "x" nil nil nil "x"] (mapv :symbol sites)))
    (is (empty? (check typed)))))

(deftest map-of-checks-trace-one-key-or-value-origin
  (let [header (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(defn take-values {:t/sig '[(s/map-of keyword? int?) :-> int?]} [m] (count m))\n"
                    "(defn maybe-values {:t/sig '[(s/nilable (s/map-of keyword? int?)) :-> int?]} [m] (count m))\n")
        source (str "(defn by-key [x] (take-values (frequencies [x])))\n"
                    "(defn by-value [p x] (take-values (zipmap [(if p :a :b)] [x])))\n"
                    "(defn two [x y] (take-values (zipmap [x] [y])))\n"
                    "(defn mismatch [x] (take-values (zipmap [x] [\"bad\"])))\n"
                    "(defn nilable-map [x] (maybe-values {:a x}))")
        typed (-> source
                  (str/replace "by-key [x]" "by-key {:t/sig '[keyword? :-> int?]} [x]")
                  (str/replace "by-value [p x]" "by-value [p ^long x]")
                  (str/replace "two [x y]" "two {:t/sig '[keyword? int? :-> int?]} [x y]")
                  (str/replace "mismatch [x]" "mismatch {:t/sig '[keyword? :-> int?]} [x]")
                  (str/replace "[\"bad\"]" "[1]")
                  (str/replace "nilable-map [x]" "nilable-map [^long x]"))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" (str header text))]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= [:untyped-parameter :untyped-parameter nil nil :untyped-parameter] (mapv :reason sites)))
    (is (= [4 5 nil nil 8] (mapv #(get-in % [:pos :row]) sites)))
    (is (= ["x" "x" nil nil "x"] (mapv :symbol sites)))
    (is (empty? (check typed)))))

(deftest nested-checks-trace-one-source-through-maps-and-collections
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(s/def ::n int?)\n"
                    "(s/def ::rows (s/coll-of (s/keys :req-un [::n])))\n"
                    "(s/def ::entry (s/keys :req-un [::n]))\n"
                    "(defn rows {:t/sig '[::rows :-> int?]} [items] (count items))\n"
                    "(defn bundle {:t/sig '[(s/keys :req-un [::rows]) :-> int?]} [m] (count m))\n"
                    "(defn tree {:t/sig '[(s/keys :req-un [::entry]) :-> int?]} [m] (count m))\n"
                    "(defn vector-of-maps [x] (rows [{:n x}]))\n"
                    "(defn map-with-vector [x] (let [p {:rows [{:n x}]}] (bundle p)))\n"
                    "(defn map-with-map [x] (let [p {:entry {:n x}}] (tree p)))\n"
                    "(defn same [x] (rows [{:n x} {:n x}]))\n"
                    "(defn different [x y] (rows [{:n x} {:n y}]))\n"
                    "(defn mismatch [x] (rows [{:n x} {:n \"bad\"}]))\n"
                    "(defn uniform [x] (rows (mapv (fn [_] {:n x}) (range 3))))")
        typed (-> source
                  (str/replace "[x]" "[^long x]")
                  (str/replace "[x y]" "[^long x ^long y]")
                  (str/replace "\"bad\"" "1"))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 7 "TSP210-01") (map :code diagnostics)))
    (is (= [8 9 10 11 nil nil 14] (mapv #(get-in % [:pos :row]) sites)))
    (is (= ["x" "x" "x" "x" nil nil "x"] (mapv :symbol sites)))
    (is (empty? (check typed)))))

(deftest structured-alternatives-require-a-shared-unknown-origin
  (let [source (str "(ns example (:require [clojure.spec.alpha :as s]))\n"
                    "(s/def ::n int?)\n"
                    "(defn take-map {:t/sig '[(s/keys :req-un [::n]) :-> int?]} [m] (:n m))\n"
                    "(defn take-rows {:t/sig '[(s/coll-of (s/keys :req-un [::n])) :-> int?]} [xs] (count xs))\n"
                    "(defn joined [p x] (take-map (if p {:n x :extra 1} {:n x})))\n"
                    "(defn one-known [p x] (take-map (if p {:n x :extra 1} {:n 0})))\n"
                    "(defn conflicting [p x y] (take-map (if p {:n x :extra 1} {:n y})))\n"
                    "(defn mismatch [p x] (take-map (if p {:n x :extra 1} {:b 0})))\n"
                    "(defn nested [p x] (take-rows [(if p {:n x :extra 1} {:n x})]))\n"
                    "(defn unrelated [p x y] (take-rows [{:n x :extra (if p {:a y} {:b y})}]))")
        typed (-> source
                  (str/replace "[p x]" "[p ^long x]")
                  (str/replace "[p x y]" "[p ^long x ^long y]")
                  (str/replace "{:b 0}" "{:n 0}"))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 6 "TSP210-01") (map :code diagnostics)))
    (is (= [5 6 nil nil 9 10] (mapv #(get-in % [:pos :row]) sites)))
    (is (= ["x" "x" nil nil "x" "x"] (mapv :symbol sites)))
    (is (empty? (check typed)))))

(deftest guards-retain-the-source-of-still-unknown-values
  (let [header "(ns example (:require [clojure.spec.alpha :as s]))\n(s/def ::amount int?)\n"
        source (str "(defn some-value [x] (if (some? x) (inc x) 0))\n"
                    "(defn some-binding [x] (if-some [n x] (inc n) 0))\n"
                    "(defn by-key [{:as m :keys [other]}] (if (some? (:amount m)) (inc (:amount m)) 0))\n"
                    "(defn by-get [{:as m :keys [other]}]\n"
                    "  (if-some [n (get m :amount)] (do (inc n) (inc (get m :amount))) 0))\n"
                    "(defn by-path [{:as m :keys [other]}]\n"
                    "  (let [outer {:data m}]\n"
                    "    (if (some? (get-in outer [:data :amount])) (inc (get-in outer [:data :amount])) 0)))\n"
                    "(defn seq-marker [x] (if (instance? clojure.lang.Sequential x) (inc x) 0))")
        typed (-> source
                  (str/replace "some-value [x]" "some-value [^long x]")
                  (str/replace "some-binding [x]" "some-binding [^long x]")
                  (str/replace "[{:as m :keys [other]}]" "{:t/sig '[(s/keys :opt-un [::amount]) :-> int?]} [{:as m}]")
                  (str/replace "(instance? clojure.lang.Sequential x) (inc x)"
                               "(instance? clojure.lang.Sequential x) (if (int? x) (inc x) 0)"))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" (str header text))]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)
        sites (mapv :unknown-origin diagnostics)]
    (is (= (repeat 7 "TSP210-01") (map :code diagnostics)))
    (is (= ["x" "x" ":amount" ":amount" ":amount" ":amount" "x"] (mapv :symbol sites)))
    (is (= [3 4 5 7 7 10 11] (mapv #(get-in % [:pos :row]) sites)))
    (is (= (nth sites 3) (nth sites 4)))
    (is (empty? (check typed)))
    (let [explicit (check (str "(s/def ::opaque t/unknown)\n"
                               "(defn f {:t/sig '[(s/keys :opt-un [::opaque]) :-> int?]} [m]\n"
                               "  (if (some? (:opaque m)) (inc (:opaque m)) 0))"))]
      (is (seq explicit))
      (is (every? (comp nil? :unknown-origin) explicit)))))

(deftest fixed-collection-positions-require-one-unknown-origin
  (let [source (str/join "\n" ["(ns example (:require [clojure.spec.alpha :as s]))"
                               "(defn take-pair {:t/sig '[(s/tuple any? int?) :-> int?]} [items] (count items))"
                               "(defn take-ints {:t/sig '[(s/coll-of int?) :-> int?]} [items] (count items))"
                               "(defn fixed [x] (take-pair [:label x]))"
                               "(defn accept-elements [x] (take-ints [1 x]))"
                               "(defn both [x] (take-ints [x x]))"
                               "(defn different [x y] (take-ints [x y]))"
                               "(defn later-mismatch [x] (take-ints [x \"wrong\"]))"
                               "(defn uniform [x] (take-pair (mapv (fn [_] x) [1 2])))"
                               "(defn ignores [x y] (take-pair [x y]))"])
        typed (str/replace source #"(\(defn \S+ \[)x( y)?(?=\])"
                           (fn [[_ declaration second-param]]
                             (str declaration "^long x" (when second-param " ^long y"))))
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)]
    (is (= (repeat 7 "TSP210-01") (map :code diagnostics)))
    (is (= [["x" 4] ["x" 5] ["x" 6] nil nil ["x" 9] ["y" 10]]
           (mapv (fn [{:keys [unknown-origin]}]
                   (when unknown-origin [(:symbol unknown-origin) (get-in unknown-origin [:pos :row])]))
                 diagnostics)))
    (is (= ["TSP2345"] (mapv :code (check typed))))
    (is (empty? (check (str/replace typed "\"wrong\"" "2"))))))

(deftest destructured-parameter-fields-explain-unknown-uses
  (let [source (str/join "\n" ["(ns example (:require [clojure.spec.alpha :as s]))"
                               "(defn total [{:keys [amount]}]"
                               "  (inc amount)"
                               "  (inc amount))"
                               "(defn qualified [{:prices/keys [amount]}]"
                               "  (inc amount))"
                               "(defn hinted [{:keys [^long amount]}]"
                               "  (inc amount))"
                               "(defn ambiguous [{:keys [amount amount]}]"
                               "  (inc amount))"])
        typed (str source "\n(s/def ::amount int?)\n(s/def :prices/amount int?)\n"
                   "(s/fdef total :args (s/cat :m (s/keys :req-un [::amount])) :ret int?)\n"
                   "(s/fdef qualified :args (s/cat :m (s/keys :req [:prices/amount])) :ret int?)\n")
        diagnose (fn [text opts]
                   (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                    (assoc opts ::check/diagnostics-only true :strict-nil true))))
        origin (fn [symbol row col]
                 {:reason :untyped-destructured-field :file "example.clj" :symbol symbol
                  :pos {:row row :col col :end-row row :end-col (+ col (count symbol))}})
        diagnostics (diagnose source {})]
    (is (= (repeat 4 "TSP210-01") (map :code diagnostics)))
    (is (= (repeat 4 #{:unknown}) (map :reasons diagnostics)))
    (is (= [(origin "amount" 2 22) (origin "amount" 2 22) (origin "amount" 5 33) nil]
           (mapv :unknown-origin diagnostics)))
    (is (= [(last diagnostics)] (diagnose typed {})))
    (let [[required :as diagnostics] (diagnose "(ns example)\n(defn plus [{:keys! [n]}] (inc n))"
                                               {:clojure "1.13.0-alpha11"})]
      (is (= ["TSP210-01"] (mapv :code diagnostics)))
      (is (= (origin "n" 2 22) (:unknown-origin required))))))

(deftest untyped-patterns-and-rest-elements-retain-their-origins
  (let [source (str/join "\n" ["(ns example (:require [clojure.spec.alpha :as s]))"
                               "(defn vector-item [[n]] (inc n))"
                               "(defn map-item [{n :amount}] (inc n))"
                               "(defn variadic [& args] (inc (first args)))"
                               "(defn anonymous [] (fn [& args] (inc (first args))))"
                               "(defmulti score (fn [kind & _] kind))"
                               "(defmethod score :sum [_ & args] (inc (first args)))"])
        typed (str (str/replace source "(fn [& args] (inc (first args))))"
                                "((fn [& args] (inc (first args))) 1))") "\n"
                   "(s/def ::amount int?)\n"
                   "(s/fdef vector-item :args (s/cat :items (s/tuple int?)) :ret int?)\n"
                   "(s/fdef map-item :args (s/cat :items (s/keys :req-un [::amount])) :ret int?)\n"
                   "(s/fdef variadic :args (s/cat :items (s/+ int?)) :ret int?)\n"
                   "(s/fdef score :args (s/cat :kind keyword? :items (s/+ int?)) :ret int?)")
        check (fn [text]
                (:diagnostics (check/check-files [(parse/parse-string "example.clj" text)]
                                                 {::check/diagnostics-only true :strict-nil true})))
        diagnostics (check source)]
    (is (= (repeat 5 "TSP210-01") (map :code diagnostics)))
    (is (= [[:untyped-parameter-pattern nil 2] [:untyped-parameter-pattern nil 3]
            [:untyped-rest-element "args" 4] [:untyped-rest-element "args" 5]
            [:untyped-rest-element "args" 7]]
           (mapv (fn [{:keys [unknown-origin]}]
                   [(:reason unknown-origin) (:symbol unknown-origin) (get-in unknown-origin [:pos :row])])
                 diagnostics)))
    (is (empty? (check typed)))))

(deftest diagnostics-only-check-keeps-the-same-report
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn clean [^String s] (clojure.string/trim s))
(defn unused [x] (str x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/clean \" x \")
(a/clean 42)
(inc #_(t/any \"fixture\") :value)")
        full (check/check-files [api client] {})
        report (check/check-files [api client] {::check/diagnostics-only true})]
    (is (seq (:types full)))
    (is (contains? (:sigs full) 'api/unused))
    (is (empty? (:types report)))
    (is (empty? (:sigs report)))
    (is (= (select-keys full [:diagnostics :trust]) (select-keys report [:diagnostics :trust])))))

(deftest project-config-filters-warnings-without-changing-cross-namespace-checks
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "typespec-warning-filter-" (make-array java.nio.file.attribute.FileAttribute 0)))
        api (io/file root "src/api.clj")]
    (try
      (io/make-parents api)
      (spit api "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef accept :args (s/cat :x string?) :ret string?)
(defn accept [x] x)")
      (spit (io/file root "src/client.clj") "(ns client (:require [api :as api]))
(defn- unknown-input [x] (api/accept x))
(defn- unchecked-accumulator [f xs] (reduce f xs))
(defn- reflective [x] (.length x))
(api/accept 42)")
      (spit (io/file root "typespec.edn") "{:suppress-warnings {TSP210-01 #{:unknown}}}")
      (let [run #(main/run-check (str root) nil %)
            filtered (run {})
            full (run {:suppress-warnings {}})
            strict (run {:strict true})
            promoted (run {:levels {'TSP210-01 :error}})
            without-reflection (run {:suppress-warnings {'TSP7020 :all}})
            [unknown accumulator reflective error] (:diagnostics full)]
        (is (= ["TSP210-01" "TSP210-01" "TSP7020" "TSP2345"]
               (mapv :code (:diagnostics full))))
        (is (= [#{:unknown} #{:accumulator}] (mapv :reasons [unknown accumulator])))
        (is (= [accumulator reflective error] (:diagnostics filtered)))
        (is (= [unknown accumulator error] (:diagnostics without-reflection)))
        (is (= [1 1] (mapv :suppressed-warnings [filtered without-reflection])))
        (is (every? #(not (contains? % :suppressed-warnings)) [full strict promoted]))
        (doseq [res [strict promoted]]
          (is (= [:error :error :warning :error] (mapv :severity (:diagnostics res)))))
        (is (= (select-keys full [:types :sigs :trust]) (select-keys filtered [:types :sigs :trust]))))
      (finally (doseq [file (reverse (file-seq root))] (.delete file))))))

(deftest warning-rules-only-remove-fully-matched-reasons
  (let [base {:code "TSP210-01" :severity :warning}
        unknown (assoc base :reasons #{:unknown})
        mixed (assoc base :reasons #{:unknown :depth})
        strict (assoc unknown :severity :error)
        diagnostics [base unknown mixed strict]]
    (is (= [[base mixed strict] 1]
           (diagnostics/filter-warnings diagnostics {'TSP210-01 #{:unknown}})))
    (is (= [[base strict] 2]
           (diagnostics/filter-warnings diagnostics {'TSP210-01 #{:unknown :depth}})))
    (is (= [[strict] 3]
           (diagnostics/filter-warnings diagnostics {'TSP210-01 :all})))))


(deftest growing-loop-reports-the-shared-analysis-limit
  (let [file (parse/parse-string "src/fixture.clj" "(ns fixture)

(defn recursive-shape [finish?]
  (loop [tree {:count 1 :label \"initial\"}]
    (if finish?
      [(inc (:count tree)) (subs (:label tree) 0)]
      (recur {:next tree :count 2 :label \"next\"}))))

(defn stable-shape [finish?]
  (loop [tree {:count 1 :label \"initial\"}]
    (if finish?
      [(inc (:count tree)) (subs (:label tree) 0)]
      (recur {:count 2 :label \"next\"}))))

(defn unknown-initializer [value finish?]
  (loop [x value]
    (if finish?
      (inc x)
      (recur x))))")
        loop-origin {:reason :loop-analysis-budget :file "src/fixture.clj"
                     :range {:start [4 4] :end [4 8]}}]
    (doseq [strict-nil [false true]]
      (let [{:keys [diagnostics unknown-summary trust]}
            (#'main/check-report (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[6 "TSP210-01"] [6 "TSP210-01"] [18 "TSP210-01"]]
               (mapv (juxt (comp first :start :range) :code) diagnostics)))
        (is (= [loop-origin loop-origin]
               (mapv :unknown-origin (take 2 diagnostics))))
        (is (= (assoc loop-origin :count 2) (first (:origins unknown-summary))))
        (is (= :untyped-parameter (get-in (last diagnostics) [:unknown-origin :reason])))
        (is (= {:cast 0 :any 0 :ignore 0} trust))))))

(deftest macro-coverage-reports-calls-without-an-unknown-result
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-macro-coverage-" (make-array java.nio.file.attribute.FileAttribute 0)))
        labels (io/file root "src/labels.clj")
        run (fn [options fmt]
              (let [status (volatile! nil)
                    output (with-out-str (vreset! status (#'main/check-cli root ["src"] fmt options nil)))]
                (is (= 0 @status))
                output))
        parse-report (fn [output] (json/read-str output :key-fn keyword))
        expected {:skipped 3 :by-symbol [{:symbol "labels/label" :calls 2 :files 2}
                                        {:symbol "labels/once" :calls 1 :files 1}]}]
    (try
      (io/make-parents labels)
      (spit labels "(ns labels)
(defmacro label [text] `(str ~text))
(defmacro once [text] `(str ~text))")
      (spit (io/file root "src/first.clj") "(ns first (:require [labels :as labels]))
(defn render [] (labels/label \"first\") (labels/once \"single\") :ready)")
      (spit (io/file root "src/second.clj") "(ns second (:require [labels :refer [label]]))
(defn render [] (label \"second\") :ready)")
      (let [report (parse-report (run {:incremental true} {:json true}))
            cached (parse-report (run {:incremental true} {:json true}))
            sarif (parse-report (run {} {:sarif true}))
            silent (parse-report (run {:levels {'TSP7031 :off}} {:json true}))
            contract {:shape :expression-args :sig '[string? :-> string?]}
            declared (parse-report (run {:macro-contracts {'labels/label contract 'labels/once contract}} {:json true}))]
        (is (= expected (:macro-coverage report) (:macro-coverage cached)
               (get-in sarif [:runs 0 :properties :macro-coverage])))
        (is (= {:checked 0 :reused 3} (:incremental cached)))
        (is (= ["labels/label" "labels/once" "labels/label"] (mapv :skipped-macro (:diagnostics report))))
        (is (= ["TSP7031" "TSP7031" "TSP7031"] (mapv :code (:diagnostics report))))
        (is (nil? (:unknown-summary report)))
        (is (= "complete" (get-in report [:source-coverage :status])))
        (is (= {:cast 0 :any 0 :ignore 0} (:trust report) (:trust declared)))
        (is (str/includes? (run {} {}) "Skipped 3 macro call(s).\n  labels/label  2 call(s) in 2 file(s)."))
        (is (every? #(and (nil? (:macro-coverage %)) (empty? (:diagnostics %))) [silent declared])))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest explicit-unknown-extern-results-point-to-the-contract
  (let [root (str (.toFile (java.nio.file.Files/createTempDirectory
                            "typespec-unknown-extern-" (make-array java.nio.file.attribute.FileAttribute 0))))
        source (io/file root "src/client.clj")
        contract (io/file root "vendor.edn")
        display {:externs ["vendor.edn"]}
        run (fn [flags opts] (with-out-str (#'main/check-cli root ["src"] flags opts nil)))
        at {:reason "unknown-extern-return" :file "vendor.edn" :symbol "vendor.math/read-num"}]
    (try
      (io/make-parents source)
      (spit source (str "(ns client (:require [vendor.math :as vendor]))\n"
                        "(inc (vendor/read-num 1))\n"
                        "(inc (vendor/read-num 1 2))\n"
                        "(inc (+ 1 (vendor/read-num 1 2)))"))
      (spit contract "{vendor.math/read-num ([int? :-> int?] [int? int? :-> t/unknown])}")
      (let [output (run {:json true} display)
            report (json/read-str output :key-fn keyword)
            diagnostics (:diagnostics report)]
        (is (= [[3 "TSP210-01"] [4 "TSP210-01"] [4 "TSP210-01"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) diagnostics)))
        (is (= (repeat 3 at) (map :unknown-origin diagnostics)))
        (is (= {:diagnostics 3 :unlocated 0 :origins [(assoc at :count 3)]
                :by-reason [{:reason "unknown-extern-return" :count 3 :origins 1}]}
               (:unknown-summary report)))
        (is (= {:cast 0 :any 0 :ignore 0} (:trust report)))
        (is (str/includes? (run {} display)
                           "vendor.edn  3 diagnostic(s), the declaration of vendor.math/read-num leaves its return type unknown"))
        (let [filtered (json/read-str (run {:json true} (assoc display :suppress-warnings {'TSP210-01 #{:unknown}}))
                                      :key-fn keyword)]
          (is (empty? (:diagnostics filtered)))
          (is (nil? (:unknown-summary filtered))))
        (spit contract "{vendor.math/read-num ([int? :-> int?] [int? int? :-> int?])}")
        (is (empty? (:diagnostics (json/read-str (run {:json true} display) :key-fn keyword)))))
      (let [owned (io/file root "src/vendor/math.clj")]
        (io/make-parents owned)
        (spit owned "(ns vendor.math) (defn read-num ([x] x) ([x y] (+ x y)))")
        (spit (io/file root "src/vendor/math.types.edn")
              "\n{vendor.math/read-num ([int? :-> int?] [int? int? :-> t/unknown])}")
        (let [report (json/read-str (run {:json true} {}) :key-fn keyword)]
          (is (= (repeat 3 (assoc at :file "src/vendor/math.types.edn" :range {:start [2 2] :end [2 22]}))
                 (map :unknown-origin (:diagnostics report))))))
      (finally (doseq [item (reverse (file-seq (io/file root)))] (.delete item))))))


(deftest explicit-unknown-parameter-contracts-point-to-the-binding
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn typed {:t/sig '[int? :-> int?]} [x] (inc x))
(defn unknown {:t/sig '[t/unknown :-> int?]} [x] (inc x))
(defn not-declared [x] (inc x))
(defn guarded {:t/sig '[t/unknown :-> int?]} [x] (if (int? x) (inc x) 0))
(defn uses-rest {:t/sig '[& t/unknown :-> int?]} [& values] (inc (first values)))
(defn narrowed-rest {:t/sig '[& t/unknown :-> int?]} [& values]
  (let [x (first values)] (if (int? x) (inc x) 0)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))
            origin (fn [diagnostic]
                     (let [{:keys [reason pos symbol]} (:unknown-origin diagnostic)]
                       [(get-in diagnostic [:pos :row]) (:code diagnostic) reason (:col pos) symbol]))]
        (is (= [[3 "TSP210-01" :unknown-parameter-contract 47 "x"]
                [3 "TSP210-01" :unknown-parameter-contract 47 "x"]
                [4 "TSP210-01" :untyped-parameter 21 "x"]
                [6 "TSP210-01" :unknown-rest-contract 53 "values"]
                [6 "TSP210-01" :unknown-rest-contract 53 "values"]]
               (mapv origin issues))
            (pr-str issues))))))


(deftest explicit-unknown-source-return-points-to-the-signature
  (let [file (parse/parse-string "fixture.clj" "(ns fixture)
(defn read-num
  {:t/sig '([int? :-> int?] [int? int? :-> t/unknown])}
  ([x] (inc x))
  ([x y] (+ x y)))
(inc (read-num 1))
(inc (read-num 1 2))
(let [reader read-num] (inc (reader 1 2)))")
        origin {:reason :unknown-return-contract :file "fixture.clj" :symbol "fixture/read-num"
                :range {:start [3 11] :end [3 55]}}]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json (:diagnostics (check/check-files [file] {:strict-nil strict-nil})))]
        (is (= [[7 "TSP210-01"] [8 "TSP210-01"]]
               (mapv (juxt #(get-in % [:range :start 0]) :code) issues)))
        (is (= [origin origin] (mapv :unknown-origin issues)))))))

(deftest selection-locates-opaque-selectors-and-required-fields
  (let [file (parse/parse-string "selection.clj" "(ns selection (:require [clojure.spec.alpha :as s]))
(s/def ::n int?)
(s/def ::entry (s/keys :req-un [::n]))
(defn numbers {:t/sig '[(s/map-of keyword? int?) :-> int?]} [x] (count x))
(defn entry {:t/sig '[::entry :-> int?]} [x] (:n x))
(defn bundle {:t/sig '[(s/keys :req-un [::entry]) :-> int?]} [x] (entry (:entry x)))

(defn opaque-selector [ks] (numbers (select-keys {:n 1} ks)))
(defn opaque-key [k] (numbers (select-keys {:n 1} [k])))
(defn open-selector {:t/sig '[(s/coll-of keyword? :kind vector?) :-> int?]} [ks]
  (numbers (select-keys {:n 1} ks)))
(defn both-opaque [m ks] (numbers (select-keys m ks)))

(defn required-field [m]
  (let [selected (select-keys m [:n])]
    (entry selected)
    (bundle {:entry selected})))
(defn different-receivers [choice m other]
  (entry (if choice (select-keys m [:n]) (select-keys other [:n]))))
(defn different-keys [choice m]
  (entry (select-keys m [(if choice :n :other)])))
(defn overwritten [m x]
  (entry (assoc (select-keys m [:n]) :n x)))
(defn typed-selector [] (numbers (select-keys {:n 1} [:n])))
(defn typed-entry {:t/sig '[::entry :-> int?]} [m] (entry (select-keys m [:n])))
(defn no-keys [ks] (numbers (select-keys {} ks)))")
        locations [[8 :untyped-parameter "ks" 8]
                   [9 :untyped-parameter "k" 9]
                   [11 :unresolved-map-selection "ks" 11]
                   [12 nil nil nil]
                   [16 :untyped-parameter "m" 14]
                   [17 :untyped-parameter "m" 14]
                   [19 nil nil nil]
                   [21 nil nil nil]
                   [23 :untyped-parameter "x" 22]
                   [26 nil nil nil]]]
    (doseq [strict-nil [false true]]
      (let [diagnostics (:diagnostics (check/check-files [file] {::check/diagnostics-only true
                                                                :strict-nil strict-nil}))]
        (is (= (repeat (count locations) "TSP210-01") (map :code diagnostics)))
        (is (= locations (mapv (fn [{:keys [pos unknown-origin]}]
                                [(:row pos) (:reason unknown-origin)
                                 (:symbol unknown-origin) (get-in unknown-origin [:pos :row])])
                              diagnostics))
            (pr-str diagnostics))))))

(deftest unresolved-values-locate-the-read-but-not-a-join-of-different-reads
  (let [check (fn [source]
                (:diagnostics (check/check-files [(parse/parse-string "consumer.clj" source)]
                                                 {::check/diagnostics-only true})))
        ds (check "(ns consumer (:refer-clojure :exclude [not-found]) (:require [vendor.dsl :as v]))
(let [n missing] (inc n) (dec n))
(v/handle :on-event [topic] (name topic))
(defn choose [flag] (inc (if flag x y)))
(inc not-found)")]
    (is (= (repeat 5 "TSP210-01") (map :code ds)))
    (is (= [[:unresolved-value "missing" 2 9] [:unresolved-value "missing" 2 9]
            [:unresolved-value "topic" 3 35] [nil nil nil nil] [:unresolved-value "not-found" 5 6]]
           (mapv (fn [{:keys [unknown-origin]}]
                   (let [{:keys [reason symbol pos]} unknown-origin] [reason symbol (:row pos) (:col pos)])) ds))
        (pr-str ds))
    (is (empty? (check "(ns consumer)
(def missing 1)
(let [n missing] (inc n) (dec n))
(let [topic :ok] (name topic))")))))

(deftest nested-branches-preserve-only-a-unique-unknown-location
  (let [source "(ns sample (:require [vendor.util :as v]))
(defn f [x y p q]
  (inc (if p x (if q 1 2)))
  (inc (if p (if q 1 2) x))
  (inc (if p (v/read) (if q 1 2)))
  (inc (or x (if q 1 2)))
  (inc (if p x (if q 1 y)))
  (inc (if p 3 (if q 1 2))))"
        file (parse/parse-string "sample.clj" source)]
    (doseq [strict-nil [true false]]
      (let [ds (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil}))]
        (is (= (repeat 5 "TSP210-01") (map :code ds)))
        (is (= [[3 :untyped-parameter 2] [4 :untyped-parameter 2] [5 :missing-extern 5]
                [6 :untyped-parameter 2] [7 nil nil]]
               (mapv (fn [{:keys [pos unknown-origin]}]
                       [(:row pos) (:reason unknown-origin) (get-in unknown-origin [:pos :row])]) ds))
            (pr-str ds))))))

(deftest merged-values-report-only-an-unambiguous-source
  (let [source "(ns merged (:require [other.lib :as ext]))
(defn base [x] (inc (merge x {:a 1})))
(defn reuse [x] [(inc (merge x x)) (inc (:id (merge {:id 1} x)))])
(defn multiple [x y] (inc (merge x y)))
(defn invalid [x] (inc (merge x 1)))
(defn external [] (inc (merge-with + (ext/input) {:a 1})))
(defn spread [x] (inc (apply merge [nil x])))
(defn ambiguous [x y] (inc (:id (merge {:id 1} x y))))
(defn repeated [x] (inc (:id (merge {:id 1} x x))))
(defn overwritten [x] (inc (:id (merge {:id 1} x {:id 2}))))
(defn wrong [x] (inc (:id (merge {:id 1} x {:id \"bad\"}))))"
        file (parse/parse-string "merged.clj" source)]
    (doseq [strict-nil [false true]]
      (let [issues (mapv main/diag->json
                         (:diagnostics (check/check-files [file] {::check/diagnostics-only true :strict-nil strict-nil})))
            param (fn [row col] [:untyped-parameter "x" [row col]])
            unknown [:unknown nil nil]]
        (is (= (concat (repeat 9 "TSP210-01") ["TSP2345"]) (map :code issues)) (pr-str issues))
        (is (= [(param 2 13) (param 3 14) (param 3 14) unknown unknown
                [:missing-extern "other.lib/input" [6 39]] (param 7 15) unknown (param 9 17)]
               (map (juxt :reason :symbol #(get-in % [:range :start])) (keep :unknown-origin issues))))))))

(deftest computed-lookup-points-to-the-spec-declaring-an-untyped-map
  (let [schema "(ns store (:require [clojure.spec.alpha :as s]))
(s/def ::db map?)
(s/def ::alias ::db)"
        client "(ns client (:require [store :as a] [clojure.spec.alpha :as s]))
(defn read-db {:t/sig '[::a/alias string? :-> int?]} [db key] (get db key 0))
(defn nested {:t/sig '[::a/db string? :-> int?]} [db k] (get-in {:db db} [:db k] 0))
(defn maybe {:t/sig '[(s/nilable ::a/db) string? :-> int?]} [db k] (get db k 0))"
        ambiguous "(ns client (:require [store :as a]))
(defn fallback {:t/sig '[::a/db string? t/unknown :-> int?]} [m k x] (get m k x))"
        diagnose (fn [source client strict-nil]
                   (mapv main/diag->json
                         (:diagnostics (check/check-files [(parse/parse-string "client.clj" client)
                                                           (parse/parse-string "store.clj" source)]
                                                          {::check/diagnostics-only true :strict-nil strict-nil}))))]
    (doseq [strict-nil [false true]]
      (let [issues (diagnose schema client strict-nil)]
        (is (= (repeat 3 "TSP210-01") (map :code issues)) (pr-str issues))
        (is (= (repeat 3 {:reason :missing-map-value-type :file "store.clj" :symbol ":store/db"
                          :range {:start [2 8] :end [2 12]}})
               (map :unknown-origin issues)))
        (is (= [{:reason :unknown}] (map :unknown-origin (diagnose schema ambiguous strict-nil))))
        (is (empty? (diagnose (str/replace schema "map?" "(s/map-of string? int?)") client strict-nil)))))))

(deftest result-notes-lead-to-the-last-expression-without-guessing-an-origin
  (let [source "(ns sample)
(defn uncertain [p x y]
  (inc (let [a x b y]
         (if p a b))))
(defn single [x]
  (inc (let [a x]
         a)))
(inc (let [a 1]
       a))
(inc (let [a :wrong]
       a))
(inc (do
       :ignored
       1))
(inc (do
       :ignored
       :wrong))
(inc (let [a :wrong] a))"
        file (parse/parse-string "sample.clj" source)
        [ambiguous single binding body inline :as issues] (:diagnostics (check/check-files [file] {}))]
    (is (= ["TSP210-01" "TSP210-01" "TSP2345" "TSP2345" "TSP2345"] (mapv :code issues)))
    (is (= [3 6 10 15 18] (mapv #(get-in % [:pos :row]) issues)))
    (is (= {:row 4 :col 10 :end-row 4 :end-col 20} (get-in ambiguous [:related 0 :pos])))
    (is (nil? (:unknown-origin ambiguous)))
    (is (= :untyped-parameter (get-in single [:unknown-origin :reason])))
    (is (nil? (:related single)))
    (is (= 11 (get-in binding [:related 0 :pos :row])))
    (is (= 17 (get-in body [:related 0 :pos :row])))
    (is (str/includes? (main/format-diagnostic body) "sample.clj:17:8  this expression supplies the result of do"))
    (is (nil? (:related inline)))))

(deftest unknown-local-values-link-to-initializers-without-guessing-a-branch
  (let [source "(ns sample)
(defn choose [p x y]
  (let [n (if p x y)
        alias n]
    (inc n)
    (dec alias)))
(defn shadow [p x y]
  (let [n (if p x y)]
    (let [n (if p y x)]
      (inc n))
    (inc n)))
(defn known [x]
  (let [n (identity x)]
    (inc n)))
(defn valid [p]
  (let [n (if p 1 2)]
    (inc n)))"
        file (parse/parse-string "sample.clj" source)]
    (doseq [opts [{} {:strict-nil true}]]
      (let [issues (:diagnostics (check/check-files [file] opts))
            ambiguous (take 4 issues)]
        (is (= (repeat 5 "TSP210-01") (map :code issues)) (pr-str issues))
        (is (= [5 6 10 11 14] (map #(get-in % [:pos :row]) issues)))
        (is (= [3 3 9 8] (map #(get-in % [:related 0 :pos :row]) ambiguous)))
        (is (= {:row 3 :col 11 :end-row 3 :end-col 21}
               (get-in (second issues) [:related 0 :pos])))
        (is (every? #(nil? (:unknown-origin %)) ambiguous))
        (is (str/includes? (main/format-diagnostic (first issues))
                           "sample.clj:3:11  this expression supplies the local value"))
        (is (= :untyped-parameter (get-in (last issues) [:unknown-origin :reason])))
        (is (nil? (:related (last issues))))))))

(deftest a-use-site-java-hint-cannot-turn-an-unknown-initializer-into-nil-evidence
  (let [file (parse/parse-string "sample.clj"
                                 "(ns sample)
(defn suspect [p x y]
  (let [s (if p x y)]
    (.length ^String s)))
(defn safe [p x y]
  (let [s (if p x y)]
    (when s (.length ^String s))))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[4 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) issues)))
    (is (nil? (:related (first issues))))))

(deftest terminal-summarizes-long-optional-key-lists-only
  (let [keys (str/join " " (map #(str ":column-" %) (range 100)))
        schema (str "(s/keys :req [:id] :opt [" keys "])")
        message (str "compatibility not checked: " schema " to " schema " (unknown)")
        d {:id "stable" :file "a.clj" :code "TSP210-01" :severity :warning :message message
           :pos {:row 1 :col 2 :end-row 1 :end-col 3}}
        text (main/format-diagnostic d)]
    (is (= 2 (count (re-seq #":req \[:id\] :opt \[:column-0 :column-1 :column-2 … \+97\]" text))))
    (is (str/ends-with? text " (unknown)  [warning]"))
    (is (= {:id "stable" :message message} (select-keys (main/diag->json d) [:id :message])))
    (doseq [m [(pr-str schema) (str ":opt [" keys "]") "(s/keys :opt [:a :b])"
               (str "(s/keys :req [" keys "])")]]
      (is (str/includes? (main/format-diag (assoc d :message m)) m)))))

(deftest vector-wrappers-identify-the-actual-opaque-mapper
  (let [helper (parse/parse-string "helper.clj" "(ns helper)
(defn batches [f xs] (into [] (mapcat (comp f vec)) (partition-all 2 xs)))
(defn collect [f xs] (mapv f xs))")
        caller (parse/parse-string "caller.clj" "(ns caller (:require [helper :as h] [external.repo :as repo]))
(inc (first (h/batches #(repo/fetch %) [1])))
(inc (first (h/batches #(repo/query %) [1])))
(inc (first (h/collect #(repo/id %) [1])))
(inc (first (h/batches repo/all [1])))
(defn run [load-fn] (inc (first (h/batches load-fn [1]))))")]
    (doseq [strict-nil [false true]]
      (let [r (check/check-files [helper caller] {::check/diagnostics-only true :strict-nil strict-nil})
            issues (mapv main/diag->json (filter #(= "caller.clj" (:file %)) (:diagnostics r)))
            origins (mapv :unknown-origin issues)]
        (is (= (repeat 5 "TSP210-01") (map :code issues)) (pr-str issues))
        (is (= [[:missing-extern "external.repo/fetch"]
                [:missing-extern "external.repo/query"]
                [:missing-extern "external.repo/id"]
                [:missing-extern-var "external.repo/all"]
                [:untyped-parameter "load-fn"]]
               (mapv (juxt :reason :symbol) origins)) (pr-str origins))
        (is (every? #(= "caller.clj" (:file %)) origins))))))

(deftest branching-external-calls-retain-both-sites
  (let [file (parse/parse-string "deps.clj" "(ns deps (:require [external.repo :as repo]))
(defn choose [p]
  (inc (if p (repo/id 1) (repo/id 2))))
(defn mixed [p]
  (inc (if p (repo/id 1) (repo/other 2))))
(defn rows [f xs] (into [] (mapcat f) xs))
(defn select [p]
  (inc (first (if p (rows #(repo/ids %) [1]) (rows #(repo/ids %) [2])))))
(defn three [p] (inc (case p 1 (repo/id 1) 2 (repo/id 2) (repo/id 3))))
(defn five [p] (inc (case p 1 (repo/id 1) 2 (repo/id 2) 3 (repo/id 3) 4 (repo/id 4) (repo/id 5))))
(defn partial-info [p x] (inc (if p (repo/id 1) x)))")
        issues (mapv main/diag->json (:diagnostics (check/check-files [file] {})))
        sites (fn [row] (->> issues (filter #(= row (get-in % [:range :start 0])))
                             (mapcat :related) (mapv #(get-in % [:range :start]))))]
    (is (= [[3 15] [3 27]] (sites 3)) (pr-str issues))
    (is (empty? (sites 5)))
    (is (= 2 (count (sites 8))) (pr-str issues))
    (is (= 3 (count (sites 9))) (pr-str issues))
    (is (empty? (sites 10)))
    (is (empty? (sites 11)))
    (is (= (repeat 6 :unknown) (map #(get-in % [:unknown-origin :reason]) issues)) (pr-str issues))))

(deftest branching-external-calls-through-apply
  (let [file (parse/parse-string "calls.clj" "(ns calls (:require [external.repo :as repo]))
(defn direct [args] (inc (apply repo/id :model args)))
(defn choose [p args]
  (inc (if p (repo/id :model 1) (apply repo/id :model args))))
(inc (apply repo/id [:model 1]))
(inc (apply repo/id 42))")
        issues (mapv main/diag->json (:diagnostics (check/check-files [file] {})))
        at (fn [row] (first (filter #(= row (get-in % [:range :start 0])) issues)))
        branch (at 4)]
    (doseq [row [2 5]]
      (is (= [:missing-extern-var "external.repo/id"]
             ((juxt :reason :symbol) (:unknown-origin (at row)))) (pr-str issues)))
    (is (some #(= "TSP2345" (:code %)) issues))
    (is (= 2 (count (:related branch))) (pr-str issues))
    (is (= :unknown (get-in branch [:unknown-origin :reason])))))

(deftest independent-external-inputs-explain-map-checks
  (let [file (parse/parse-string "fields.clj" "(ns fields (:require [external.repo :as repo] [clojure.spec.alpha :as s]))
(defn accept {:t/sig '[(s/map-of int? string?) :-> any?]} [m] m)
(defn keys-only {:t/sig '[(s/map-of int? any?) :-> any?]} [m] m)
(accept (into {} (map (fn [x] [(repo/id x) (repo/label x)])) [1]))
(keys-only (into {} (map (fn [x] [(repo/id x) (repo/label x)])) [1]))
(accept (into {} (map (fn [x] [(repo/id x) 2])) [1]))")
        issues (mapv main/diag->json (:diagnostics (check/check-files [file] {})))
        at (fn [row] (first (filter #(= row (get-in % [:range :start 0])) issues)))]
    (is (= :unknown (get-in (at 4) [:unknown-origin :reason])) (pr-str issues))
    (is (= ["external.repo/id" "external.repo/label"]
           (mapv #(last (str/split (:message %) #" ")) (:related (at 4)))) (pr-str issues))
    (is (= "external.repo/id" (get-in (at 5) [:unknown-origin :symbol])) (pr-str issues))
    (is (empty? (:related (at 5))))
    (is (empty? (:related (at 6))))))

(deftest case-diagnostics-locate-the-dispatch-value
  (let [library (parse/parse-string "domain.clj" "(ns domain)
(defn tag {:t/sig '[:-> (s/nilable #{:yes :no})]} [] :yes)")
        client (parse/parse-string "client.clj" "(ns client (:require [domain :as d]))
(defn pick {:t/sig '[(s/nilable #{:yes :no}) :-> any?]} [tag]
  (case tag :yes 1 :no 2))
(case (d/tag) :yes 1 :no 2)
(defn label {:t/sig '[#{:yes :no} :-> any?]} [tag]
  (case tag :yes 1 :no 2 :never 3))
(defn shadow {:t/sig '[#{:yes :no} :-> any?]} [tag]
  (let [tag (d/tag)]
    (case tag :yes 1 :no 2)))")
        diagnostics (:diagnostics (check/check-files [library client] {}))
        rows (mapv (fn [d] [(:code d) (get-in d [:related 0 :file])
                             (get-in d [:related 0 :pos :row])]) diagnostics)]
    (is (= [["TSP8001" "client.clj" 2] ["TSP8001" "domain.clj" 2]
            ["TSP2678" "client.clj" 5] ["TSP8001" "client.clj" 8]]
           rows) (pr-str diagnostics))))

(deftest case-diagnostics-locate-the-dispatch-field
  (let [file (parse/parse-string "events.clj" "(ns events (:require [clojure.spec.alpha :as s]))
(s/def ::kind #{:read :write})
(s/def ::event (s/keys :req-un [::kind]))
(defn handle {:t/sig '[::event :-> any?]} [e]
  (case (keyword (:kind e)) :read 1))
(defn direct {:t/sig '[::event :-> any?]} [e]
  (case (:kind e) :read 1 :write 2 :never 3))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= ["TSP8001" "TSP2678"] (mapv :code issues)) (pr-str issues))
    (is (= [4 6] (mapv #(get-in % [:related 0 :pos :row]) issues)))
    (is (every? #(re-find #":kind" (or (get-in % [:related 0 :message]) "")) issues))))

(deftest nullable-parameters-and-map-reads-link-to-inputs
  (let [file (parse/parse-string "source.clj" "(ns source (:require [clojure.spec.alpha :as s]))
(defn load-data {:t/sig '[:-> (s/map-of keyword? int?)]} [] {})
(defn direct {:t/sig '[(s/nilable int?) :-> any?]} [amount]
  (inc amount))
(defn lookup {:t/sig '[(s/map-of keyword? int?) :-> any?]} [m]
  (inc (get m :k)))
(inc (get (load-data) :x))
(defn deep {:t/sig '[(s/map-of keyword? (s/map-of keyword? int?)) :-> any?]} [data]
  (inc (get-in data [:x :y])))
(defn shadowed {:t/sig '[(s/map-of keyword? int?) :-> any?]} [m]
  (let [m (load-data)]
    (inc (get m :k))))")
        issues (filterv #(= "TSP2531" (:code %)) (:diagnostics (check/check-files [file] {})))]
    (is (= [4 6 7 9 12] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [3 5 2 8 11] (mapv #(get-in % [:related 0 :pos :row]) issues)) (pr-str issues))
    (is (every? #(= "source.clj" (get-in % [:related 0 :file])) issues))))

(deftest missing-case-values-are-structured
  (let [file (parse/parse-string "branch.clj" "(ns branch (:require [clojure.spec.alpha :as s]))
(defn choose {:t/sig '[(s/nilable #{:ok :late}) :-> any?]} [x] (case x :ok 1))
(defn word {:t/sig '[#{\"yes\" \"nil\"} :-> any?]} [x] (case x \"yes\" 1))
(defn status {:t/sig '[(s/nilable #{:ok :late}) :-> any?]} [x] (condp = x :late 1 :ok 2))
(defn handled {:t/sig '[(s/nilable #{:ok :late}) :-> any?]} [x] (case x :ok 1 2))")
        issues (filterv #(= "TSP8001" (:code %)) (:diagnostics (check/check-files [file] {})))
        as-json (mapv main/diag->json issues)
        properties (mapv :properties (get-in (sarif/report "." 1 issues) [:runs 0 :results]))]
    (is (= [2 3 4] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [#{":late" "nil"} #{"\"nil\""} #{"nil"}] (mapv (comp set :missing-cases) as-json)))
    (is (= [["unhandled-nil" "unhandled-value"] ["unhandled-value"] ["unhandled-nil"]]
           (mapv :reasons as-json)))
    (is (= (mapv :missing-cases as-json) (mapv :missing-cases properties)))
    (is (= (mapv :reasons as-json) (mapv :reasons properties)))
    (is (= [2 4] (mapv (comp :row :pos)
                       (#'main/select-text-diagnostics issues {:diagnostic-reasons #{:unhandled-nil}}))))))
