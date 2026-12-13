(ns typespec.coverage-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [typespec.check :as check]
            [typespec.main :as main]
            [typespec.parse :as parse])
  (:import [java.nio.file Files OpenOption]
           [java.nio.file.attribute FileAttribute]))

(defn- analyze [source & [opts]]
  (check/check-files [(parse/parse-string "src/example.cljc" source)] (assoc opts ::check/coverage true)))

(defn- at [report row col]
  (first (filter #(= [row col] ((juxt :row :col) (:pos %))) (:expressions report))))

(deftest counts-source-expressions-without-bindings-and-declarations
  (let [source "(ns example (:require [clojure.spec.alpha :as s]))
;; A comment is not an expression.
(s/fdef twice :args (s/cat :n int?) :ret int?)
(defn twice [n] (+ n n))
(twice 3)
(let [n 2] (+ n 1))
'(inc \"data\")
[]"
        report (:coverage (analyze source))]
    (is (:complete report) (pr-str (:gaps report)))
    (is (= {:expressions 12 :visited 12 :proved 12 :failed 0 :not-checked 0
            :type-gaps 0 :trusted 0 :unclassified-regions 0}
           (:summary report)) (pr-str (:expressions report)))
    (is (= 100.0 (:percentage report)))
    (is (nil? (at report 4 14)))
    (is (= :passed (:obligation (at report 4 17))))
    (is (= report (:coverage (analyze source))))))

(deftest failed-obligations-survive-ignore-and-levels
  (let [source (str "(ns example)\n"
                    "(defn broken {:t/sig '[int? :-> number?]} [n]\n"
                    "  #_(t/ignore TSP2345 \"known mismatch\") (+ n \"bad\"))")
        result (analyze source {:levels {'TSP2345 :off}})
        report (:coverage result)
        corrected (:coverage (analyze "(ns example)
(defn broken {:t/sig '[int? :-> number?]} [n]
  (+ n 1))"))
        failed (first (filter #(= :failed (:obligation %)) (:expressions report)))
        literal (last (:expressions report))]
    (is (empty? (:diagnostics result)))
    (is (= :failed (:obligation failed)))
    (is (= [:ignore] (:trust failed)))
    (is (= ["TSP2345"] (mapv :code (:diagnostics failed))))
    (is (re-matches #"[0-9a-f]{32}" (get-in failed [:diagnostics 0 :id])))
    (is (:proved literal))
    (is (= (get-in report [:summary :expressions]) (get-in corrected [:summary :expressions])))
    (is (= 0 (get-in corrected [:summary :failed])))))

(deftest retains-nested-type-gaps-trust-and-known-outer-results
  (let [report (:coverage (analyze "(ns example)
(defn wrap [x] [x])
(defn label [row] (str (:label row)))
(defn escape [x] [#_(t/any \"legacy\") x #_(t/cast string?) x])
(defn hinted [^String value] value)"))
        wrapper (at report 2 16)
        label (at report 3 19)
        read-label (at report 3 24)
        trust-sites (filter #(and (= 4 (get-in % [:pos :row])) (seq (:trust %))) (:expressions report))]
    (is (= [{:path [:items 0] :reason :unknown}] (:type-issues wrapper)))
    (is (= ["string?"] (:types label)))
    (is (:proved label))
    (is (seq (:type-issues read-label)))
    (is (= #{:any :cast} (into #{} (mapcat :trust) trust-sites)))
    (is (= [["t/unknown"] ["t/unknown"]] (into [] (keep :original-types) trust-sites)))
    (is (= {:cast 1 :any 1 :ignore 0} (:trust report)))
    (is (some #(contains? (set (:trust %)) :platform) (:expressions report)))))

(deftest retains-unknown-origins-and-any-assumptions-at-use-sites
  (let [report (:coverage (analyze "(ns example (:require [third.party :as bridge]))
(defmacro hidden [] nil)
(defn wrap [flag] (let [x (if flag (bridge/value) (hidden))] [x]))
(defn boundary {:t/sig '[any? :-> number?]} [x] (inc x))
(defn explicit {:t/sig '[t/unknown :-> any?]} [x] [x])"))
        sites (:expressions report)
        issues (mapcat :type-issues sites)]
    (is (some #(= {:path [:items 0] :reason :unknown :origins [:missing-extern :unsupported-macro]} %) issues)
        (pr-str issues))
    (is (some #(= {:path [:items 0] :reason :unknown :origins [:explicit-unknown]} %) issues))
    (is (some #(and (= [:any-contract] (:trust %)) (false? (:proved %))) sites))))

(deftest dependent-generic-observations-keep-their-nested-gaps
  (let [report (:coverage (analyze "(ns example)
(defn choose {:t/sig '(t/all [a] [a :-> (t/if-sub a int? int? t/unknown)])} [x] x)
(defn relay {:t/sig '(t/all [a] [a :-> (t/if-sub a int? int? t/unknown)])}
  [x] (choose x))
(defn stamp {:t/sig '(t/all [(r :< map?)] [r t/unknown :-> (t/row-assoc r :payload t/unknown)])}
  [r payload] (assoc r :payload payload))"))
        conditional (at report 4 7)
        row (at report 6 15)]
    (is (= [{:path [:else] :reason :unknown :origins [:explicit-unknown]}] (:type-issues conditional)))
    (is (false? (:proved conditional)))
    (is (some #(= [:edits 0 :value] (:path %)) (:type-issues row)) (pr-str row))
    (is (not-any? #(= :unclassified-type (:reason %))
                  (mapcat :type-issues (:expressions report))))))

(deftest records-unexamined-regions-without-counting-guessed-macro-arguments
  (let [result (analyze "(ns example)
(defmacro hidden [& args] (cons 'do args))
(hidden (+ 1 \"bad\"))
(with-loading-context (+ 2 \"bad\"))
`(inc \"opaque reader form\")
#?(:clj 1 :cljs (inc \"inactive form\"))")
        report (:coverage result)]
    (is (= ["TSP7031"] (mapv :code (:diagnostics result))))
    (is (false? (:complete report)))
    (is (= [:skipped-macro :skipped-macro :reader-form] (mapv :reason (:gaps report))))
    (is (= [3 4 6] (mapv (comp :row :pos) (:expressions report))))
    (is (not (contains? report :percentage)))
    (is (= :clj (:platform report)))))

(deftest reports-dynamic-code-outside-the-classified-source
  (let [report (:coverage (analyze "(ns example)\n(eval '(inc \"not checked\"))"))]
    (is (false? (:complete report)))
    (is (= [:dynamic-code] (mapv :reason (:gaps report))))
    (is (= 2 (get-in report [:summary :expressions])))))

(deftest keeps-return-and-call-obligations-independent
  (let [report (:coverage (analyze "(ns example (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(defn label {:t/sig '[(s/keys :req-un [::label]) :-> string?]} [row]
  (:label row))"))
        site (at report 4 3)]
    (is (= [:return] (:checks site)))
    (is (= :untracked (:obligation site)))
    (is (false? (:proved site)))))

(deftest tracks-threaded-source-steps-without-synthetic-duplicates
  (let [report (:coverage (analyze "(ns example)\n(-> 1 inc (inc))"))]
    (is (:complete report))
    (is (= 4 (get-in report [:summary :expressions]) (get-in report [:summary :visited])))
    (is (= 2 (count (filter #(= :call (:role %)) (:expressions report)))))))

(deftest traverses-recursive-and-missing-specs-conservatively
  (let [report (:coverage (analyze "(ns example (:require [clojure.spec.alpha :as s]))
(s/def ::node (s/keys :opt-un [::node]))
(defn traverse {:t/sig '[::node :-> any?]} [x] x)
(defn unresolved {:t/sig '[::missing :-> any?]} [x] x)
(defn table {:t/sig '[(s/map-of keyword? t/unknown) :-> any?]} [x] x)"))
        issues (mapv :type-issues (:expressions report))]
    (is (some #(= :recursive-reference (:reason %)) (first issues)))
    (is (= [{:path [] :reason :missing-reference}] (second issues)))
    (is (= [{:path [:v] :reason :unknown :origins [:explicit-unknown]}] (nth issues 2)))))

(deftest reports-proved-declared-and-assumed-hints-at-their-source
  (let [result (analyze "(ns example)
(defn sample ^String [^String s x]
  (let [^String text x
        ^MissingClass untyped nil
        ^String known \"ready\"]
    (str s text known untyped)))" {:levels {'TSP111-01 :warning 'TSP111-02 :warning}})
        report (:coverage result)
        hints (:hints report)
        selected (mapv (juxt (comp :row :pos) :status :role :tag) hints)
        json (#'main/coverage->json report)]
    (is (= [[2 :declared :return "String"] [2 :declared :binding "String"]
            [3 :assumed :binding "String"] [4 :unresolved :binding "MissingClass"]
            [5 :proved :binding "String"]] selected))
    (is (= ["TSP111-02" "TSP111-01"] (mapv :code (:diagnostics result))))
    (is (some #(= :unresolved-type-hint (:reason %)) (:gaps report)))
    (is (some #(some #{:type-hint} (:trust %)) (:expressions report)))
    (is (= 3 (get-in json [:hints 2 :range :start 0])))))

(deftest coverage-cli-api-reports-files-parse-failures-and-empty-input
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-coverage" (make-array java.nio.file.attribute.FileAttribute 0)))
        good (io/file root "src/good.clj")
        bad (io/file root "src/bad.clj")]
    (try
      (io/make-parents good)
      (spit good "(ns good)\n")
      (let [empty (main/run-coverage (str root) nil {})]
        (is (:complete empty))
        (is (= 0 (get-in empty [:summary :expressions])))
        (is (not (contains? empty :percentage))))
      (spit (io/file root "typespec.edn") "{:externs [\"vendor.edn\"]}")
      (spit (io/file root "vendor.edn") "{vendor/id [string? :-> string?]}")
      (spit good "(ns good (:require [vendor :as v]))\n(v/id \"value\")")
      (let [report (main/run-coverage (str root) nil {})
            call (at report 2 1)]
        (is (:complete report))
        (is (= ["string?"] (:types call)))
        (is (= [:extern] (:trust call)))
        (is (= :passed (:obligation call)))
        (is (false? (:proved call))))
      (spit good "(ns good)\n42")
      (spit bad "(ns bad\n")
      (let [report (main/run-coverage (str root) nil {})
            json (#'main/coverage->json report)]
        (is (= ["src/bad.clj" "src/good.clj"] (:files report)))
        (is (= (set (:files report)) (set (keys (:source-hashes report)))))
        (is (= [[:parse-error "src/bad.clj"]] (mapv (juxt :reason :file) (:gaps report))))
        (is (false? (:complete report)))
        (is (= "src/good.clj:2:1-2:3" (get-in json [:expressions 0 :id])))
        (is (= {:start [2 1] :end [2 3]} (get-in json [:expressions 0 :range]))))
      (finally
        (doseq [file (reverse (file-seq root))] (io/delete-file file))))))

(deftest coverage-reports-unreadable-source-inputs
  (let [attrs (make-array FileAttribute 0)
        root (Files/createTempDirectory "typespec-coverage-inputs" attrs)
        good (.resolve root "src/good.clj")
        link (.resolve root "src/linked.clj")
        target (.resolve root "target.clj")
        prefix "(ns good)\n42\n;; "
        run #(main/run-coverage (str root) ["src"] {})]
    (try
      (io/make-parents (.toFile good))
      (spit (.toFile good) (str prefix "\uFFFD") :encoding "UTF-8")
      (let [report (run)]
        (is (:complete report))
        (is (= ["src/good.clj"] (:files report)))
        (is (= #{"src/good.clj"} (set (keys (:source-hashes report)))))
        (is (= ["42"] (:types (at report 2 1)))))
      (let [bytes (.getBytes prefix "UTF-8")
            bad (byte-array (concat bytes [(unchecked-byte 0x80)]))]
        (Files/write good bad (make-array OpenOption 0)))
      (let [report (run)]
        (is (false? (:complete report)))
        (is (= ["src/good.clj"] (:files report)))
        (is (empty? (:source-hashes report)))
        (is (= [[:invalid-source-encoding "src/good.clj"]]
               (mapv (juxt :reason :file) (:gaps report))))
        (is (empty? (:expressions report))))
      (spit (.toFile good) (str prefix "valid") :encoding "UTF-8")
      (when (.supportsFileAttributeView (Files/getFileStore root) "posix")
        (Files/createSymbolicLink link target attrs)
        (let [report (run)]
          (is (false? (:complete report)))
          (is (= [[:unresolved-link "src/linked.clj"]]
                 (mapv (juxt :reason :file) (:gaps report))))
          (is (= ["42"] (:types (at report 2 1)))))
        (spit (.toFile target) "(ns linked)\n18")
        (let [report (run)]
          (is (:complete report))
          (is (= ["src/good.clj" "src/linked.clj"] (:files report)))))
      (finally
        (Files/deleteIfExists link)
        (doseq [file (reverse (file-seq (.toFile root)))] (io/delete-file file))))))

(deftest lazy-cat-visits-each-deferred-expression
  (let [r (analyze "(ns example)\n(lazy-cat [(inc :bad)] [2])")
        report (:coverage r)]
    (is (= ["TSP2345"] (mapv :code (:diagnostics r))))
    (is (:complete report))
    (is (= 6 (get-in report [:summary :expressions]) (get-in report [:summary :visited])))
    (is (= :failed (:obligation (at report 2 12))))
    (is (:proved (at report 2 25)))))

(deftest transaction-and-precision-syntax-is-excluded-from-coverage
  (let [r (analyze "(ns example)
(dosync (inc 1))
(sync (inc :ignored) 3)
(io! \"msg\" 4)
(with-precision 4 :rounding UP 3)")
        report (:coverage r)]
    (is (empty? (:diagnostics r)))
    (is (:complete report))
    (is (= 10 (get-in report [:summary :expressions]) (get-in report [:summary :visited])))))

(deftest memfn-method-and-parameter-names-are-not-expressions
  (let [r (analyze "(ns example)
((memfn ^String length) \"abc\")
(map (memfn ^String substring i) [\"abc\"] [1])")
        report (:coverage r)]
    (is (empty? (:diagnostics r)))
    (is (:complete report))
    (is (= 9 (get-in report [:summary :expressions]) (get-in report [:summary :visited])))))
