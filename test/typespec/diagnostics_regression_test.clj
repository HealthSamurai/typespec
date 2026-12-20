(ns typespec.diagnostics-regression-test
  (:require [clojure.test :refer [deftest is testing]]
            [typespec.baseline :as baseline]
            [typespec.parse :as parse]
            [typespec.check :as check]
            [typespec.check.diagnostics :as diagnostics]
            [typespec.check.suggestions :as suggestions]
            [typespec.main :as main]))

(defn result [source & [opts]]
  (check/check-files [(parse/parse-string "src/sample.clj" (str "(ns sample)\n" source))] (or opts {})))
(defn codes [source & [opts]]
  (mapv :code (:diagnostics (result source opts))))

(deftest private-source-vars-reject-direct-access-and-allow-var-references
  (let [provider (parse/parse-string
                  "src/library/secret.clj"
                  "(ns library.secret)
                   (def ^{:private true} data 41)
                   (defn- hidden {:t/sig '[int? :-> int?]} [x] (inc x))
                   (defn marked {:private true :t/sig '[int? :-> int?]} [x] (inc x))
                   (declare ^:private missing)
                   (defn call-here [] (hidden data))
                   (def ^:private restored 1)
                   (def restored 2)
                   (defn- visible {:private false} [x] x)")
        consumer (parse/parse-string
                  "src/consumer.clj"
                  "(ns consumer (:require [library.secret :as secret]))
                   (secret/hidden \"bad argument\")
                   secret/data
                   (secret/marked 41)
                   secret/missing
                   (#'secret/hidden 41)
                   @(var secret/data)
                   (secret/visible 42)
                   secret/restored")
        diagnostics (:diagnostics (check/check-files [provider consumer] {}))]
    (is (= ["TSP2305" "TSP2305" "TSP2305" "TSP2305"] (mapv :code diagnostics)))
    (is (= ["Var library.secret/hidden is private" "Var library.secret/data is private"
            "Var library.secret/marked is private" "Var library.secret/missing is private"]
           (mapv :message diagnostics)))
    (is (= [2 3 4 5] (mapv (comp :row :pos) diagnostics)))
    (is (= [3 2 4 5] (mapv #(get-in % [:related 0 :pos :row]) diagnostics)))
    (is (every? #(= "src/library/secret.clj" (get-in % [:related 0 :file])) diagnostics))))

(deftest diagnostic-identity
  (let [files (mapv #(parse/parse-string % "(ns sample)\n(inc \"bad\")\n(inc \"bad\")")
                    ["a/same.clj" "b/same.clj"])
        ds (:diagnostics (check/check-files files {}))]
    (is (= 4 (count ds)))
    (is (every? #(re-matches #"[0-9a-f]{32}" (:id %)) ds))
    (is (= 4 (count (set (map :id ds)))))
    (is (= ds (:diagnostics (check/check-files files {})))))
  (let [base {:code "TSP2345" :file "a.clj" :message "same"
              :pos {:row 1 :col 1 :end-row 1 :end-col 3}}
        id baseline/diagnostic-id]
    (doseq [key [:row :col :end-row :end-col]]
      (is (not= (id base) (id (update-in base [:pos key] inc)))))))

(deftest diagnostic-identity-matches-edn
  (let [base {:code "TSP2345" :file "src/имя 🐱.clj" :message "bad value"
              :pos {:row (int 20) :col 1 :end-row 21 :end-col Long/MAX_VALUE}}
        same? (fn [{:keys [code file pos message] :as d}]
                (= (subs (baseline/fingerprint
                          [code (str file) (mapv pos [:row :col :end-row :end-col]) message]) 0 32)
                   (baseline/diagnostic-id d)))]
    (binding [*print-length* 1 *print-level* 1 *print-readably* false]
      (is (same? base))
      (is (same? (assoc base :pos {} :message nil)))
      (is (same? (assoc-in base [:pos :row] 20N)))
      (doseq [field [:code :file :message]
              ch (concat (map char (range 32)) [\" \\ \λ])]
        (is (same? (update base field str ch "tail")))))))

(deftest suggestions-preserve-precedence-and-distance
  (let [suggest suggestions/hint-suffix]
    (is (= ". Did you mean :tone?" (suggest :bone [:tone :cone])))
    (is (= ". Did you mean 🐱-name?" (suggest "🐱_Name" ["🐱namer" "🐱-name"])))
    (is (= ". Did you mean keeps?" (suggest "keep" ["keep" "keeps" nil])))
    (is (= ". Did you mean remainder?" (suggest "remaindeXXr" ["remainder"])))
    (is (= ". Did you mean a?" (suggest "" ["ab" "a"])))
    (is (= "" (suggest "name" ["an-unrelated-name" 42])))))

(deftest selective-and-legacy-suppression
  (is (= ["TSP2554"] (codes "#_(t/ignore TSP2345 \"reason\") (do (inc \"bad\") (inc))")))
  (is (= [] (codes "#_(t/ignore \"legacy reason\") (do (inc \"bad\") (inc))")))
  (is (= ["TSP2345"] (codes "#_(t/ignore TSP2345 \"reason\") ; comment\n(inc \"bad\") (inc \"bad\")")))
  (is (= [] (codes "#_(t/ignore TSP2345 \"types\") #_(t/ignore TSP2554 \"arity\") (do (inc \"bad\") (inc))"))))

(deftest invalid-directives-do-not-suppress
  (doseq [args ["" "\"\"" "\"  \"" "TSP2345" "TSP2345 \"\"" "TSP2345 \" \\t \""
                "TSP2345 42" "TSP99999 \"reason\"" "TSP2345 \"reason\" :extra"]]
    (testing args
      (is (= ["TSP830-01" "TSP2345"] (codes (str "#_(t/ignore " args ") (inc \"bad\")"))))))
  (is (= ["TSP2578" "TSP830-01"]
         (codes "#_(t/ignore \"outer\") (do #_(t/ignore TSP2345 \"\") (inc 1))"))))

(deftest unused-after-code-matching
  (is (= ["TSP2578"] (codes "#_(t/ignore TSP2345 \"fixed\") (inc 1)")))
  (is (= ["TSP2578" "TSP2554"] (codes "#_(t/ignore TSP2345 \"wrong code\") (inc)")))
  (is (= ["TSP2578"] (codes "#_(t/ignore TSP2345 \"first\") #_(t/ignore TSP2345 \"duplicate\") (inc \"bad\")")))
  (let [ds (:diagnostics (result "#_(t/ignore TSP2345 \"outer\") (do #_(t/ignore TSP2345 \"inner\") (inc \"bad\"))"))]
    (is (= ["TSP2578"] (mapv :code ds)))
    (is (= 3 (:col (:pos (first ds))))))
  (is (= [] (codes "#_(t/ignore TSP2345 \"reason\") (inc \"bad\")" {:levels {'TSP2345 :off}}))))

(deftest unvisited-and-unattached-directives
  (is (= ["TSP2578"] (codes "(defn f [#_(t/ignore TSP2345 \"unused parameter\") x] x)")))
  (is (= ["TSP830-01"] (codes "#_(t/ignore TSP2345 \"no target\")")))
  (is (= ["TSP830-01"] (codes "(do #_(t/ignore TSP2345 \"no target\"))"))))

(deftest suppression-does-not-change-types
  (let [plain (result "(inc \"bad\")")
        ignored (result "#_(t/ignore TSP2345 \"reason\") (inc \"bad\")")]
    (is (= (:sigs plain) (:sigs ignored)))
    (is (= (map :type (:types plain)) (map :type (:types ignored))))
    (is (= 1 (get-in ignored [:trust :ignore])))))

(deftest exact-range-boundaries
  (let [inside? diagnostics/inside?
        outer {:row 1 :col 3 :end-row 1 :end-col 10}]
    (is (inside? outer outer))
    (is (not (inside? {:row 1 :col 10 :end-row 1 :end-col 11} outer)))
    (is (not (inside? {:row 1 :col 9 :end-row 1 :end-col 11} outer)))
    (is (not (inside? {} outer)))))

(deftest data-is-not-directive-scope
  (doseq [source ["'[#_(t/ignore TSP2345 \"\") (inc \"bad\")]"
                  "(quote [#_(t/ignore TSP2345 \"reason\") (inc \"bad\")])"
                  "(clojure.core/quote [#_(t/ignore) 1])"
                  "(comment #_(t/ignore) (inc \"bad\"))"
                  "(clojure.core/comment #_(t/ignore) (inc \"bad\"))"
                  "#_[#_(t/ignore) (inc \"bad\")]"
                  "(defmacro m [] #_(t/ignore) '(inc \"bad\"))"]]
    (testing source
      (let [r (result source)]
        (is (empty? (:diagnostics r)))
        (is (zero? (get-in r [:trust :ignore]))))))
  (testing "directives before the boundary form still count"
    (is (= ["TSP2578"] (codes "#_(t/ignore TSP2345 \"reason\") '(inc \"bad\")"))))
  (testing "ordinary collection values remain executable"
    (is (= ["TSP830-01" "TSP2345"] (codes "[#_(t/ignore) (inc \"bad\")]")))))

(deftest incomplete-diagnostic-is-a-known-code
  (is (= ["TSP2578"] (codes "#_(t/ignore TSP210-01 \"known limitation\") (inc 1)"))))

(deftest ignore-policy-preserves-protected-diagnostics
  (let [opts {:forbid-ignore #{'TSP2345}}
        targeted "#_(t/ignore TSP2345 \"blocked\") (inc \"bad\")"
        broad "#_(t/ignore \"legacy\") (do (inc \"bad\") (inc))"]
    (is (= ["TSP830-02" "TSP2345"] (codes targeted opts)))
    (is (= ["TSP2345"] (codes broad opts)))
    (is (= ["TSP2578" "TSP2345"]
           (codes "#_(t/ignore \"legacy\") (inc \"bad\")" opts)))
    (is (= ["TSP830-01" "TSP2345"]
           (codes "#_(t/ignore TSP2345 \"\") (inc \"bad\")" opts)))))

(deftest ignore-audit-records-original-diagnostics-and-their-owner
  (let [source "#_(t/ignore TSP2345 \"outer\")
(do #_(t/ignore TSP2345 \"inner\") (inc \"a\") (inc \"b\") (inc))"
        opts {:audit-ignores true :levels {'TSP2345 :off}}
        {:keys [ignore-audit trust diagnostics]} (result source opts)
        events (:suppressed ignore-audit)
        diags (mapv :diagnostic events)
        directives (mapv :directive events)]
    (is (= ["TSP2554"] (mapv :code diagnostics)))
    (is (= 2 (:ignore trust) (:directives ignore-audit) (:used ignore-audit)))
    (is (= ["inner" "outer"] (mapv :reason directives)))
    (is (= [3 2] (mapv (comp :row :pos) directives)))
    (is (= [:error :error] (mapv :severity diags)))
    (is (= 2 (count (set (map :id diags)))))
    (is (= ignore-audit (:ignore-audit (result source (dissoc opts :levels)))))
    (is (not (contains? (result source) :ignore-audit)))
    (let [json (#'main/ignore-audit->json ignore-audit)]
      (is (= "error" (get-in json [:suppressed 0 :diagnostic :severity])))
      (is (= [3 7] (get-in json [:suppressed 0 :directive :range :start]))))))

(deftest directive-order-survives-wide-and-nested-forms
  (let [padding (apply str (repeat 80 "0 "))
        run (fn [tail]
              (result (str "[#_(t/ignore TSP2345 \"first\") (inc \"a\") " padding
                           "'[#_(t/ignore) 1] [#_(t/ignore TSP2345 \"nested\") (inc \"b\")]]\n"
                           tail "(inc \"c\")") {:audit-ignores true}))
        covered (run "#_(t/ignore TSP2345 \"last\") ")
        exposed (run "")]
    (is (empty? (:diagnostics covered)))
    (is (= ["TSP2345"] (mapv :code (:diagnostics exposed))))
    (doseq [[report reasons] [[covered ["first" "nested" "last"]] [exposed ["first" "nested"]]]]
      (is (= (count reasons) (get-in report [:trust :ignore])))
      (is (= reasons (mapv (comp :reason :directive) (get-in report [:ignore-audit :suppressed])))))))

(deftest ignores-apply-only-in-their-own-file
  (let [prefix "#_(t/ignore TSP2345 \"first file only\") "
        form "(inc \"bad\")"
        files [(parse/parse-string "src/a.clj" (str "(ns a)\n" prefix form))
               (parse/parse-string "src/b.clj" (str "(ns b)\n" (apply str (repeat (count prefix) \space)) form))]
        {:keys [diagnostics ignore-audit]} (check/check-files files {:audit-ignores true})
        [visible] diagnostics
        [{:keys [diagnostic directive]}] (:suppressed ignore-audit)]
    (is (= ["src/b.clj"] (mapv :file diagnostics)))
    (is (= "TSP2345" (:code visible) (:code diagnostic)))
    (is (= (:pos visible) (:pos diagnostic)))
    (is (= "src/a.clj" (:file diagnostic) (:file directive)))
    (is (= 1 (:used ignore-audit)))))

(deftest nil-to-string-lint-uses-resolved-calls-and-current-types
  (let [api (parse/parse-string "src/api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::nullable (s/nilable string?))
(s/def ::alias ::nullable)
(defn check-strings {:t/sig '[::alias :-> string?]} [x]
  (clojure.core/str x)
  (if (some? x) (str x) \"missing\")
  (if (nil? x) \"missing\" (str x))
  (str x))
(defn hinted [^String x] (str x))
(defn opaque [x] (str x))
(defn unchecked {:t/sig '[any? :-> string?]} [x] (str x))
(str (.getName (Class/forName \"java.lang.String\")))
(str (if (odd? (rand-int 2)) nil (System/getProperty \"unknown\")))
(str)
(str nil false)
(str false)
(apply str [nil])
(let [f str] (f nil))
(let [str identity] (str nil))
(-> nil str)
(if false (str nil) \"unreachable\")
(str (throw (Exception.)))
#_(t/ignore TSP820-01 \"Intentional empty string\") (str nil)
(str nil)
(defn mixed-platform [^String x flag] (str (if flag nil x)))")
        shadow (parse/parse-string "src/shadow.clj" "(ns shadow (:refer-clojure :exclude [str]))
(defn str [x] x)
(str nil)
(clojure.core/str nil)")
        renamed (parse/parse-string "src/renamed.clj" "(ns renamed (:refer-clojure :rename {str render}))
(render nil)")
        opts {:levels {'TSP820-01 :warning}}
        run #(check/check-files [api shadow renamed] %)
        lint #(filterv (fn [d] (= "TSP820-01" (:code d))) (:diagnostics %))
        warnings (lint (run opts))
        strict (lint (run (assoc opts :strict-nil true)))]
    (is (= [["src/api.clj" 5] ["src/api.clj" 8] ["src/api.clj" 13] ["src/api.clj" 24]
            ["src/renamed.clj" 2] ["src/shadow.clj" 4]]
           (mapv (juxt :file (comp :row :pos)) warnings))
        (pr-str warnings))
    (is (= warnings strict))
    (is (every? #(= :warning (:severity %)) warnings))
    (is (= [:error :error :error :error :error :error]
           (mapv :severity (lint (run {:levels {'TSP820-01 :error}})))))
    (is (empty? (lint (run {}))))
    (is (empty? (lint (run {:levels {'TSP820-01 :off}}))))
    (is (not-any? #(= "TSP2578" (:code %)) (:diagnostics (run opts))))
    (let [diagnostic (nth warnings 3)
          json (main/diag->json diagnostic)]
      (is (= {:start [24 6] :end [24 9]} (:range json)))
      (is (= (:id diagnostic) (:id json)))
      (is (not (contains? json :fixes))))))
