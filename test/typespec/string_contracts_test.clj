(ns typespec.string-contracts-test
  (:require [clojure.test :refer :all]
            [clojure.string :as str]
            [typespec.check :as check]
            [typespec.edits :as edits]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.externs-regression-test :refer [project]]))

(defn diagnostics [form]
  (let [out (atom nil)]
    (project (str "(ns app (:require [clojure.string :as s :refer [join replace blank?]]))\n" form)
             "{}" {} #(reset! out (:diagnostics %)))
    @out))

(deftest accepted-contracts
  (doseq [form ["(s/upper-case (StringBuilder. \"ab\"))"
                "(s/lower-case (StringBuilder. \"AB\"))"
                "(s/capitalize (StringBuilder. \"ab\"))"
                "(s/trim (StringBuilder. \" ab \"))"
                "(s/reverse (StringBuilder. \"ab\"))"
                "(blank? nil)" "(blank? false)" "(s/blank? (StringBuilder.))"
                "(s/split (StringBuilder. \"a,b\") #\",\")"
                "(s/split \"a,b\" #\",\" 2)"
                "(s/split \"a,b\" #\",\" 1.5)"
                "(s/split-lines (StringBuilder. \"a\\nb\"))"
                "(s/starts-with? (StringBuilder. \"ab\") \"a\")"
                "(s/ends-with? (StringBuilder. \"ab\") \"b\")"
                "(s/includes? (StringBuilder. \"ab\") (StringBuilder. \"b\"))"
                "(s/upper-case (slurp (java.io.StringReader. \"ab\")))"
                "(s/upper-case (clojure.core/slurp (java.io.File. \"body.txt\") :encoding \"UTF-8\"))"
                "(join nil)" "(join [1 nil :a])" "(join #{1 2})" "(join '(1 2))"
                "(join {:a 1})" "(join (range 2))" "(join \"ab\")"
                "(join (StringBuilder. \"ab\"))"
                "(join (java.util.ArrayList.))" "(join (java.util.HashMap.))"
                "(join 42 [1 2])" "(join nil [1 2])"
                "(join (Object.) [1 2])" "(str (Object.))" "(str (new Object))"
                "(replace \"abc\" \\a \\x)"
                "(replace (StringBuilder. \"abc\") (StringBuilder. \"a\") (StringBuilder. \"x\"))"
                "(replace \"abc\" #\"a\" (StringBuilder. \"x\"))"
                "(replace \"b\" #\"(a)?b\" (fn [groups] (str groups)))"
                "(replace \"a\" #\"a\" (fn [match] \"x\"))"]]
    (let [ds (diagnostics form)]
      (is (empty? ds) (str form " => " (pr-str ds))))))

(deftest rejected-contracts
  (doseq [form ["(s/upper-case nil)" "(s/lower-case nil)" "(s/capitalize nil)"
                "(s/trim nil)" "(s/reverse 42)" "(blank? true)" "(blank? 0)"
                "(join 42)" "(join false)" "(join (Object.))" "(join (new Object))"
                "(join (java.lang.Object.))" "(join (new java.lang.Object))"
                "(s/split \"abc\" \",\")" "(s/split nil #\",\")"
                "(s/split \"abc\" #\",\" \"1.5\")" "(s/split-lines nil)"
                "(s/starts-with? \"abc\" (StringBuilder. \"a\"))"
                "(s/ends-with? \"abc\" nil)" "(s/includes? nil \"a\")"
                "(replace \"abc\" \\a \"x\")" "(replace \"abc\" \"a\" \\x)"
                "(replace \"abc\" nil \"x\")" "(replace \"abc\" #\"a\" 42)"
                "(replace \"abc\" #\"a\" (fn [x] 42))"
                "(replace \"abc\" #\"a\" (fn [x] nil))"
                "(replace \"abc\" #\"a\" (fn [x] (StringBuilder. \"x\")))"
                "(join)" "(join 1 2 3)" "(s/split \"abc\")"
                "(replace \"abc\" \"a\")" "(s/blank? nil nil)"
                "(slurp)" "(spit \"body.txt\")"
                "(inc (slurp (java.io.StringReader. \"ab\")))"]]
    (let [ds (diagnostics form)]
      (is (some #(and (= :error (:severity %))
                      (#{"TSP2345" "TSP2554" "TSP2322"} (:code %))) ds)
          (str form " => " (pr-str ds))))))

(deftest substring-predicates-stringify-only-the-receiver
  (let [api (parse/parse-string
             "source.clj"
             "(ns source (:require [clojure.spec.alpha :as s]))
(s/fdef flag :args (s/cat) :ret boolean?)
(defn flag [] false)")
        client (parse/parse-string
                "client.clj"
                "(ns client (:require [source :as source] [clojure.string :as s]))
(s/starts-with? 42 \"4\")
(s/ends-with? :ready \"dy\")
(s/includes? (source/flag) (StringBuilder. \"als\"))
(s/starts-with? nil \"\")
(s/ends-with? \"abc\" (StringBuilder. \"c\"))
(s/includes? \"abc\" :a)")
        ds (:diagnostics (check/check-files [api client] {:strict-nil true}))]
    (is (= [[5 "TSP2345"] [6 "TSP2345"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) ds))
        (pr-str ds)))
  (is (str/starts-with? 42 "4"))
  (is (str/ends-with? :ready "dy"))
  (is (str/includes? false (StringBuilder. "als")))
  (is (thrown? NullPointerException (str/starts-with? nil "")))
  (is (thrown? ClassCastException (str/ends-with? "abc" (StringBuilder. "c"))))
  (is (thrown? ClassCastException (str/includes? "abc" :a))))

(deftest case-conversions-stringify-nonnil-values
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef display-flag :args (s/cat) :ret boolean?)
(defn display-flag [] false)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as s]))
(s/upper-case :label)
(s/upper-case (a/display-flag))
(s/lower-case 42)
(s/capitalize :HELLO)
(s/lower-case nil)
(s/reverse 42)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= [":LABEL" "FALSE" "42" ":hello"]
         [(str/upper-case :label) (str/upper-case false) (str/lower-case 42) (str/capitalize :HELLO)]))
  (is (thrown? NullPointerException (str/lower-case nil)))
  (is (thrown? ClassCastException (str/reverse 42))))

(deftest blank-accepts-false-from-another-namespace
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef disabled :args (s/cat) :ret false?)
(defn disabled [] false)
(s/fdef flag :args (s/cat) :ret boolean?)
(defn flag [] true)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as s]))
(s/blank? (a/disabled))
(s/blank? (a/flag))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 3 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (true? (str/blank? false)))
  (is (thrown? ClassCastException (str/blank? true))))

(deftest join-consumes-primitive-and-reference-arrays
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.string :as str]))
(defn ^String render [^String/1 parts] (str/join \",\" parts))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(a/render (into-array String [\"a\" \"b\"]))
(str/join (int-array [1 2]))
(str/join \",\" (long-array [1 2]))
(str/join (into-array Object [:k 2]))
(str/join nil)
(str/join 42)
(str/join \",\" (java.util.Date.))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= ["12" "1,2" ":k2" ""]
         [(str/join (int-array [1 2])) (str/join "," (long-array [1 2]))
          (str/join (into-array Object [:k 2])) (str/join nil)]))
  (is (thrown? IllegalArgumentException (str/join 42))))

(deftest join-propagates-utf16-widths-and-collection-bounds
  (let [source (parse/parse-string "join.clj"
                 "(ns joined (:require [clojure.string :as str :refer [join]] [clojure.spec.alpha :as s]))
(count (join \"😀\" [\"a\" nil \"é\"]))
(count (str/join \"😀\"))
(count (str/join \"-\" \"😀\"))
(count (str/join nil [\"a\" \"😀\"]))
(count (str/join nil))
(count (str/join [1 false :x]))
(count (str/join (Object.) [\"abc\"]))
(str/join [(Object.)])
(count (str/join ^java.util.List [\"abc\"]))
(defn bounded {:t/sig '[(s/coll-of #{\"xy\"} :kind vector? :min-count 2 :max-count 4) :-> (s/int-in 5 12)]} [items]
  (count (str/join \",\" items)))
(defn overflow {:t/sig '[(s/coll-of #{\"ab\"} :kind vector? :min-count 1073741824) :-> any?]} [items]
  (str/join items))")
        rebound (parse/parse-string "rebound-join.clj"
                  "(ns rebound-join (:require [clojure.string :as str]))
(str/join [\"abc\"])
(with-redefs [clojure.core/str (fn [& _] \"replacement\")] nil)")
        result (check/check-files [source] {})
        rebound-result (check/check-files [rebound] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["6" "2" "3" "3" "0" "8" "3" "string?" "int?"]
           (mapv #(main/type-at result "join.clj" % 1) (range 2 11))))
    (is (= "(s/int-in 5 12)" (main/type-at result "join.clj" 12 3)))
    (is (= "t/never" (main/type-at result "join.clj" 14 3)))
    (is (= "string?" (main/type-at rebound-result "rebound-join.clj" 2 1))))
  (is (= [6 2 3 3] (mapv count [(str/join "😀" ["a" nil "é"])
                                 (str/join "😀")
                                 (str/join "-" "😀")
                                 (str/join nil ["a" "😀"])]))))

(deftest stringification-preserves-literal-and-ranged-widths
  (let [source (parse/parse-string "stringify.clj"
                 "(ns stringify (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/def ::prefix (s/and string? #(<= 3 (count %))))
(count (str :a 'thing false nil 17))
(count (apply str [nil -7 :tag]))
(defn decimal {:t/sig '[(s/int-in -99 200) :-> (s/int-in 4 7)]} [n]
  (count (str \"id=\" n)))
(defn decimals {:t/sig '[(s/int-in -99 200) :-> (s/int-in 3 8)]} [n]
  (count (str/join \",\" (repeat 2 n))))
(defn prefix {:t/sig '[any? :-> ::prefix]} [x]
  (str \"abc\" x))
(defn width {:t/sig '[any? :-> (s/int-in 3 2147483648)]} [x]
  (count (str \"abc\" x)))")
        result (check/check-files [source] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["14" "6"] (mapv #(main/type-at result "stringify.clj" % 1) [3 4])))
    (is (= ["(s/int-in 4 7)" "(s/int-in 3 8)" "(s/int-in 3 2147483648)"]
           (mapv #(main/type-at result "stringify.clj" % 3) [6 8 12]))))
  (is (= [6 4 6] (mapv #(count (str "id=" %)) [-99 0 199]))))

(deftest generated-symbols-have-a-nonempty-name
  (let [source (parse/parse-string "generated.clj"
                 "(ns generated)
(defn accept {:t/sig '[[:string {:min 1}] :-> string?]} [text] text)
(defn default-symbol [] (accept (str (gensym))))
(defn empty-prefix [] (accept (str (gensym \"\"))))
(defn qualified [] (accept (name (gensym \"context/\"))))
(defn empty-symbol [] (accept (str (symbol \"\"))))
(defn either {:t/sig '[boolean? :-> string?]} [flag]
  (accept (str (if flag (gensym \"\") (symbol \"\")))))
(defn opaque {:t/sig '[boolean? symbol? :-> string?]} [flag other]
  (accept (str (if flag (gensym) other))))
(defn reversed {:t/sig '[boolean? symbol? :-> string?]} [flag other]
  (accept (str (if flag other (gensym)))))")
        rebound (parse/parse-string "rebound.clj"
                  "(ns rebound)
(defn accept {:t/sig '[[:string {:min 1}] :-> string?]} [text] text)
(with-redefs [clojure.core/gensym (fn ([] (symbol \"\")) ([_] (symbol \"\")))]
  (accept (str (gensym))))")]
    (doseq [opts [{} {:strict-nil true}]]
      (let [issues (:diagnostics (check/check-files [source] opts))
            rebound-issues (:diagnostics (check/check-files [rebound] opts))]
        (is (= [[6 "TSP2345"] [8 "TSP210-01"] [10 "TSP210-01"] [12 "TSP210-01"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))
        (is (= [[4 "TSP210-01"]] (mapv (juxt (comp :row :pos) :code) rebound-issues))
            (pr-str rebound-issues)))))
  (is (every? seq [(str (gensym)) (str (gensym "")) (name (gensym "context/"))]))
  (is (= "" (str (symbol "")))))

(deftest trimming-variants-check-char-sequences-and-return-strings
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef trim-left :args (s/cat :text java.lang.CharSequence) :ret string?)
(defn trim-left [text] (str/triml text))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/trim (a/trim-left (StringBuilder. \" a\")))
(str/trim (str/trimr (StringBuilder. \"a \")))
(str/trim (str/trim-newline (StringBuilder. \"a\\n\\r\")))
(str/triml 42)
(str/trimr nil)
(str/trim-newline false)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= ["a" "a" "a"] [(str/triml (StringBuilder. " a")) (str/trimr (StringBuilder. "a "))
                        (str/trim-newline (StringBuilder. "a\n\r"))]))
  (is (thrown? ClassCastException (str/triml 42)))
  (is (thrown? NullPointerException (str/trimr nil))))

(deftest reverse-and-trim-preserve-proven-utf16-lengths
  (let [source (parse/parse-string "widths.clj" "(ns widths (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(count (str/reverse \"a😀b\"))
(count (str/trim \"\\u2003a😀\\u2003\"))
(count (str/triml \"\\u2003😀 \\n\"))
(count (str/trimr \"\\u2003😀 \\n\"))
(count (str/trim-newline \"😀 \\r\\n\\r\"))
(count (str/trim \"\\u00a0\"))
(count (str/trim \"\\u2003\\t\"))
(str/reverse (StringBuilder. \"text\"))
(s/def ::bounded (s/and string? #(<= 2 (count %) 4)))
(s/def ::at-least-two (s/and string? #(<= 2 (count %))))
(s/def ::at-most-four (s/and string? #(<= (count %) 4)))
(defn reverse-bounded {:t/sig '[::bounded :-> ::bounded]} [text] (str/reverse text))
(defn reverse-minimum {:t/sig '[::at-least-two :-> ::at-least-two]} [text] (str/reverse text))
(defn trim-bounded {:t/sig '[::bounded :-> ::at-most-four]} [text] (str/trim text))
(defn trim-left {:t/sig '[::bounded :-> ::at-most-four]} [text] (str/triml text))
(defn trim-right {:t/sig '[::bounded :-> ::at-most-four]} [text] (str/trimr text))
(defn trim-end {:t/sig '[::bounded :-> ::at-most-four]} [text] (str/trim-newline text))
(defn loses-minimum {:t/sig '[::bounded :-> ::bounded]} [text] (str/trim text))")
        result (check/check-files [source] {})]
    (is (= ["4" "3" "4" "3" "3" "1" "0" "string?"]
           (mapv #(main/type-at result "widths.clj" % 1) (range 2 10))))
    (is (= [[19 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (let [source (parse/parse-string "rebound.clj" "(ns rebound (:require [clojure.string :as str]))
(with-redefs-fn {#'str/trim (fn [_] :replacement)} (fn [] nil))
(str/trim \"text\")")
        result (check/check-files [source] {})]
    (is (= "t/unknown" (main/type-at result "rebound.clj" 3 1))))
  (is (= "b😀a" (str/reverse "a😀b")))
  (is (= [3 4 3 3 1]
         (mapv count [(str/trim "\u2003a😀\u2003") (str/triml "\u2003😀 \n")
                      (str/trimr "\u2003😀 \n") (str/trim-newline "😀 \r\n\r")
                      (str/trim "\u00a0")]))))

(deftest replace-keeps-utf16-length-for-equal-width-literal-replacements
  (let [source (parse/parse-string "widths.clj" "(ns widths (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(count (str/replace \"a😀a\" \\a \\b))
(count (str/replace \"ab😀ab\" \"ab\" \"😀\"))
(count (str/replace \"a\" #\"a\" \"long\"))
(count (str/replace \"a\" \"a\" \"long\"))
(s/def ::bounded (s/and string? #(<= 2 (count %) 4)))
(defn substitute {:t/sig '[::bounded :-> ::bounded]} [text] (str/replace text \\a \\b))")
        result (check/check-files [source] {})]
    (is (= ["4" "6" "int?" "int?"]
           (mapv #(main/type-at result "widths.clj" % 1) (range 2 6))))
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result))))
  (is (= [4 6] (mapv count [(str/replace "a😀a" \a \b) (str/replace "ab😀ab" "ab" "😀")]))))

(deftest replace-first-checks-replacement-types-by-match-kind
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef label :args (s/cat :v some?) :ret string?)
(defn label [value] (str/replace-first value \"x\" \"_\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/trim (a/label :x))
(str/replace-first \"abc\" \\a nil)
(str/replace-first \"abc\" \"a\" 42)
(str/replace-first \"abc\" #\"a\" (fn [_] \"x\"))
(str/replace-first \"abc\" \"a\" nil)
(str/replace-first \"abc\" #\"a\" (fn [_] 42))
(str/replace-first \"abc\" 42 \"x\")
(str/replace-first nil \\a \\x)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= "bc" (str/replace-first "abc" \a nil)))
  (is (= "42bc" (str/replace-first "abc" "a" 42)))
  (is (= "xbc" (str/replace-first "abc" #"a" (fn [_] "x"))))
  (is (thrown? NullPointerException (str/replace-first "abc" "a" nil)))
  (is (thrown? ClassCastException (str/replace-first "abc" #"a" (fn [_] 42)))))

(deftest regex-replacements-use-the-known-match-shape
  (let [patterns (parse/parse-string "patterns.clj" "(ns patterns)
(def simple #\"b\")
(def captured (re-pattern \"(a)?b\"))")
        api (parse/parse-string "api.clj" "(ns api (:require [patterns :as p] [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef replace-text :args (s/cat :text string?) :ret string?)
(defn replace-text [text] (str/replace text p/simple (fn [match] (subs match 0))))
(s/fdef word :args (s/cat :match string?) :ret string?)
(defn word [match] (str/upper-case match))
(s/fdef grouped :args (s/cat :match (s/tuple string? (s/nilable string?))) :ret string?)
(defn grouped [[full piece]] (str full (or piece \"\")))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [patterns :as p] [clojure.string :as str]))
(a/replace-text \"b\")
(str/replace-first \"b\" p/simple a/word)
(str/replace \"b\" p/captured a/grouped)
(str/replace \"b\" p/captured (fn [[full _]] (str/trim full)))
(str/replace \"b\" p/captured (fn [[_ piece]] (str/trim piece)))
(str/replace \"b\" p/captured (fn [groups] (str (nth groups 5))))
(str/replace-first \"b\" p/captured a/word)
(str/replace \"b\" p/simple a/grouped)
(str/replace \"b\" p/captured \"$1\")
(str/replace-first \"b\" p/simple (fn [_] (StringBuilder. \"not String\")))")
        issues (:diagnostics (check/check-files [client api patterns] {}))]
    (is (= [[6 "TSP2531"] [7 "TSP330-02"] [8 "TSP2345"] [9 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (every? #(= "client.clj" (:file %)) issues))
    (is (re-find #"\(s/tuple string\? \(s/nilable string\?\)\)" (:message (nth issues 2)))))
  (is (= "B" (str/replace "b" #"b" str/upper-case)))
  (is (= "B" (str/replace-first "b" #"(a)?b" (fn [[whole part]] (str/upper-case (or part whole))))))
  (is (thrown? NullPointerException (str/replace "b" #"(a)?b" (fn [[_ part]] (str/trim part))))))

(deftest literal-regex-alternatives-check-maps-used-as-replacements
  (let [api (parse/parse-string "api.clj" "(ns api)
(defn replacements [] {\"\\n\" \"\\\\n\" \"\\t\" \"\\\\t\"})")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(defn replace-escapes [^String text] (str/replace text #\"\\n|\\t\" (a/replacements)))
(str/replace-first \"a\\n\\tb\" #\"\\n|\\t\" {\"\\n\" \"newline\"})
(str/replace \"a\\n\\tb\" #\"\\n|\\t\" {\"\\n\" \"newline\"})
(str/replace \"plain\" #\"\\n\" {})
(str/replace \"a|b\" #\"a\\|b\" {\"a|b\" \"joined\"})
(str/replace \"\\n\" #\"\\n\" {\"\\n\" 42})")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= "newline\tb" (str/replace-first "\n\tb" #"\n|\t" {"\n" "newline"})))
  (is (thrown? NullPointerException (str/replace "\n\t" #"\n|\t" {"\n" "newline"})))
  (is (thrown? ClassCastException (str/replace "\n" #"\n" {"\n" 42}))))

(deftest string-index-contracts-check-search-inputs-and-nullable-results
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef needle-index :args (s/cat :text some? :needle char?) :ret (s/nilable int?))
(defn needle-index [text needle] (str/index-of text needle))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(when-some [i (a/needle-index :text \\t)] (inc i))
(when-some [i (str/last-index-of (StringBuilder. \"aaa\") \"a\" 1.5)] (inc i))
(inc (str/index-of \"abc\" \"missing\"))
(str/index-of \"abc\" (StringBuilder. \"a\"))
(str/last-index-of \"abc\" \"a\" \"0\")
(str/index-of nil \\a)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2531"] ["client.clj" 5 "TSP2345"]
            ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= 1 (str/index-of :text \t)))
  (is (= 1 (str/last-index-of (StringBuilder. "aaa") "a" 1.5)))
  (is (nil? (str/index-of "abc" "missing")))
  (is (thrown? ClassCastException (str/index-of "abc" (StringBuilder. "a")))))

(deftest string-search-preserves-exact-indices-and-bounds-through-callables
  (let [file "search.clj"
        source "(ns search (:require [clojure.string :as str] [clojure.spec.alpha :as s]))
(str/index-of \"😀ab\" \"ab\")
(str/index-of \"ab\" \"missing\")
(str/last-index-of \"abba\" \"a\")
(let [find-index str/index-of] (apply find-index [\"abba\" \"b\" 2]))
((partial str/last-index-of \"abba\" \"a\") -1)
((comp inc str/index-of) \"ab\" \"b\")
(str/index-of \"ab\" \"\" 4294967297)
(s/def ::short (s/and string? #(<= 1 (count %) 3)))
(s/fdef bounded :args (s/cat :text ::short) :ret (s/nilable (s/int-in 0 3)))
(defn bounded [text]
  (str/index-of text \"a\"))
(s/fdef too-long :args (s/cat :text ::short) :ret nil?)
(defn too-long [text]
  (str/last-index-of text \"long\"))"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["2" "nil?" "3" "2" "nil?" "2" "1"]
           (mapv #(main/type-at result file % 1) (range 2 9)))))
  (is (= 2 (str/index-of "😀ab" "ab")))
  (is (= 1 (str/index-of "ab" "" 4294967297))))

(deftest string-search-with-characters-and-explicit-offsets
  (let [file "offsets.clj"
        source "(ns offsets (:require [clojure.string :as str]))
(str/index-of \"😀ab\" \\a)
(str/last-index-of \"aba\" \\a 1)
(str/index-of \"abb\" \\a 1)
(defn forward {:t/sig '[string? string? :-> int?]} [s n]
  (if (str/includes? s n) (str/index-of s n 0) -1))
(defn wrapped {:t/sig '[string? :-> int?]} [s]
  (if (str/starts-with? s \"a\") (str/index-of s \\a 4294967296) -1))
(defn backward {:t/sig '[string? :-> int?]} [s]
  (if (str/includes? s \"b\") (str/last-index-of s \"b\" 2147483647) -1))
(defn missed {:t/sig '[string? :-> nil?]} [s]
  (str/last-index-of s \"a\" -1))
(defn partial-search {:t/sig '[string? :-> any?]} [s]
  (when (str/includes? s \"b\") (inc (str/last-index-of s \"b\" 0)))
  (when (str/includes? s \"b\") (inc (str/index-of s \"b\" 4294967297))))"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (= ["2" "0" "nil?"] (mapv #(main/type-at result file % 1) [2 3 4])))
    (is (= [[14 "TSP2531"] [15 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest missing-string-index-explains-the-nil-path
  (let [source "(ns missing-index (:require [clojure.string :as text]))
(defn find-separator {:t/sig '[string? :-> any?]} [s]
  (let [i (text/index-of s \":\")
        j (text/last-index-of s \":\")]
    (pos? i)
    (inc j)))"
        result (check/check-files [(parse/parse-string "missing.clj" source)] {})]
    (is (= [#{:search-miss} #{:search-miss}] (mapv :reasons (:diagnostics result))))
    (is (= ["i may be nil: text/index-of returns nil when no match is found"
            "j may be nil: text/last-index-of returns nil when no match is found"]
           (mapv :message (:diagnostics result))))))

(deftest string-search-refinement-respects-replaced-and-shadowed-functions
  (let [file "rebound-search.clj"
        source "(ns rebound-search (:require [clojure.string :as str]))
(alter-var-root #'str/index-of (constantly (constantly 42)))
(str/index-of \"a\" \"a\")
(let [last-index-of (fn [& _] :other)] (last-index-of \"a\" \"a\"))
(str/last-index-of \"ab\" \"b\")"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (= ["t/unknown" ":other" "1"]
           (mapv #(main/type-at result file % 1) [3 4 5])))))

(deftest substring-guards-prove-a-match-for-the-same-strings
  (let [file "guarded-search.clj"
        source "(ns guarded-search (:require [clojure.string :as str]))
(defn included {:t/sig '[string? string? :-> int?]} [text needle]
  (if (str/includes? text needle) (str/index-of text needle) -1))
(defn suffix {:t/sig '[string? :-> int?]} [text]
  (if (str/ends-with? text \"/\") (str/last-index-of text \"/\") -1))
(defn prefix {:t/sig '[string? :-> int?]} [text]
  (let [matches? (str/starts-with? text \"x\")]
    (if matches? (str/index-of text \"x\") -1)))
(defn offset {:t/sig '[string? string? :-> any?]} [text needle]
  (when (str/includes? text needle) (inc (str/index-of text needle 3))))
(defn shadowed {:t/sig '[string? string? :-> any?]} [text needle]
  (when (str/includes? text needle)
    (let [needle (str needle \"x\")] (inc (str/last-index-of text needle)))))
(defn disjunction {:t/sig '[string? string? boolean? :-> any?]} [text needle flag]
  (when (or (str/includes? text needle) flag) (inc (str/index-of text needle))))
(defn mutable [^StringBuilder text]
  (when (str/includes? text \"x\")
    (.setLength text 0)
    (inc (str/index-of text \"x\"))))
(defn arbitrary {:t/sig '[any? :-> any?]} [text]
  (when (str/includes? text \"x\") (inc (str/index-of text \"x\"))))
(defn after-check {:t/sig '[string? string? :-> int?]} [text needle]
  (when-not (str/includes? text needle) (throw (IllegalArgumentException.)))
  (str/index-of text needle))"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (= [[10 "TSP2531"] [13 "TSP2531"] [15 "TSP2531"] [19 "TSP2531"] [21 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest substring-guards-respect-rebound-predicates-and-negation
  (let [file "guard-redefs.clj"
        source "(ns guard-redefs (:require [clojure.string :as str]))
(defn predicate-changed {:t/sig '[string? string? :-> any?]} [text needle]
  (with-redefs [str/includes? (constantly true)]
    (when (str/includes? text needle) (inc (str/index-of text needle)))))
(defn negation-changed {:t/sig '[string? string? :-> any?]} [text needle]
  (with-redefs [clojure.core/not (constantly false)]
    (if-not (str/starts-with? text needle) nil (inc (str/index-of text needle)))))"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (= [[4 "TSP2531"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest substring-tests-refine-absence-and-exact-positions
  (let [file "substring-results.clj"
        source "(ns substring-results (:require [clojure.string :as str] [clojure.spec.alpha :as s]))
(defn no-match {:t/sig '[string? string? int? :-> nil?]} [text needle from]
  (if (str/includes? text needle)
    nil
    (str/last-index-of text needle from)))
(defn prefix-position {:t/sig '[string? :-> #{0}]} [text]
  (if (str/starts-with? text \"a\") (str/index-of text \"a\") 0))
(s/def ::text (s/and string? #(= (count %) 4)))
(s/fdef suffix-position :args (s/cat :text ::text) :ret #{2})
(defn suffix-position [text]
  (if (str/ends-with? text \"ab\") (str/last-index-of text \"ab\") 2))
(defn joined {:t/sig '[string? string? :-> int?]} [text needle]
  (if (or (str/starts-with? text needle) (str/ends-with? text needle))
    (str/index-of text needle)
    -1))
(defn not-a-suffix {:t/sig '[string? :-> (s/nilable int?)]} [text]
  (when-not (str/ends-with? text \"a\") (str/index-of text \"a\")))
(defn after-prefix {:t/sig '[string? :-> any?]} [text]
  (when (str/starts-with? text \"a\") (inc (str/index-of text \"a\" 1))))"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (= [[19 "TSP2531"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "(s/nilable int?)" (main/type-at result file 17 39)))))

(deftest quoted-replacement-converts-non-nil-inputs-to-strings
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef literal-replacement :args (s/cat :value some?))
(defn literal-replacement [value] (str/re-quote-replacement value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/trim (a/literal-replacement \"$1\"))
(str/replace \"abc\" #\"b\" (str/re-quote-replacement (StringBuilder. \"$1\")))
(str/re-quote-replacement 42)
(a/literal-replacement nil)
(inc (a/literal-replacement \"$1\"))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= "a$1c" (str/replace "abc" #"b" (str/re-quote-replacement (StringBuilder. "$1")))))
  (is (= "42" (str/re-quote-replacement 42)))
  (is (thrown? NullPointerException (str/re-quote-replacement nil))))

(deftest escape-checks-character-mappers-and-allows-empty-text
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef escape :args (s/cat :text (s/nilable (partial instance? CharSequence))) :ret string?)
(defn escape [text] (str/escape text {\\< \"&lt;\" \\> \"&gt;\"}))
(s/fdef convert :args (s/cat :value char?) :ret any?)
(defn convert [value] (str value))
(s/fdef incompatible :args (s/cat :value int?) :ret string?)
(defn incompatible [value] (str value))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(str/trim (a/escape (StringBuilder. \"<x>\")))
(str/escape \"abc\" a/convert)
(str/escape \"abc\" a/incompatible)
(str/escape \"abc\" (fn [ch] (.charValue ch)))
(str/escape \"abc\" (fn [ch] (inc ch)))
(str/escape \"abc\" (fn [_ _] :bad))
(str/escape \"abc\" [])
(str/escape \"abc\" 42)
(str/escape \"abc\" nil)
(str/escape :bad {})
(str/escape [1] {})
(str/escape \"abc\" #{\\a})
(str/escape \"abc\" :missing)
(str/escape nil nil)
(str/escape \"\" 42)
(str/escape \"\" (fn [_ _] :unused))
(str/escape \"abc\")")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 3 "TSP2531"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP7023"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2554"] ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]
            ["client.clj" 10 "TSP2345"] ["client.clj" 11 "TSP2345"] ["client.clj" 12 "TSP2345"]
            ["client.clj" 15 "TSP2345"] ["client.clj" 18 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= "a42c" (str/escape "abc" {\a false \b 42})))
  (is (= "" (str/escape "" 42)))
  (is (thrown? NullPointerException (str/escape nil {})))
  (is (thrown? IllegalArgumentException (str/escape "abc" []))))

(deftest split-checks-jvm-int-casts-and-propagates-limit-bounds
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef head-one :args (s/cat :text string?) :ret (s/tuple string?))
(defn head-one [text] (str/split text #\",\" 1.5))
(s/fdef wrong-two :args (s/cat :text string?) :ret (s/tuple string? string?))
(defn wrong-two [text] (str/split text #\",\" 1))
(s/fdef take-first :args (s/cat :text string?) :ret string?)
(defn take-first [text] (first (str/split text #\",\" -1)))
(defn limited [^CharSequence text] (str/split text #\",\" 2))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(a/head-one \"a,b\")
(a/take-first \"a,b\")
(nth (a/limited \"a,b\") 2)
(str/split \"a,b,c\" #\",\" 5/2)
(str/split \"a,b,c\" #\",\" 2M)
(str/split \"a,b,c\" #\",\" \"2\")
(str/split \"a,b,c\" #\",\" \\u0002)
(str/split \"a,b,c\" #\",\" 2147483648)
(str/split \"a,b,c\" #\",\" ##Inf)
(str/split \",\" #\",\" ##NaN)
(str/split \",\" #\",\" 0.5)")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 5 "TSP330-01"] ["client.clj" 4 "TSP330-02"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]
            ["client.clj" 9 "TSP2345"] ["client.clj" 10 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues))
    (is (re-find #"JVM int: 2147483648" (:message (nth issues 4)))))
  (is (= ["a,b"] (str/split "a,b" #"," 1.5)))
  (is (= ["" ""] (str/split "," #"," -1)))
  (is (= [] (str/split "," #"," 0.5)))
  (is (thrown? ArithmeticException (str/split "a,b" #"," 2147483648))))

(deftest literal-splits-check-exact-positions-and-dropped-trailing-fields
  (let [source "(ns fields (:require [clojure.string :as str]))
(nth (str/split \"a,b\" #\",\") 1)
(nth (str/split \"a,b\" #\",\") 2)
(nth (str/split \"a,\" #\",\") 1)
(nth (str/split \"a,\" #\",\" -1) 1)
(let [[_ x] (str/split \"a,b\" #\",\" 2)] (re-matches #\"x\" x))
(let [[_ x] (str/split \"a\" #\",\" 2)] (re-matches #\"x\" x))
(nth (str/split \"a:b,c\" #\":|,\" 2) 1)
(nth (str/split \"a:b,c\" #\":|,\" 2) 2)
(nth (str/split \"a.b\" #\"\\.\" 0) 2)
(nth (str/split \"a,b\" #\",+\") 3)
(let [split (fn [_ _] [1 2 3])] (nth (split \"a\" #\",\") 2))"
        file (parse/parse-string "fields.clj" source)]
    (doseq [strict? [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict?}))]
        (is (= [[3 "TSP330-02"] [4 "TSP330-02"] [7 "TSP2531"] [9 "TSP330-02"] [10 "TSP330-02"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))
    (is (= ["a"] (str/split "a," #",")))
    (is (= ["a" ""] (str/split "a," #"," -1)))
    (is (= ["a" "b,c"] (str/split "a:b,c" #":|," 2)))))

(deftest literal-line-splits-and-local-strings-preserve-exact-positions
  (let [source (str "(ns lines (:require [clojure.string :as str]))
(nth (str/split-lines \"one\\r\\ntwo\\n\") 1)
(nth (str/split-lines \"one\\r\\ntwo\\n\") 2)
(nth (str/split-lines \"\\n\") 0)
(nth (str/split-lines \"\") 0)
(let [s \"one,two\"] (nth (str/split s #\",\") 2))
(let [s \"one\\ntwo\"] (nth (str/split-lines s) 2))
(let [split-lines (fn [_] [1 2])] (nth (split-lines \"one\") 1))
(nth (str/split-lines " (pr-str (apply str (repeat 65 "x\n"))) ") 65)
(nth (str/split-lines " (pr-str (apply str (repeat 4097 "x"))) ") 1)")
        file (parse/parse-string "lines.clj" source)
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[3 "TSP330-02"] [4 "TSP330-02"] [6 "TSP330-02"] [7 "TSP330-02"] [9 "TSP330-02"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= ["one" "two"] (str/split-lines "one\r\ntwo\n")))
    (is (= [] (str/split-lines "\n")))
    (is (= [""] (str/split-lines ""))))
  (is (empty? (diagnostics "(with-redefs [s/split-lines (fn [_] [\"a\" \"b\"])]
                            (nth (s/split-lines \"one\") 1))"))))

(deftest spit-returns-nil
  (is (= ["TSP2531"] (mapv :code (diagnostics "(subs (spit (java.io.StringWriter.) \"ab\") 0)"))))
  (let [writer (java.io.StringWriter.)]
    (is (nil? (spit writer "text")))
    (is (= "text" (.toString writer)))))

(deftest regex-find-infers-nullable-matches-and-capture-positions
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef head :args (s/cat :source java.lang.CharSequence) :ret (s/nilable string?))
(defn head [source] (re-find #\"[^-]+\" source))
(s/fdef groups :args (s/cat :source java.lang.CharSequence) :ret (s/nilable (s/tuple string? (s/nilable string?))))
(defn groups [source] (re-find #\"(a)?b\" source))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(when-some [head (a/head (StringBuilder. \"part-2\"))] (str/trim head))
(when-let [[whole optional] (re-find #\"(a)?b\" \"b\")] (str/trim whole))
(when-let [head (re-find #\"(?:x)+\" \"xx\")] (str/trim head))
(when-let [[whole optional] (re-find #\"(a)?b\" \"b\")] (str/trim optional))
(str/trim (re-find #\"x\" \"empty\"))
(re-find \"x\" \"x\")
(re-find #\"x\" 42)
(re-find #\"x\")
(re-find (re-matcher #\"(x)\" \"x\"))
(when-let [[whole optional] (a/groups \"b\")] (str/trim whole))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2531"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2345"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= "part" (re-find #"[^-]+" (StringBuilder. "part-2"))))
  (is (= ["b" nil] (re-find #"(a)?b" "b")))
  (is (= "xx" (re-find #"(?:x)+" "xx")))
  (is (nil? (re-find #"x" "empty")))
  (is (thrown? ClassCastException (re-find #"x" 42))))

(deftest regex-find-keeps-captures-from-a-fresh-matcher
  (let [file (parse/parse-string "matcher.clj" "(ns matcher (:require [clojure.spec.alpha :as s]))
(s/fdef non-null :args (s/cat :value some?))
(defn non-null [value] value)
(when-let [[whole capture] (re-find (re-matcher #\"(x)\" \"x\"))] (subs capture 0))
(when-let [[whole capture] (re-find (java.util.regex.Pattern/.matcher #\"(x)\" \"x\"))] (subs capture 0))
(when-let [whole (re-find (re-matcher #\"x\" \"x\"))] (subs whole 0))
(when-let [[whole capture] (re-find (re-matcher #\"(x)?y\" \"y\"))] (subs capture 0))
(let [matcher (re-matcher #\"(x)\" \"x\")]
  (.matches matcher)
  (non-null (re-groups matcher)))
(let [matcher (re-matcher #\"(x)\" \"x\")]
  (.usePattern matcher #\"x\")
  (when-let [[whole capture] (re-find matcher)] (subs capture 0)))
(java.util.regex.Pattern/.matcher #\"x\" nil)")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [[7 "TSP2531"] [13 "TSP2345"] [14 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= ["x" "x"] (re-find (re-matcher #"(x)" "x"))))
  (let [matcher (re-matcher #"(x)?y" "y")]
    (is (.matches matcher))
    (is (= ["y" nil] (re-groups matcher))))
  (is (thrown? NullPointerException (.matcher #"x" nil))))

(deftest regex-matches-types-the-full-match-and-its-captures
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef whole :args (s/cat :source java.lang.CharSequence) :ret (s/nilable string?))
(defn whole [source] (re-matches #\"[a-z]+\" source))
(s/fdef groups :args (s/cat :source java.lang.CharSequence) :ret (s/nilable (s/tuple string? (s/nilable string?) (s/nilable string?))))
(defn groups [source] (re-matches #\"(a)?(b)\" source))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(when-some [word (a/whole (StringBuilder. \"ok\"))] (str/trim word))
(when-let [[whole optional more] (re-matches #\"(a)?(b)\" \"b\")] (str/trim whole))
(when-let [[whole optional more] (re-matches #\"(a)?(b)\" \"b\")] (str/trim optional))
(str/trim (re-matches #\"[a-z]+\" \"wrong 7\"))
(re-matches \"x\" \"x\")
(re-matches #\"x\" 42)
(re-matches #\"x\")
(when-let [[whole optional more] (a/groups \"b\")] (str/trim whole))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2531"] ["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= "ok" (re-matches #"[a-z]+" (StringBuilder. "ok"))))
  (is (= ["b" nil "b"] (re-matches #"(a)?(b)" "b")))
  (is (nil? (re-matches #"[a-z]+" "wrong 7")))
  (is (thrown? ClassCastException (re-matches #"x" 42))))

(deftest condp-regex-predicates-preserve-successful-match-shapes
  (let [source (parse/parse-string "condp.clj" "(ns regex-condp)
(defn grant-role {:t/sig '[string? :-> string?]} [grant]
  (condp re-find grant
    #\"^GRANT (.+) TO \" :>> (fn [[_ roles]] (subs roles 0))
    \"\"))
(def captured #\"(a)?(b)\")
(condp clojure.core/re-matches \"b\" captured :>> (fn [[_ _ required]] (subs required 0)) \"\")
(condp re-find \"xx\" #\"(?:x)+\" :>> (fn [whole] (subs whole 0)) \"\")
(condp re-find \"b\" #\"(a)?b\" :>> (fn [[_ optional]] (subs optional 0)) \"\")
(defn opaque {:t/sig '[java.util.regex.Pattern string? :-> any?]} [pattern text]
  (condp re-find text pattern :>> (fn [[_ capture]] (subs capture 0)) \"\"))
(condp re-find 42 #\"(x)\" :>> identity nil)
(let [re-find (fn [_ _] [\"x\" 1])]
  (condp re-find \"x\" #\"(x)\" :>> (fn [[_ capture]] (subs capture 0)) \"\"))")
        rebound (parse/parse-string "rebound.clj" "(ns regex-rebound)
(with-redefs-fn {#'re-find (fn [& _] \"replacement\")} (fn [] nil))
(condp re-find \"x\" #\"(x)\" :>> (fn [[_ capture]] (subs capture 0)) \"\")")
        issues (fn [file]
                 (->> (check/check-files [file] {:strict-nil true})
                      :diagnostics
                      (mapv (juxt (comp :row :pos) :code))))]
    (is (= [[9 "TSP2531"] [11 "TSP2345"] [12 "TSP2345"] [14 "TSP2345"]] (issues source)))
    (is (= [[3 "TSP2345"]] (issues rebound))))
  (is (= "role" (condp re-find "GRANT role TO user"
                  #"^GRANT (.+) TO " :>> (fn [[_ roles]] (subs roles 0))
                  ""))))

(deftest condp-regex-matches-refine-the-subject-in-the-selected-branch
  (let [source (parse/parse-string "regex-subject.clj" "(ns regex-subject (:require [clojure.string :as str]))
(defn matching [arg]
  (condp re-seq arg
    #\"^--\" (str/split arg #\"=\" 2)
    []))
(defn via-re-find [arg]
  (condp clojure.core/re-find arg
    #\"^--\" (str/split arg #\"=\" 2)
    []))
(defn local-shadow [arg]
  (let [re-seq (fn [_ _] true)]
    (condp re-seq arg
      #\"^--\" (str/split arg #\"=\" 2)
      [])))
(defn across-clauses [arg]
  (condp re-seq arg
    #\"^--\" (str/split arg #\"=\" 2)
    #\"^-\" (str/split arg #\"=\" 2)
    (str/split arg #\"=\" 2)))")
        rebound (parse/parse-string "rebound-regex.clj" "(ns rebound-regex (:require [clojure.string :as str]))
(defn matching [arg]
  (with-redefs [re-seq (fn [_ _] true)]
    (condp re-seq arg
      #\"^--\" (str/split arg #\"=\" 2)
      [])))")
        issues (fn [file]
                 (mapv (juxt (comp :row :pos) (comp :col :pos) :code)
                       (:diagnostics (check/check-files [file] {:strict-nil true}))))]
    (is (= [[4 5 "TSP210-01"] [8 5 "TSP210-01"] [13 25 "TSP210-01"] [17 5 "TSP210-01"]]
           (issues source)))
    (is (some #(= [5 25 "TSP210-01"] %) (issues rebound)))))

(deftest a-successful-regex-test-refines-the-original-input
  (let [file (parse/parse-string "cron.clj" "(ns cron (:require [clojure.string :as str]))
(defn minutes {:t/sig '[string? :-> any?]} [source]
  (let [[_ minutes] (str/split source #\"\\s+\")]
    (when (re-matches #\"\\d+\" minutes) (str/trim minutes))))
(defn seconds {:t/sig '[string? :-> any?]} [source]
  (let [[_ seconds] (str/split source #\"\\s+\")
        matched (re-find #\"\\d+\" seconds)]
    (when matched (do (str/trim matched) (str/trim seconds)))))
(defn hours {:t/sig '[string? :-> any?]} [source]
  (let [[_ hours] (str/split source #\"\\s+\")]
    (when-some [_ (re-seq #\"\\d+\" hours)] (str/trim hours))))
(defn not-a-match {:t/sig '[string? :-> any?]} [source]
  (let [[_ minutes] (str/split source #\"\\s+\")]
    (when-not (re-matches #\"\\d+\" minutes) (str/trim minutes))))
(defn shadowed {:t/sig '[string? :-> any?]} [source]
  (let [re-matches (fn [_ _] true)
        [_ minutes] (str/split source #\"\\s+\")]
    (when (re-matches #\"\\d+\" minutes) (str/trim minutes))))
(defn unknown [text]
  (when (re-find #\"x\" text) (subs text 1)))")
        diagnostics (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[4 30 "TSP2531"] [7 33 "TSP2531"] [11 34 "TSP2531"]
            [14 34 "TSP2531"] [14 53 "TSP2531"] [18 49 "TSP2531"]
            [20 23 "TSP210-01"] [20 35 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest regex-group-count-survives-local-and-cross-namespace-bindings
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(def captured #\"(a)?b\")
(def plain #\"(?:b)+\")
(s/fdef groups :args (s/cat :text string?) :ret (s/nilable (s/tuple string? (s/nilable string?))))
(defn groups [text] (re-find captured text))
(s/fdef whole :args (s/cat :text string?) :ret (s/nilable string?))
(defn whole [text] (let [p plain] (re-matches p text)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(when-let [[whole optional] (re-find a/captured \"b\")] (str/trim whole))
(when-let [word (re-matches a/plain \"bb\")] (str/trim word))
(when-let [[whole optional] (re-find a/captured \"b\")] (str/trim optional))
(let [p #\"(x)\"] (when-let [[whole part] (re-find p \"x\")] (str/trim whole)))
(when-let [[whole optional] (a/groups \"b\")] (str/trim whole))
(when-let [word (a/whole \"b\")] (str/trim word))
(defn same-count [flag] (when-let [word (re-find (if flag #\"x\" #\"y\") \"x\")] (str/trim word)))
(defn mixed-count [flag] (when-let [word (re-find (if flag #\"x\" #\"(x)\") \"x\")] (str/trim word)))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2531"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest regex-captures-are-present-on-every-successful-branch
  (let [source (parse/parse-string "captures.clj" "(ns captures (:require [clojure.string :as str]))
(defn lower [^String text] (when-let [[_ lang country] (re-matches #\"^(\\w{2})(?:[-_](\\w{2}))?$\" text)] (str/lower-case lang)))
(when-let [[_ lang country] (re-matches #\"^(\\w{2})(?:[-_](\\w{2}))?$\" \"en\")] (str/lower-case country))
(when-let [[_ a b] (re-find #\"(a)|(b)\" \"b\")] (str/trim a))
(when-let [[_ a b] (re-find #\"(a+)(?:|(b))\" \"a\")] (str/trim a))
(when-let [[_ a b] (re-find (re-pattern \"(a){0,2}(b){2,}\") \"bb\")] (str/trim b))
(when-let [[_ a b] (re-find #\"(a){0,2}(b){2,}\" \"bb\")] (str/trim a))
(str/replace \"abc\" #\"(b)\" (fn [[_ hit]] (str/upper-case hit)))
(defn same [flag] (when-let [[_ hit] (re-find (if flag #\"(a)\" #\"(b)\") \"a\")] (str/trim hit)))
(defn mixed [flag] (when-let [[_ hit] (re-find (if flag #\"(a)\" #\"(b)?\") \"a\")] (str/trim hit)))
(when-let [[_ hit] (re-find #\"(?x)(a)\" \"a\")] (str/trim hit))
(when-let [[_ hit] (re-find #\"(?i)^(timestamp|date)\" \"DATE\")] (str/trim hit))
(when-let [[_ hit] (re-find #\"(?i:(?<hit>a))\" \"A\")] (str/trim hit))
(when-let [[_ hit] (re-find #\"(?>(a|b))\" \"b\")] (str/trim hit))")
        issues (:diagnostics (check/check-files [source] {}))]
    (is (= [[3 "TSP2531"] [4 "TSP2531"] [7 "TSP2531"] [10 "TSP2531"] [11 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= ["en" "en" nil] (re-matches #"^(\w{2})(?:[-_](\w{2}))?$" "en")))
  (is (= ["b" nil "b"] (re-find #"(a)|(b)" "b"))))

(deftest positive-regex-assertions-retain-required-captures
  (let [source (parse/parse-string "assertions.clj" "(ns assertions (:require [clojure.string :as str]))
(when-let [[_ captured] (re-find #\"(?=(a))a\" \"a\")] (str/trim captured))
(when-let [[_ captured] (re-find #\"(?<=(a))b\" \"ab\")] (str/trim captured))
(when-let [[_ captured] (re-find #\"(?!b)(a)\" \"a\")] (str/trim captured))
(when-let [[_ hidden captured] (re-find #\"(?!(b))(a)\" \"a\")] (str/trim captured))
(when-let [[_ hidden] (re-find #\"(?<!(b))a\" \"a\")] (str/trim hidden))
(when-let [[_ optional] (re-find #\"(?=(a)|b).\" \"b\")] (str/trim optional))
(str/replace \"ab\" #\"(?<=(a))b\" (fn [[_ captured]] (str/upper-case captured)))")
        issues (:diagnostics (check/check-files [source] {}))]
    (is (= [[6 "TSP2531"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= ["b" "a"] (re-find #"(?<=(a))b" "ab")))
  (is (= ["a" nil "a"] (re-find #"(?!(b))(a)" "a"))))

(deftest java-pattern-compile-preserves-groups-with-known-flags
  (let [source (parse/parse-string "pattern.clj" "(ns pattern (:require [clojure.string :as str]) (:import java.util.regex.Pattern))
(when-let [[_ captured] (re-find (Pattern/compile \"(a)\") \"a\")] (str/trim captured))
(when-let [[_ captured] (re-matches (Pattern/compile \"(a)\" Pattern/CASE_INSENSITIVE) \"A\")] (str/trim captured))
(when-let [whole (re-matches (Pattern/compile \"(a)\" Pattern/LITERAL) \"(a)\")] (str/trim whole))
(when-let [[_ maybe] (re-find (Pattern/compile \"(a) # a comment\" Pattern/COMMENTS) \"a\")] (str/trim maybe))
(Pattern/compile nil)")
        issues (:diagnostics (check/check-files [source] {}))]
    (is (= [[5 "TSP2531"] [6 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= "(a)" (re-matches (java.util.regex.Pattern/compile "(a)" java.util.regex.Pattern/LITERAL) "(a)"))))

(deftest compiled-pattern-facts-survive-public-var-and-return-hints
  (let [api (parse/parse-string "api.clj" "(ns api (:import java.util.regex.Pattern))
(def saved (Pattern/compile \"(a)\"))
(def ^Pattern hinted (Pattern/compile \"(a)\"))
(defn wrapped ^Pattern [] (Pattern/compile \"(a)\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(when-let [[_ captured] (re-find a/saved \"a\")] (str/trim captured))
(when-let [[_ captured] (re-find a/hinted \"a\")] (str/trim captured))
(when-let [[_ captured] (re-find (a/wrapped) \"a\")] (str/trim captured))")
        issues (:diagnostics (check/check-files [client api] {}))]
    (is (empty? issues) (pr-str issues))))

(deftest regex-seq-carries-the-match-type-and-nonempty-branch
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(def pattern #\"(a)?b\")
(s/def ::match (s/tuple string? (s/nilable string?)))
(s/fdef hits :args (s/cat :text java.lang.CharSequence) :ret (s/nilable (s/coll-of ::match :kind seq? :min-count 1)))
(defn hits [text] (re-seq pattern text))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(when-let [ms (a/hits (StringBuilder. \"ab b\"))] (str/trim (first (first ms))))
(when-let [ms (re-seq #\"x+\" \"xxx xx\")] (str/trim (first ms)))
(when-let [ms (re-seq #\"(a)?b\" \"b\")] (str/trim (second (first ms))))
(str/trim (first (re-seq #\"x\" \"empty\")))
(re-seq \"x\" \"x\")
(re-seq #\"x\" 42)
(re-seq #\"x\")")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2531"] ["client.clj" 5 "TSP2531"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2554"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= [["ab" "a"] ["b" nil]] (vec (re-seq #"(a)?b" (StringBuilder. "ab b")))))
  (is (= ["xxx" "xx"] (vec (re-seq #"x+" "xxx xx"))))
  (is (nil? (re-seq #"x" "empty")))
  (is (thrown? ClassCastException (re-seq #"x" 42))))

(deftest compiled-regex-values-carry-known-capture-counts
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef groups :args (s/cat :text string?) :ret (s/nilable (s/tuple string? (s/nilable string?))))
(defn groups [text] (re-find (re-pattern \"(a)?b\") text))
(s/fdef plain :args (s/cat :text string?) :ret (s/nilable string?))
(defn plain [text] (let [source \"(?:b)+\" p (re-pattern source)] (re-matches p text)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a] [clojure.string :as str]))
(when-let [[whole optional] (re-find (re-pattern \"(a)?b\") \"b\")] (str/trim whole))
(when-let [[whole optional] (re-find (re-pattern #\"(a)?b\") \"b\")] (str/trim whole))
(when-let [[whole optional] (re-find (re-pattern \"(a)?b\") \"b\")] (str/trim optional))
(when-let [word (re-matches (re-pattern \"b+\") \"bb\")] (str/trim word))
(when-let [[whole] (a/groups \"b\")] (str/trim whole))
(when-let [word (a/plain \"b\")] (str/trim word))")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest regex-pattern-accepts-strings-and-compiled-patterns
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef as-pattern :args (s/cat :pattern (s/or :text string? :regex java.util.regex.Pattern)) :ret java.util.regex.Pattern)
(defn as-pattern [pattern] (re-pattern pattern))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.find (re-matcher (a/as-pattern \"x\") \"x\"))
(.find (re-matcher (re-pattern \"x\") (StringBuilder. \"x\")))
(re-pattern #\"x\")
(re-pattern (StringBuilder. \"x\"))
(re-pattern 42)
(re-pattern nil)
(re-pattern)
(a/as-pattern :wrong)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"]
            ["client.clj" 8 "TSP2554"] ["client.clj" 9 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [p #"x"]
    (is (identical? p (re-pattern p))))
  (is (.find (re-matcher (re-pattern "x") "x")))
  (is (thrown? ClassCastException (re-pattern (StringBuilder. "x"))))
  (is (thrown? NullPointerException (re-pattern nil))))

(deftest regex-matcher-carries-its-class-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef matcher :args (s/cat :source java.lang.CharSequence) :ret java.util.regex.Matcher)
(defn matcher [source] (re-matcher #\"(x)\" source))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(.find ^java.util.regex.Matcher (a/matcher (StringBuilder. \"x\")))
(.find (re-matcher #\"x\" \"x\"))
(re-matcher \"x\" \"x\")
(re-matcher #\"x\" 42)
(re-matcher #\"x\" nil)
(re-matcher #\"x\")
(a/matcher 42)")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2345"] ["client.clj" 6 "TSP2345"]
            ["client.clj" 7 "TSP2554"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (.find (re-matcher #"x" (StringBuilder. "x"))))
  (is (thrown? ClassCastException (re-matcher #"x" 42)))
  (is (thrown? NullPointerException (re-matcher #"x" nil))))

(deftest core-naming-contracts-accept-named-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef label :args (s/cat :x clojure.lang.Named) :ret string?)
(defn label [x] (name x))
(s/fdef qualifier :args (s/cat :x clojure.lang.Named) :ret (s/nilable string?))
(defn qualifier [x] (namespace x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(defn from-hint [^clojure.lang.Named x] (str (api/qualifier x) (api/label x)))
(name \"plain\")
(name :ns/name)
(namespace 'ns/name)
(name 42)
(namespace \"plain\")
(api/label \"plain\")")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 7 "TSP2345"] ["client.clj" 8 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [named (reify clojure.lang.Named
                (getName [_] "label")
                (getNamespace [_] "example"))]
    (is (= "label" (name named)))
    (is (= "example" (namespace named))))
  (is (thrown? ClassCastException (name 42)))
  (is (thrown? ClassCastException (namespace "plain"))))

(deftest namespace-uses-known-keyword-and-symbol-qualification
  (let [file (parse/parse-string "names.clj" "(ns names (:require [clojure.string :as str]))
(namespace :space/key)
(namespace 'space/symbol)
(clojure.core/namespace :unqualified)
(str/upper-case (namespace :space/key))
(str/upper-case (namespace 'unqualified))
(namespace true)
(namespace)")
        result (check/check-files [file] {})]
    (is (= ["\"space\"" "\"space\"" "nil?"]
           (mapv #(main/type-at result "names.clj" % 1) [2 3 4])))
    (is (= [[6 "TSP2531"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (is (= "space" (namespace 'space/symbol)))
  (is (nil? (namespace :unqualified)))
  (is (thrown? NullPointerException (str/upper-case (namespace :unqualified)))))

(deftest private-namespace-inputs-require-all-call-sites
  (let [file (parse/parse-string "names.clj" "(ns names (:require [clojure.string :as str]))
(defn- invoke [target & args] (str/upper-case (namespace target)))
(defn load-it [] (invoke 'example/load 1 2))
(defn save-it [] (invoke (quote example/save)))
(defn- scope [k] (str/upper-case (namespace k)))
(defn scope-of [] (scope :example/key))
(defn- mixed [target & args] (str/upper-case (namespace target)))
(defn both [] (mixed 'example/load) (mixed 'plain 1))
(defn- dynamic [target] (str/upper-case (namespace target)))
(defn indirect [x] (dynamic 'example/load) (dynamic x))
(defn- escapes [target] (str/upper-case (namespace target)))
(defn holder [] (escapes 'example/load) escapes)
(defn- tail [target & args] (str/upper-case (namespace (first args))))
(defn caller [] (tail 'example/load 'plain))")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [7 9 11 13] (mapv (comp :row :pos) (filter #(= "TSP2531" (:code %)) issues)))
        (pr-str issues))))

(deftest name-preserves-the-local-part-of-known-names
  (let [file (parse/parse-string "names.clj" "(ns names)
(name \"as-is\")
(name :space/local)
(name 'space/local)
(name :plain)
(name 42)
(name :a :b)")
        result (check/check-files [file] {})]
    (is (= ["\"as-is\"" "\"local\"" "\"local\"" "\"plain\""]
           (mapv #(main/type-at result "names.clj" % 1) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (is (= "local" (name 'space/local)))
  (is (thrown? ClassCastException (name 42))))

(deftest core-text-io-checks-output-types-and-end-of-input
  (let [file (parse/parse-string "text.clj" "(ns text)
(print :ok)
(pr 1 nil)
((partial printf \"%s\") :x)
(newline)
(flush)
(let [render print-str] (render 1))
(println-str)
(apply prn-str [1 2])
(read-line)
(if-let [line (read-line)] (subs line 0) \"\")
(subs (read-line) 0)
(inc (print-str :ok))
(printf :bad)
(printf)
(newline :bad)
(flush :bad)
(read-line :bad)")
        result (check/check-files [file] {:strict-nil true})]
    (is (= ["nil?" "nil?" "nil?" "nil?" "nil?" "string?" "string?" "string?" "(s/nilable string?)"]
           (mapv #(main/type-at result "text.clj" % 1) (range 2 11))))
    (is (= [[12 "TSP2531"] [13 "TSP2345"] [14 "TSP2345"] [15 "TSP2554"]
            [16 "TSP2554"] [17 "TSP2554"] [18 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (is (= ["ok" nil] (with-in-str "ok" [(read-line) (read-line)]))))

(deftest find-keyword-may-miss-even-for-valid-names
  (let [file (parse/parse-string "lookup.clj" "(ns lookup)
(find-keyword :ok)
(find-keyword \"ok\")
(find-keyword 'ok)
(find-keyword nil \"ok\")
(find-keyword 42)
(find-keyword :ns \"ok\")
(find-keyword \"ns\" nil)
(find-keyword)")
        result (check/check-files [file] {:strict-nil true})]
    (is (= "keyword?" (main/type-at result "lookup.clj" 2 1)))
    (is (every? #{"(s/nilable keyword?)"} (map #(main/type-at result "lookup.clj" % 1) (range 3 7))))
    (is (= [[7 "TSP2345"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (is (= :ok (find-keyword :ok)))
  (is (nil? (find-keyword 42))))

(deftest parse-long-keeps-known-integers-and-failed-parses
  (let [file (parse/parse-string "parsing.clj" "(ns parsing)
(parse-long \"+42\")
(parse-long \"-9223372036854775808\")
(parse-long \"9223372036854775808\")
(inc (parse-long \"42\"))
(inc (parse-long \" 42\"))
(parse-long 42)
(parse-long)")
        result (check/check-files [file] {})]
    (is (= ["42" "-9223372036854775808" "nil?"]
           (mapv #(main/type-at result "parsing.clj" % 1) [2 3 4])))
    (is (= [[6 "TSP2531"] [7 "TSP2345"] [8 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (is (= 42 (parse-long "+42")))
  (is (nil? (parse-long "9223372036854775808")))
  (is (thrown? NullPointerException (inc (parse-long " 42")))))

(deftest parse-double-distinguishes-valid-floating-point-strings
  (let [file (parse/parse-string "parsing.clj" "(ns parsing)
(parse-double \" 0x1.0p2 \")
(parse-double \"NaN\")
(parse-double \"Infinity\")
(parse-double \"broken\")
(+ (parse-double \"3.25\") 1.0)
(+ (parse-double \"broken\") 1.0)
(parse-double :broken)")
        result (check/check-files [file] {})]
    (is (= ["4.0" "double?" "##Inf" "nil?"]
           (mapv #(main/type-at result "parsing.clj" % 1) [2 3 4 5])))
    (is (= [[7 "TSP2531"] [8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (is (= 4.0 (parse-double " 0x1.0p2 ")))
  (is (Double/isNaN (parse-double "NaN")))
  (is (thrown? NullPointerException (+ (parse-double "broken") 1.0))))

(deftest parse-boolean-keeps-false-separate-from-invalid-input
  (let [file (parse/parse-string "parsing.clj" "(ns parsing)
(parse-boolean \"true\")
(parse-boolean \"false\")
(parse-boolean \"FALSE\")
(if-some [flag (parse-boolean \"false\")] (if flag :on :off) :invalid)
(parse-boolean 42)
(parse-boolean \"true\" \"false\")")
        result (check/check-files [file] {})]
    (is (= ["true" "false" "nil?" ":off"]
           (mapv #(main/type-at result "parsing.clj" % 1) [2 3 4 5])))
    (is (= [[6 "TSP2345"] [7 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (is (false? (parse-boolean "false")))
  (is (nil? (parse-boolean "FALSE")))
  (is (thrown? IllegalArgumentException (parse-boolean 42))))

(deftest parse-uuid-distinguishes-valid-input-before-interop
  (let [file (parse/parse-string "parsing.clj" "(ns parsing)
(parse-uuid \"b20c1fd0-5fe9-4ccb-81a1-51d0ad221049\")
(parse-uuid \"1-1-1-1-1\")
(parse-uuid \"invalid\")
(.version (parse-uuid \"b20c1fd0-5fe9-4ccb-81a1-51d0ad221049\"))
(.version (parse-uuid \"invalid\"))
(parse-uuid :bad)")
        result (check/check-files [file] {})]
    (is (= ["uuid?" "uuid?" "nil?"]
           (mapv #(main/type-at result "parsing.clj" % 1) [2 3 4])))
    (is (= [[6 "TSP2531"] [7 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))))
  (is (uuid? (parse-uuid "1-1-1-1-1")))
  (is (nil? (parse-uuid "invalid")))
  (is (thrown? NullPointerException (.version (parse-uuid "invalid")))))

(deftest keyword-qualification-carries-through-specs-guards-and-filter
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef ns-of :args (s/cat :x qualified-keyword?) :ret string?)
(defn ns-of [x] (namespace x))
(s/fdef words :args (s/cat) :ret (s/coll-of keyword? :kind vector?))
(defn words [] [:space/x :plain])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s] [clojure.string :as str]))
(api/ns-of :space/key)
(api/ns-of :plain)
(s/fdef label :args (s/cat :x keyword?) :ret (s/nilable string?))
(defn label [x] (let [ok (qualified-keyword? x)] (when ok (str/upper-case (namespace x)))))
(mapv #(str/upper-case (namespace %)) (filter qualified-keyword? (api/words)))
(s/fdef mistake :args (s/cat :x keyword?) :ret (s/nilable string?))
(defn mistake [x] (when (simple-keyword? x) (str/upper-case (namespace x))))
(qualified-keyword? :space/key)
(qualified-keyword? :plain)
(simple-keyword? :plain)
(qualified-keyword? :a :b)")
        result (check/check-files [api client] {})]
    (is (= [[3 "TSP2345"] [8 "TSP2531"] [12 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["true" "false" "true"]
           (mapv #(main/type-at result "client.clj" % 1) [9 10 11]))))
  (is (= ["SPACE"] (mapv #(str/upper-case (namespace %)) (filter qualified-keyword? [:space/x :plain]))))
  (is (thrown? NullPointerException (str/upper-case (namespace :plain)))))

(deftest symbol-qualification-carries-through-contracts-and-narrowing
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef scoped :args (s/cat) :ret qualified-symbol?)
(defn scoped [] 'scope/value)
(s/fdef source :args (s/cat :x simple-symbol?) :ret symbol?)
(defn source [x] x)")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.spec.alpha :as s] [clojure.string :as str]))
(str/upper-case (namespace (api/scoped)))
(api/source 'plain)
(api/source 'scope/value)
(s/fdef use-ns :args (s/cat :x symbol?) :ret (s/nilable string?))
(defn use-ns [x] (when-not (simple-symbol? x) (str/upper-case (namespace x))))
(qualified-symbol? 'scope/value)
(simple-symbol? 'scope/value)
(simple-symbol? :plain)
(str/upper-case (namespace (api/source 'plain)))")
        result (check/check-files [api client] {})]
    (is (= [[4 "TSP2345"] [10 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["true" "false" "false"]
           (mapv #(main/type-at result "client.clj" % 1) [7 8 9]))))
  (is (qualified-symbol? 'scope/value))
  (is (simple-symbol? 'plain))
  (is (thrown? NullPointerException (str/upper-case (namespace 'plain)))))

(deftest symbol-guards-compose-with-simple-symbol-and-map-destructuring
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/def ::name (s/or :sym symbol? :kw keyword? :text string?))
(s/def ::entry (s/keys :req-un [::name]))
(s/fdef normalize :args (s/cat :form any?) :ret any?)
(defn normalize [form]
  (if (symbol? form) (if (simple-symbol? form) form (symbol (namespace form))) form))
(s/fdef upper :args (s/cat :entry ::entry) :ret (s/nilable string?))
(defn upper [{:keys [name]}]
  (when (and (symbol? name) (not (simple-symbol? name))) (str/upper-case (namespace name))))
(s/fdef unsafe :args (s/cat :form any?) :ret (s/nilable string?))
(defn unsafe [form] (when (symbol? form) (str/upper-case (namespace form))))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/normalize 'plain)
(a/normalize 'scope/form)
(a/upper {:name 'scope/form})
(a/upper {:name 42})")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 11 "TSP2531"] ["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (let [normalize (fn [form] (if (symbol? form) (if (simple-symbol? form) form (symbol (namespace form))) form))]
    (is (= ['plain 'scope :scope/form] (mapv normalize ['plain 'scope/form :scope/form]))))
  (is (thrown? NullPointerException (when (symbol? 'plain) (str/upper-case (namespace 'plain))))))

(deftest keyword-construction-retains-the-namespace-and-nil-result
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef tag :args (s/cat :text string?) :ret qualified-keyword?)
(defn tag [text] (keyword \"space\" text))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.string :as str]))
(namespace (keyword \"space/label\"))
(namespace (keyword 'space/label))
(namespace (keyword nil \"space/label\"))
(name (keyword nil \"space/label\"))
(namespace (keyword \"\" \"label\"))
(keyword 42)
(keyword nil)
(str/upper-case (namespace (api/tag \"label\")))
(str/upper-case (namespace (keyword nil \"label\")))
(keyword 42 \"label\")
(keyword \"label\" nil)
(keyword)")
        result (check/check-files [api client] {})]
    (is (= ["\"space\"" "\"space\"" "nil?" "\"space/label\"" "\"\"" "nil?" "nil?"]
           (mapv #(main/type-at result "client.clj" % 1) (range 2 9))))
    (is (= [[10 "TSP2531"] [11 "TSP2345"] [12 "TSP2345"] [13 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (nil? (keyword 42)))
  (is (nil? (namespace (keyword nil "space/label"))))
  (is (= "" (namespace (keyword "" "label"))))
  (is (thrown? NullPointerException (keyword "label" nil))))

(deftest symbol-construction-retains-names-and-supports-vars
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef make-name :args (s/cat :scope string? :text string?) :ret qualified-symbol?)
(defn make-name [scope text] (symbol scope text))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.string :as str]))
(namespace (symbol :space/local))
(name (symbol \"space/local\"))
(namespace (symbol nil \"space/local\"))
(namespace (symbol #'api/make-name))
(str/upper-case (namespace (api/make-name \"scope\" \"name\")))
(str/upper-case (namespace (symbol nil \"plain\")))
(symbol 42)
(symbol)")
        result (check/check-files [api client] {})]
    (is (= ["\"space\"" "\"local\"" "nil?" "\"api\""]
           (mapv #(main/type-at result "client.clj" % 1) (range 2 6))))
    (is (= [[7 "TSP2531"] [8 "TSP2345"] [9 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= 'clojure.core/inc (symbol #'inc)))
  (is (nil? (namespace (symbol nil "space/local"))))
  (is (thrown? IllegalArgumentException (symbol 42))))

(deftest naming-functions-preserve-qualification-through-indirect-calls
  (let [file (parse/parse-string "identifiers.clj" "(ns identifiers)
((comp namespace symbol) \"scope/key\")
((comp name keyword) :scope/key)
(let [to-symbol symbol] (namespace (apply to-symbol [nil \"plain\"])))
(let [to-keyword keyword] (namespace ((partial to-keyword \"scope\") \"key\")))
(defn namespace-of-tag {:t/sig '[qualified-symbol? :-> string?]} [x]
  ((comp namespace keyword) x))
(let [to-keyword keyword] (to-keyword false))")
        result (check/check-files [file] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= ["\"scope\"" "\"key\"" "nil?" "\"scope\"" "string?" "nil?"]
           (mapv (fn [[row col]] (main/type-at result "identifiers.clj" row col))
                 [[2 1] [3 1] [4 1] [5 1] [7 3] [8 1]]))))
  (let [file (parse/parse-string "rebound.clj" "(ns rebound)
(defn select-branch {:t/sig '[qualified-symbol? :-> any?]} [x]
  (if (namespace x) :has-namespace (subs 42 0)))
(with-redefs [clojure.core/namespace (constantly nil)] (select-branch 'scope/key))
(let [lookup namespace] (lookup 'scope/key))")
        result (check/check-files [file] {})]
    (is (= [[3 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= "t/unknown" (main/type-at result "rebound.clj" 5 1)))))

(deftest keyword-keeps-its-nilable-result-for-broad-inputs
  (let [file (parse/parse-string "keyword-input.clj" "(ns keyword-input)
(defn convert {:t/sig '[any? :-> (s/tuple (s/nilable keyword?) (s/nilable keyword?) (s/nilable keyword?) (s/nilable keyword?))]} [x]
  (let [to-keyword keyword]
    [(keyword x)
     (to-keyword x)
     ((comp to-keyword to-keyword) x)
     (apply to-keyword [x])]))")
        result (check/check-files [file] {:strict-nil true})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= (repeat 4 "(s/nilable keyword?)")
           (mapv (fn [[row col]] (main/type-at result "keyword-input.clj" row col))
                 [[4 6] [5 6] [6 6] [7 6]])))))

(deftest naming-retains-the-known-part-of-a-constructed-identifier
  (let [file "identifier-parts.clj"
        source "(ns identifier-parts)
(defn scope {:t/sig '[string? :-> #{\"api\"}]} [local]
  (namespace ((comp symbol (partial keyword \"api\")) local)))
(defn local-name {:t/sig '[(s/nilable string?) :-> #{\"display/name\"}]} [scope]
  (name (keyword (symbol scope \"display/name\"))))
(defn joined {:t/sig '[boolean? string? string? :-> #{\"api\"}]} [flag left right]
  (namespace (if flag (keyword \"api\" left) (keyword \"api\" right))))
(defn different {:t/sig '[boolean? string? :-> string?]} [flag local]
  (namespace (if flag (keyword \"left\" local) (keyword \"right\" local))))
(defn no-scope {:t/sig '[string? :-> nil?]} [local] (namespace (symbol nil local)))"
        result (check/check-files [(parse/parse-string file source)] {})]
    (is (empty? (:diagnostics result)) (pr-str (:diagnostics result)))
    (is (= "string?" (main/type-at result file 9 3))))
  (is (= "display/name" (name (keyword (symbol "api" "display/name")))))
  (is (= "" (namespace (symbol "" "local")))))

(deftest namespace-equality-refines-the-identifier-and-stable-map-field
  (let [file "namespace-guard.clj"
        source "(ns namespace-guard (:require [clojure.spec.alpha :as s]))
(s/def ::tag keyword?)
(defn local {:t/sig '[symbol? :-> #{\"api\"}]} [value]
  (if (= \"api\" (namespace value))
    (namespace (keyword value))
    \"api\"))
(defn projected {:t/sig '[(s/keys :req-un [::tag]) :-> #{\"api\"}]} [row]
  (if (not= (namespace (:tag row)) \"api\")
    \"api\"
    (namespace (:tag row))))
(defn custom {:t/sig '[clojure.lang.Named :-> #{\"api\"}]} [value]
  (if (= (namespace value) \"api\") (namespace value) \"api\"))"
        redefs (parse/parse-string "rebound.clj" "(ns rebound (:require [namespace-guard :as g]))
(with-redefs [clojure.core/not= (constantly false)] (g/projected {:tag :bare}))")
        file-data (parse/parse-string file source)
        checked (fn [files]
                  (mapv (juxt :file (comp :row :pos) :code)
                        (:diagnostics (check/check-files files {:strict-nil true}))))]
    (is (= [[file 12 "TSP2322"]] (checked [file-data])))
    (is (= [[file 8 "TSP2322"] [file 12 "TSP2322"]] (checked [file-data redefs])))))

(deftest namespace-equality-flows-through-predicates-and-validators
  (let [rules (parse/parse-string "rules.clj" "(ns naming-rules)
(defn api-key? {:t/sig '[keyword? :-> boolean?]} [x]
  (= \"api\" (namespace x)))
(defn api-symbol? {:t/sig '[symbol? :-> boolean?]} [x]
  (let [scope (namespace x)] (= scope \"api\")))
(defn api-only! {:t/sig '[symbol? :-> nil?]} [x]
  (when-not (= (namespace x) \"api\") (throw (IllegalArgumentException.))))
(defn shadowed? {:t/sig '[symbol? :-> boolean?]} [x]
  (let [namespace (constantly \"api\")] (= \"api\" (namespace x))))
(defn api-if-not? {:t/sig '[symbol? :-> boolean?]} [x]
  (if-not (= \"api\" (namespace x)) false true))")
        client (parse/parse-string "client.clj" "(ns client (:require [naming-rules :as rules]))
(defn as-code {:t/sig '[#{\"api\"} :-> int?]} [_] 1)
(defn codes {:t/sig '[(s/coll-of keyword? :kind vector?) :-> (s/coll-of int? :kind vector?)]} [xs]
  (mapv #(as-code (namespace %)) (filter rules/api-key? xs)))
(defn conditional {:t/sig '[symbol? :-> #{\"api\"}]} [x]
  (if (rules/api-symbol? x) (namespace x) \"api\"))
(defn validated {:t/sig '[symbol? :-> #{\"api\"}]} [x]
  (rules/api-only! x)
  (namespace x))
(defn shadowed {:t/sig '[symbol? :-> #{\"api\"}]} [x]
  (if (rules/shadowed? x) (namespace x) \"api\"))
(defn inverted {:t/sig '[symbol? :-> #{\"api\"}]} [x]
  (if (rules/api-if-not? x) (namespace x) \"api\"))
(defn transduced {:t/sig '[(s/coll-of keyword? :kind vector?) :-> (s/coll-of int? :kind vector?)]} [xs]
  (into [] (comp (filter rules/api-key?) (map #(as-code (namespace %)))) xs))")
        override (parse/parse-string "override.clj" "(ns override (:require [client :as c]))
(with-redefs [clojure.core/not (constantly false)] (c/inverted 'bare))")
        issues (fn [files]
                 (mapv (juxt :file (comp :row :pos) :code)
                       (:diagnostics (check/check-files files {:strict-nil true}))))]
    (is (= [["client.clj" 11 "TSP2322"]] (issues [client rules])))
    (is (= [["client.clj" 11 "TSP2322"] ["client.clj" 13 "TSP2322"]]
           (issues [client rules override])))))

(deftest qualified-ident-covers-keywords-and-symbols-in-specs-and-guards
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef ns-of :args (s/cat :x qualified-ident?) :ret string?)
(defn ns-of [x] (namespace x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.string :as str]))
(str/upper-case (api/ns-of :space/key))
(str/upper-case (api/ns-of 'space/key))
(api/ns-of :plain)
(api/ns-of 'plain)
(defn indexed [x] (when (qualified-ident? x) (str/upper-case (namespace x))))
(qualified-ident? 42)
(qualified-ident? :space/key)
(qualified-ident? 'space/key)")
        result (check/check-files [api client] {})]
    (is (= [[4 "TSP2345"] [5 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["false" "true" "true"]
           (mapv #(main/type-at result "client.clj" % 1) [7 8 9]))))
  (is (every? qualified-ident? [:space/key 'space/key]))
  (is (not-any? qualified-ident? [:plain 'plain 42 nil])))

(deftest simple-ident-proves-the-namespace-absent-for-either-kind
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef simple-ns :args (s/cat :x simple-ident?) :ret nil?)
(defn simple-ns [x] (namespace x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.string :as str]))
(api/simple-ns :plain)
(api/simple-ns 'plain)
(api/simple-ns :space/key)
(simple-ident? (symbol nil \"space/key\"))
(simple-ident? (keyword \"\" \"key\"))
(mapv name (filter simple-ident? [:space/key 'plain]))
(str/upper-case (api/simple-ns 'plain))")
        result (check/check-files [api client] {})]
    (is (= [[4 "TSP2345"] [8 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["true" "false"]
           (mapv #(main/type-at result "client.clj" % 1) [5 6]))))
  (is (every? simple-ident? [:plain 'plain]))
  (is (not-any? simple-ident? [:space/key 'space/key 42 nil])))

(deftest ident-spec-and-guard-accept-keywords-and-symbols
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.core :as core]))
(s/fdef label :args (s/cat :x core/ident?) :ret string?)
(defn label [x] (name x))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.string :as str]))
(api/label :label)
(api/label 'label)
(api/label \"label\")
(defn guarded [x] (when (ident? x) (str/upper-case (name x))))
(ident? :x)
(ident? 'x)
(ident? \"x\")")
        result (check/check-files [api client] {})]
    (is (= [[4 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["true" "true" "false"]
           (mapv #(main/type-at result "client.clj" % 1) [6 7 8]))))
  (let [shadowed (parse/parse-string "shadowed.clj" "(ns shadowed
  (:refer-clojure :exclude [ident?])
  (:require [clojure.spec.alpha :as s]))
(defn ident? [x] (string? x))
(s/def ::custom ident?)")
        result (check/check-files [shadowed] {})]
    (is (= ["TSP9002"] (mapv :code (:diagnostics result)))))
  (is (every? ident? ['value :key]))
  (is (not-any? ident? ["value" 42 nil])))

(deftest leading-nil-guard-specializes-inferred-naming-returns
  (let [origin (parse/parse-string "origin.clj" "(ns origin)
(defn qualified-label [x]
  (cond
    (nil? x) nil
    (keyword? x) (str (symbol x))
    (symbol? x) (str x)
    :else (if-let [scope (when (instance? clojure.lang.Named x) (namespace x))]
            (str scope \"/\" (name x))
            (name x))))
(defn forwarded [x] (qualified-label x))
(defn only-keyword [x] (cond (nil? x) nil (keyword? x) (name x)))")
        facade (parse/parse-string "facade.clj" "(ns facade (:require [origin :as o] [potemkin :as p]))
(p/import-vars [o qualified-label])")
        shadowed (parse/parse-string "shadowed.clj" "(ns shadowed (:refer-clojure :exclude [nil?]))
(defn nil? [_] true)
(defn label [x] (cond (nil? x) nil :else (str x)))")
        client (parse/parse-string "client.clj" "(ns client (:require [origin :as o] [facade :as f] [shadowed :as s]))
(f/qualified-label :space/key)
(f/qualified-label nil)
(o/forwarded \"ready\")
(defn unknown-label [x] (o/qualified-label x))
(o/only-keyword \"ready\")
(s/label :space/key)")
        result (check/check-files [origin facade shadowed client] {:strict-nil true})]
    (is (= [["origin.clj" 8 "TSP210-01"] ["origin.clj" 9 "TSP210-01"]]
           (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["(t/or string? [:string {:min 1}])" "nil?" "(t/or string? [:string {:min 1}])"
            "(s/nilable (t/or string? [:string {:min 1}]))" "(s/nilable string?)"]
           (mapv #(main/type-at result "client.clj" %1 %2) [2 3 4 5 6] [1 1 1 25 1])))
    (is (not= "string?" (main/type-at result "client.clj" 7 1)))))

(deftest replacing-a-facade-var-invalidates-its-imported-return
  (let [origin (parse/parse-string "origin.clj" "(ns origin)
(defn label [x] (cond (nil? x) nil :else (str x)))")
        facade (parse/parse-string "facade.clj" "(ns facade (:require [origin :as o] [potemkin :as p]))
(p/import-vars [o label])")
        reexport (parse/parse-string "reexport.clj" "(ns reexport (:require [facade :as f] [potemkin :as p]))
(p/import-vars [f label])")
        client (parse/parse-string "client.clj" "(ns client (:require [origin :as o] [facade :as f] [reexport :as r]))
(alter-var-root #'f/label (constantly (constantly nil)))
(f/label :ready)
(r/label :ready)
(o/label :ready)")
        scoped-client (parse/parse-string "scoped.clj" "(ns scoped (:require [facade :as f] [reexport :as r]))
(with-redefs [f/label (constantly nil)] (r/label :ready))
(r/label :ready)")
        result (check/check-files [origin facade reexport client] {:strict-nil true})
        scoped (check/check-files [origin facade reexport scoped-client] {:strict-nil true})]
    (is (= ["t/unknown" "t/unknown" "string?"]
           (mapv #(main/type-at result "client.clj" % 1) [3 4 5])))
    (is (= ["t/unknown" "string?"]
           (mapv #(main/type-at scoped "scoped.clj" % 1) [2 3])))))

(deftest namespace-as-a-callback-keeps-qualification-from-the-input-spec
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef tags :args (s/cat) :ret (s/coll-of qualified-ident? :kind vector?))
(defn tags [] [])
(s/fdef plain :args (s/cat) :ret (s/coll-of simple-ident? :kind vector?))
(defn plain [] [])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.string :as str]))
(mapv clojure.core/namespace (api/tags))
(mapv namespace (api/plain))
(mapv str/upper-case (mapv namespace (api/tags)))
(mapv str/upper-case (mapv namespace (api/plain)))
(mapv namespace [42])
(let [namespace (fn [_] 42)] (mapv namespace (api/tags)))")
        result (check/check-files [api client] {})]
    (is (= [[5 "TSP2531"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of string? :kind vector?)" "(s/coll-of nil? :kind vector?)"
            "(s/coll-of int? :kind vector?)"]
           (mapv #(main/type-at result "client.clj" % 1) [2 3 7]))))
  (is (= ["space" "scope"] (mapv namespace [:space/key 'scope/key])))
  (is (thrown? ClassCastException (mapv namespace [42]))))

(deftest namespace-as-a-predicate-tracks-the-qualification-of-identifiers
  (let [file (parse/parse-string "filter.clj" "(ns filtering (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef labels :args (s/cat :xs (s/coll-of ident?)) :ret (s/coll-of string? :kind vector?))
(defn labels [xs] (mapv #(str/upper-case (namespace %)) (filter namespace xs)))
(s/fdef wrong :args (s/cat :xs (s/coll-of ident?)) :ret (s/coll-of string? :kind vector?))
(defn wrong [xs] (mapv #(str/upper-case (namespace %)) (remove namespace xs)))
(s/fdef unknown :args (s/cat :xs (s/coll-of clojure.lang.Named)) :ret (s/coll-of string? :kind vector?))
(defn unknown [xs] (mapv #(str/upper-case (namespace %)) (filter namespace xs)))")
        result (check/check-files [file] {})]
    (is (= [[5 "TSP2531"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [:space/key 'scope/key (keyword "" "key")]
         (vec (filter namespace [:space/key :plain 'scope/key 'plain (keyword "" "key")]))))
  (is (thrown? NullPointerException (mapv #(str/upper-case (namespace %)) (remove namespace [:plain])))))

(deftest testing-namespace-refines-immutable-identifiers
  (let [file (parse/parse-string "guard.clj" "(ns guard (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef good :args (s/cat :x ident?) :ret (s/nilable string?))
(defn good [x] (when (namespace x) (str/upper-case (namespace x))))
(s/fdef opposite :args (s/cat :x ident?) :ret (s/nilable string?))
(defn opposite [x] (when-not (namespace x) (str/upper-case (namespace x))))
(s/fdef unknown :args (s/cat :x clojure.lang.Named) :ret (s/nilable string?))
(defn unknown [x] (when (namespace x) (str/upper-case (namespace x))))")
        result (check/check-files [file] {})]
    (is (= [[5 "TSP2531"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= "SPACE" (when (namespace :space/key) (str/upper-case (namespace :space/key)))))
  (let [names (atom ["space" nil])
        unstable (reify clojure.lang.Named
                   (getName [_] "key")
                   (getNamespace [_] (first (first (swap-vals! names next)))))]
    (is (thrown? NullPointerException
                 (when (namespace unstable) (str/upper-case (namespace unstable)))))))

(deftest nil-tests-on-namespace-refine-the-original-identifier
  (let [file (parse/parse-string "guard.clj" "(ns guard (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef bound :args (s/cat :x ident?) :ret (s/nilable string?))
(defn bound [x] (when-some [ns (namespace x)] (str ns (str/upper-case (namespace x)))))
(s/fdef selected :args (s/cat :x ident?) :ret string?)
(defn selected [x] (if (nil? (namespace x)) \"\" (str/upper-case (namespace x))))
(s/fdef wrong :args (s/cat :x ident?) :ret (s/nilable string?))
(defn wrong [x] (when-not (some? (namespace x)) (str/upper-case (namespace x))))")
        result (check/check-files [file] {})]
    (is (= [[7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= "spaceSPACE" (when-some [ns (namespace :space/key)] (str ns (str/upper-case (namespace :space/key))))))
  (is (thrown? NullPointerException (when-not (some? (namespace :plain)) (str/upper-case (namespace :plain))))))

(deftest blank-guards-remove-nil-only-from-the-false-branch
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/def ::text (s/nilable string?))
(s/def ::config (s/keys :opt-un [::text]))
(s/fdef split-opts :args (s/cat :text ::text) :ret (s/coll-of string? :kind vector?))
(defn split-opts [text] (if (str/blank? text) [] (str/split text #\",\")))
(s/fdef from-config :args (s/cat :cfg ::config) :ret (s/nilable string?))
(defn from-config [cfg] (when-not (str/blank? (:text cfg)) (str/trim (:text cfg))))
(s/fdef retained :args (s/cat :text ::text) :ret (s/nilable string?))
(defn retained [text] (let [blank (str/blank? text)] (when-not blank (str/trim text))))
(s/fdef present-text? :args (s/cat :text ::text) :ret boolean?)
(defn present-text? [text] (not (str/blank? text)))
(s/fdef wrapped :args (s/cat :text ::text) :ret (s/nilable string?))
(defn wrapped [text] (when (present-text? text) (str/trim text)))
(s/fdef clean :args (s/cat :texts (s/coll-of (s/nilable string?) :kind vector?)) :ret (s/coll-of string? :kind vector?))
(defn clean [texts] (into [] (comp (remove str/blank?) (map str/trim)) texts))
(s/fdef wrong :args (s/cat :text ::text) :ret (s/nilable string?))
(defn wrong [text] (when (str/blank? text) (str/trim text)))
(s/fdef shadowed :args (s/cat :text ::text) :ret string?)
(defn shadowed [text] (let [blank? (constantly false)] (if (blank? text) \"\" (str/trim text))))
(defn untyped [text] (when-not (str/blank? text) (str/trim text)))
(defn needs-string [text] (when-not (str/blank? text) (subs text 0)))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as a]))
(a/split-opts nil)
(a/split-opts \"a,b\")
(a/split-opts 42)
(a/from-config {:text 42})")
        diagnostics (:diagnostics (check/check-files [client api] {}))]
    (is (= [["api.clj" 17 "TSP2531"] ["api.clj" 19 "TSP2531"] ["api.clj" 20 "TSP210-01"]
            ["api.clj" 21 "TSP210-01"] ["api.clj" 21 "TSP210-01"]
            ["client.clj" 4 "TSP2345"] ["client.clj" 5 "TSP2322"]]
           (mapv (juxt :file (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics)))
  (is (= ["a" "b"] (into [] (comp (remove str/blank?) (map str/trim)) [nil " " " a  " "b"])))
  (is (= "present" (let [text (StringBuilder. " present ")] (when-not (str/blank? text) (str/trim text)))))
  (is (thrown? ClassCastException (let [text (StringBuilder. " present ")] (when-not (str/blank? text) (subs text 0)))))
  (is (true? (str/blank? false)))
  (is (thrown? NullPointerException (when (str/blank? nil) (str/trim nil)))))

(deftest parse-long-as-a-callback-uses-the-literal-element-contract
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s]))
(s/fdef values :args (s/cat) :ret (s/coll-of #{\"0\" \"2\"} :kind vector? :min-count 1))
(defn values [] [\"0\" \"2\"])
(s/fdef mixed :args (s/cat) :ret (s/coll-of #{\"2\" \"bad\"} :kind vector? :min-count 1))
(defn mixed [] [\"2\" \"bad\"])")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api]))
(mapv parse-long (api/values))
(mapv inc (mapv parse-long (api/values)))
(mapv inc (mapv parse-long (api/mixed)))
(some clojure.core/parse-long (api/values))
(mapv parse-long [42])
(let [parse-long (fn [_] :local)] (mapv parse-long (api/values)))")
        result (check/check-files [api client] {})]
    (is (= [[4 "TSP2531"] [6 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))
    (is (= ["(s/coll-of int? :kind vector? :min-count 1)" "#{0 2}" "(s/coll-of keyword? :kind vector? :min-count 1)"]
           (mapv #(main/type-at result "client.clj" % 1) [2 5 7]))))
  (is (= [0 2] (mapv parse-long ["0" "2"])))
  (is (thrown? NullPointerException (mapv inc (mapv parse-long ["bad"])))))

(deftest string-parser-callbacks-share-the-direct-call-result-types
  (let [file (parse/parse-string "parsing.clj" "(ns parsing (:require [clojure.spec.alpha :as s]))
(s/fdef doubles :args (s/cat :values (s/coll-of #{\"1.25\" \"NaN\"} :kind vector?)) :ret (s/coll-of double? :kind vector?))
(defn doubles [values] (mapv parse-double values))
(s/fdef malformed :args (s/cat :values (s/coll-of #{\"1.25\" \"bad\"} :kind vector?)) :ret (s/coll-of double? :kind vector?))
(defn malformed [values] (mapv parse-double values))
(s/fdef flags :args (s/cat :values (s/coll-of #{\"false\"} :kind vector? :min-count 1)) :ret nil?)
(defn flags [values] (some parse-boolean values))
(s/fdef uuids :args (s/cat :values (s/coll-of #{\"1-1-1-1-1\"} :kind vector?)) :ret (s/coll-of uuid? :kind vector?))
(defn uuids [values] (mapv parse-uuid values))
(s/fdef malformed-uuids :args (s/cat :values (s/coll-of #{\"bad\"} :kind vector?)) :ret (s/coll-of uuid? :kind vector?))
(defn malformed-uuids [values] (mapv parse-uuid values))")
        result (check/check-files [file] {})]
    (is (= [[5 "TSP2322"] [11 "TSP2322"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [1.25 nil] (mapv parse-double ["1.25" "bad"])))
  (is (nil? (some parse-boolean ["false"])))
  (is (every? uuid? (mapv parse-uuid ["1-1-1-1-1"])))
  (is (= [nil] (mapv parse-uuid ["bad"]))))

(deftest replace-and-spec-check-non-nil-values-across-namespaces
  (let [api (parse/parse-string "api.clj" "(ns api (:require [clojure.spec.alpha :as s] [clojure.string :as str]))
(s/fdef replace-x :args (s/cat :x some?) :ret string?)
(defn replace-x [x] (str/replace x #\"x\" \"_\"))")
        client (parse/parse-string "client.clj" "(ns client (:require [api :as api] [clojure.string :as str] [clojure.spec.alpha :as s]))
(api/replace-x :x)
(api/replace-x false)
(api/replace-x {:x 1})
(str/replace 42 \"4\" \"0\")
(api/replace-x nil)
(s/fdef maybe-replace :args (s/cat :x (s/nilable string?)) :ret string?)
(defn maybe-replace [x] (str/replace x #\"x\" \"_\"))")
        issues (:diagnostics (check/check-files [api client] {}))]
    (is (= [["client.clj" 6 "TSP2345"] ["client.clj" 8 "TSP2531"]]
           (mapv (juxt :file (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= ":_" (str/replace :x #"x" "_")))
  (is (= "02" (str/replace 42 "4" "0")))
  (is (= "f0lse" (str/replace false "a" "0")))
  (is (thrown? NullPointerException (str/replace nil #"x" "_"))))

(deftest honest-incomplete-boundaries
  (is (some #(= "TSP210-01" (:code %))
            (diagnostics "(defn replace-with [^java.util.regex.Pattern pattern]
                           (replace \"abc\" pattern (fn [x] (s/trim x))))")))
  (is (= ["TSP2345"]
         (mapv :code (diagnostics "(replace \"abc\" #\"(a)\" (fn [x] (s/trim x)))")))))

(deftest replace-reports-arguments-from-the-closest-overload
  (is (= [["TSP2345" "\"_\" is not assignable to java.lang.Character"]]
         (mapv (juxt :code :message) (diagnostics "(replace 42 \\x \"_\")"))))
  (is (= [["TSP2345" "nil? is not assignable to some?"]
          ["TSP2345" "\"_\" is not assignable to java.lang.Character"]]
         (mapv (juxt :code :message) (diagnostics "(replace nil \\x \"_\")")))))

(deftest character-roundtrip
  (doseq [source ["\\a" "\\newline" "\\space" "\\u03bb"]]
    (let [node (first (:forms (parse/parse-string "char.clj" source)))]
      (is (= :char (:op node)))
      (is (= (read-string source) (parse/node->data node)))
      (is (= (read-string source) (read-string (parse/unparse node)))))))

(deftest runtime-probes-1-12-4
  (is (= "1.12.4" (clojure-version)))
  (doseq [[f input expected] [[str/upper-case "ab" "AB"] [str/lower-case "AB" "ab"]
                             [str/capitalize "ab" "Ab"] [str/trim " ab " "ab"]
                             [str/reverse "ab" "ba"] [str/blank? " " true]
                             [str/split-lines "a\nb" ["a" "b"]]]]
    (is (= expected (f (StringBuilder. input)))))
  (is (true? (str/blank? nil)))
  (is (= ["a" "b,c"] (str/split (StringBuilder. "a,b,c") #"," 2)))
  (is (str/starts-with? (StringBuilder. "ab") "a"))
  (is (str/ends-with? (StringBuilder. "ab") "b"))
  (is (str/includes? (StringBuilder. "ab") (StringBuilder. "b")))
  (is (= "a,b" (str/join "," (StringBuilder. "ab"))))
  (is (= "1422" (str/join 42 [1 2])))
  (is (= "" (str/join nil)))
  (is (= "a,b" (str/join "," (java.util.ArrayList. ["a" "b"]))))
  (is (= "xbc" (str/replace "abc" \a \x)))
  (is (= "xbc" (str/replace (StringBuilder. "abc") (StringBuilder. "a") (StringBuilder. "x"))))
  (is (= "xbc" (str/replace "abc" #"a" (StringBuilder. "x"))))
  (is (= "[\"b\" nil]" (str/replace "b" #"(a)?b" pr-str)))
  (is (= "\"a\"" (str/replace "a" #"a" pr-str)))
  (doseq [bad [42 nil (StringBuilder. "x")]]
    (is (thrown? Exception (str/replace "a" #"a" (fn [_] bad)))))
  (is (thrown? Exception (str/replace "a" \a "x")))
  (is (thrown? Exception (str/starts-with? "a" (StringBuilder. "a"))))
  (is (thrown? Exception (str/join 42))))


(deftest condp-inline-predicates-preserve-regex-capture-shapes
  (let [file (parse/parse-string
              "captures.clj"
              "(ns captures)
(defn join-two {:t/sig '[string? string? :-> string?]} [left right] (str left right))
(defn join-one {:t/sig '[string? :-> string?]} [text] text)
(defn parse-text {:t/sig '[string? :-> string?]} [text]
  (condp (fn [pattern value] (next (re-find pattern value))) text
    #\"^([a-z])([0-9])$\" :>> (fn [parts] (apply join-two parts))
    #\"^([a-z])$\" :>> (fn [parts] (apply join-one parts))
    \"\"))

(condp (fn [pattern value] (next (re-find pattern value))) \"a\"
  #\"^([a-z])$\" :>> (fn [parts] (apply join-two parts))
  \"\")")
        issues (:diagnostics (check/check-files [file] {:strict-nil true}))]
    (is (= [[11 "TSP2554"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))))


(deftest successful-private-matches-keep-only-required-groups
  (let [source (parse/parse-string "captures.clj" "(ns captures (:import [java.util.regex Matcher Pattern]))
(def ^Pattern required-pattern #\"(x)y\")
(def ^Pattern optional-pattern #\"(x)?y\")
(defn- required [^Matcher m] (.length (.group m 1)))
(defn right [^String input]
  (let [m (.matcher required-pattern input)]
    (when (.matches m) (required m))))
(defn- optional [^Matcher m] (.length (.group m 1)))
(defn maybe-group [^String input]
  (let [m (.matcher optional-pattern input)]
    (when (.matches m) (optional m))))
(defn- changed [^Matcher m]
  (.usePattern m #\"y\")
  (.length (.group m 0)))
(defn after-change [^String input]
  (let [m (.matcher required-pattern input)]
    (when (.matches m) (changed m))))
(defn- shadowed [^Matcher m] (.length (.group m 1)))
(defn from-shadow [^String input]
  (let [required-pattern optional-pattern
        m (.matcher required-pattern input)]
    (when (.matches m) (shadowed m))))
(defn- extra-arg [^Matcher m ignored] (.length (.group m 0)))
(defn changed-at-call [^String input]
  (let [m (.matcher required-pattern input)]
    (when (.matches m) (extra-arg m (.usePattern m #\"y\")))))")
        diagnostics (:diagnostics (check/check-files [source] {}))]
    (is (= [8 14 18 23]
           (mapv (comp :row :pos) (filter #(= "TSP2531" (:code %)) diagnostics)))
        (pr-str diagnostics))))

(deftest total-dotall-matches-remove-only-the-no-match-alternative
  (let [file (parse/parse-string "regex_total.clj" "(ns regex-total
  (:require [clojure.string :as str])
  (:import [java.util.regex Pattern]))
(defn line {:t/sig '[string? :-> string?]} [text]
  (let [[_ indent body] (re-matches #\"(?s)([ \\t]*)(.*)\" text)]
    (str (str/trim indent) (str/trim body))))
(defn plain {:t/sig '[string? :-> string?]} [text]
  (str/trim (re-matches #\"(?s).*\" text)))
(defn compiled {:t/sig '[string? :-> string?]} [text]
  (let [[_ body] (re-matches (Pattern/compile \"(.*)\" Pattern/DOTALL) text)]
    (str/trim body)))
(defn from-string {:t/sig '[string? :-> string?]} [text]
  (let [[_ body] (re-matches (re-pattern \"(?s)(.*)\") text)]
    (str/trim body)))
(defn missing-dotall {:t/sig '[string? :-> string?]} [text]
  (str/trim (re-matches #\".*\" text)))
(defn required-prefix {:t/sig '[string? :-> string?]} [text]
  (let [[_ body] (re-matches #\"(?s)a(.*)\" text)]
    (str/trim body)))
(defn optional-capture {:t/sig '[string? :-> string?]} [text]
  (let [[_ prefix body] (re-matches #\"(?s)([a-z]+)?(.*)\" text)]
    (str/trim prefix)))
(defn undecided-flag {:t/sig '[boolean? string? :-> string?]} [flag text]
  (str/trim (re-matches (if flag #\"(?s).*\" #\".*\") text)))
(defn literal-mode {:t/sig '[string? :-> string?]} [text]
  (str/trim (re-matches (Pattern/compile \"(?s).*\" Pattern/LITERAL) text)))
(defn both-total {:t/sig '[boolean? string? :-> string?]} [flag text]
  (str/trim (re-matches (if flag #\"(?s).*\" #\"(?s)(?:.*)\") text)))
(defn nonempty-pattern {:t/sig '[string? :-> string?]} [text]
  (str/trim (re-matches #\"(?s).+\" text)))
(defn nil-input {:t/sig '[(clojure.spec.alpha/nilable string?) :-> string?]} [text]
  (let [[_ body] (re-matches #\"(?s)(.*)\" text)]
    (str/trim body)))")]
    (doseq [strict-nil [false true]]
      (let [issues (:diagnostics (check/check-files [file] {:strict-nil strict-nil}))]
        (is (= [[16 "TSP2531"] [19 "TSP2531"] [22 "TSP2531"] [24 "TSP2531"]
                [26 "TSP2531"] [30 "TSP2531"] [32 "TSP2531"]]
               (mapv (juxt (comp :row :pos) :code) issues))
            (pr-str issues))))))

(deftest successful-index-tests-prove-presence-only-for-the-same-pair
  (let [source "(ns search (:require [clojure.string :as str]))
(defn lookup [^String text]
  (when (str/index-of text \":\")
    (subs text 0 (str/index-of text \":\"))
    (inc (str/last-index-of text \":\"))
    (inc (str/index-of text \"!\"))
    (inc (str/index-of text \":\" 2)))
  (when (str/last-index-of text \":\") (inc (str/index-of text \":\"))))"
        result (check/check-files [(parse/parse-string "search.clj" source)] {})]
    (is (= [[6 "TSP2531"] [7 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result)))))

(deftest character-matches-prove-unbounded-string-searches
  (let [source "(ns search (:require [clojure.string :as str]))
(defn split-at-colon [^String text ^String other]
  (when (= 1 (count (filter #{\\:} text)))
    (subs text 0 (str/index-of text \":\"))
    (inc (str/last-index-of text \\:))
    (inc (str/index-of text \":\" 1))
    (inc (str/index-of other \":\"))
    (inc (str/index-of text \";\"))
    (let [text other] (inc (str/index-of text \":\"))))
  (when (seq (filterv #{\\:} text)) (inc (str/index-of text \":\")))
  (when (some #{\\:} text) (inc (str/index-of text \":\")))
  (when (pos? (count (filter #{\\:} text))) (inc (str/index-of text \\:)))
  (when (zero? (count (filter #{\\:} text))) (inc (str/index-of text \":\")))
  (when (seq (filter #{\\: \\;} text)) (inc (str/index-of text \":\")))
  (let [filter (fn [_ _] [true])]
    (when (= 1 (count (filter #{\\:} text))) (inc (str/index-of text \":\")))))"
        ds (:diagnostics (check/check-files [(parse/parse-string "search.clj" source)] {}))]
    (is (= [6 7 8 9 13 14 16]
           (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds))) (pr-str ds))))

(deftest parse-long-uses-decimal-capture-bounds
  (let [source "(ns decimal)
(defn read-date [^String text]
  (when-let [[_ year month] (re-matches #\"(\\d{4})-([0-9]{1,2})\" text)]
    (+ (parse-long year) (parse-long month)))
  (when-let [n (re-find #\"\\d{1,18}\" text)] (inc (parse-long n)))
  (when (re-matches #\"[0-9]{2}\" text) (inc (parse-long text)))
  (when (re-find #\"[0-9]{2}\" text) (inc (parse-long text)))
  (when-let [[_ n] (re-find #\"id:(\\d+)\" text)] (inc (parse-long n)))
  (when-let [n (re-find #\"\\d{19}\" text)] (inc (parse-long n)))
  (when-let [n (re-find #\"\\d{0,4}\" text)] (inc (parse-long n)))
  (when-let [[_ n] (re-find #\"(\\d{2})?\" text)] (inc (parse-long n)))
  (when-let [n (re-find #\"(?U)\\d{2}\" text)] (inc (parse-long n)))
  (when-let [n (re-find #\"\\d{3}\" text)] (inc (parse-long (if (empty? text) n text)))))"
        ds (:diagnostics (check/check-files [(parse/parse-string "decimal.clj" source)] {}))
        errors (filter #(= :error (:severity %)) ds)]
    (is (= [7 8 9 10 11 12 13] (mapv (comp :row :pos) errors)) (pr-str ds))
    (is (str/includes? (or (:message (first (filter #(= 8 (get-in % [:pos :row])) errors))) "") "64-bit"))
    (is (= "n may be nil" (:message (first (filter #(= 11 (get-in % [:pos :row])) errors)))))
    (is (thrown? IllegalArgumentException (parse-long nil)))
    (is (= 999999999999999999 (parse-long "999999999999999999")))
    (is (nil? (parse-long "9999999999999999999")))))

(deftest decimal-captures-do-not-leak-across-patterns
  (let [source "(ns dates)
(defn run [^String text flag]
  (let [pattern (if flag #\"(\\d{2})\" #\"([a-z]{2})\")]
    (when-let [[_ part] (re-find pattern text)] (inc (parse-long part))))
  (when-let [[_ part] (re-find #\"(?U:(\\d{2}))\" text)] (inc (parse-long part)))
  (when-let [[_ part] (re-find #\"(?<month>[0-9]{2})\" text)] (inc (parse-long part)))
  (when-let [part (re-matches (re-pattern \"[0-9]{1,8}\") text)] (inc (parse-long part)))
  (when-let [part (re-find #\"[0-9]{1,}\" text)] (inc (parse-long part)))
  (when-let [[_ name suffix] (re-matches #\"^(\\w+)_([1-9]\\d*)$\" text)] (dec (parse-long suffix))))"
        ds (:diagnostics (check/check-files [(parse/parse-string "dates.clj" source)] {}))]
    (is (= [4 5 8 9] (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds))) (pr-str ds))
    (is (= [4 5] (mapv (comp :row :pos) (filter #(str/includes? (:message %) "invalid integers") ds))))
    (is (= [8 9] (mapv (comp :row :pos) (filter #(str/includes? (:message %) "digits exceed") ds))))))

(deftest parse-long-after-str
  (let [source "(ns roundtrip)
(defn read-number [n]
  (when (int? n) (inc (parse-long (str n))))
  (inc (parse-long (str (long n))))
  (when (integer? n) (inc (parse-long (str n))))
  (when (int? n) (inc (parse-long (str n \"0\"))))
  (inc (parse-long (str (when (int? n) n))))
  (inc (parse-long (str 9223372036854775808N)))
  (inc (parse-long (str (double n)))))"
        ds (:diagnostics (check/check-files [(parse/parse-string "roundtrip.clj" source)] {}))]
    (is (= [5 6 7 8 9] (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds))) (pr-str ds))))

(deftest signed-decimal-parser-results
  (let [source "(ns signed)
(defn parse-number [^String text]
  (when (re-matches #\"[+-]?\\d{1,18}\" text) (inc (parse-long text)))
  (when-let [[_ n] (re-find #\"x=(-?[0-9]{2})\" text)] (inc (parse-long n)))
  (when-let [n (re-find #\"\\+\\d{3}\" text)] (inc (parse-long n)))
  (when (re-matches #\"[-+]?\\d+\" text) (inc (parse-double text)))
  (when (re-matches #\"[+-]?\\d{19}\" text) (inc (parse-long text)))
  (when (re-matches #\"-?\\d*\" text) (inc (parse-double text)))
  (when (re-matches #\"[+-]*\\d{2}\" text) (inc (parse-long text)))
  (when (re-matches #\"[+|-]?\\d{2}\" text) (inc (parse-long text)))
  (when (re-matches #\"[+-]?\\d+\" text) (inc (parse-long text)))
  (when-let [[_ n] (re-find #\"x=(-?\\d+)?\" text)] (inc (parse-double n))))"
        ds (:diagnostics (check/check-files [(parse/parse-string "signed.clj" source)] {}))
        errors (filter #(= :error (:severity %)) ds)]
    (is (= [7 8 9 10 11 12] (mapv (comp :row :pos) errors)) (pr-str ds))
    (is (= "n may be nil" (:message (last errors))))
    (is (thrown? IllegalArgumentException (parse-double nil)))
    (is (= -99 (parse-long "-99")))
    (is (= 123 (parse-long "+123")))
    (is (= Double/POSITIVE_INFINITY (parse-double (apply str (repeat 400 "9")))))))

(deftest successful-subs-refines-local-index
  (let [source "(ns index (:require [clojure.string :as str]))
(defn split-at-marker [^String text]
  (let [i (str/index-of text \":\")
        prefix (subs text 0 i)]
    [prefix (subs text (inc i))]))
(defn after-statement [^String text]
  (let [i (str/index-of text \":\")]
    (subs text i)
    (inc i)))
(defn caught [^String text]
  (let [i (str/index-of text \":\")]
    (try (subs text i) (catch Exception _ nil))
    (inc i)))
(defn shadowed [^String text]
  (let [i (str/index-of text \":\")
        subs (fn [_ _] text)]
    (subs text i)
    (inc i)))
(defn rebound [^String text]
  (let [i (str/index-of text \":\")
        prefix (subs text i)
        i (str/index-of prefix \"/\")]
    (inc i)))"
        ds (:diagnostics (check/check-files [(parse/parse-string "index.clj" source)] {}))]
    (is (= [4 8 12 13 18 21 23] (mapv (comp :row :pos) (filter #(= :error (:severity %)) ds))) (pr-str ds))
    (is (thrown? NullPointerException (subs "abc" 0 nil)))
    (is (thrown? NullPointerException (subs "abc" nil)))))

(deftest namespace-requires-non-nil-input
  (let [source "(ns identifiers)
(defn dotted [x]
  (let [k (keyword x)]
    (if-let [scope (namespace k)]
      (str scope \".\" (name k))
      (name k))))
(defn compare-scope [x]
  (let [k (keyword x)]
    (if (= \"app\" (namespace k)) (name k) (name k))))
(defn parts [x]
  (let [k (keyword x)
        scope (namespace k)]
    [scope (name k)]))
(defn local-name [x]
  (let [k (keyword x) n (name k)]
    [n (namespace k)]))
(defn caught [x]
  (let [k (keyword x)]
    (if-let [scope (try (namespace k) (catch Exception _ nil))]
      scope
      (name k))))
(defn shadow [x]
  (let [k (keyword x) namespace (constantly nil)]
    (namespace k)
    (name k)))"
        ds (:diagnostics (check/check-files [(parse/parse-string "identifiers.clj" source)] {}))
        errors (filter #(= :error (:severity %)) ds)]
    (is (= [4 9 12 15 19 21 25] (mapv (comp :row :pos) errors)) (pr-str errors))
    (is (nil? (namespace :plain)))
    (is (thrown? NullPointerException (namespace nil)))
    (is (thrown? NullPointerException (name nil)))))

(deftest matcher-group-guard-only-protects-immediate-read
  (let [source "(ns groups (:require [clojure.string :as str]) (:import [java.util.regex Matcher]))
(defn read-groups [^Matcher m ^Matcher other]
  (cond-> [] (.group m 1) (conj (str/trim (.group m 1))))
  (when (.group m \"id\") (str/trim (.group m \"id\")))
  (if (.group m 1) (subs (.group m 1) 0) \"\")
  (when (.group m 1) (str/trim (.group m 2)))
  (when (.group m 1) (str/trim (.group other 1)))
  (when (.group m 1) (.find m) (str/trim (.group m 1)))
  (cond-> [] (.group m 1) (conj (.find m) (str/trim (.group m 1))))
  (when (.group m 1) (let [m other] (str/trim (.group m 1))))
  (when-not (.group m 1) (str/trim (.group m 1)))
  (if (.group m 1) \"\" (str/trim (.group m 1)))
  (when (.group m 1) (fn [] (str/trim (.group m 1))))
  (str/trim (.group m 1))
  (cond-> {} (.group m 1) (assoc :text (str/trim (.group m 1))))
  (cond-> [] (.group m 1) (conj (str/trim (.group m 1)))
             true (conj (str/trim (.group m 1))))
  (when (.group m 1) (str/trim (.group m 1)) (str/trim (.group m 1))))"
        ds (:diagnostics (check/check-files [(parse/parse-string "groups.clj" source)] {}))
        errors (filter #(= :error (:severity %)) ds)]
    (is (= [6 7 8 9 10 11 12 13 14 17 18] (mapv (comp :row :pos) errors)) (pr-str errors))
    (is (every? #(= "TSP2531" (:code %)) errors) (pr-str errors)))
  (let [m (re-matcher #"(x)?y" "xy y")]
    (is (.find m))
    (is (= "x" (.group m 1)))
    (is (.find m))
    (is (nil? (.group m 1)))))

(deftest immediate-whole-match-after-success
  (let [source "(ns matcher-guards (:require [clojure.string :as str]) (:import [java.util.regex Matcher]))
(defn read-match [^Matcher m ^Matcher other]
  (when (.find m) (str/trim (.group m)))
  (if (.matches m) (.length (.group m 0)) 0)
  (cond-> [] (.lookingAt m) (conj (str/trim (.group m))))
  (when (.find m) (str/trim (.group m 1)))
  (when (.matches m) (str/trim (.group other)))
  (when (.find m) (.usePattern m #\"x\") (str/trim (.group m)))
  (if (.matches m) \"\" (str/trim (.group m)))
  (when-not (.lookingAt m) (str/trim (.group m)))
  (when (.find m) (fn [] (str/trim (.group m))))
  (when (.find m) (let [m other] (str/trim (.group m))))
  (when (.find m) (str (.usePattern m #\"x\") (str/trim (.group m))))
  (if-not (.find m) (str/trim (.group m)) nil)
  (when (.find m) (let [_ (.usePattern m #\"y\") s (.group m)] (str/trim s)))
  (cond (.find m) (str/trim (.group m 1)))
  (when (.find m) (let [s (.group m)] (str/trim s)))
  (if-not (.find m) nil (str/trim (.group m)))
  (cond (.matches m) (str/trim (.group m)))
  (while (.find m) (.length (.group m)))
  (str/trim (.group m)))"
        issues (:diagnostics (check/check-files [(parse/parse-string "matcher_guards.clj" source)] {}))]
    (is (= (mapv #(vector % "TSP2531") (conj (vec (range 6 17)) 21))
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [m (re-matcher #"(x)?y" "y")]
    (is (.find m))
    (is (= "y" (.group m) (.group m 0)))
    (is (nil? (.group m 1)))
    (.usePattern m #"y")
    (is (nil? (.group m)))))

(deftest re-pattern-with-string-fragments-from-vars
  (let [source "(ns patterns)
(def ^:private classes \"\\\\p{L}\\\\p{M}\\\\p{N}\")
(def ^:private word (str \"[\\\\p{L}\\\\p{N}][\" classes \"]*\"))
(def ^:private pattern (re-pattern word))
(defn size [^String text] (.length text))
(defn by-word [^String s] (mapv size (re-seq pattern s)))
(def with-capture (str \"(\" classes \")\"))
(defn problem [^String s] (mapv size (re-seq (re-pattern with-capture) s)))
(def ^:dynamic *piece* \"a\")
(def changing (str \"b\" *piece*))
(defn unproven [^String s] (mapv size (re-seq (re-pattern changing) s)))"
        issues (:diagnostics (check/check-files [(parse/parse-string "patterns.clj" source)] {}))]
    (is (= [[8 "TSP2345"] [11 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (let [classes "\\p{L}\\p{M}\\p{N}"
        pattern (re-pattern (str "[\\p{L}\\p{N}][" classes "]*"))]
    (is (= ["item" "42"] (re-seq pattern "item 42")))
    (is (= [["a" "a"]] (re-seq (re-pattern (str "([" classes "])")) "a")))))

(deftest a-present-threaded-result-requires-a-present-source
  (let [source "(ns saved-source (:require [clojure.string :as str]))
(defn paths {:t/sig '[(s/nilable string?) (s/nilable string?) :-> t/unknown]} [domain other]
  (let [base (some-> domain (str/replace #\"^www\\.\" \"\"))]
    (when base (str/starts-with? domain \"www.\")) (when-let [x base] (str/trim domain))
    (when (some? base) (str/trim domain))
    (when-not base (str/trim domain))
    (when base (str/trim other))
    (let [domain other] (when base (str/trim domain))))
  (let [tail (some->> domain (str \"prefix\"))]
    (when (some? tail) (str/trim domain)))
  (when-let [base (some-> domain str/trim)] (str/trim domain))
  (when (some-> domain str/trim) (str/trim domain))
  (when (some? (some-> domain str/trim)) (str/trim domain))
  (when-some [tail (some->> domain str)] (str/trim domain))
  (str/trim domain))
(defn maybe-flag {:t/sig '[(s/nilable boolean?) :-> t/unknown]} [x]
  (let [label (some-> x str)]
    (when label (if x 0 (inc \"bad\")))))"
        issues (:diagnostics (check/check-files [(parse/parse-string "saved_source.clj" source)] {}))]
    (is (= [[6 "TSP2531"] [7 "TSP2531"] [8 "TSP2531"] [15 "TSP2531"] [18 "TSP2345"]]
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (= "false" (some-> false str)))
  (is (nil? (some-> "present" (get :missing)))))

(deftest repeated-string-parses-use-the-same-parser-and-binding
  (let [source "(ns parse-saved)
(defn read-value [^String s ^String other]
  (when (parse-long s) (inc (parse-long s)))
  (when (some? (parse-long s)) (inc (parse-long s)))
  (when-let [n (parse-long s)] (+ n (parse-long s)))
  (when (parse-long s) (inc (parse-long other)))
  (when (parse-long s) (let [s other] (inc (parse-long s))))
  (when (parse-long s) (inc (parse-double s)))
  (when-not (parse-long s) (inc (parse-long s)))
  (when (parse-double s) (inc (parse-double s)))
  (when (parse-uuid s) (.version (parse-uuid s)))
  (inc (parse-long s)))
(defn saved [^String s]
  (let [parsed (parse-long s)]
    (when parsed (inc (parse-long s))))
  (when (some-> s parse-long) (inc (parse-long s)))
  (when (some-> s (str \"1\") parse-long) (inc (parse-long s)))
  (when (some-> s parse-long str) (inc (parse-long s)))
  (let [parse-long (constantly 4)] (when (parse-long s) (inc (clojure.core/parse-long s)))))
(defn bool-only {:t/sig '[boolean? :-> boolean?]} [flag] flag)
(defn bool-value [^String s]
  (when-some [v (parse-boolean s)] (bool-only (parse-boolean s)))
  (when-not (parse-boolean s) (bool-only (parse-boolean s))))"
        issues (:diagnostics (check/check-files [(parse/parse-string "parse_saved.clj" source)] {}))]
    (is (= (mapv #(vector % "TSP2531") [6 7 8 9 12 17 19 23])
           (mapv (juxt (comp :row :pos) :code) issues))
        (pr-str issues)))
  (is (false? (parse-boolean "false")))
  (is (nil? (parse-boolean "invalid")))
  (is (= 1 (some-> "" (str "1") parse-long)))
  (is (nil? (parse-long ""))))

(deftest parsing-checks-the-input-before-refining-it
  (let [source "(ns parsed-inputs (:require [clojure.string :as str]))
(defn parse-id [id]
  (cond-> {} (some-> id parse-long) (assoc :id (inc (parse-long id)))))
(defn label [raw]
  (when-let [n (parse-long raw)] (str/trim raw)))
(defn invalid [^String s]
  (when s (inc (parse-long s))))
(defn fail [^String s]
  (when (parse-long s) (inc (parse-long (str s \"x\")))))"
        issues (:diagnostics (check/check-files [(parse/parse-string "parsed_inputs.clj" source)] {}))]
    (is (= [[3 22 "TSP210-01"] [5 28 "TSP210-01"] [7 16 "TSP2531"] [9 29 "TSP2531"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code) issues))
        (pr-str issues))))

(deftest nullable-parser-results-explain-the-failing-branch
  (let [source "(ns parse-reason)
(defn to-numeric {:t/sig '[string? :-> number?]} [s]
  (if (re-find #\"\\.\" s)
    (parse-double s)
    (or (parse-long s) (biginteger s))))
(defn millis [^String s] (* 1000 (parse-long s)))
(defn label {:t/sig '[string? :-> boolean?]} [s] (parse-boolean s))
(defn guarded {:t/sig '[string? :-> number?]} [s]
  (if (some? (parse-double s)) (parse-double s) nil))
(defn maybe-id [^String s]
  (let [id (parse-uuid s)] (.version id)))"
        issues (:diagnostics (check/check-files [(parse/parse-string "parse_reason.clj" source)] {}))
        [branch integer flag guarded uuid] issues]
    (is (= [[3 "TSP2322"] [6 "TSP2531"] [7 "TSP2322"] [9 "TSP2322"] [11 "TSP2531"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= {:file "parse_reason.clj" :pos {:row 4 :col 5 :end-row 4 :end-col 21}
            :message "parse-double returns nil for invalid floating-point text"}
           (first (:related branch))))
    (is (str/includes? (:message integer) "signed 64-bit range"))
    (is (str/includes? (:message flag) "\"true\" or \"false\""))
    (is (empty? (:related guarded)))
    (is (str/includes? (:message uuid) "invalid UUID text")))
  (is (nil? (parse-double "1.2.3")))
  (is (nil? (parse-boolean "TRUE"))))

(deftest successful-decimal-parses-preserve-positive-capture-bounds
  (let [file (parse/parse-string "token.clj" "(ns token (:require [clojure.spec.alpha :as s]))
(s/fdef positive :args (s/cat :n pos-int?))
(defn positive [n] n)
(defn read-token [^String text]
  (when-let [[_ digits] (re-matches #\"^([1-9]\\d*)_.+$\" text)]
    (positive (Integer/parseInt digits))
    (positive (Long/parseLong digits))
    (when-let [n (parse-long digits)] (positive n))
    (inc (parse-long digits)))
  (when-let [digits (re-matches #\"-?[1-9][0-9]*\" text)] (positive (Integer/parseInt digits)))
  (when-let [digits (re-matches #\"[0-9]+\" text)] (positive (Long/parseLong digits)))
  (when-let [digits (re-matches #\"[1-9][0-9]*\" text)] (positive (Integer/parseInt digits 16))))")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[9 "TSP2531"] [10 "TSP210-01"] [11 "TSP210-01"] [12 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) ds)) (pr-str ds))
    (is (str/includes? (or (:message (first ds)) "") "digits exceed"))
    (is (nil? (parse-long "9223372036854775808")))
    (is (thrown? NumberFormatException (Integer/parseInt "2147483648")))))

(deftest replacement-references-use-the-regex-capture-count
  (let [source (parse/parse-string "sample_test.clj" "(ns sample-test (:require [clojure.string :as s] [clojure.test :as t]))
(s/replace \"a\" #\"(a)\" \"$2\")
(s/replace-first \"a\" #\"a\" \"$1\")
(s/replace \"a\" #\"(a)\" \"$10\")
(s/replace \"x\" #\"a\" \"$1\")
(s/replace \"a\" \"a\" \"$1\")
(s/replace \"a\" #\"a\" \"$0\")
(s/replace \"a\" #\"a\" \"\\\\$1\")
(s/replace \"a\" #\"(?<name>a)\" \"${name}\")
(defn rewrite [s] (s/replace s #\"(?:foo)(bar)\" \"$1/$2\"))
(t/deftest negative
  (t/is (thrown? IndexOutOfBoundsException (s/replace \"a\" #\"a\" \"$1\")))
  (t/is (thrown? IllegalArgumentException (s/replace \"a\" #\"a\" \"$1\")))
  (try (s/replace \"a\" #\"a\" \"$1\") (catch IndexOutOfBoundsException e :ok))
  (try (s/replace \"a\" #\"a\" \"$1\") (catch IndexOutOfBoundsException e (throw e))))")
        issues (filterv #(= :error (:severity %)) (:diagnostics (check/check-files [source] {})))]
    (is (= [2 3 10 13 15] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= "TSP2345" (:code %)) issues))
    (is (re-find #"group 2" (or (:message (first issues)) ""))))
  (is (= "a0" (str/replace "a" #"(a)" "$10")))
  (is (thrown? IndexOutOfBoundsException (str/replace-first "a" #"a" "$1"))))

(deftest malformed-replacement-references-are-distinct-from-missing-groups
  (let [source (parse/parse-string "repl_test.clj" "(ns repl-test (:require [clojure.string :as s] [clojure.test :as t]))
(s/replace \"a\" #\"a\" \"$\")
(s/replace-first \"a\" #\"a\" \"$$\")
(s/replace \"a\" #\"a\" \"\\\\\")
(s/replace \"a\" #\"a\" \"$x\")
(s/replace \"a\" #\"a\" \"\\\\$\")
(s/replace \"a\" #\"a\" \"\\\\\\\\\")
(s/replace \"a\" \"a\" \"$\")
(s/replace \"x\" #\"a\" \"$\")
(t/deftest expected
  (t/is (thrown? IllegalArgumentException (s/replace \"a\" #\"a\" \"$\")))
  (t/is (thrown? IndexOutOfBoundsException (s/replace \"a\" #\"a\" \"$\")))
  (try (s/replace \"a\" #\"a\" \"$$\") (catch IllegalArgumentException e :ok)))")
        issues (filterv #(= :error (:severity %)) (:diagnostics (check/check-files [source] {})))]
    (is (= [2 3 4 5 12] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(str/includes? (:message %) "IllegalArgumentException") issues)))
  (is (thrown? IllegalArgumentException (str/replace "a" #"a" "$")))
  (is (= "$" (str/replace "a" #"a" "\\$"))))

(deftest bounded-searches-prove-presence-but-can-miss-earlier-matches
  (let [source "(ns search (:require [clojure.string :as s]))
(defn split [^String text offset]
  (when (s/index-of text \":\" 2) (inc (s/last-index-of text \":\")))
  (when (s/last-index-of text \":\" offset) (inc (s/index-of text \":\")))
  (when-not (s/index-of text \":\" 2) (inc (s/index-of text \":\")))
  (when (s/index-of text \":\" 2) (inc (s/index-of text \"!\")))
  (when (s/index-of text \":\" 2) (inc (s/index-of text \":\" 4)))
  (when (s/index-of text \":\" 2)
    (let [text (str text)] (inc (s/index-of text \":\")))))"
        ds (filterv #(= "TSP2531" (:code %))
                    (:diagnostics (check/check-files [(parse/parse-string "search.clj" source)] {})))]
    (is (= [5 6 7 9] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (every? #(= #{:search-miss} (:reasons %)) ds)))
  (is (nil? (str/index-of ":abc" ":" 2)))
  (is (zero? (str/index-of ":abc" ":"))))

(deftest search-reason-survives-unknown-inputs
  (let [ds (diagnostics "(defn split [s] (let [i (s/index-of s \":\")] (subs s 0 i)))
(defn other [s] (let [i (s/last-index-of s \":\")] (inc i)))
(defn shadow [s] (let [index-of (fn [_ _] (when s 2)) i (index-of s \":\")] (inc i)))")]
    (is (= [#{:search-miss} #{:search-miss} nil]
           (mapv :reasons (filter #(= "TSP2531" (:code %)) ds))) (pr-str ds))))

(deftest offsets-bound-possible-indices-even-without-literal-text
  (let [source "(ns bounds (:require [clojure.string :as str] [clojure.spec.alpha :as s]))
(s/def ::text (s/and string? #(<= 2 (count %) 4)))
(defn beyond {:t/sig '[::text :-> nil?]} [s] (str/index-of s \"a\" 4))
(defn only-last {:t/sig '[::text :-> (s/nilable #{3})]} [s] (str/index-of s \\a 3))
(defn only-first {:t/sig '[string? :-> (s/nilable #{0})]} [s] (str/last-index-of s \"x\" 0))
(defn empty-forward {:t/sig '[string? :-> #{0}]} [s] (str/index-of s \"\"))
(defn clamped {:t/sig '[::text :-> (s/int-in 2 5)]} [s] (str/index-of s \"\" 9))
(defn empty-back {:t/sig '[::text :-> #{1}]} [s] (str/last-index-of s \"\" 1))
(defn wrapped {:t/sig '[::text :-> #{1}]} [s] (str/index-of s \"\" 4294967297))
(defn offset {:t/sig '[string? int? :-> int?]} [s i] (str/index-of s \"\" i))
(defn partial {:t/sig '[string? int? :-> any?]} [s i] (inc (str/last-index-of s \"\" i)))
(defn maybe-empty {:t/sig '[::text string? :-> (s/nilable (s/int-in 2 5))]} [s n] (str/index-of s n 9))
(defn not-always-nil {:t/sig '[::text string? :-> nil?]} [s n] (str/index-of s n 9))"
        result (check/check-files [(parse/parse-string "bounds.clj" source)] {})]
    (is (= [[11 "TSP2531"] [13 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
        (pr-str (:diagnostics result))))
  (is (= [0 2 2 nil] (mapv #(str/index-of "ab" %1 %2) ["" "" "" "a"] [-1 2 9 2])))
  (is (= [nil 0 2 2] (mapv #(str/last-index-of "ab" "" %) [-1 0 2 9]))))

(deftest split-accessors-explain-missing-fields
  (let [ds (diagnostics "(defn card-id [s] (parse-long (second (s/split s #\":\"))))
(defn label [s] (s/trim (first (s/split s #\",\"))))
(defn safe [s] (some-> (s/split s #\":\") second parse-long))
(inc (first [nil]))")
        issues (filterv #(= "TSP2531" (:code %)) ds)]
    (is (= [2 3 5] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= [#{:short-sequence} #{:short-sequence} #{:nil-element}] (mapv :reasons issues))))
  (is (thrown? IllegalArgumentException (parse-long (second (str/split "card:" #":"))))))

(deftest fresh-match-proves-required-captures-only-for-immediate-reads
  (let [source "(ns match (:require [clojure.string :as str]))
(def digits #\"([0-9]+)\")
(defn read-id [^String s]
  (let [m (re-matcher #\"a([0-9]+)\" s)] (when (.find m) (parse-long (.group m 1))))
  (let [m (re-matcher digits s)] (if (.matches m) (str/trim (.group m 1)) nil))
  (let [m (.matcher #\"(x)\" s)] (when (.lookingAt m) (.length (.group m 1))))
  (let [m (re-matcher #\"(x)?y\" s)] (when (.find m) (str/trim (.group m 1))))
  (let [m (re-matcher digits s)] (.usePattern m #\"(x)?y\") (when (.find m) (str/trim (.group m 1))))
  (let [m (re-matcher digits s)] (when (.find m) (.usePattern m #\"(x)?y\") (str/trim (.group m 1))))
  (let [m (re-matcher digits s)] (when (.find m) (fn [] (str/trim (.group m 1)))))
  (let [m (re-matcher digits s)] (when-not (.find m) (str/trim (.group m 1))))
  (let [m (re-matcher digits s) other (re-matcher #\"(x)?y\" s)]
    (when (.find m) (parse-long (.group other 1)))))"
        ds (:diagnostics (check/check-files [(parse/parse-string "match.clj" source)] {}))]
    (is (= [7 8 9 10 11 13] (mapv (comp :row :pos) (filter #(= "TSP2531" (:code %)) ds))) (pr-str ds))))

(deftest subs-rejects-only-impossible-ranges
  (let [file (parse/parse-string "slice.clj" "(ns slice (:require [clojure.spec.alpha :as s] [clojure.test :as t]))
(subs \"abc\" -1)
(subs \"abc\" 2 1)
(subs \"abc\" 4)
(subs \"😀\" 0 3)
(subs \"😀\" 0 2)
(subs \"abc\" 3 3)
(subs \"abc\" 4294967296)
(s/def ::small (s/and string? #(<= 1 (count %) 3)))
(defn short {:t/sig '[::small :-> string?]} [s] (subs s 4))
(defn possible {:t/sig '[::small :-> string?]} [s] (subs s 2))
(defn reversed {:t/sig '[string? (s/int-in 3 6) :-> string?]} [s i] (subs s i 2))
(let [subs (fn [_ _] :ok)] (subs \"\" 1))
(t/deftest negative
  (t/is (thrown? StringIndexOutOfBoundsException (subs \"\" 1)))
  (t/is (thrown? IndexOutOfBoundsException (subs \"x\" -1)))
  (t/is (thrown? ArithmeticException (subs \"x\" 4294967296)))
  (try (subs \"x\" 2) (catch StringIndexOutOfBoundsException e :ok))
  (t/is (thrown? ArithmeticException (subs \"x\" 2)))
  (t/is (thrown? IndexOutOfBoundsException (fn [] (subs \"x\" 2)))))
(try (subs \"x\" 2) (catch StringIndexOutOfBoundsException e :ok))")
        result (check/check-files [file] {})
        ds (filterv #(= :error (:severity %)) (:diagnostics result))]
    (is (= [2 3 4 5 8 10 12 19 20 21] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (every? #(= "TSP330-02" (:code %)) ds))
    (is (= "t/never" (main/type-at result "slice.clj" 3 1))))
  (is (thrown? StringIndexOutOfBoundsException (subs "abc" 2 1)))
  (is (thrown? ArithmeticException (subs "abc" 4294967296)))
  (is (= "😀" (subs "😀" 0 2))))

(deftest java-string-index-contracts
  (let [file (parse/parse-string "java-string.clj" "(ns java-string (:require [clojure.test :as t]))
(.substring \"abc\" 4)
(. \"abc\" substring 2 1)
(.subSequence \"abc\" -1 3)
(.charAt \"abc\" 3)
(.charAt \"abc\" -1)
(.substring \"abc\" 3)
(.subSequence \"abc\" 1 3)
(.charAt \"abc\" 2)
(subs \"abc\" 1 2)
(.substring (StringBuilder. \"abc\") 1)
(t/deftest negative
  (t/is (thrown? StringIndexOutOfBoundsException (.charAt \"\" 0)))
  (t/is (thrown? IndexOutOfBoundsException (.substring \"a\" 2)))
  (t/is (thrown? ArithmeticException (.subSequence \"a\" 1 0))))
(.charAt \"😀\" 1)
(.substring \"😀\" 1)
(.substring \"😀\" 0 2)")
        result (check/check-files [file] {})
        ds (filterv #(= :error (:severity %)) (:diagnostics result))]
    (is (= [2 3 4 5 6 15] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (every? #(= "TSP330-02" (:code %)) ds))
    (is (= ["\"\"" "\"bc\"" "char" "\"b\"" "\"😀\""]
           (mapv #(main/type-at result "java-string.clj" % 1) [7 8 9 10 18])))))

(deftest nullable-class-name-edits
  (let [source "(ns class-name)
(defn render [x] (.getCanonicalName ; keep
                    (class (identity x))))
(defn simple [x] (.getSimpleName (class x)))
(defn saved [x] (let [k (class x)] (.getName k)))
(defn unsafe [x] (.getDeclaredField (class x) \"secret\"))
(defn guarded [x] (when (some? x) (.getName (class x))))
(defn threaded [x] (-> x class .getName))"
        issues (fn [body]
                 (filterv #(= "TSP2531" (:code %))
                          (:diagnostics (check/check-files [(parse/parse-string "class-name.clj" body)] {}))))
        ds (issues source)
        fixes (mapcat :fixes ds)
        changed (if (seq fixes) (edits/apply-edits source (mapcat :edits fixes)) source)]
    (is (= [3 4 5 6 8] (mapv (comp :row :pos) ds)) (pr-str ds))
    (is (every? #(= #{:nullable-class} (:reasons %)) ds))
    (is (= ["review" "review"] (mapv :risk fixes)))
    (is (str/includes? changed "(clojure.core/some-> ; keep\n                    (class (identity x)) .getCanonicalName)"))
    (is (= [5 6 8] (mapv (comp :row :pos) (issues changed))))))

(deftest string-index-assertions-on-literals
  (let [file (parse/parse-string "slice_test.clj" "(ns slice-test (:require [clojure.test :as t]))
(t/is (thrown? Exception (subs \"abc\" 3)))
(t/is (thrown-with-msg? RuntimeException #\"x\" (clojure.core/subs \"abc\" 1 1)))
(t/is (thrown? IndexOutOfBoundsException (.charAt \"😀\" 1)))
(t/is (thrown? Throwable (.substring \"\" 0)))
(t/is (thrown? Exception (.subSequence \"abc\" 0 3)))
(t/is (thrown? Exception (subs \"abc\" 4)))
(t/is (thrown? RuntimeException (.charAt \"abc\" 3)))
(t/is (thrown? Throwable (subs \"abc\" 4294967296)))
(t/is (thrown? ArithmeticException (subs \"abc\" -1)))
(t/is (thrown? Exception (throw (Exception.)) (subs \"abc\" 1)))
(let [subs (fn [_ _] (throw (Exception.)))] (t/is (thrown? Exception (subs \"abc\" 2))))
(t/is (thrown? Exception (subs (do (throw (Exception.)) \"abc\") 0)))
(t/is (thrown? Exception (subs \"abc\" (do (throw (Exception.)) 0))))
(t/is (thrown? Exception (.charAt \"a\" (Integer/parseInt \"bad\"))))")
        issues (filterv #(= :error (:severity %)) (:diagnostics (check/check-files [file] {})))]
    (is (= [2 3 4 5 6 10] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (= (conj (vec (repeat 5 "TSP420-05")) "TSP330-02") (mapv :code issues)))))

(deftest private-input-census-includes-references-in-other-batches
  (let [source (parse/parse-string "names.clj" "(ns names (:require [clojure.string :as str]))
(defn- scope [k] (str/upper-case (namespace k)))
(defn scope-of [] (scope :example/key))")
        fillers (mapv #(parse/parse-string (str "f" % ".clj") (str "(ns f" % ")")) (range 126))
        rows (fn [tail]
               (let [files (into [source] (conj fillers (parse/parse-string "last.clj" tail)))
                     result (check/check-files files {:strict-nil true ::check/parallel-bodies true
                                                      ::check/diagnostics-only true})]
                 (into [] (comp (filter #(= "TSP2531" (:code %))) (map (comp :row :pos)))
                       (:diagnostics result))))]
    (is (= [] (rows "(ns last-file) (ns-resolve 'other 'scope)")))
    (is (= [2] (rows "(ns last-file) (ns-resolve 'names 'scope)")))))
