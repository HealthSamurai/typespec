(ns typespec.reader-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [rewrite-clj.node :as node]
            [rewrite-clj.parser :as reader]
            [rewrite-clj.reader :as input]
            [typespec.cancellation :as cancellation]
            [typespec.check :as check]
            [typespec.env :as env]
            [typespec.parse :as parse]))

(deftest repeated-symbols-keep-independent-source-locations-and-hints
  (let [[a b c d] (:forms (parse/parse-string "names.clj" "^String x\nx\na/x\nb/x"))]
    (is (identical? (:val a) (:val b)))
    (is (= [1 2 3 4] (mapv #(get-in % [:pos :row]) [a b c d])))
    (is (= 'String (get-in a [:meta 0 :val])))
    (is (nil? (:meta b)))
    (is (= '[x x a/x b/x] (mapv :val [a b c d])))))

(deftest diagnostic-source-text-preserves-delimiters-and-escapes
  (let [text "(f   '[nil true 1] {:k #{:only}}  #'g #(h % \\space \"x\\n\\\"y\") [] () {})"
        form (first (:forms (parse/parse-string "example.clj" text)))]
    (is (= "(f '[nil true 1] {:k #{:only}} #'g #(h % \\space \"x\\n\\\"y\") [] () {})"
           (parse/unparse form)))
    (is (= "(f …)" (parse/unparse {:op :list :children (list {:op :sym :val 'f} {:op :opaque})})))
    (is (= "…" (parse/unparse nil)))))

(deftest reader-positions-retain-source-coordinates
  (let [token (reader/parse-string "label")
        position {:row 1 :col 1 :end-row 1 :end-col 6}]
    (doseq [metadata [(assoc position :extra :reader) (with-meta position {:extra :reader})]]
      (let [converted (:pos (parse/convert (with-meta token metadata) {}))]
        (is (= position converted))
        (is (nil? (meta converted)))))
    (is (= (assoc position :end-col nil)
           (:pos (parse/convert (with-meta token (dissoc position :end-col)) {}))))))

(deftest positions-obey-persistent-map-semantics
  (let [pos (:pos (first (:forms (parse/parse-string "source.clj" "  name"))))
        plain {:row (int 1) :col (int 3) :end-row (int 1) :end-col (int 7)}]
    (is (map? pos))
    (is (= pos plain pos))
    (is (.equals pos plain))
    (is (.equals plain pos))
    (is (= (hash pos) (hash plain)))
    (is (= (.hashCode pos) (.hashCode plain)))
    (is (= :found (get {pos :found} plain)))
    (is (= :found (get {plain :found} pos)))
    (is (= [1 3 1 7 :missing] (mapv #(pos % :missing) [:row :col :end-row :end-col :extra])))
    (is (= 3 (apply pos [:col])))
    (is (thrown? clojure.lang.ArityException (pos)))
    (is (thrown? clojure.lang.ArityException (pos :row nil :extra)))
    (is (= (seq plain) (seq pos)))
    (is (= plain (reduce-kv assoc {} pos)))
    (is (= (pr-str plain) (pr-str pos)))
    (is (= plain (edn/read-string (pr-str pos))))
    (is (= {:m true} (meta (with-meta pos {:m true}))))
    (is (= (assoc plain :row 10 :extra true) (assoc pos :row 10 :extra true)))
    (is (= (dissoc plain :end-col) (dissoc pos :end-col)))
    (is (= {} (empty pos)))
    (is (thrown? UnsupportedOperationException (.put ^java.util.Map pos :row 3)))
    (is (= 1 (pos :row))))
  (let [pos (:pos (parse/convert (with-meta (reader/parse-string "x") {}) {}))]
    (is (contains? pos :end-col))
    (is (nil? (get pos :end-col :missing)))
    (is (not (contains? pos :other)))))

(deftest reader-nodes-support-map-edits-without-changing-the-source
  (let [form (first (:forms (parse/parse-string "nodes.clj" "(str false :k)")))
        [head flag key] (:children form)
        edited (-> form
                   (assoc-in [:children 0 :val] 'vector)
                   (update-in [:children 1] assoc :meta [key])
                   (assoc :directives [head]))]
    (is (= "(str false :k)" (parse/unparse form)))
    (is (= "(vector false :k)" (parse/unparse edited)))
    (is (= [key] (get-in edited [:children 1 :meta])))
    (is (= [head] (:directives edited)))
    (is (nil? (:meta flag)))
    (is (false? (get flag :val :missing)))
    (is (= (map :pos (:children form)) (map :pos (:children edited))))
    (doseq [node [form head flag key]]
      (let [plain (edn/read-string (pr-str node))]
        (is (= node plain node))
        (is (= (hash plain) (hash node)))
        (is (= (keys plain) (keys node)))
        (is (= (assoc plain :extra 1) (persistent! (assoc! (transient node) :extra 1))))
        (is (= (dissoc plain :pos) (dissoc node :pos)))
        (is (= (select-keys plain [:op :val :children]) (select-keys node [:op :val :children])))))))

(deftest shared-row-numbers-preserve-wide-and-multiline-positions
  (doseq [line [127 128 4095 4096 5000]]
    (let [text (str (apply str (repeat (dec line) "\n")) "(f x\n  y)")
          form (first (:forms (parse/parse-string "line.clj" text)))
          [f x y] (:children form)]
      (is (= {:row line :col 1 :end-row (inc line) :end-col 5} (:pos form)))
      (is (= {:row line :col 4 :end-row line :end-col 5} (:pos x)))
      (is (= (inc line) (get-in y [:pos :row])))
      (when (<= 128 line 4095)
        (is (identical? (get-in f [:pos :row]) (get-in x [:pos :end-row])))))))

(deftest top-level-trivia-preserves-directives-and-diagnostic-positions
  (let [run (fn [prefix]
              (let [source (str "; header\r\n(ns fixture),\r\n" prefix
                                "\r\n; between forms\r\n(inc \"wrong\")")]
                (:diagnostics (check/check-files [(parse/parse-string "trivia.clj" source)] {}))))
        valid (run "#_(t/ignore TSP2345 \"fixture\")")
        invalid (run "#_:unrelated")]
    (is (empty? valid) (pr-str valid))
    (is (= [[5 6 "TSP2345"]] (mapv (juxt (comp :row :pos) (comp :col :pos) :code) invalid))
        (pr-str invalid))))

(deftest top-level-separators-match-the-cancellable-reader
  (let [prefix (str "#! fixture\r\n,\u2003(ns example)\r\n; header\r\n"
                    "#_(t/ignore TSP2345 \"fixture\"),\u2003\r(inc \"ignored\")\r\n,\t")
        source (str prefix "(inc \"wrong\") ; at EOF")
        file (parse/parse-string "trivia.clj" source)
        cancellable (binding [cancellation/*requested?* (constantly false)]
                      (parse/parse-string "trivia.clj" source))
        malformed (str prefix "]")
        failure (fn [requested?]
                  (binding [cancellation/*requested?* requested?]
                    (try (parse/parse-string "trivia.clj" malformed)
                         (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
    (is (= cancellable file))
    (is (= [[6 8 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code)
                 (:diagnostics (check/check-files [file] {})))))
    (is (= (failure (constantly false)) (failure nil)))
    (is (true? (::parse/reader-error (failure nil))))))

(deftest plain-string-values-match-rewrite-clj-decoding
  (doseq [source ["\"\"" "\"αβ\"" "\"two\nlines\"" "\"two\r\nlines\""
                  "\"adjacent\\\\slashes\"" "\"escaped\\nnewline\""
                  "\"literal \\\"quote\\\" here\"" "\"before\n\\u03bb after\""]]
    (let [parsed (reader/parse-string source)
          converted (parse/convert parsed {})]
      (is (= :str (:op converted)) source)
      (is (= (node/sexpr parsed) (:val converted)) source)
      (is (= (select-keys (meta parsed) [:row :col :end-row :end-col]) (:pos converted)) source)))
  (let [parsed (reader/parse-string "\"bad\\q\"")
        failure (fn [f] (try (f) nil (catch Exception e (ex-message e))))]
    (is (= (failure #(node/sexpr parsed)) (failure #(parse/convert parsed {}))))
    (is (some? (failure #(parse/convert parsed {}))))))

(deftest nested-separators-preserve-reader-macros-and-delimiter-errors
  (let [read-one (fn [source requested?]
                   (binding [cancellation/*requested?* requested?]
                     (try (parse/parse-string "nested.cljc" source)
                          (catch clojure.lang.ExceptionInfo e
                            {:error [(ex-message e) (ex-data e)]}))))]
    (doseq [[text error?]
            [["(ns x (:require [demo ; alias\r\n :as d]))\r\n[1, ; ]\r\n {:k ::d/key}]" false]
             ["(f [\\] \\; \\) \";[]\"] #{:x :y} #\"[)]\")" false]
             ["[:a #_ignored #_(t/any \"legacy\") (g #?@(:clj [1 2]))]" false]
             ["(let [a ^String s] [@x '[] `(~a) #:a{:k 1}])" false]
             ["[a a' x:y _foo! S/f bar# a/b' c.d/E π юникод]" false]
             ["[nil:key true'x false:other true? nil? true# falsey]" false]
             ["(f\r\n  read'\r\n  X:1, _0 +2 -2 -x 8N ##Inf \\a)" false]
             ["[alphaΩ💡 a'東京:β true:ok]" false]
             ["(ns x (:require [demo :as d])) [::k ::d/k :&::before :λ :a/b :/]" false]
             ["[\"α💡\" \"x\\\\\" \"escaped\\\"quote\" \"a\r\n\r\nb\" \"\\u03bb\" :end]" false]
             ["[\"unterminated" true]
             ["[\"a\\\"b]" true]
             [":" true]
             ["[:ok :::bad]" true]
             ["FinalSymbolAtEOF" false]
             ["FinalSymbolAtEOF/" true]
             ["[x/]" true]
             ["[foo:]" true]
             ["(f ; skipped\n [1 2)" true]
             ["[1 ; ]\n #_]" true]
             ["{:k ^String}" true]
             ["[(inc 1) ; unfinished" true]
             ["{:x 1 :x 2}" true]]]
      (let [actual (read-one text nil)]
        (is (= error? (contains? actual :error)) text)
        (is (= (read-one text (constantly false)) actual) text)
        (when-not error?
          (is (= (#'parse/source-nodes "nested.cljc" (#'parse/read-whole-forms (input/string-reader text)))
                 actual) text))))))

(deftest source-reader-cancels-without-reporting-a-read-error
  (let [source (str (apply str (repeat 128 "0\n")) "(broken ]")
        comments (str (apply str (repeat 128 "; comment\n")) "(broken ]")
        checkpoints (atom 0)
        failure (fn [text request-canceled?]
                  (binding [cancellation/*requested?* request-canceled?]
                    (try
                      (parse/parse-string "large.clj" text)
                      nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
    (doseq [text [source comments
                  (str "(f " (apply str (repeat 96 "[a] ")) "]")
                  (str "[" (apply str (repeat 96 "; comment\n")) ")")]]
      (reset! checkpoints 0)
      (let [canceled (failure text #(<= 2 (swap! checkpoints inc)))]
        (is (true? (::cancellation/canceled canceled)))
        (is (nil? (::parse/reader-error canceled)))))
    (let [malformed (failure source (constantly false))]
      (is (true? (::parse/reader-error malformed)))
      (is (nil? (::cancellation/canceled malformed)))
      (is (= 129 (:row malformed))))))

(deftest standard-uuid-literals-do-not-invoke-data-readers
  (let [source "#uuid \"00000000-0000-0000-0000-000000000000\"
                #uuid \"bad\" #uuid 42 #uuid (inc \"hidden\")
                #custom/uuid \"00000000-0000-0000-0000-000000000000\""
        fail (fn [_] (throw (AssertionError. "unexpected data reader")))
        file (binding [*data-readers* {'uuid fail 'custom/uuid fail}]
               (parse/parse-string "uuid.clj" source))
        forms (:forms file)]
    (is (= [:uuid :opaque :opaque :opaque :opaque] (mapv :op forms)))
    (is (= (java.util.UUID. 0 0) (parse/node->data (first forms))))
    (is (= 1 (get-in forms [0 :pos :col])))
    (is (empty? (:diagnostics (check/check-files [file] {}))))))

(deftest tagged-literals-stay-opaque
  (let [source "(vector #js [(inc \"inside\")] #inst \"2020-01-01\" #sql/inline \"SELECT 1\" (inc \"bad\"))"
        file (parse/parse-string "tagged.cljc" source)
        args (rest (get-in file [:forms 0 :children]))]
    (is (= [:opaque :opaque :opaque :list] (mapv :op args)))
    (is (= [9 30 49] (mapv (comp :col :pos) (take 3 args))))
    (is (= [[1 77 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code)
                 (:diagnostics (check/check-files [file] {})))))))

(deftest clojure-reader-branches-use-source-order-and-splice
  (let [source "[#?(:default :first :clj :second)
                  #?(:cljs :absent)
                  #?(:clj #_:discarded :kept)
                  #?@(:clj [:vector #?@(:clj [:nested])])
                  #?@(:default (:list :last))
                  #?@(:cljs [:absent])]
                #?(:cljs (inc \"skipped\"))
                #?(:clj (inc \"bad\") :default (inc 1))"
        {:keys [forms] :as file} (parse/parse-string "branches.cljc" source)]
    (is (= (read-string {:read-cond :allow} source)
           (parse/node->data (first forms))))
    (is (= 2 (count forms)))
    (is (= [[8 30 "TSP2345"]]
           (mapv (juxt (comp :row :pos) (comp :col :pos) :code)
                 (:diagnostics (check/check-files [file] {})))))))

(deftest directives-follow-the-first-form-of-a-reader-splice
  (let [source "[#_(t/ignore \"outer\") #?@(:cljs [:absent]) #?@(:clj [])
                 #?@(:clj [#_(t/cast int?) 1 2])]
                [#_(t/ignore \"missing\") #?@(:clj [])]"
        {[spliced trailing] :forms} (parse/parse-string "directives.cljc" source)
        [first-form second-form] (:children spliced)
        missing (first (:children trailing))]
    (is (= [1 2] (mapv :val (:children spliced))))
    (is (= '[t/ignore t/cast] (mapv #(-> % :children first :val) (:directives first-form))))
    (is (empty? (:directives second-form)))
    (is (= {:op :opaque :missing-directive-target true}
           (select-keys missing [:op :missing-directive-target])))
    (is (= (get-in missing [:directives 0 :pos]) (:pos missing)))))

(deftest reader-conditionals-report-active-structural-errors
  (doseq [[source message token]
          [["#?@(:clj [1])" #"not allowed at the top level" "#?@"]
           ["#?@(:clj [])" #"not allowed at the top level" "#?@"]
           ["#?@(:clj #(inc %))" #"not allowed at the top level" "#?@"]
           ["[#?@(:clj 42)]" #"must produce a list or vector" "#?@"]
           ["[#?@(:clj #{1})]" #"must produce a list or vector" "#?@"]
           ["#?[:clj 1]" #"body must be a list" "#?"]
           ["#?(:clj)" #"requires an even number" "#?"]
           ["#?(:cljs 1 :none 2)" #"feature :none is reserved" ":none"]
           ["#?(:cljs 1 clj 2)" #"feature should be a keyword" "clj 2"]]]
    (is (thrown? RuntimeException (read-string {:read-cond :allow} source)) source)
    (let [error (try (parse/parse-string "branches.cljc" (str "(ns branches)\n" source))
                     (catch clojure.lang.ExceptionInfo e e))]
      (is (and (instance? clojure.lang.ExceptionInfo error) (re-find message (ex-message error))) source)
      (is (= {:row 2 :col (inc (.indexOf ^String source ^String token)) ::parse/reader-error true}
             (select-keys (ex-data error) [:row :col ::parse/reader-error])) source)))
  (doseq [source ["#?@(:cljs [1])" "#?(:cljs)" "#?(:clj 1 :else 2)" "#?(:clj 1 :cljs)"
                  "[#?@(:cljs 42 :clj [1])]" "#?(#?(:clj :clj) 1)"
                  "[#?@(:clj '(1 2))]" "[#?@(:clj #'clojure.core/inc)]"
                  "#?(:clj #?(:cljs 1) :default 2)"]]
    (let [result (read-string {:read-cond :allow :eof ::end} source)
          file (parse/parse-string "branches.cljc" source)]
      (is (= (if (= ::end result) [] [result]) (mapv parse/node->data (:forms file))) source)))
  (let [source "[#?@(:clj #(inc %))]"
        file (parse/parse-string "branches.cljc" source)]
    (is (= 'fn* (first (read-string {:read-cond :allow} source))))
    (is (= [:opaque] (mapv :op (get-in file [:forms 0 :children]))))))

(deftest map-literals-require-key-value-pairs-after-reader-conditionals
  (doseq [form ["{:key}" "#:data{:key}" "{:key #?(:cljs 1)}" "{#?@(:clj [:key 1 :other])}"]]
    (is (thrown? RuntimeException (read-string {:read-cond :allow} form)))
    (let [error (try
                  (parse/parse-string "invalid.cljc" (str "(ns invalid)\n" form))
                  nil
                  (catch clojure.lang.ExceptionInfo e e))]
      (is (re-find #"even number of forms" (or (ex-message error) "")))
      (is (= {:row 2 :col 1 ::parse/reader-error true}
             (select-keys (ex-data error) [:row :col ::parse/reader-error])))))
  (let [source "[#:data{:key #?(:clj 1)} {#_(t/ignore TSP2345 \"missing target\")}]"
        file (parse/parse-string "valid.cljc" source)]
    (is (= [{:data/key 1} {}] (read-string {:read-cond :allow} source)))
    (is (= {:data/key 1} (parse/node->data (get-in file [:forms 0 :children 0]))))
    (is (= ["TSP830-01"] (mapv :code (:diagnostics (check/check-files [file] {})))))))

(deftest repeated-literal-map-keys-and-set-members-fail-at-the-duplicate
  (doseq [[form duplicate] [["{:a 1 :a 2}" ":a"]
                            ["#:data{:a 1 :data/a 2}" ":data/a"]
                            ["{#?@(:clj [:a 1]) :a 2}" ":a"]
                            ["{x 1 x 2}" "x"]
                            ["{[1] :first (1) :second}" "(1)"]
                            ["{1 :first 1N :second}" "1N"]
                            ["{0.0 :first -0.0 :second}" "-0.0"]
                            ["#{nil nil}" "nil"]
                            ["#{##NaN ##NaN}" "##NaN"]
                            ["#{#?@(:clj [1]) 1}" "1"]]]
    (is (thrown? RuntimeException (read-string {:read-cond :allow} form)))
    (let [error (try
                  (parse/parse-string "duplicate.cljc" (str "(ns duplicate)\n" form))
                  nil
                  (catch clojure.lang.ExceptionInfo e e))]
      (is (re-find #"Duplicate (map key|set member)" (or (ex-message error) "")) form)
      (is (= {:row 2 :col (inc (.lastIndexOf ^String form ^String duplicate)) ::parse/reader-error true}
             (select-keys (ex-data error) [:row :col ::parse/reader-error]))
          form)))
  (let [source "[{1 :integer 1.0 :float} #{#\"same\" #\"same\"} #{#foreign/tag :a #foreign/tag :a}
                {#?@(:clj [:a 1 #_(t/ignore TSP2345 \"trailing\")]) :b :a}]"
        children (-> (parse/parse-string "valid.cljc" source) :forms first :children)]
    (is (= [:map :set :set :map] (mapv :op children)))
    (is (= 4 (count (:children (first children)))))
    (is (= [:regex :regex] (mapv :op (:children (nth children 1)))))
    (is (= [:opaque :opaque] (mapv :op (:children (nth children 2)))))))

(deftest namespace-prefix-lists-resolve-aliased-and-referred-libraries
  (let [source "(ns prefix-lists (:require (clojure [string :as text])
                                           [clojure [set :refer [union] :rename {union combine}]]
                                           (workspace [record :as-alias r])))
                [::text/key #::r{:key 1}]
                (text/trim 42)"
        file (parse/parse-string "prefix_lists.clj" source)
        diagnostics (:diagnostics (check/check-files [file] {}))]
    (is (= '{text clojure.string r workspace.record} (:aliases file)))
    (is (= '{combine clojure.set/union} (:refers file)))
    (is (= [:clojure.string/key {:workspace.record/key 1}]
           (parse/node->data (get-in file [:forms 1]))))
    (is (= [[5 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest literal-prelude-loads-establish-namespace-bindings
  (let [source "( ns prefix-loader (:refer-clojure :rename {require load-libs}))
                (import 'java.io.File)
                (load-libs '(clojure [string :as text] [set :refer [union] :rename {union combine}]))
                #?(:cljs (load-libs '[wrong :as w]))
                #?(:clj (clojure.core/require '[workspace.record :as-alias r]))
                (use '[clojure.set :only [intersection]])
                [::text/key #::r{:key 1}]
                (text/trim 42)
                (combine #{1} #{2})
                (intersection #{1} #{2})"
        file (parse/parse-string "prelude.cljc" source)
        literal-vector (first (filter #(= :vector (:op %)) (:forms file)))
        diagnostics (:diagnostics (check/check-files [file] {}))]
    (is (= 'prefix-loader (:ns file)))
    (is (= '{text clojure.string r workspace.record} (:aliases file)))
    (is (= '{combine clojure.set/union intersection clojure.set/intersection} (:refers file)))
    (is (= '[clojure.string clojure.set clojure.set] (mapv :target (::parse/runtime-requires file))))
    (is (= [:clojure.string/key {:workspace.record/key 1}] (parse/node->data literal-vector)))
    (is (= [[8 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) diagnostics))
        (pr-str diagnostics))))

(deftest prelude-loads-need-a-static-core-loader
  (doseq [source ["(ns shadowed (:refer-clojure :exclude [require]))
                    (require '[missing :as dep])"
                  "(ns changed (:require [custom :refer [require]]))
                    (require '[missing :as dep])"
                  "(ns dynamic)
                    (clojure.core/require (first choices))"
                  "(ns late)
                    (defn require [x] x)
                    (require '[missing :as dep])"]]
    (let [file (parse/parse-string "prelude.clj" source)]
      (is (empty? (:aliases file)))
      (is (empty? (::parse/runtime-requires file))))))

(deftest leading-alias-and-refer-establish-static-bindings
  (let [source "(ns binds (:refer-clojure :rename {alias bind-alias refer bind-vars}))
                (require 'clojure.string)
                (bind-alias 'text 'clojure.string)
                (bind-vars 'clojure.string :only '[trim join] :exclude '(join) :rename '{trim trim-text})
                (clojure.core/refer 'clojure.set :refer :all :exclude '[difference] :rename '{union combine})
                [::text/key (trim-text 42) (combine #{1} #{2})]"
        file (parse/parse-string "binds.clj" source)
        diagnostics (:diagnostics (check/check-files [file] {}))]
    (is (= '{text clojure.string} (:aliases file)))
    (is (= '{trim-text clojure.string/trim} (:refers file)))
    (is (= '[[clojure.set {:exclude [difference] :rename {union combine}}]] (:refer-all file)))
    (is (= :clojure.string/key (get-in file [:forms 5 :children 0 :val])))
    (is (= [[6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) diagnostics))))
  (let [file (parse/parse-string "dynamic.clj" "(ns dynamic) (alias 'text (load-target)) (refer 'clojure.string)")]
    (is (empty? (:aliases file)))
    (is (empty? (:refer-all file)))))

(deftest top-level-imports-use-the-selected-reader-branch-and-core-binding
  (let [source "(ns imported (:refer-clojure :rename {import add-class}) (:require [clojure.core :as core]))
                (add-class (java.time LocalDate) java.time.Instant)
                #?(:cljs (core/import [java.util Calendar])
                   :clj (core/import '[java.time ZoneId]))
                (defn day ^LocalDate [^String text] (LocalDate/parse text))
                (core/import '(java.util Map$Entry))
                (ZoneId/of 42)"
        file (parse/parse-string "imported.cljc" source)
        result (check/check-files [file] {})]
    (is (= '{LocalDate "java.time.LocalDate" Instant "java.time.Instant"
             ZoneId "java.time.ZoneId" Map$Entry "java.util.Map$Entry"} (:imports file)))
    (is (= [[7 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) (:diagnostics result))))
    (is (= "java.time.LocalDate" (get-in result [:env :vars 'imported/day :type :arities 0 :ret :name]))))
  (doseq [header ["(ns local-import)" "(ns local-import (:refer-clojure :exclude [import]))"]]
    (let [file (parse/parse-string "local_import.clj"
                                   (str header "\n(defn import [value] value)\n"
                                        "(import 'java.time.LocalDate)\n"
                                        "(clojure.core/import java.time.Instant)"))]
      (is (= '{Instant "java.time.Instant"} (:imports file))))))

(deftest reader-arity-follows-positional-and-rest-arguments
  (let [parameters #(parse/reader-fn-parameters (first (:forms (parse/parse-string "args.clj" %))))
        mixed (parameters "#(vector \"%99\" a/%88 % %3 %& #_%19)")]
    (is (= '[%1 %2 %3] (mapv :val (:fixed mixed))))
    (is (= '%& (get-in mixed [:rest :val])))
    (is (= 20 (count (:fixed (parameters "#(vector %20)")))))
    (is (nil? (parameters "#(vector %21)")))
    (is (nil? (parameters "#(vector %99999999999999999999999)")))))

(deftest wildcard-and-use-refers-follow-public-names-and-filters
  (let [library (parse/parse-string
                 "tools.clj"
                 "(ns library.tools)
                  (defn greet {:t/sig '[string? :-> string?]} [x] x)
                  (defn- hidden [x] x)
                  (defn ^{:private true} marked [x] x)
                  (defn local {:private true} [x] x)
                  (defn ignored [x] x)
                  (defrecord Value [item])")
        consumer (parse/parse-string
                  "consumer.clj"
                  "(ns consumer (:require (library [tools :refer :all :rename {greet hello} :exclude [ignored]])))
                   (hello 42)
                   (->Value :item)")
        stdlib (parse/parse-string
                "stdlib.clj"
                "(ns stdlib (:require [clojure.string :refer :all :exclude [upper-case] :rename {trim clear}]))
                 (clear 42)")
        legacy (parse/parse-string
                "legacy.clj"
                "(ns legacy (:use [clojure.string :only [trimr upper-case] :exclude [upper-case] :rename {trimr right}]))
                 (right 42)")
        spec (parse/parse-string
              "spec_wildcard.clj"
              "(ns spec-wildcard (:require [clojure.spec.alpha :refer :all]))
               (def value \"text\")
               (inc value)")
        files [library consumer stdlib legacy spec]
        [_ client standard selected spec-file] (env/expand-wildcard-refers files)]
    (is (= '{hello library.tools/greet ->Value library.tools/->Value map->Value library.tools/map->Value}
           (:refers client)))
    (is (= 'clojure.string/trim (get-in standard [:refers 'clear])))
    (is (not-any? (:refers standard) '[trim upper-case]))
    (is (= '{right clojure.string/trimr} (:refers selected)))
    (is (= 'clojure.spec.alpha/def (get-in spec-file [:refers 'def])))
    (is (= 'def (env/head spec-file (get-in spec-file [:forms 1]))))
    (is (= [["consumer.clj" "TSP2345"] ["legacy.clj" "TSP2345"]
            ["spec_wildcard.clj" "TSP2345"] ["stdlib.clj" "TSP2345"]]
           (mapv (juxt :file :code) (:diagnostics (check/check-files files {})))))))

(deftest spliced-namespace-clauses-and-calls-use-cross-file-contracts
  (let [api (parse/parse-string
             "api.cljc"
             "(ns reader.api (:require #?@(:clj [[clojure.spec.alpha :as s]]
                                           :cljs [[cljs.spec.alpha :as s]])))
              #?(:clj (s/fdef echo :args (s/cat :x string?) :ret string?))
              #?(:cljs (defn echo [] nil) :clj (defn echo [x] x))")
        use (parse/parse-string
             "client.clj"
             "(ns reader.client #?@(:clj [(:require [reader.api :as api :refer [echo]])
                                         (:import [java.time Instant])]))
              (api/echo #?@(:cljs [42] :clj [\"ok\"]))
              (echo #?@(:clj [42]))
              (Instant/parse \"2020-01-01T00:00:00Z\")")
        ds (:diagnostics (check/check-files [api use] {}))]
    (is (= {'s 'clojure.spec.alpha} (:aliases api)))
    (is (= {'Instant "java.time.Instant"} (:imports use)))
    (is (= [["client.clj" 4 31 "TSP2345"]]
           (mapv (juxt :file (comp :row :pos) (comp :col :pos) :code) ds))
        (pr-str ds))))

(deftest an-initial-namespace-form-precedes-its-own-core-exclusions
  (let [source (parse/parse-string "shadow.clj" "(ns shadow (:refer-clojure :exclude [ns]))
(defn ns [x] x)
(ns :ok)
(ns :wrong :arity)")
        result (check/check-files [source] {})]
    (is (= [[4 "TSP2554"]]
           (mapv (juxt (comp :row :pos) :code) (filter #(= :error (:severity %)) (:diagnostics result))))
        (pr-str (:diagnostics result)))))

(deftest large-source-comments-preserve-token-positions
  (let [source (str "; ά first" (.repeat "x" (int (* 256 1024)))
                    "\r\n(ns comments)\r; second\n"
                    "(inc 7)\r\n; third\r(inc \"bad\")\n; at EOF")
        file (parse/parse-string "comments.clj" source)
        [diagnostic :as diagnostics] (:diagnostics (check/check-files [file] {}))]
    (is (= 3 (count (:forms file))))
    (is (= 1 (count diagnostics)) (pr-str diagnostics))
    (is (= [6 6 "TSP2345"] ((juxt (comp :row :pos) (comp :col :pos) :code) diagnostic)))))

(deftest invalid-literals-keep-a-source-position-and-a-usable-prefix
  (let [prefix "(ns sample)\r\n(def ok 1)\r\n"
        source #(str prefix "  [x " % "]")]
    (doseq [[bad good] [["invalid/" "valid/name"] ["0xXX" "0xFF"] ["1/0" "1/2"]
                        ["\\bogus" "\\space"] ["##bad" "##Inf"] ["\"bad\\q\"" "\"ok\\n\""]
                        ["\"\\u12\"" "\"\\u1234\""] ["\"\\400\"" "\"\\377\""]
                        ["#(bad/ %)" "#(inc %)"] ["'bad/" "'ok/name"]]]
      (let [text (source bad)
            failure (try (parse/parse-string "sample.clj" text)
                         nil
                         (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= [true 3 6] ((juxt ::parse/reader-error :row :col) failure)) bad)
        (is (= 2 (count (:forms (parse/recover-prefix "sample.clj" text failure)))) bad)
        (is (= 3 (count (:forms (parse/parse-string "sample.clj" (source good))))) good)))
    (let [failure (try (parse/parse-string "sample.clj" (source ":bad/"))
                       (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= [true 3 11] ((juxt ::parse/reader-error :row :col) failure))))))

(deftest regex-literals-are-checked-before-conditional-selection
  (doseq [context ["%" "(def p %)" "'[%]" "#_% :ok" "#?(:clj :ok :cljs %)" "#?(:clj % :default nil)"]]
    (let [source #(str "(ns sample)\n" (str/replace context "%" %))
          invalid (source "#\"[\"")
          valid (source "#\"\\[\"")
          failure (try (parse/parse-string "sample.cljc" invalid)
                       (catch clojure.lang.ExceptionInfo e e))]
      (is (thrown? java.util.regex.PatternSyntaxException
                   (read-string {:read-cond :allow} (str "[" invalid "]"))) context)
      (is (= [true 2 (inc (.indexOf ^String context "%"))]
             ((juxt ::parse/reader-error :row :col) (ex-data failure))) context)
      (is (str/includes? (ex-message failure) "Invalid regex literal") context)
      (is (= 1 (count (:forms (parse/recover-prefix "sample.cljc" invalid (ex-data failure))))) context)
      (is (= 2 (count (:forms (parse/parse-string "sample.cljc" valid)))) context)))
  (is (= 3 (count (:forms (parse/parse-string "plain.clj" "; #\"[\"\n\"[\" (re-pattern \"[\") #\"(a)\""))))))

(deftest batch-symbols-share-names-without-sharing-source-information
  (let [read-one (fn [file text] (first (:forms (parse/parse-string file text))))
        [a b c] (parse/with-batch-symbols
                 #(vector (read-one "a.clj" "^String shared/x")
                          (read-one "b.clj" "\nshared/x")
                          (read-one "c.clj" "other/x")))]
    (is (identical? (:val a) (:val b)))
    (is (= [1 2] (mapv #(get-in % [:pos :row]) [a b])))
    (is (= 'String (get-in a [:meta 0 :val])))
    (is (nil? (:meta b)))
    (is (= 'other/x (:val c)))
    (is (not (identical? (:val a) (:val (read-one "new.clj" "shared/x")))))))

(deftest single-line-and-multiline-positions-have-the-same-map-interface
  (let [[a b] (:forms (parse/parse-string "lines.clj" "(f x)\n(f\n x)"))]
    (doseq [[pos plain] [[(:pos a) {:row 1 :col 1 :end-row 1 :end-col 6}]
                         [(:pos b) {:row 2 :col 1 :end-row 3 :end-col 4}]]]
      (is (= 4 (count pos) (.size ^java.util.Map pos)))
      (is (= pos plain pos))
      (is (= (pr-str plain) (pr-str pos)))
      (is (= (hash plain) (hash pos)))
      (is (= (assoc plain :end-row 9) (assoc pos :end-row 9)))
      (is (= (dissoc plain :row) (dissoc pos :row))))))

(deftest reader-preserves-sibling-order-across-buffer-growth
  (doseq [width [0 1 4 5 31 32 33 1025]]
    (let [prefix (str "[() {:items [" (str/join " " (range width)) "]}")
          form (first (:forms (parse/parse-string "siblings.clj" (str prefix "]"))))
          items (get-in form [:children 1 :children 1 :children])]
      (is (vector? items))
      (is (= (range width) (map :val items)))
      (is (thrown? clojure.lang.ExceptionInfo
                   (parse/parse-string "siblings.clj" (str prefix ")")))))))

(deftest keyword-scanner-matches-the-edn-token-boundaries
  (let [parse-one (fn [read-form s]
                    (let [input (input/string-reader s)]
                      (try
                        (let [node (read-form input)]
                          [(node/string node) (meta node) (input/peek input)])
                        (catch Exception e [(ex-message e) (ex-data e)]))))]
    (doseq [s [":alpha" "::alpha" "::alias/name" ":k'ey" ":a::before" ":x#tag"
               ":_bar/1" ":aλ💡," ":a;comment" ":a\\b" ":a^b" ":a\r\n:b"
               ":bad@" ":bad~" ":bad`" "::a/b/" ":key:" "::" ":::bad" ":x/y/z"]]
      (is (= (parse-one (fn [r]
                          (input/next r)
                          (let [auto? (= \: (input/peek r))]
                            (when auto? (input/next r))
                            (node/keyword-node (input/read-keyword r) auto?))) s)
             (parse-one #'parse/read-source-keyword s)) s))))

(deftest reader-position-storage-preserves-wide-coordinates
  (doseq [[row col] [[1 1] [127 128] [128 1022] [2048 513] [4095 1022] [4095 1023]
                     [4096 3] [4097 1024] [65537 65537]]]
    (let [text (str (str/join (repeat (dec row) "\n")) (str/join (repeat (dec col) " ")) "x")
          pos (:pos (first (:forms (parse/parse-string "wide.clj" text))))
          expected {:row row :col col :end-row row :end-col (inc col)}]
      (is (= expected pos expected))
      (is (= (hash expected) (hash pos)))
      (is (every? #(instance? Integer %) (vals pos)))
      (is (= (pr-str expected) (pr-str pos)))
      (is (= (assoc expected :row 3) (assoc pos :row 3))))))

(deftest short-and-wide-nodes-keep-the-same-range-semantics
  (doseq [[row col] [[1 1] [4095 1020] [4095 1021] [4096 1]]]
    (let [source (str (apply str (repeat (dec row) "\n")) (apply str (repeat (dec col) " ")) "(x)")
          form (first (:forms (parse/parse-string "range.clj" source)))
          token (first (:children form))]
      (doseq [[node start end] [[form col (+ col 3)] [token (inc col) (+ col 2)]]]
        (let [pos {:row row :col start :end-row row :end-col end}]
          (is (= pos (:pos node) (:pos (assoc node :extra true))))
          (is (= :present (get {(:pos node) :present} (:pos node))))
          (is (= (assoc node :pos pos) node))
          (is (= (hash (assoc node :pos pos)) (hash node))))))))

(deftest converted-siblings-keep-order-and-directives-across-vector-boundaries
  (doseq [n [0 1 31 32 33 64 129]]
    (let [prefix (str/join " " (range n))
          text (str "[" prefix " #_99 #_(t/const) #?@(:cljs [1]) #?@(:clj [])"
                    " #?@(:clj [:a :b :c]) :end]")
          [form] (:forms (parse/parse-string "many.cljc" text))
          children (:children form)]
      (is (vector? children))
      (is (= (read-string {:read-cond :allow} text) (parse/node->data form)))
      (is (= [:a :b :c :end] (mapv :val (subvec children n))))
      (is (= ['t/const] (mapv #(-> % :children first :val) (:directives (nth children n)))))
      (is (= 1 (count (filter :directives children))))))
  (doseq [[item codes] [["2" []] [":bad" ["TSP2345"]]]]
    (let [text (str "(inc (nth [#?@(:cljs [:omit]) #_99 #?@(:clj [1 " item "]) 3] 1))")
          source (parse/parse-string "example.cljc" text)]
      (is (= codes (mapv :code (:diagnostics (check/check-files [source] {}))))))))

(deftest repeated-reader-words-keep-context-suffixes-and-occurrences
  ;; FB and Ea collide under String.hashCode.
  (let [[_ words names] (:forms (parse/parse-string
                                 "words.clj"
                                 "(ns sample (:require [shared.ns :as s]))
[FB FB Ea FB Ea Ea FB' FB:x FB true:tag nil:tag false:tag]
[:id ::id ::s/id :s/id #:data{:id :v :_/id :w} :id]"))]
    (is (= '[FB FB Ea FB Ea Ea FB' FB:x FB true :tag nil :tag false :tag]
           (parse/node->data words)))
    (is (= [2 5 8 11 14 17 20 24 29]
           (mapv #(get-in % [:pos :col]) (take 9 (:children words)))))
    (is (= [:id :sample/id :shared.ns/id :s/id {:data/id :v :id :w} :id]
           (parse/node->data names))))
  (let [source "(ns sample)\n(inc (#:data{:id 1 :_/id :bad} :data/id))\n(inc (#:data{:id 1 :_/id :bad} :id))"
        issues (:diagnostics (check/check-files [(parse/parse-string "words.clj" source)] {}))]
    (is (= [[3 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues)))))
