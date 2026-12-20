(ns typespec.extern-resources-test
  (:require [clojure.test :refer :all]
            [clojure.java.io :as io]
            [typespec.check :as check]
            [typespec.parse :as parse]
            [typespec.externs :as externs]
            [typespec.main :as main])
  (:import (java.net URL URLClassLoader URLStreamHandler)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util Collections)
           (java.util.jar JarEntry JarOutputStream)))

(def resource "vendor/types.edn")

(defn with-project
  ([texts f] (with-project resource texts f))
  ([entry-name texts f]
   (let [root (.toFile (Files/createTempDirectory "extern-resources-" (make-array FileAttribute 0)))
         jars (mapv (fn [i text]
                      (let [file (io/file root (str i ".jar"))]
                        (with-open [out (JarOutputStream. (io/output-stream file))]
                          (.putNextEntry out (JarEntry. entry-name))
                          (.write out (.getBytes ^String text "UTF-8"))
                          (.closeEntry out))
                        file)) (range) texts)]
     (try
       ;; All data lives outside cwd; only these real JARs are visible to the loader.
       (with-open [loader (URLClassLoader. (into-array URL (map #(.toURL (.toURI %)) jars)) nil)]
         (with-bindings {clojure.lang.Compiler/LOADER loader}
           (f root)))
       (finally (doseq [file (reverse (file-seq root))] (.delete file)))))))

(defn load-resource [root & [cfg]]
  (externs/load-contracts root (merge {:extern-resources [resource]} cfg)))

(defn errors? [res]
  (and (seq (:diagnostics res))
       (every? #(= "TSP9003" (:code %)) (:diagnostics res))))

(deftest jar-loading-provenance-and-no-require
  (with-project ["{never.loaded/f [string? :-> :vendor/result] :vendor/result int?}"]
    (fn [root]
      (let [loaded (load-resource root)
            [env ds] (externs/merge-contracts {} loaded)
            v (get-in env [:vars 'never.loaded/f])]
        (is (empty? ds))
        (is (= :extern (:source v)))
        (is (= resource (:extern/resource v)))
        (is (= (str "classpath:" resource) (:extern/path v)))
        (is (nil? (find-ns 'never.loaded)))
        (is (re-find #"extern classpath:vendor/types.edn"
                     (first (main/sig-lines {:env env} 'never.loaded))))
        (let [[merged ds] (externs/merge-contracts {:vars {'never.loaded/f {:source :hints :body :kept}}} loaded)]
          (is (empty? ds))
          (is (= :kept (get-in merged [:vars 'never.loaded/f :body])))
          (is (= resource (get-in merged [:vars 'never.loaded/f :extern/resource]))))))))

(deftest emits-reproducible-public-bundles-with-transitive-specs
  (with-project []
    (fn [producer]
      (let [source (io/file producer "src" "published.clj")]
        (io/make-parents source)
        (spit source "(ns published (:require [clojure.spec.alpha :as s]))
(s/def ::word string?)
(s/def ::label ::word)
(defn label {:t/sig '[::label :-> ::label]} [value] value)
(defn keep-value {:t/sig '(t/all [a] [a :-> a])} [value] value)
(defn- internal {:t/sig '[int? :-> int?]} [value] value)")
        (let [{:keys [bundle diagnostics]} (main/run-emit producer nil 'published {})
              wire (pr-str bundle)]
          (is (empty? diagnostics) (pr-str diagnostics))
          (is (= #{'published/label 'published/keep-value :published/label :published/word}
                 (set (keys (:declarations bundle)))))
          (is (= wire (pr-str (:bundle (main/run-emit producer nil 'published {})))))
          (is (re-matches #"[0-9a-f]{64}" (:sha256 bundle)))
          (with-project [wire]
            (fn [consumer]
              (let [source (io/file consumer "src" "consumer.clj")]
                (io/make-parents source)
                (spit source "(ns consumer (:require [published :as p]))
(subs (p/keep-value (p/label \"valid\")) 0)
(p/label :wrong)")
                (let [result (main/run-check consumer nil {:extern-resources [resource]})]
                  (is (= [[3 "TSP2345"]]
                         (mapv (juxt (comp :row :pos) :code) (:diagnostics result)))
                      (pr-str (:diagnostics result)))
                  (is (= (:sha256 bundle) (get-in result [:env :vars 'published/label :extern/bundle :sha256])))
                  (is (= "src/published.clj" (get-in result [:env :vars 'published/label :extern/origin :file])))
                  (is (= (str "classpath:" resource) (get-in (:diagnostics result) [0 :related 0 :file])))
                  (is (nil? (find-ns 'published)))))))
          (with-project [wire]
            (fn [consumer]
              (let [path (str "classpath:" resource)
                    good {path {:sha256 (:sha256 bundle) :clojure (:clojure bundle)}}
                    ok (load-resource consumer {:extern-pins good})
                    bad (load-resource consumer {:extern-pins (assoc-in good [path :sha256] (apply str (repeat 64 "0")))})
                    version (load-resource consumer {:clojure "1.13.0-alpha11"})]
                (is (true? (get-in ok [:vars 'published/label :extern/bundle :pinned])))
                (is (= [#{:extern-pin-mismatch}] (mapv :reasons (:diagnostics bad))))
                (is (empty? (:vars bad)))
                (is (= [#{:extern-clojure-mismatch}] (mapv :reasons (:diagnostics version))))
                (is (empty? (:vars version))))))
          (doseq [[wire code] [[(assoc bundle :sha256 "tampered") "TSP710-03"]
                               [(assoc bundle :typespec.export/version 2) "TSP710-01"]]]
            (with-project [(pr-str wire)]
              (fn [consumer]
                (let [{:keys [vars specs diagnostics]} (load-resource consumer)]
                  (is (= [code] (mapv :code diagnostics)) (pr-str diagnostics))
                  (is (empty? vars))
                  (is (empty? specs)))))))))))

(deftest exported-string-bounds-map-tails-and-generic-cells-remain-checked
  (with-project []
    (fn [producer]
      (let [source (io/file producer "src/published.clj")
            options '{:macro-contracts {malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}]
        (io/make-parents source)
        (spit source "(ns published (:require [malli.experimental :as m] [clojure.spec.alpha :as s]))
(m/defn prefix :- [:string {:min 2 :max 2}] [text :- :string] (subs text 0 2))
(defn to-cell {:t/sig '(t/all [a] [a :-> (t/atom a)])} [value] (atom value))
(s/def ::id string?)
(defn field {:t/sig '[(t/keys {:req-un [::id]} :rest (s/map-of keyword? int?)) :-> string?]}
  [row] (:id row))")
        (let [{:keys [bundle diagnostics]} (main/run-emit producer nil 'published options)]
          (is (empty? diagnostics) (pr-str diagnostics))
          (when bundle
            (is (= '[string? :-> [:string {:min 2 :max 2}]]
                   (get-in bundle [:declarations 'published/prefix])))
            (with-project [(pr-str bundle)]
              (fn [consumer]
                (let [file (io/file consumer "src/consumer.clj")]
                  (io/make-parents file)
                  (spit file "(ns consumer (:require [published :as p]))
(defn checked {:t/sig '[:-> [:string {:min 2 :max 2}]]} [] (p/prefix \"label\"))
(defn too-wide {:t/sig '[:-> [:string {:min 3}]]} [] (p/prefix \"label\"))
(inc @(p/to-cell 12))
(p/field {:id \"ok\" :value 1})
(p/field {:id \"ok\" :value \"wrong\"})")
                  (let [issues (:diagnostics (main/run-check consumer nil {:extern-resources [resource]}))]
                    (is (= [[3 "TSP2322"] [6 "TSP2345"]] (mapv (juxt (comp :row :pos) :code) issues))
                        (pr-str issues))))))))))))

(deftest emit-requires-portable-checked-declarations
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "published.clj")]
        (io/make-parents source)
        (spit source "(ns published)\n(defn incomplete [x] x)")
        (let [result (main/run-emit root nil 'published {})]
          (is (= ["TSP710-04"] (mapv :code (:diagnostics result))) (pr-str result))
          (is (nil? (:bundle result))))
        (spit source "(ns published)\n(defn broken {:t/sig '[string? :-> int?]} [x] x)")
        (let [result (main/run-emit root nil 'published {})]
          (is (= ["TSP2322"] (mapv :code (:diagnostics result))))
          (is (nil? (:bundle result))))))))

(deftest exported-operators-keep-input-specs-and-dependent-map-results
  (with-project []
    (fn [producer]
      (let [source (io/file producer "src" "published.clj")]
        (io/make-parents source)
        (spit source "(ns published (:require [clojure.spec.alpha :as s]))
(s/def ::suffix #{\"created\" \"deleted\"})
(defn event? {:t/sig '[(t/template \"user/\" ::suffix) :-> boolean?]} [_] true)
(defn versioned {:t/sig '(t/all [(r :< map?)] [r :-> (t/row-assoc r :version int?)])}
  [row] (assoc row :version 1))")
        (let [{:keys [bundle diagnostics] :as emitted} (main/run-emit producer nil 'published {})]
          (is (empty? diagnostics) (pr-str emitted))
          (is (= #{'published/event? 'published/versioned :published/suffix} (set (keys (:declarations bundle)))))
          (with-project [(pr-str bundle)]
            (fn [consumer]
              (let [source (io/file consumer "src/consumer.clj")]
                (io/make-parents source)
                (spit source "(ns consumer (:require [published :as p]))
(p/event? \"user/created\")
(p/event? \"user/wrong\")
(defn label {:t/sig '[string? :-> string?]} [x] (:label (p/versioned {:label x})))
(defn wrong {:t/sig '[string? :-> string?]} [x] (:version (p/versioned {:label x})))")
                (let [checked (main/run-check consumer nil {:extern-resources [resource]})]
                  (is (= [[3 "TSP2345"] [5 "TSP2322"]]
                         (mapv (juxt (comp :row :pos) :code) (:diagnostics checked)))
                      (pr-str (:diagnostics checked))))))))))))

(deftest extern-callback-arity-error-links-to-the-declaration
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "sample.clj")]
        (io/make-parents source)
        (spit source "(ns sample (:require [vendor :as v]))
(v/run (fn [] 1))
(v/run (fn [x] x))")
        (spit (io/file root "api.edn") "{vendor/run [[int? :-> int?] :-> int?]}")
        (let [issues (:diagnostics (main/run-check root nil {:externs ["api.edn"]}))]
          (is (= [[2 "TSP2554"]] (mapv (juxt (comp :row :pos) :code) issues)))
          (is (= [["api.edn" "external declaration"]]
                 (mapv (juxt :file :message) (mapcat :related issues)))))))))

(deftest extern-files-check-all-visible-implementation-arities-and-bodies
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "visible.clj")
            stub (io/file root "declarations.edn")
            options {:externs ["declarations.edn"]}]
        (io/make-parents source)
        (spit source "(ns visible)\n(defn render [value] value)")
        (spit stub "{visible/render ([string? :-> string?] [string? int? :-> string?])}")
        (let [result (main/run-check root nil options)
              problem (first (:diagnostics result))]
          (is (= ["TSP2790"] (mapv :code (:diagnostics result))) (pr-str (:diagnostics result)))
          (is (= ["declarations.edn" "src/visible.clj"] [(:file problem) (get-in problem [:related 0 :file])])))
        (spit stub "{visible/render [string? :-> int?]}")
        (let [result (main/run-check root nil options)]
          (is (= ["TSP2322"] (mapv :code (:diagnostics result))) (pr-str (:diagnostics result))))))))

(deftest missing-third-party-declarations-can-be-reported-at-the-call
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "consumer.clj")]
        (io/make-parents source)
        (spit source "(ns consumer (:require [unavailable.vendor :as vendor]))\n(vendor/parse 42)")
        (let [result (main/run-check root nil {:levels {'TSP711-02 :warning}})
              issue (first (:diagnostics result))]
          (is (= ["TSP711-02" :warning #{:missing-extern}] ((juxt :code :severity :reasons) issue)))
          (is (= "t/unknown" (main/type-at result "src/consumer.clj" 2 1))))))))

(deftest duplicates-and-missing
  (with-project [] #(is (errors? (load-resource %))))
  (with-project ["{}" "{}"] #(is (errors? (load-resource %))))
  (with-project ["{vendor/f [int? :-> int?]}"]
    #(is (empty? (:diagnostics (load-resource % {:extern-resources [resource resource]}))))))

(deftest namespace-sidecars-are-discovered-and-check-source-bodies
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "app" "text.clj")
            sidecar (io/file root "src" "app" "text.types.edn")
            client (io/file root "src" "client.clj")]
        (io/make-parents source)
        (spit source "(ns app.text)\n(defn decorate [label] 42)")
        (spit sidecar "{:common/label string? app.text/decorate [:common/label :-> string?]}")
        (spit client "(ns client (:require [app.text :as t]))
(t/decorate \"draft\")
(t/decorate 42)")
        (let [result (main/run-check root nil {}) issues (:diagnostics result)]
          (is (= [["src/app/text.clj" 2 "TSP2322"] ["src/client.clj" 3 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) issues))
              (pr-str issues))
          (is (some #(re-find #"extern src/app/text.types.edn" %) (main/sig-lines result 'app.text))))
        (spit sidecar "{app.text/missing [string? :-> string?] other.ns/decorate [int? :-> int?]}")
        (let [result (main/run-check root nil {:externs ["src/app/text.types.edn"]})]
          (is (= ["TSP9003" "TSP9003"] (mapv :code (:diagnostics result)))
              (pr-str (:diagnostics result)))
          (is (nil? (get-in result [:env :vars 'app.text/missing])))
          (is (nil? (get-in result [:env :vars 'other.ns/decorate]))))))))

(deftest sidecar-diagnostics-point-to-the-entry
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "app" "text.clj")]
        (io/make-parents source)
        (spit source "(ns app.text)\n(defn decorate {:t/sig '[string? :-> string?]} [text] text)")
        (spit (io/file root "src" "app" "text.types.edn")
              "#:app.text{
                ;; Keys in a namespaced map use the declared namespace.
                other.ns/foreign [int? :-> int?]
                missing [string? :-> string?]
                decorate [int? :-> int?]
                :bad (t/missing string?)
                :unresolved :app.text/absent}")
        (let [issues (:diagnostics (main/run-check root nil {}))]
          (is (= [[3 17 33 "TSP9003"]
                  [4 17 24 "TSP9003"]
                  [5 17 25 "TSP2790"]
                  [6 22 41 "TSP9003"]
                  [7 17 28 "TSP9003"]]
                 (mapv (fn [{:keys [pos code]}] [(:row pos) (:col pos) (:end-col pos) code]) issues))
              (pr-str issues))
          (is (every? #(= "src/app/text.types.edn" (:file %)) issues)))))))

(deftest sidecar-contracts-follow-source-arity-dispatch
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "api" "text.clj")
            client (io/file root "src" "client.clj")]
        (io/make-parents source)
        (spit source "(ns api.text)
(defn fixed [value] value)
(defn prefix [title & labels] title)
(defn joined
  ([label] label)
  ([label suffix & more] (apply str label suffix more)))
(defn broken
  ([label] label)
  ([label suffix & more] 42))")
        (spit (io/file root "src" "api" "text.types.edn")
              "{api.text/fixed ([string? :-> string?] [string? string? :-> string?])
                api.text/prefix [string? & string? :-> string?]
                api.text/joined [string? & string? :-> string?]
                api.text/broken [string? & string? :-> string?]}")
        (spit client "(ns client (:require [api.text :as t]))
(t/fixed \"one\")
(t/fixed \"one\" \"two\")
(t/prefix \"title\" \"tag\")
(t/joined \"one\")
(t/joined \"one\" \"two\" \"three\")
(t/joined \"one\" 2)")
        (let [result (main/run-check root nil {})
              diagnostics (:diagnostics result)]
          (is (= [["src/api/text.clj" 9 "TSP2322"]
                  ["src/api/text.types.edn" 1 "TSP2790"]
                  ["src/client.clj" 3 "TSP2554"]
                  ["src/client.clj" 7 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics))
              (pr-str diagnostics))
          (is (= :hints (get-in result [:env :vars 'api.text/fixed :source])))
          (is (= :extern (get-in result [:env :vars 'api.text/joined :source]))))))))

(deftest inline-positional-signatures-follow-source-arity-dispatch
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "api.clj")
            client (io/file root "src" "client.clj")]
        (io/make-parents source)
        (spit source "(ns api)
(defn only-one {:t/sig '([string? :-> string?] [string? string? :-> string?])}
  [value] value)
(defn bad-rest {:t/sig '[string? & string? :-> string?]}
  [value] value)
(defn joined {:t/sig '[string? & string? :-> string?]}
  ([first] first)
  ([first second & more] (apply str first second more)))
(defn two {:t/sig '[string? string? :-> string?]}
  [first & more] (apply str first more))
(defn bad-body {:t/sig '[string? & string? :-> string?]}
  ([first] first)
  ([first second & more] 42))")
        (spit client "(ns client (:require [api :as a]))
(a/only-one \"a\")
(a/only-one \"a\" \"b\")
(a/bad-rest \"a\" \"b\")
(a/joined \"a\")
(a/joined \"a\" \"b\" \"c\")
(a/joined \"a\" 42)
(a/two \"a\" \"b\")")
        (let [{:keys [env diagnostics]} (main/run-check root nil {})]
          (is (= [["src/api.clj" 2 "TSP2790"] ["src/api.clj" 4 "TSP2790"] ["src/api.clj" 13 "TSP2322"]
                  ["src/client.clj" 3 "TSP2554"] ["src/client.clj" 4 "TSP2554"] ["src/client.clj" 7 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics))
              (pr-str diagnostics))
          (is (= [:hints :hints :sig :sig :sig]
                 (mapv #(get-in env [:vars % :source])
                       ['api/only-one 'api/bad-rest 'api/joined 'api/two 'api/bad-body]))))))))

(deftest inline-signatures-require-quoted-function-data
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "api.clj")
            client (io/file root "src" "client.clj")]
        (io/make-parents source)
        (spit source "(ns api (:require [clojure.spec.alpha :as s]))
(defn unquoted {:t/sig [string? :-> string?]} [value] value)
(defn non-callable {:t/sig 'string?} [value] value)
(defn quoted {:t/sig (quote [string? :-> string?])} [value] value)
(defn overloaded {:t/sig '([string? :-> string?] [string? string? :-> string?])}
  ([value] value)
  ([value extra] (str value extra)))
(s/fdef inferred-from-spec :args (s/cat :value int?) :ret int?)
(defn inferred-from-spec {:t/sig 'keyword?} [value] value)
(defn partial-type {:t/sig '[t/unknown :-> misspelled?]} [value] value)")
        (spit client "(ns client (:require [api :as a]))
(a/unquoted 42)
(a/non-callable \"ready\")
(a/quoted \"ready\")
(a/quoted 42)
(a/overloaded \"a\" \"b\")
(a/overloaded \"a\" 42)
(a/inferred-from-spec \"bad\")")
        (let [{:keys [env diagnostics]} (main/run-check root nil {})]
          (is (= [["src/api.clj" 2 "TSP9001"] ["src/api.clj" 3 "TSP9001"]
                  ["src/api.clj" 9 "TSP9001"] ["src/api.clj" 10 "TSP9001"]
                  ["src/client.clj" 5 "TSP2345"] ["src/client.clj" 7 "TSP2345"]
                  ["src/client.clj" 8 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics))
              (pr-str diagnostics))
          (is (= [:hints :hints :sig :sig :fdef]
                 (mapv #(get-in env [:vars % :source])
                       ['api/unquoted 'api/non-callable 'api/quoted 'api/overloaded 'api/inferred-from-spec])))
          (is (false? (get-in env [:vars 'api/partial-type :complete?]))))))))

(deftest malformed-rest-signatures-do-not-install-a-partial-arity
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "api.clj")
            client (io/file root "src" "client.clj")]
        (io/make-parents source)
        (spit source "(ns api)
(defn valid {:t/sig '[string? & string? :-> string?]}
  [first & tail] (apply str first tail))
(defn missing {:t/sig '[string? & :-> string?]}
  [first & tail] (apply str first tail))
(defn extra {:t/sig '[string? & int? string? :-> string?]}
  [first & tail] (apply str first tail))
(defn repeated {:t/sig '[string? & & :-> string?]}
  [first & tail] (apply str first tail))
(defn registered [base & args] (apply str base args))")
        (spit (io/file root "src" "api.types.edn")
              "{api/registered ([string? :-> string?] [string? & string? string? :-> string?])}")
        (spit client "(ns client (:require [api :as a]))
(a/valid \"a\" \"b\")
(a/valid \"a\" 42)
(a/missing \"a\" \"b\")
(a/extra \"a\" 42)
(a/repeated \"a\" \"b\")
(a/registered \"a\" \"b\")")
        (let [{:keys [env diagnostics]} (main/run-check root nil {})]
          (is (= [["src/api.clj" 4 "TSP9001"] ["src/api.clj" 6 "TSP9001"] ["src/api.clj" 8 "TSP9001"]
                  ["src/api.types.edn" 1 "TSP9003"] ["src/client.clj" 3 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics))
              (pr-str diagnostics))
          (is (= [:sig :hints :hints :hints :hints]
                 (mapv #(get-in env [:vars % :source])
                       ['api/valid 'api/missing 'api/extra 'api/repeated 'api/registered]))))))))

(deftest sidecars-refine-static-spec-types-without-changing-validation
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "api.clj")
            client (io/file root "src" "client.clj")]
        (io/make-parents source)
        (spit source "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label string?)
(s/def ::size int?)
(s/def ::opaque (s/and string? #(odd? (count %))))
(s/def ::decoded (s/or :label ::label))
(s/fdef declare-label :args (s/cat :value ::label) :ret ::label)
(defn declare-label [value] value)
(s/fdef guarded :ret ::label)
(defn guarded [value] (if (s/valid? ::label value) value \"ok\"))
(s/fdef conformed :ret ::label)
(defn conformed [value]
  (let [result (s/conform ::decoded value)] (if (s/invalid? result) \"ok\" (second result))))")
        (spit (io/file root "src" "api.types.edn")
              "{:api/label #{\"ok\"}
                :api/size string?
                :api/opaque #{\"even\"}}")
        (spit client "(ns client (:require [api :as a]))
(a/declare-label \"ok\")
(a/declare-label \"other\")")
        (let [result (main/run-check root nil {})
              diagnostics (:diagnostics result)]
          (is (= [["src/api.clj" 9 "TSP2322"] ["src/api.clj" 12 "TSP2322"]
                  ["src/api.types.edn" 2 "TSP2791"] ["src/api.types.edn" 3 "TSP2791"]
                  ["src/client.clj" 3 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics))
              (pr-str diagnostics))
          (is (= "src/api.types.edn" (get-in result [:env :specs :api/label :extern/path])))
          (is (re-find #"is outside" (:message (nth diagnostics 2))))
          (is (re-find #"cannot be verified" (:message (nth diagnostics 3)))))))))

(deftest sidecars-prove-structural-refinements-through-nested-type-references
  (with-project []
    (fn [root]
      (let [source (io/file root "src/api.clj")]
        (io/make-parents source)
        (spit source "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::words (s/coll-of string? :kind vector?))
(s/def ::invalid (s/coll-of string? :kind vector?))
(s/fdef read-words :args (s/cat :x ::words) :ret ::words)
(defn read-words [x] x)")
        (spit (io/file root "src/api.types.edn")
              "{:api/word #{\"ok\"}
                :api/words (s/tuple :api/word)
                :api/invalid (s/tuple int?)}")
        (spit (io/file root "src/client.clj") "(ns client (:require [api :as a]))
(a/read-words [\"ok\"])
(a/read-words [\"other\"])
(a/read-words [\"ok\" \"extra\"])")
        (let [{:keys [diagnostics env]} (main/run-check root nil {})
              conflict (first diagnostics)
              words (get-in env [:specs :api/words])]
          (is (= [["src/api.types.edn" 3 "TSP2791"] ["src/client.clj" 3 "TSP2345"]
                  ["src/client.clj" 4 "TSP330-01"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics)) (pr-str diagnostics))
          (is (= "src/api.clj" (get-in conflict [:related 0 :file])))
          (is (= 3 (get-in conflict [:related 0 :pos :row])))
          (is (= "src/api.types.edn" (:extern/path words)))
          (is (= :string (get-in words [:typespec.types/runtime-type :of :name])))
          (is (= "ok" (get-in words [:type :items 0 :val]))))))))

(deftest sidecars-check-keyword-fspecs-against-source-arity-coverage
  (with-project []
    (fn [root]
      (let [source (io/file root "src/api.clj")]
        (io/make-parents source)
        (spit source "(ns api)
(defn render [name & {:keys [limit]}] limit)
(defn fixed [name] name)")
        (spit (io/file root "src/api.types.edn")
              "{:api/limit int?
                api/render (s/fspec :args (s/cat :name string? :opts (s/keys* :req-un [:api/limit])) :ret int?)
                api/fixed (s/fspec :args (s/cat :name string? :opts (s/keys* :req-un [:api/limit])) :ret int?)}")
        (spit (io/file root "src/client.clj") "(ns client (:require [api :as a]))
(a/render \"ok\" :limit 3)
(a/render \"bad\" :limit \"wrong\")
(a/fixed \"ok\")
(a/fixed \"bad\" :limit 3)")
        (let [{:keys [diagnostics env]} (main/run-check root nil {})]
          (is (= [["src/api.types.edn" 3 "TSP2790"] ["src/client.clj" 3 "TSP2322"]
                  ["src/client.clj" 5 "TSP2554"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics)) (pr-str diagnostics))
          (is (= [:extern :hints] (mapv #(get-in env [:vars % :source]) ['api/render 'api/fixed]))))))))

(deftest source-preconditions-refine-parameters-declared-in-a-sidecar
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "api.clj")
            client (io/file root "src" "client.clj")]
        (io/make-parents source)
        (spit source "(ns api)
(defn length [value]
  {:pre [(some? value)]}
  (.length ^String value))
(defn field-length [{:keys [value]}]
  {:pre [(some? value)]}
  (.length ^String value))
(defn unchecked [value] (.length ^String value))")
        (spit (io/file root "src" "api.types.edn")
              "{:api/value string?
                api/length [(s/nilable string?) :-> int?]
                api/field-length [(s/keys :opt-un [:api/value]) :-> int?]
                api/unchecked [(s/nilable string?) :-> int?]}")
        (spit client "(ns client (:require [api :as a]))
(a/length \"ready\")
(a/field-length {:value \"ready\"})
(a/length 7)
(a/field-length {:value 7})")
        (let [diagnostics (:diagnostics (main/run-check root nil {}))]
          (is (= [["src/api.clj" 8 "TSP2531"]
                  ["src/client.clj" 4 "TSP2345"] ["src/client.clj" 5 "TSP2322"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics))
              (pr-str diagnostics)))))))

(deftest sidecar-signatures-are-checked-against-source-hints
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "api.clj")
            client (io/file root "src" "client.clj")]
        (io/make-parents source)
        (spit source "(ns api)
(defn good ^String [^String label] (if (some? label) (.toUpperCase label) \"fallback\"))
(defn bad-arg [^String label] (.toUpperCase label))
(defn bad-ret ^String [] \"ready\")
(defn sequence-name ^CharSequence [^CharSequence label] label)")
        (spit (io/file root "src" "api.types.edn")
              "{:api/label string?
                api/good [(s/nilable :api/label) :-> :api/label]
                api/bad-arg [int? :-> string?]
                api/bad-ret [:-> int?]
                api/sequence-name [:api/label :-> :api/label]}")
        (spit client "(ns client (:require [api :as a]))
(.length (a/good \"ready\"))
(.length (a/good nil))
(a/good 42)
(a/bad-arg 42)
(subs (a/sequence-name \"ready\") 0)")
        (let [result (main/run-check root nil {})
              diagnostics (:diagnostics result)
              vars (get-in result [:env :vars])]
          (is (= [["src/api.types.edn" 3 "TSP2790"] ["src/api.types.edn" 4 "TSP2790"]
                  ["src/client.clj" 4 "TSP2345"] ["src/client.clj" 5 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) diagnostics))
              (pr-str diagnostics))
          (is (= [:extern :hints :hints :extern]
                 (mapv #(get-in vars [% :source])
                       ['api/good 'api/bad-arg 'api/bad-ret 'api/sequence-name]))))))))

(deftest duplicate-externs-retain-sidecar-ownership
  (with-project []
    (fn [root]
      (let [source (io/file root "src" "library.clj")
            client (io/file root "src" "client.clj")
            declarations "{library/existing [string? :-> string?]
                           library/missing [string? :-> string?]"]
        (io/make-parents source)
        (spit source "(ns library)\n(defn existing [value] value)")
        (spit (io/file root "src" "library.types.edn") (str declarations "}"))
        (spit (io/file root "declared.edn")
              (str declarations " third.party/actual [string? :-> string?]}"))
        (spit client "(ns client (:require [library :as lib] [third.party :as tp]))
(lib/existing \"one\")
(lib/missing \"one\")
(tp/actual \"one\")
(tp/actual 42)")
        (let [result (main/run-check root nil {:externs ["declared.edn"]})
              diagnostics (:diagnostics result)
              vars (get-in result [:env :vars])]
          (is (some #(and (= "src/library.types.edn" (:file %))
                          (= 2 (get-in % [:pos :row]))
                          (= "TSP9003" (:code %))) diagnostics) (pr-str diagnostics))
          (is (some #(and (= "src/client.clj" (:file %))
                          (= 5 (get-in % [:pos :row]))
                          (= "TSP2345" (:code %))) diagnostics) (pr-str diagnostics))
          (is (nil? (get vars 'library/missing)))
          (is (= "src/library.types.edn" (:extern/path (get vars 'library/existing))))
          (is (= "declared.edn" (:extern/path (get vars 'third.party/actual)))))))))

(deftest file-externs-can-declare-branded-arguments-and-results
  (with-project []
    (fn [root]
      (let [extern (io/file root "api.edn")
            source (io/file root "src" "client.clj")]
        (spit extern "{vendor/issue [string? :-> (t/brand string? :user/id)]
                        vendor/render [(t/brand string? :user/id) :-> string?]}")
        (io/make-parents source)
        (spit source "(ns client (:require [vendor :as v]))
(v/render (v/issue \"user\"))
(v/render \"plain\")")
        (is (errors? (externs/load-contracts root {:externs ["api.edn"]})))
        (let [issues (:diagnostics (main/run-check root nil {:brands true :externs ["api.edn"]}))]
          (is (= [["src/client.clj" 3 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) issues))
              (pr-str issues)))))))

(deftest branded-sidecar-types-retain-their-identity-across-generic-calls
  (with-project []
    (fn [root]
      (let [api (io/file root "src" "domain.clj")
            sidecar (io/file root "src" "domain.types.edn")
            client (io/file root "src" "client.clj")
            options {:brands true}]
        (io/make-parents api)
        (spit api "(ns domain)\n(defn render [value] (subs value 0))")
        (spit sidecar "{:domain/id (t/brand string? :domain/id)
                        domain/render [:domain/id :-> string?]}")
        (spit client "(ns client (:require [domain :as d]))
(defn keep-id {:t/sig '(t/all [a] [a :-> a])} [value] value)
(defn label {:t/sig '[(t/brand #{\"staff\"} :domain/id) :-> string?]} [value]
  (d/render (keep-id value)))
(d/render #_(t/cast :domain/id) \"checked by caller\")
(d/render \"plain\")")
        (let [issues (:diagnostics (main/run-check root nil options))]
          (is (= [["src/client.clj" 6 "TSP2345"]]
                 (mapv (juxt :file (comp :row :pos) :code) issues))
              (pr-str issues)))
        (spit (io/file root "src" "wrong.clj")
              "(ns wrong)
(defn incompatible {:t/sig '[(t/brand keyword? :domain/id) :-> keyword?]} [value] value)")
        (let [issues (:diagnostics (main/run-check root nil options))
              conflict (first (filter #(= "TSP290-01" (:code %)) issues))]
          (is (= [["src/client.clj" 6 "TSP2345"] ["src/wrong.clj" 2 "TSP290-01"]]
                 (mapv (juxt :file (comp :row :pos) :code) issues))
              (pr-str issues))
          (is (= "src/client.clj" (get-in conflict [:related 0 :file])))
          (is (= ["brand-base-conflict"] (:reasons (main/diag->json conflict)))))))))

(deftest path-and-config-validation
  (is (empty? (:diagnostics (externs/load-contracts "." {}))))
  (is (empty? (:diagnostics (externs/load-contracts "." {:extern-resources []}))))
  (with-project ["{}"]
    (fn [root]
      (doseq [names [nil "vendor/types.edn" [1] [""] ["/vendor/types.edn"]
                     ["../types.edn"] ["a/../types.edn"] ["./types.edn"]
                     ["a//types.edn"] ["a\\types.edn"] ["http://host/a"]
                     ["a/%2e%2e/types.edn"] ["a?x"] ["a#x"]]]
        (let [result (load-resource root {:extern-resources names})]
          (is (errors? result) (pr-str names))
          (is (= [":extern-resources must be a vector of relative resource names without dot segments or URL syntax"]
                 (mapv :message (:diagnostics result)))
              (str "validation must reject before resource lookup: " (pr-str names))))))))

(deftest mixed-conflicts-equivalence-and-core-guard
  (with-project ["{vendor/f [int? :-> int?]}"]
    (fn [root]
      (spit (io/file root "api.edn") "{vendor/f [string? :-> string?]}")
      (let [res (load-resource root {:externs ["api.edn"]})]
        (is (errors? res))
        (is (= "api.edn" (get-in res [:vars 'vendor/f :extern/path]))))
      (spit (io/file root "api.edn") "{vendor/f [int? :-> int?]}")
      (is (empty? (:diagnostics (load-resource root {:externs ["api.edn"]}))))))
  (with-project ["{clojure.core/inc [string? :-> string?]}"]
    (fn [root]
      (is (errors? (load-resource root)))
      (is (empty? (:vars (load-resource root))))
      (is (empty? (:diagnostics (load-resource root {:externs-core :override})))))))

(deftest inert-malformed-and-missing-references
  (let [called (atom false)]
    (binding [*data-readers* {'evil/tag (fn [_] (reset! called true) {})}]
      (doseq [text ["" "#evil/tag {}" "#=(System/exit 1)" "[]" "{} {}" "{"
                    "{f [int? :-> int?]}" "{vendor/f int?}" "{vendor/f [bogus? :-> int?]}"]]
        (with-project [text] #(is (errors? (load-resource %)) text))))
    (is (false? @called)))
  (with-project ["{vendor/f [:missing/type :-> int?]}"]
    (fn [root]
      (let [[env ds] (externs/merge-contracts {} (load-resource root))]
        (is (= ["TSP9003"] (mapv :code ds)))
        (is (false? (get-in env [:vars 'vendor/f :complete?])))))))

(deftest unsafe-url-handlers-are-never-opened
  (doseq [address ["https://example.invalid/types.edn" "jar:https://example.invalid/a.jar!/vendor/types.edn"
                   "file://example.invalid/types.edn" "custom:/types.edn"]]
    (let [opened (atom false)
          handler (proxy [URLStreamHandler] []
                    (openConnection [_] (reset! opened true) (throw (Exception. "must not open"))))
          url (URL. nil address handler)
          loader (proxy [ClassLoader] [nil]
                   (getResources [_] (Collections/enumeration [url])))]
      (with-bindings {clojure.lang.Compiler/LOADER loader}
        (is (errors? (load-resource ".")) address))
      (is (false? @opened) address))))

(deftest local-directory-resource
  (with-project []
    (fn [root]
      (let [f (io/file root resource)]
        (io/make-parents f)
        (spit f "{vendor/f [int? :-> int?]}")
        (with-open [loader (URLClassLoader. (into-array URL [(.toURL (.toURI root))]) nil)]
          (with-bindings {clojure.lang.Compiler/LOADER loader}
            (is (empty? (:diagnostics (load-resource root))))))))))

(deftest duplicate-entries-within-one-jar
  (with-project []
    (fn [root]
      (let [jar (io/file root "duplicates.jar")
            other "vendor/typez.edn"]
        (with-open [out (JarOutputStream. (io/output-stream jar))]
          (doseq [name [resource other]]
            (.putNextEntry out (JarEntry. name))
            (.write out (.getBytes "{}" "UTF-8"))
            (.closeEntry out)))
        ;; JarOutputStream refuses duplicates. Rewrite equal-length entry names in
        ;; both ZIP headers, leaving compressed contents and their CRC untouched.
        (let [bytes (Files/readAllBytes (.toPath jar))
              text (String. bytes "ISO-8859-1")]
          (with-open [out (io/output-stream jar)]
            (.write out (.getBytes (.replace text other resource) "ISO-8859-1"))))
        (with-open [loader (URLClassLoader. (into-array URL [(.toURL (.toURI jar))]) nil)]
          (with-bindings {clojure.lang.Compiler/LOADER loader}
            (let [res (load-resource root)]
              (is (errors? res))
              (is (re-find #"duplicate entry" (-> res :diagnostics first :message))))))))))

(deftest dependency-source-declarations-check-project-callers
  (let [resource "vendor/dependency.cljc"
        config {:dependency-sources [resource]}
        vendor "(ns vendor.dependency (:require [clojure.spec.alpha :as s]))
(throw (Exception. \"dependency namespace ran\"))
#?(:clj (s/fdef label :args (s/cat :text string?) :ret string?))
(defn label [text] (inc text))"
        client "(ns app (:require [vendor.dependency :as dep]))
(subs (dep/label \"okay\") 0)
(dep/label :wrong)"]
    (with-project resource [vendor]
      (fn [root]
        (let [src (io/file root "src/app.clj")]
          (io/make-parents src)
          (spit src client)
          (let [result (main/run-check root nil config)]
            (is (= 1 (:files result)))
            (is (= [["src/app.clj" 3 "TSP2345"]]
                   (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
                (pr-str (:diagnostics result)))
            (is (= (str "classpath:" resource) (get-in result [:env :vars 'vendor.dependency/label :file])))
            (is (nil? (find-ns 'vendor.dependency))))
          (spit src "(ns app)")
          (is (= ["TSP710-04"] (mapv :code (:diagnostics (main/run-emit root nil 'vendor.dependency config)))))
          (spit src client)
          (let [local (io/file root "src/vendor/dependency.cljc")]
            (io/make-parents local)
            (spit local "(ns vendor.dependency)
(defn label {:t/sig '[keyword? :-> string?]} [text] (name text))")
            (let [result (main/run-check root nil config)]
              (is (= 2 (:files result)))
              (is (= [["src/app.clj" 2 "TSP2345"]]
                     (mapv (juxt :file (comp :row :pos) :code) (:diagnostics result)))
                  (pr-str (:diagnostics result))))))))))

(deftest dependency-source-input-errors
  (let [resource "vendor/dependency.clj"
        cases [[[] [resource] "TSP9006"]
               [["(ns vendor.dependency)" "(ns vendor.dependency)"] [resource] "TSP9006"]
               [["(ns vendor.dependency"] [resource] "TSP9005"]
               [["(ns some.other)"] [resource] "TSP9005"]
               [[] [resource resource] "TSP9004"]
               [[] ["../dependency.clj"] "TSP9004"]]]
    (doseq [[texts selected code] cases]
      (with-project resource texts
        (fn [root]
          (let [{:keys [files diagnostics]} (main/run-check root nil {:dependency-sources selected})]
            (is (zero? files))
            (is (= [code] (mapv :code diagnostics)) (pr-str diagnostics))))))))

(deftest toucan-row-counts-are-opt-in
  (let [cfg {:extern-resources ["typespec/externs/toucan2.edn"]}
        loaded (externs/load-contracts "." cfg)
        [env issues] (externs/merge-contracts {} loaded)]
    (is (empty? (:diagnostics loaded)) (pr-str (:diagnostics loaded)))
    (is (empty? issues))
    (doseq [sym '[toucan2.core/update! toucan2.core/delete!]]
      (is (= :int (get-in env [:vars sym :type :arities 0 :ret :name]))))
    (is (not (contains? (:vars (first (externs/merge-contracts {} (externs/load-contracts "." {}))))
                        'toucan2.core/update!)))))

(deftest json-and-reader-contracts-are-explicit-and-check-normal-returns
  (let [cfg {:extern-resources ["typespec/externs/cheshire.edn" "typespec/externs/tools-reader.edn"]}
        contracts (externs/load-contracts "." cfg)
        file (parse/parse-string "sample.clj" "(ns sample (:require [cheshire.core :as json]
                            [clojure.tools.reader.reader-types :as rdr]))
(defn emit {:t/sig '[any? :-> string?]} [v] (json/generate-string v))
(json/encode nil nil)
(json/generate-string {:id 1} {:pretty true})
(json/generate-string)
(json/encode {} 42)
(inc (json/generate-string {}))
(defn read-one {:t/sig '[any? :-> char?]} [r] (rdr/read-char r))
(defn read-maybe {:t/sig '[any? :-> (s/nilable char?)]} [r] (rdr/peek-char r))
(rdr/peek-char)")
        result (check/check-files [file] {:extern-contracts contracts :strict-nil true})
        issues (:diagnostics result)]
    (is (empty? (:diagnostics contracts)) (pr-str (:diagnostics contracts)))
    (is (= [[6 "TSP2554"] [7 "TSP2345"] [8 "TSP2345"] [9 "TSP2322"] [11 "TSP2554"]]
           (mapv (juxt #(get-in % [:pos :row]) :code) issues)) (pr-str issues))
    (is (empty? (select-keys (:vars (externs/load-contracts "." {}))
                             '[cheshire.core/generate-string clojure.tools.reader.reader-types/read-char])))))

(deftest json-decoding-checks-inputs-without-assuming-output-shapes
  (let [cfg {:extern-resources ["typespec/externs/cheshire.edn"]}
        contracts (externs/load-contracts "." cfg)
        file (parse/parse-string "decoder.clj" "(ns decoder (:require [cheshire.core :as json]))
(json/parse-string \"[]\")
(json/parse-string-strict nil true)
(json/decode \"{}\" keyword (fn [_] []))
(json/decode-strict \"false\" false)
(json/parse-string 42)
(json/decode-strict {})
(json/decode)
(json/parse-string-strict \"[]\" nil nil nil)
(inc (json/parse-string \"1\"))")
        result (check/check-files [file] {:extern-contracts contracts})
        issues (:diagnostics result)]
    (is (empty? (:diagnostics contracts)) (pr-str (:diagnostics contracts)))
    (is (= [[6 "TSP2345"] [7 "TSP2345"] [8 "TSP2554"] [9 "TSP2554"] [10 "TSP210-01"]]
           (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
    (is (= :unknown-extern-return (get-in (last issues) [:unknown-origin :reason])))))
