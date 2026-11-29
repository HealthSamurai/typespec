(ns typespec.extern-resources-test
  (:require [clojure.test :refer :all]
            [clojure.java.io :as io]
            [typespec.externs :as externs]
            [typespec.main :as main])
  (:import (java.net URL URLClassLoader URLStreamHandler)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util Collections)
           (java.util.jar JarEntry JarOutputStream)))

(def resource "vendor/types.edn")

(defn with-project [texts f]
  (let [root (.toFile (Files/createTempDirectory "extern-resources-" (make-array FileAttribute 0)))
        jars (mapv (fn [i text]
                     (let [file (io/file root (str i ".jar"))]
                       (with-open [out (JarOutputStream. (io/output-stream file))]
                         (.putNextEntry out (JarEntry. resource))
                         (.write out (.getBytes ^String text "UTF-8"))
                         (.closeEntry out))
                       file)) (range) texts)]
    (try
      ;; All data lives outside cwd; only these real JARs are visible to the loader.
      (with-open [loader (URLClassLoader. (into-array URL (map #(.toURL (.toURI %)) jars)) nil)]
        (with-bindings {clojure.lang.Compiler/LOADER loader}
          (f root)))
      (finally (doseq [file (reverse (file-seq root))] (.delete file))))))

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
