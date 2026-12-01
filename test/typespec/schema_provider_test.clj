(ns typespec.schema-provider-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.spec.alpha :as s]
            [clojure.test :refer [deftest is]]
            [typespec.main :as main]
            [typespec.schema-provider :as schema])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util HexFormat]))

(defn- project [f]
  (let [root (.toFile (Files/createTempDirectory "typespec-schema-test" (make-array FileAttribute 0)))]
    (try (f root)
         (finally (doseq [file (reverse (file-seq root))] (io/delete-file file))))))

(defn- write! [root path text]
  (let [file (io/file root path)]
    (io/make-parents file)
    (spit file text :encoding "UTF-8")
    file))

(defn- snapshot [root path data types]
  (let [file (write! root path (json/write-str data))
        bytes (Files/readAllBytes (.toPath file))]
    {:path path :types types
     :sha256 (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") bytes))}))

(defn- configuration [sources]
  {:provider :json-schema-2020-12 :artifact "typespec/schema.edn" :sources (vec sources)})

(defn- configure! [root config]
  (write! root "typespec.edn" (pr-str {:schema-provider config})))

(deftest pinned-schema-checks-wire-keys-nullability-and-closed-objects
  (project
   (fn [root]
     (let [pin (snapshot root "models/account.json"
                         {"$schema" "https://json-schema.org/draft/2020-12/schema"
                          "type" "object" "required" ["id"] "additionalProperties" false
                          "properties" {"id" {"type" "integer"}
                                        "name" {"type" ["string" "null"]}
                                        "tags" {"type" "array" "items" {"type" "string"} "minItems" 1}}}
                         {:test/account ""})
           config (assoc (configuration [pin]) :integers :coerced)]
       (configure! root config)
       (write! root "src/client.clj" "(ns client)
(defn accept {:t/sig '[:test/account :-> any?]} [account] account)
(accept {\"id\" 7})
(accept {\"id\" 7 \"name\" nil \"tags\" [\"x\"]})
(accept {\"id\" \"bad\"})
(accept {})
(accept {:id 7})
(accept {\"id\" 7 \"extra\" true})
(accept {\"id\" 7 \"tags\" []})")
       (is (empty? (:diagnostics (main/run-schema root nil :generate))))
       (let [artifact (slurp (io/file root (:artifact config)))
             result (main/run-check root nil {})
             errors (:diagnostics result)
             json (main/diag->json (first errors))]
         (is (= [[5 "TSP2322"] [6 "TSP2741"] [7 "TSP2353"] [7 "TSP2741"] [8 "TSP2353"] [9 "TSP2322"]]
                (mapv (juxt (comp :row :pos) :code) errors)) (pr-str errors))
         (is (= [["models/account.json" "/properties/id"]]
                (mapv (juxt :file :schema-pointer) (:related json))))
         (is (= [5 15] (get-in json [:range :start])))
         (is (empty? (:diagnostics (main/run-schema root nil :verify))))
         (is (empty? (:diagnostics (main/run-schema root nil :generate))))
         (is (= artifact (slurp (io/file root (:artifact config))))))))))

(deftest pinned-references-are-deterministic-and-keep-the-defining-pointer
  (project
   (fn [root]
     (let [scalar (snapshot root "models/scalars.json" {"$defs" {"a/b~c" {"type" "string"}}} {})
           name (snapshot root "models/root.json" {"$ref" "scalars.json#/$defs/a~1b~0c"} {:test/name ""})
           config (configuration [name scalar])
           artifact (schema/compile-project root config)]
       (is (= (:text artifact) (:text (schema/compile-project root (update config :sources #(vec (reverse %)))))))
       (is (= {:file "models/scalars.json" :pointer "/$defs/a~1b~0c"}
              (get-in artifact [:data :declarations :test/name :origins 0 1])))
       (configure! root (configuration [name]))
       (is (= ["TSP150-01"] (mapv :code (:diagnostics (main/run-schema root nil :generate)))))))))

(deftest failed-generation-and-stale-artifacts-never-publish-new-declarations
  (project
   (fn [root]
     (let [pin (snapshot root "schema.json" {"type" "string"} {:test/value ""})
           config (configuration [pin])
           out (io/file root (:artifact config))]
       (configure! root config)
       (is (empty? (:diagnostics (main/run-schema root nil :generate))))
       (let [previous (slurp out)]
         (write! root "schema.json" "{}")
         (is (= ["TSP150-01"] (mapv :code (:diagnostics (main/run-schema root nil :generate)))))
         (is (= previous (slurp out)))
         (configure! root (configuration [(snapshot root "schema.json" {"type" "string"} {:test/value ""})]))
         (spit out (str previous " "))
         (is (= ["TSP150-01"] (mapv :code (:diagnostics (main/run-schema root nil :verify)))))
         (is (= ["TSP150-01"] (mapv :code (:diagnostics (main/run-check root nil {}))))))))))

(deftest schema-provider-reports-loss-conflicts-and-recursion
  (project
   (fn [root]
     (let [model (snapshot root "schema.json" {"type" "string" "pattern" "^x"} {:test/value ""})
           config (configuration [model])]
       (configure! root config)
       (is (= [["TSP150-02" "/pattern"]]
              (mapv (juxt :code :schema-pointer) (:diagnostics (main/run-schema root nil :generate)))))
       (configure! root (assoc config :loss-policy :allow))
       (is (= [{:file "schema.json" :pointer "/pattern" :keyword "pattern"}]
              (:losses (main/run-schema root nil :generate))))
       (write! root "src/specs.clj" "(ns specs (:require [clojure.spec.alpha :as s])) (s/def :test/value number?)")
       (let [[conflict] (:diagnostics (main/run-schema root nil :generate))]
         (is (= "TSP150-03" (:code conflict)))
         (is (= "src/specs.clj" (get-in conflict [:related 0 :file]))))
       (let [cycle (snapshot root "cycle.json" {"$ref" "#"} {:test/cycle ""})]
         (configure! root (configuration [cycle]))
         (is (= ["TSP150-02"] (mapv :code (:diagnostics (main/run-schema root nil :generate))))))))))

(deftest equivalent-declarations-keep-their-sources-and-runtime-spec-is-separate
  (project
   (fn [root]
     (let [left (snapshot root "left.json" {"type" "string"} {:test/offline ""})
           right (snapshot root "right.json" {"type" "string"} {:test/offline ""})
           config (configuration [right left])]
       (configure! root config)
       (write! root "src/client.clj" "(ns client (:require [clojure.spec.alpha :as s]))
(defn accept {:t/sig '[:test/offline :-> any?]} [value] value)
(accept 42)
(defn decode [value] (if (s/valid? :test/offline value) (subs value 0) \"unavailable\"))")
       (is (= 1 (:declarations (main/run-schema root nil :generate))))
       (let [result (main/run-check root nil {})]
         (is (= ["left.json" "right.json"] (mapv :file (get-in result [:diagnostics 0 :related]))))
         (is (= ["TSP2345" "TSP210-01"] (mapv :code (:diagnostics result))) (pr-str (:diagnostics result)))
         (is (nil? (s/get-spec :test/offline))))
       (write! root "src/specs.clj" "(ns specs (:require [clojure.spec.alpha :as s])) (s/def :test/offline string?)")
       (is (empty? (:diagnostics (main/run-schema root nil :generate))))
       (is (= ["TSP2345"] (mapv :code (:diagnostics (main/run-check root nil {})))))))))

(deftest open-object-tails-check-extra-values-and-keep-the-tail-pointer
  (project
   (fn [root]
     (let [pin (snapshot root "models.json"
                         {"$defs" {"loose" {"type" "object" "required" ["id"]
                                            "properties" {"id" {"type" "number"}}}
                                   "typed" {"type" "object" "additionalProperties" {"type" "boolean"}}}}
                         {:test/loose "/$defs/loose" :test/typed "/$defs/typed"})]
       (configure! root (configuration [pin]))
       (write! root "src/client.clj" "(ns client)
(defn general {:t/sig '[:test/loose :-> any?]} [value] value)
(defn flags {:t/sig '[:test/typed :-> any?]} [value] value)
(general {\"id\" 7 \"ids\" :additional})
(flags {\"ready\" true})
(flags {\"ready\" \"no\"})")
       (is (empty? (:diagnostics (main/run-schema root nil :generate))))
       (let [issues (:diagnostics (main/run-check root nil {}))]
         (is (= [[6 "TSP2322"]] (mapv (juxt (comp :row :pos) :code) issues)) (pr-str issues))
         (is (= "/$defs/typed/additionalProperties" (get-in (first issues) [:related 0 :schema-pointer]))))))))
