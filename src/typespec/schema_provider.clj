(ns typespec.schema-provider
  "Compile pinned JSON Schema snapshots into inert TypeSpec declarations."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.externs :as externs]
            [typespec.types :as t])
  (:import [java.net URI]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def ^:private dialect "https://json-schema.org/draft/2020-12/schema")
(def ^:private provider :json-schema-2020-12)
(def ^:private version 1)

(defn- fail! [code file pointer message]
  (throw (ex-info message {:code code :file file :pointer pointer})))

(defn- invalid-input! [file message]
  (fail! "TSP150-01" file nil message))

(defn- unsupported! [{:keys [file pointer]} message]
  (fail! "TSP150-02" file pointer message))

(defn- project-file [root path]
  (when-not (and (string? path) (not (str/blank? path)) (not (.isAbsolute (io/file path))))
    (invalid-input! "typespec.edn" "schema provider paths must be relative to the project root"))
  (try
    (let [root (.getCanonicalFile (io/file root))
          file (.getCanonicalFile (io/file root path))]
      (when (or (= file root) (not (.startsWith (.toPath file) (.toPath root))))
        (invalid-input! path "schema provider path is outside the project root"))
      file)
    (catch java.io.IOException e (invalid-input! path (str "cannot resolve local path: " (ex-message e))))))

(defn- sha256 [^bytes bytes]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") bytes)))

(defn- pointer-token [value]
  (-> (str value) (str/replace "~" "~0") (str/replace "/" "~1")))

(defn- child-origin [{:keys [pointer] :as origin} & tokens]
  (assoc origin :pointer (str pointer (apply str (map #(str "/" (pointer-token %)) tokens)))))

(defn- pointer-segments [file pointer]
  (cond
    (= "" pointer) []
    (and (string? pointer) (str/starts-with? pointer "/") (not (re-find #"~(?:[^01]|$)" pointer)))
    (mapv #(-> % (str/replace "~1" "/") (str/replace "~0" "~")) (str/split (subs pointer 1) #"/" -1))
    :else (invalid-input! file (str "invalid JSON Pointer " (pr-str pointer)))))

(defn- lookup-pointer [file document pointer]
  (let [missing (Object.)
        result (reduce (fn [value token]
                         (cond
                           (map? value) (get value token missing)
                           (and (vector? value) (re-matches #"0|[1-9][0-9]*" token))
                           (let [index (parse-long token)]
                             (if (and index (< index (count value))) (get value index) missing))
                           :else missing))
                       document (pointer-segments file pointer))]
    (when (identical? missing result)
      (invalid-input! file (str "unresolved JSON Pointer " (pr-str pointer))))
    result))

(defn- read-source [root {:keys [path types] expected :sha256}]
  (let [file (project-file root path)]
    (when-not (and (string? expected) (re-matches #"[0-9a-f]{64}" expected)
                   (map? types) (every? qualified-keyword? (keys types)) (every? string? (vals types)))
      (invalid-input! path "schema pin needs a lowercase SHA-256 and a map of qualified type names to JSON pointers"))
    (try
      (let [bytes (Files/readAllBytes (.toPath file))]
        (when-not (= expected (sha256 bytes))
          (invalid-input! path "schema SHA-256 differs from the configured pin"))
        (let [text (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap bytes)))
              document (json/read-str (str/replace text #"[ \t\r\n]+\z" "")
                                      :bigdec true :extra-data-fn json/on-extra-throw)]
          (when (and (map? document) (contains? document "$schema") (not= dialect (get document "$schema")))
            (unsupported! {:file path :pointer "/$schema"} (str "expected JSON Schema dialect " dialect)))
          {:path path :file file :sha256 expected :types (into (sorted-map) types) :document document}))
      (catch Exception e
        (if (:code (ex-data e))
          (throw e)
          (invalid-input! path (str "cannot read schema snapshot: " (ex-message e))))))))

(def ^:private annotations
  #{"$schema" "$defs" "$comment" "title" "description" "default" "examples" "deprecated" "readOnly" "writeOnly"})

(def ^:private lossy-keywords
  #{"pattern" "minLength" "maxLength" "format" "minimum" "maximum" "exclusiveMinimum"
    "exclusiveMaximum" "multipleOf" "minProperties" "maxProperties" "uniqueItems"})

(defn- check-keywords! [{:keys [losses loss-policy]} origin schema allowed]
  (doseq [name (sort (keys schema))
          :when (not (or (annotations name) (allowed name)))]
    (let [at (child-origin origin name)]
      (if (and (= :allow loss-policy) (lossy-keywords name))
        (vswap! losses conj (assoc at :keyword name))
        (unsupported! at (str "unsupported JSON Schema keyword " name))))))

(defn- reference-origin [{:keys [root sources]} {:keys [file] :as origin} ref]
  (when-not (string? ref) (unsupported! origin "$ref must be a URI reference"))
  (let [uri (try (URI. ref) (catch Exception _ (unsupported! origin "invalid $ref URI")))
        path (.getPath uri)
        pointer (or (.getFragment uri) "")]
    (when (or (.isAbsolute uri) (.getAuthority uri) (.getQuery uri) (str/starts-with? path "/"))
      (fail! "TSP150-01" file (:pointer (child-origin origin "$ref"))
             (str "external schema reference is outside the pinned snapshots: " ref)))
    (let [directory (.getParentFile (io/file file))
          target (cond (str/blank? path) file directory (.getPath (io/file directory path)) :else path)
          canonical (project-file root target)]
      (if-let [source (get sources canonical)]
        {:file (:path source) :pointer pointer}
        (fail! "TSP150-01" file (:pointer (child-origin origin "$ref"))
               (str "schema reference has no configured pin: " ref))))))

(declare translate-type)

(defn- translate-object [ctx origin schema path active]
  (let [properties (get schema "properties" {})
        required (get schema "required" [])
        additional (get schema "additionalProperties" true)]
    (when-not (map? properties) (unsupported! (child-origin origin "properties") "properties must be an object"))
    (when-not (and (vector? required) (every? string? required) (= (count required) (count (distinct required))))
      (unsupported! (child-origin origin "required") "required must be an array of unique property names"))
    (when-not (every? #(contains? properties %) required)
      (unsupported! (child-origin origin "required") "required properties need a schema in properties"))
    (let [required (set required)
          fields (into (sorted-map)
                       (map (fn [[name property]]
                              [name (translate-type ctx (child-origin origin "properties" name)
                                                    property (conj path name) active)]))
                       properties)
          req (into (sorted-map) (filter (comp required key)) fields)
          opt (into (sorted-map) (remove (comp required key)) fields)
          tail (case additional
                 false [:closed true]
                 true []
                 [:rest (translate-type ctx (child-origin origin "additionalProperties") additional
                                        (conj path :additional-properties) active)])]
      (apply list 't/keys-str req (concat (when (seq opt) [:opt opt]) tail)))))

(defn- collection-bound [origin schema key default]
  (if (contains? schema key)
    (let [value (get schema key)
          value (if (instance? java.math.BigDecimal value)
                  (try (.toBigIntegerExact ^java.math.BigDecimal value) (catch ArithmeticException _ nil))
                  value)]
      (when-not (and (integer? value) (<= 0 value Integer/MAX_VALUE))
        (unsupported! (child-origin origin key) (str key " must fit a non-negative JVM collection size")))
      (int value))
    default))

(defn- translate-array [ctx origin schema path active]
  (let [items (translate-type ctx (child-origin origin "items") (get schema "items" true) (conj path :items) active)
        minimum (collection-bound origin schema "minItems" 0)
        maximum (collection-bound origin schema "maxItems" nil)]
    (if (and maximum (> minimum maximum))
      't/never
      (apply list 's/coll-of items :kind 'vector?
             (cond-> [] (pos? minimum) (conj :min-count minimum) maximum (conj :max-count maximum))))))

(defn- translate-kind [ctx origin schema path active kind]
  (let [specific (case kind
                   "object" #{"properties" "required" "additionalProperties"}
                   "array" #{"items" "minItems" "maxItems"}
                   #{})]
    (check-keywords! ctx origin schema (conj specific "type"))
    (case kind
      "object" (translate-object ctx origin schema path active)
      "array" (translate-array ctx origin schema path active)
      "string" 'string?
      "boolean" 'boolean?
      "null" 'nil?
      "number" 'number?
      "integer" (cond
                  (= :coerced (:integers ctx)) 'integer?
                  (= :allow (:loss-policy ctx))
                  (do (vswap! (:losses ctx) conj (assoc (child-origin origin "type") :keyword "integer")) 'number?)
                  :else (unsupported! (child-origin origin "type") "integer requires :integers :coerced or a recorded loss"))
      (unsupported! (child-origin origin "type") (str "unsupported JSON Schema type " (pr-str kind))))))

(defn- translate-type [{:keys [origins budget root sources] :as ctx} origin schema path active]
  (when (or (neg? (vswap! budget dec)) (> (count active) 128))
    (unsupported! origin "schema expansion exceeded the type conversion limit"))
  (when (contains? active origin)
    (unsupported! origin "recursive JSON Schema references are unsupported"))
  (vswap! origins assoc path origin)
  (let [active (conj active origin)]
    (cond
      (true? schema) 'any?
      (false? schema) 't/never
      (not (map? schema)) (unsupported! origin "expected a JSON Schema object or boolean")
      (contains? schema "$ref")
      (let [target (reference-origin ctx origin (get schema "$ref"))
            document (:document (get sources (project-file root (:file target))))]
        (check-keywords! ctx origin schema #{"$ref"})
        (translate-type ctx target (lookup-pointer (:file target) document (:pointer target)) path active))
      (contains? schema "type")
      (let [kind (get schema "type")]
        (if (and (vector? kind) (= 2 (count kind)) (some #{"null"} kind) (= 1 (count (remove #{"null"} kind))))
          (list 's/nilable (translate-kind ctx origin schema path active (first (remove #{"null"} kind))))
          (translate-kind ctx origin schema path active kind)))
      :else (do (check-keywords! ctx origin schema #{}) 'any?))))

(defn- combine-declaration [declarations [name {:keys [form origins losses] :as entry}]]
  (if-let [prior (get declarations name)]
    (if (= form (:form prior))
      (assoc declarations name (-> prior (update :origins into origins) (update :losses into losses)))
      (let [[_ at] (first origins)]
        (throw (ex-info (str "conflicting generated declarations for " name)
                        {:code "TSP150-03" :file (:file at) :pointer (:pointer at)
                         :related (mapv second (filter (comp empty? first) (:origins prior)))}))))
    (assoc declarations name entry)))

(defn compile-project
  "Read and validate all pinned schemas and return a deterministic artifact in memory."
  [root {:keys [artifact sources integers loss-policy] :or {loss-policy :reject} :as config}]
  (when-not (and (map? config) (= provider (:provider config)) (vector? sources) (seq sources)
                 (every? #{:provider :artifact :sources :integers :loss-policy} (keys config))
                 (every? #(and (map? %) (string? (:path %)) (every? #{:path :sha256 :types} (keys %))) sources)
                 (#{:allow :reject} loss-policy) (or (nil? integers) (= :coerced integers)))
    (invalid-input! "typespec.edn" "expected a JSON Schema provider, pinned sources, and a supported decoder profile"))
  (let [output (project-file root artifact)
        snapshots (mapv #(read-source root %) (sort-by :path sources))
        indexed (into {} (map (juxt :file identity)) snapshots)
        _ (when (or (contains? indexed output) (= output (project-file root "typespec.edn")))
            (invalid-input! artifact "schema artifact must have its own output path"))
        _ (when (not= (count indexed) (count snapshots))
            (invalid-input! "typespec.edn" "schema source paths must be unique"))
        context {:root root :sources indexed :loss-policy loss-policy :integers integers :budget (volatile! 20000)}
        declarations
        (reduce combine-declaration (sorted-map)
                (for [{:keys [path types document]} snapshots
                      [name pointer] types
                      :let [origins (volatile! {})
                            losses (volatile! [])
                            form (translate-type (assoc context :origins origins :losses losses)
                                                 {:file path :pointer pointer} (lookup-pointer path document pointer) [] #{})]]
                  [name {:form form
                         :origins (vec (sort-by (comp pr-str first) @origins))
                         :losses (vec (sort-by (juxt :file :pointer :keyword) (distinct @losses)))}]))
        manifest {:profile {:map-keys :string :integers integers :loss-policy loss-policy}
                  :sources (mapv #(select-keys % [:path :sha256 :types]) snapshots)}
        data {:version version :provider provider :manifest manifest :declarations declarations}
        text (binding [*print-length* nil *print-level* nil *print-meta* false] (str (pr-str data) "\n"))]
    {:file output :path artifact :text text :data data}))

(defn verify-artifact!
  "Require the on-disk artifact to match the declared pins and translation."
  [{:keys [^java.io.File file path text] :as artifact}]
  (try
    (when-not (= text (Files/readString (.toPath file) StandardCharsets/UTF_8))
      (invalid-input! path "schema artifact differs from the pinned translation"))
    (catch java.io.IOException e (invalid-input! path (str "cannot read schema artifact: " (ex-message e)))))
  artifact)

(defn publish-artifact!
  "Publish a fully checked artifact by atomic replacement."
  [{:keys [^java.io.File file path text]}]
  (try
    (io/make-parents file)
    (let [destination (.toPath file)
          temporary (Files/createTempFile (.getParent destination) ".typespec-schema-" ".edn"
                                          (make-array FileAttribute 0))]
      (try
        (Files/writeString temporary text StandardCharsets/UTF_8 (make-array java.nio.file.OpenOption 0))
        (Files/move temporary destination (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE
                                                                         StandardCopyOption/REPLACE_EXISTING]))
        (finally (Files/deleteIfExists temporary))))
    (catch java.io.IOException e (invalid-input! path (str "cannot publish schema artifact: " (ex-message e))))))

(defn declaration-contracts [{:keys [data]}]
  (into (sorted-map)
        (for [[name {:keys [form origins losses]}] (:declarations data)
              :let [root-origin (some (fn [[path origin]] (when (empty? path) origin)) origins)
                    model (t/parse-type {:fail #(unsupported! root-origin (str "cannot represent generated type " (pr-str %)))} form)]]
          [name {:type (cond-> model (seq losses) (vary-meta assoc ::t/unchecked-contract true))
                 ::t/runtime-type t/unknown
                 :source :extern :complete? (empty? losses) :file (:file root-origin) :pos externs/position
                 :schema-origins origins :schema-losses losses}])))

(defn error-diagnostic [error]
  (let [{:keys [code file pointer related]} (ex-data error)]
    (when-not code (throw error))
    (cond-> (externs/diagnostic file code (ex-message error))
      (some? pointer) (assoc :schema-pointer pointer)
      (seq related) (assoc :related (mapv (fn [{:keys [file pointer]}]
                                           {:file file :pos externs/position :schema-pointer pointer
                                            :message "other schema declaration"}) related)))))
