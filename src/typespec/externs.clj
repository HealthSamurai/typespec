(ns typespec.externs
  "Inert EDN contracts. :externs is a vector of paths relative to the project root.
  :extern-resources names explicit classpath EDN resources (local files or JARs only).
  Each file is a map: qualified var symbols -> signatures, keywords -> types.
  Built-in replacements require :externs-core :override; default is :error."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.contract-exports :as exports]
            [typespec.parse :as parse]
            [typespec.types :as t]
            [typespec.contract-sources :as contract-sources]
            [typespec.type-operators :as operators]
            [typespec.core-types :as core]))

(def position {:row 1 :col 1 :end-row 1 :end-col 1})

(defn diagnostic [path code message & [pos]]
  {:code code :severity :error :file (str path) :pos (or pos position) :message message})

(defn- source-conflict [external source code message]
  (let [{:keys [file pos]} (if (:file (:contract source)) (:contract source) source)]
    (cond-> (diagnostic (:file external) code message (:pos external))
      (and file pos) (assoc :related [{:file file :pos pos :message "source declaration"}]))))

(defn- schema-conflict [schema other name]
  (let [origin (some (fn [[path origin]] (when (empty? path) origin)) (:schema-origins schema))]
    (assoc (source-conflict (assoc schema :file (:file origin) :pos position) other "TSP150-03"
                            (str "generated contract conflicts with declaration of " name))
           :schema-pointer (:pointer origin))))

(defn- keep-schema-origins [entry schema]
  (merge entry (select-keys schema [:schema-origins :schema-losses])))

(defn- equivalent-declaration? [env bucket left right]
  (or (t/alpha-equivalent? left right)
      (= :equal (:status (if (= :vars bucket)
                          (contract-sources/compare-signatures env left right)
                          (contract-sources/compare-types env left right))))))

(defn- add-schema-contracts
  [env contracts generated]
  (reduce-kv (fn [acc name entry]
               (if-let [old (get-in acc [:specs name])]
                 (if (equivalent-declaration? env :specs (:type old) (:type entry))
                   (update-in acc [:specs name] keep-schema-origins entry)
                   (update acc :diagnostics conj (schema-conflict entry old name)))
                 (assoc-in acc [:specs name] entry)))
             contracts generated))

(defn- read-map [path]
  (with-open [r (java.io.PushbackReader. (io/reader path))]
    (let [eof (Object.)
          opts {:eof eof :readers {} :default (fn [tag _] (throw (ex-info (str "unsupported EDN tag " tag) {})))}
          data (edn/read opts r)]
      (when-not (map? data) (throw (ex-info "expected an EDN map" {})))
      (when-not (identical? eof (edn/read opts r))
        (throw (ex-info "expected exactly one EDN map" {})))
      data)))

(defn- read-sidecar [file]
  (let [text (slurp file)
        entries (read-map (java.io.StringReader. text))
        form (first (:forms (parse/parse-string (str file) text)))
        locations (into {}
                        (map (fn [[k v]] [(parse/node->data k) {:key (:pos k) :value (:pos v)}]))
                        (partition 2 (:children form)))]
    [entries locations]))

(defn- valid-resource? [resource]
  (and (string? resource)
       (boolean (re-matches #"[A-Za-z0-9_.-]+(?:/[A-Za-z0-9_.-]+)*" resource))
       (not-any? #{"." ".."} (.split ^String resource "/"))))

(defn- local-file [uri]
  (let [uri (java.net.URI. uri)]
    (when-not (and (= "file" (.getScheme uri))
                   (nil? (.getAuthority uri)) (nil? (.getQuery uri))
                   (nil? (.getFragment uri)))
      (throw (ex-info "extern resource must be a local file or local JAR" {})))
    (io/file uri)))

(defn- read-resource [resource]
  ;; Enumerate, never take the classloader's first match. Do not invoke URL handlers:
  ;; even a jar: URL can wrap an HTTP URL or a custom protocol.
  (let [urls (vec (enumeration-seq (.getResources (clojure.lang.RT/baseLoader) resource)))]
    (when-not (= 1 (count urls))
      (throw (ex-info (if (empty? urls) "extern resource not found on classpath"
                         (str "duplicate extern resource: " (count urls) " classpath entries")) {})))
    (let [^java.net.URL url (first urls)
          address (.toExternalForm url)]
      (case (.getProtocol url)
        "file" (read-map (local-file address))
        "jar" (let [separator (.indexOf address "!/")]
                (when (neg? separator) (throw (ex-info "invalid local JAR resource URL" {})))
                (let [jar (local-file (subs address 4 separator))
                      entry (.getPath (java.net.URI. (str "file:/" (subs address (+ separator 2)))))]
                  (when-not (= (str "/" resource) entry)
                    (throw (ex-info "JAR resource entry does not match requested name" {})))
                  (with-open [jf (java.util.jar.JarFile. jar)]
                    (let [entries (filter #(= resource (.getName ^java.util.jar.JarEntry %))
                                          (enumeration-seq (.entries jf)))]
                      (when-not (= 1 (count entries))
                        (throw (ex-info "missing or duplicate entry in extern JAR" {})))
                      (with-open [stream (.getInputStream jf (first entries))]
                        (read-map stream))))))
        (throw (ex-info "extern resource must be a local file or local JAR" {}))))))

(defn- project-file [root path]
  (let [file (io/file path)]
    (if (.isAbsolute file) file (io/file root path))))

(defn- namespace-sidecars [root files]
  (let [root-path (.toPath (.getCanonicalFile (io/file root)))]
    (reduce (fn [sidecars {:keys [file ns]}]
              (let [path (io/file (str/replace file #"\.cljc?$" ".types.edn"))]
                (if (and ns (.isFile path))
                  (let [relative (str (.relativize root-path (.toPath (.getCanonicalFile path))))]
                    (update sidecars relative (fnil conj #{}) ns))
                  sidecars)))
            (sorted-map) files)))

(defn- bundle-pin? [pin]
  (and (map? pin) (every? #{:sha256 :clojure} (keys pin))
       (string? (:sha256 pin)) (re-matches #"[0-9a-f]{64}" (:sha256 pin))
       (or (not (contains? pin :clojure)) (string? (:clojure pin)))))

(defn- checked-bundle [wire cfg path]
  (let [bundle (when (exports/bundle? wire) (exports/verify-bundle wire))
        pin (get-in cfg [:extern-pins path])
        clojure-target (or (:clojure pin) (:clojure cfg))]
    (when (and pin (not= (:sha256 pin) (:sha256 bundle)))
      (throw (ex-info "extern bundle does not match its configured SHA-256 pin"
                      {:code "TSP711-01" :reason :extern-pin-mismatch})))
    (when (and bundle clojure-target (not= clojure-target (:clojure bundle)))
      (throw (ex-info (str "extern bundle targets Clojure " (:clojure bundle)
                           ", expected " clojure-target)
                      {:code "TSP711-01" :reason :extern-clojure-mismatch})))
    bundle))

(defn load-contracts
  "Reads namespace sidecars, explicit files and :extern-resources without loading namespaces or
  evaluating forms. Resource names must be relative slash-separated names, without dot
  segments, URL syntax or escapes; exactly one local classloader resource must exist.
  Returns {:vars :specs :diagnostics}; malformed entries are not installed.
  Resources retain :extern/path as classpath:<name> for existing presentation callers,
  and :extern/resource as the original name. File provenance is unchanged."
  [root cfg & [files]]
  (let [diags (atom [])
        error! (fn [path message & [pos]]
                 (swap! diags conj (diagnostic path "TSP9003" message pos)))
        paths (:externs cfg [])
        resources (:extern-resources cfg [])
        policy (:externs-core cfg :error)
        files-valid? (and (vector? paths) (every? string? paths))
        resources-valid? (and (vector? resources) (every? valid-resource? resources))
        valid? (and files-valid? resources-valid?)
        sidecars (namespace-sidecars root files)
        inputs (when valid?
                 (let [automatic (set (map #(.getCanonicalFile (project-file root %)) (keys sidecars)))]
                   (vec (concat (map (fn [[path owners]] [:sidecar path owners]) sidecars)
                                (for [path paths
                                      :when (not (contains? automatic (.getCanonicalFile (project-file root path))))]
                                  [:file path])
                                (map #(vector :resource %) resources)))))
        available (into #{} (map (fn [[kind name]] (if (= :resource kind) (str "classpath:" name) name))) inputs)
        pins (:extern-pins cfg {})
        pins-valid? (and (map? pins)
                         (every? (fn [[path pin]] (and (contains? available path) (bundle-pin? pin))) pins))
        result
        (if (and valid? pins-valid? (#{:error :override} policy))
          (reduce
           (fn [acc [kind name owners]]
             (let [resource? (= :resource kind)
                   owner (first owners)
                   path (if resource? (str "classpath:" name) name)
                   f (if resource? path (project-file root path))]
               (try
                 (when (next owners)
                   (throw (ex-info (str "sidecar has several namespace owners " (pr-str (sort owners))) {})))
                 (let [[wire locations] (case kind
                                             :sidecar (read-sidecar f)
                                             :resource [(read-resource name)]
                                             [(read-map f)])
                       bundle (checked-bundle wire cfg path)
                       entries (if bundle (:declarations bundle) wire)
                       before (count @diags)
                       imported (reduce
                    (fn [acc [k form]]
                      (let [{key-pos :key value-pos :value} (get locations k)]
                        (try
                          (when-not (or (qualified-symbol? k) (keyword? k))
                            (throw (ex-info "extern key must be a qualified symbol or keyword" {})))
                          (when (and owner
                                     (if (symbol? k) (not= (str owner) (namespace k)) (not (qualified-keyword? k))))
                            (throw (ex-info (str "sidecar expects a Var in " owner " or a qualified keyword") {})))
                          (let [ctx {:aliases {} :imports {} :brands (true? (:brands cfg))
                                     :validated-specs (:validated-specs cfg)
                                     :key-conflict (fn [code _ message]
                                                     (throw (ex-info message {:code code :pos value-pos})))
                                     :operator-error (fn [code _ message]
                                                       (throw (ex-info message {:code code :pos value-pos})))
                                     :fail (fn [bad]
                                             (throw (ex-info (str "not a type: " (pr-str bad)) {:pos value-pos})))}
                                ty (if (and (symbol? k) (seq? form) (every? vector? form))
                                     (t/parse-sig ctx form)
                                     (t/parse-type ctx form))
                                _ (when (symbol? k)
                                    (let [callable (if (= :all (:t ty)) (:body ty) ty)]
                                      (when-not (and (= :fn (:t callable)) (seq (:arities callable)))
                                        (throw (ex-info "extern var must have a callable signature" {:pos value-pos})))))
                                ty (cond-> ty (and (symbol? k) (= :fn (:t ty))) (dissoc :ret))
                                bucket (if (symbol? k) :vars :specs)
                                old (get-in acc [bucket k])
                                builtin? (and (symbol? k) (or (= "clojure.core" (namespace k)) (contains? core/table k)))]
                            (cond
                              (and builtin? (not= :override policy))
                              (do (error! f (str "extern " k " requires :externs-core :override") key-pos) acc)
                              (and old (not (t/alpha-equivalent? ty (:type old))))
                              (do (error! f (str "conflicting extern " k "; first declared in " (:extern/path old)) key-pos) acc)
                              ;; An identical external declaration cannot erase local ownership checks.
                              (or (::sidecar-owner old) (get-in old [:extern/bundle :pinned])) acc
                              :else (assoc-in acc [bucket k]
                                              (cond-> {:type ty :source :extern :extern/path path
                                                       :file (str f) :pos (or key-pos position) :complete? true}
                                                bundle (assoc :extern/bundle (cond-> (select-keys bundle [:namespace :platform :clojure :sha256])
                                                                               (get pins path) (assoc :pinned true))
                                                              :extern/origin (get-in bundle [:origins k]))
                                                owner (assoc ::sidecar-owner owner)
                                                resource? (assoc :extern/resource name)))))
                          (catch Exception e
                            (swap! diags conj (diagnostic f (get (ex-data e) :code (if bundle "TSP710-03" "TSP9003"))
                                                           (str "invalid extern " (pr-str k) ": " (.getMessage e))
                                                           (or (:pos (ex-data e)) key-pos)))
                          acc))))
                    acc (sort-by (comp pr-str key) entries))]
                   (when (and bundle (= before (count @diags)))
                     (when-let [[name missing] (exports/unbound-reference bundle imported)]
                       (swap! diags conj
                              (diagnostic f "TSP710-03" (str "extern bundle declaration " name " refers to " missing
                                                           ", which is missing from the bundle")))))
                   (if (and bundle (< before (count @diags))) acc imported))
                 (catch Exception e
                   (let [{:keys [code reason]} (ex-data e)]
                     (swap! diags conj
                            (cond-> (diagnostic f (or code "TSP9003") (str "cannot read extern: " (.getMessage e)))
                              reason (assoc :reasons #{reason}))))
                   acc))))
           {:vars {} :specs {}} inputs)
          (do (if (and valid? (not pins-valid?))
                (swap! diags conj (assoc (diagnostic (io/file root "typespec.edn") "TSP711-01"
                                                     ":extern-pins requires a configured extern path and a SHA-256 pin for each entry")
                                         :reasons #{:invalid-extern-pin}))
                (error! (io/file root "typespec.edn")
                        (cond
                          (not files-valid?) ":externs must be a vector of path strings"
                          (not resources-valid?) ":extern-resources must be a vector of relative resource names without dot segments or URL syntax"
                          :else "invalid :externs-core policy; use :error or :override")))
              {:vars {} :specs {}}))]
    (assoc result :diagnostics @diags)))

(defn normalize-contracts
  "Normalize operator references using both source and external spec declarations."
  [source-env contracts]
  (if (::normalized contracts)
    contracts
    (let [diags (atom (vec (:diagnostics contracts)))
          normalize (fn [env entries]
                      (into {}
                            (for [[k entry] (sort-by (comp pr-str key) entries)]
                              [k (update entry :type
                                         #(operators/normalize env %
                                            (fn [code _ message]
                                              (swap! diags conj (diagnostic (:file entry) code
                                                                             (str "invalid extern " k ": " message)
                                                                             (:pos entry))))))])))
          scope (fn [specs] (assoc source-env :specs (merge (:schema-specs contracts) specs (:specs source-env))))
          specs (normalize (scope (:specs contracts)) (:specs contracts))
          vars (normalize (scope specs) (:vars contracts))]
      (add-schema-contracts (scope specs) (assoc contracts :specs specs :vars vars :diagnostics @diags ::normalized true)
                            (:schema-specs contracts)))))

(defn- factory-signature? [arity ty]
  (let [ty (if (= :all (:t ty)) (:body ty) ty)
        arities (:arities ty)]
    (and (seq arities)
         (every? #(and (= arity (count (:params %))) (not (:rest %)) (not (:kwargs %))) arities))))

(defn- external-implementation-plans [env source external source-arities]
  (when (and source-arities (or (= :hints (:source source)) (:return-only? source)))
    (when-let [runtime (seq (source-arities source))]
      (let [declared (:type external)
            declared (if (= :all (:t declared)) (:body declared) declared)]
        (mapv #(if (:keyword-regex? %)
                 (t/keyword-regex-plan env runtime % :total)
                 (t/dispatch-plan runtime %))
              (:arities declared))))))

(defn- external-hint-conflict [env plans]
  (first (for [[body declared] (mapcat identity plans)
               [hint type] (conj (mapv vector (:params body) (:params declared)) [(:ret body) (:ret declared)])
               :when (not= t/unknown hint)
               :let [allowed (if (:platform hint) (t/remove-nil env type) type)]
               :when (= :mismatch (:status (t/contract-sub-result env allowed hint)))]
           [hint type])))

(defn- exact-refinement-type [env type]
  (let [budget (volatile! 512)]
    (letfn [(resolve-type [type seen]
              (when (and (not (neg? (vswap! budget dec)))
                         (not (::t/unchecked-contract (meta type))))
                (let [child #(resolve-type % seen)
                      children (fn [types] (let [resolved (mapv child types)]
                                            (when (every? some? resolved) resolved)))
                      fields (fn [types] (let [resolved (update-vals types child)]
                                          (when (every? some? (vals resolved)) resolved)))]
                  (case (:t type)
                    :ref (let [name (:name type)]
                           (when-not (seen name)
                             (resolve-type (get-in env [:specs name :type]) (conj seen name))))
                    :union (when-let [types (children (:types type))]
                             (apply t/union types))
                    :map (when-not (or (:map-index type) (:record type))
                           (when-let [req (fields (:req type))]
                             (when-let [opt (fields (:opt type))]
                               (assoc type :req req :opt opt))))
                    :map-of (let [key (child (:k type)) value (child (:v type))]
                              (when (and key value) (assoc type :k key :v value)))
                    :coll (when (#{:vector :set} (:kind type))
                            (if-let [items (:items type)]
                              (when-let [items (children items)]
                                (assoc type :items items :of (apply t/union items)))
                              (when-let [element (child (:of type))]
                                (assoc type :of element))))
                    (:prim :lit :class :nil :any :some :never) type
                    nil))))]
      (resolve-type type #{}))))

(defn- spec-refinement [source-env spec-env original external]
  (let [before (exact-refinement-type source-env original)
        after (exact-refinement-type spec-env external)]
    (if (and before after)
      {:type after :status (:status (t/contract-sub-result source-env after before))}
      {:status :inconclusive})))

(defn- fill-spec-arguments [env source external]
  (when (:return-only? source)
    (let [result (get-in source [:type :arities 0 :ret])
          type (:type external)
          generic? (= :all (:t type))
          arities (:arities (if generic? (:body type) type))]
      (when (and result (seq arities)
                 (every? #(or (= t/unknown (:ret %)) (equivalent-declaration? env :specs result (:ret %))) arities))
        (let [arities (mapv #(assoc % :ret result) arities)]
          (-> source
              (merge (select-keys external [:extern/path :extern/resource :extern/bundle :extern/origin :complete?]))
              (assoc :return-only? false :argument-contract (select-keys external [:file :pos])
                     :type (if generic? (assoc-in type [:body :arities] arities) (assoc type :arities arities)))))))))

(defn merge-contracts
  "Merges externs with source declarations. Source contracts win conflicts.
  An unannotated source function keeps its body and receives the extern signature."
  [source-env externs & [source-arities]]
  (let [drop-invalid #(into {} (remove (comp operators/invalid? :type val)) %)
        externs (-> (normalize-contracts source-env externs)
                    (update :specs drop-invalid)
                    (update :vars drop-invalid))
        spec-env (update source-env :specs #(merge (:specs externs) %))
        diags (atom (vec (:diagnostics externs)))
        merged (reduce
                (fn [env bucket]
                  (reduce-kv
                   (fn [env k ext]
                     (let [old (get-in env [bucket k])
                           owner (::sidecar-owner ext)
                           source-contract? (and old (or (= bucket :specs)
                                                         (not (#{:hints :record} (:source old)))
                                                         (and (not owner) (:tagged? old))))
                           factory-arity (:factory-arity old)
                           plans (when (= :vars bucket) (external-implementation-plans spec-env old ext source-arities))
                           [hint type] (external-hint-conflict env plans)
                           combined (when (= :vars bucket) (fill-spec-arguments spec-env old ext))]
                       (cond
                         (and owner (= :vars bucket)
                              (not (contains? (get-in env [:ns-defs owner]) (symbol (name k)))))
                         (do (swap! diags conj (diagnostic (:file ext) "TSP9003"
                                                         (str "sidecar Var " k " has no declaration in checked source")
                                                         (:pos ext)))
                             env)
                         (and (some? factory-arity) (not (factory-signature? factory-arity (:type ext))))
                         (do (swap! diags conj (source-conflict ext old "TSP2790"
                                                              (str "extern " k " must have the generated factory arity " factory-arity)))
                             env)
                         (some nil? plans)
                         (do (swap! diags conj (source-conflict ext old "TSP2790"
                                                              (str "implementation of " k " does not accept every arity in "
                                                                   (t/show (:type ext)))))
                             env)
                         hint
                         (do (swap! diags conj (source-conflict ext old "TSP2790"
                                                              (str (if owner "sidecar " "extern ") k " declares " (t/show type)
                                                                   " where the source hint requires " (t/show hint))))
                             env)
                         (and old (= :specs bucket) (seq (:schema-origins ext)))
                         (if (equivalent-declaration? spec-env :specs (:type old) (:type ext))
                           (update-in env [bucket k] keep-schema-origins ext)
                           (do (swap! diags conj (schema-conflict ext old k)) env))
                         (and owner (= :specs bucket) (contains? old :spec-form)
                              (not (equivalent-declaration? spec-env :specs (:type old) (:type ext))))
                         (let [{:keys [type status]} (spec-refinement source-env spec-env (:type old) (:type ext))]
                           (if (= :proved status)
                             (assoc-in env [bucket k]
                                       (assoc old :type type ::t/runtime-type (:type old)
                                                  :extern/path (:extern/path ext)))
                             (do (swap! diags conj (source-conflict ext old "TSP2791"
                                                                  (str "sidecar " k (if (= :mismatch status)
                                                                                      " is outside the source Spec in "
                                                                                      " cannot be verified against the source Spec in ")
                                                                       (:file old))))
                                 env)))
                         combined (assoc-in env [bucket k] combined)
                         source-contract?
                         (do (when (not (equivalent-declaration? spec-env bucket (:type old) (:type ext)))
                               (swap! diags conj (source-conflict ext old "TSP2790"
                                                                (str "extern " k " conflicts with source contract in " (:file old)))))
                             env)
                         :else
                         (assoc-in env [bucket k]
                                   (if old
                                     (cond-> (merge old (select-keys ext [:type :source :extern/path :extern/resource
                                                                          :extern/bundle :extern/origin :complete?]))
                                       (seq plans) (assoc :extern-implementation? true
                                                         :argument-contract (select-keys ext [:file :pos]))
                                       owner (assoc :sidecar? true :argument-contract (select-keys ext [:file :pos])))
                                     ext)))))
                   env (get externs bucket {})))
                source-env [:specs :vars])]
    (letfn [(missing [ty seen]
              (mapcat (fn [node]
                        (when (and (map? node) (= :ref (:t node)) (not (contains? seen (:name node))))
                          (if-let [target (get-in merged [:specs (:name node) :type])]
                            (missing target (conj seen (:name node)))
                            [(:name node)])))
                      (tree-seq coll? seq ty)))]
      (let [validated
            (reduce (fn [env bucket]
                      (reduce-kv
                       (fn [env k ext]
                         (let [refs (set (missing (:type ext) #{}))]
                           (if (seq refs)
                             (do (swap! diags conj (diagnostic (:file ext) "TSP9003"
                                                              (str "extern " k " refers to undefined types: "
                                                                   (pr-str (sort refs))) (:pos ext)))
                                 (if (= :extern (get-in env [bucket k :source]))
                                   (assoc-in env [bucket k :complete?] false) env))
                             env)))
                       env (get externs bucket {})))
                    merged [:specs :vars])]
        [(cond-> (assoc validated :key-nss (set (keep namespace (keys (:specs validated)))))
           (seq (:schema-specs externs)) (assoc :schema-types? true)) @diags]))))
