(ns typespec.externs
  "Inert EDN contracts. :externs is a vector of paths relative to the project root.
  :extern-resources names explicit classpath EDN resources (local files or JARs only).
  Each file is a map: qualified var symbols -> signatures, keywords -> types.
  Built-in replacements require :externs-core :override; default is :error."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.parse :as parse]
            [typespec.types :as t]
            [typespec.type-operators :as operators]
            [typespec.core-types :as core]))

(def position {:row 1 :col 1 :end-row 1 :end-col 1})

(defn diagnostic [path code message & [pos]]
  {:code code :severity :error :file (str path) :pos (or pos position) :message message})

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
        result
        (if (and valid? (#{:error :override} policy))
          (reduce
           (fn [acc [kind name owners]]
             (let [resource? (= :resource kind)
                   owner (first owners)
                   path (if resource? (str "classpath:" name) name)
                   f (if resource? path (project-file root path))]
               (try
                 (when (next owners)
                   (throw (ex-info (str "sidecar has several namespace owners " (pr-str (sort owners))) {})))
                 (let [[entries locations] (case kind
                                             :sidecar (read-sidecar f)
                                             :resource [(read-resource name)]
                                             [(read-map f)])]
                   (reduce
                    (fn [acc [k form]]
                      (let [{key-pos :key value-pos :value} (get locations k)]
                        (try
                          (when-not (or (qualified-symbol? k) (keyword? k))
                            (throw (ex-info "extern key must be a qualified symbol or keyword" {})))
                          (when (and owner
                                     (if (symbol? k) (not= (str owner) (namespace k)) (not (qualified-keyword? k))))
                            (throw (ex-info (str "sidecar expects a Var in " owner " or a qualified keyword") {})))
                          (let [ctx {:aliases {} :imports {} :brands (and (true? (:brands cfg)) (symbol? k))
                                     :operator-error (fn [code _ message]
                                                       (throw (ex-info message {:code code :pos value-pos})))
                                     :fail (fn [bad]
                                             (throw (ex-info (str "not a type: " (pr-str bad)) {:pos value-pos})))}
                                ty (if (and (symbol? k) (seq? form) (every? vector? form))
                                     (t/parse-sig ctx form)
                                     (t/parse-type ctx form))
                                _ (when (and (symbol? k) (not (#{:fn :all} (:t ty))))
                                    (throw (ex-info "extern var must have a callable signature" {:pos value-pos})))
                                bucket (if (symbol? k) :vars :specs)
                                old (get-in acc [bucket k])
                                builtin? (and (symbol? k) (or (= "clojure.core" (namespace k)) (contains? core/table k)))]
                            (cond
                              (and builtin? (not= :override policy))
                              (do (error! f (str "extern " k " requires :externs-core :override") key-pos) acc)
                              (and old (not (t/alpha-equivalent? ty (:type old))))
                              (do (error! f (str "conflicting extern " k "; first declared in " (:extern/path old)) key-pos) acc)
                              ;; An identical external declaration cannot erase local ownership checks.
                              (::sidecar-owner old) acc
                              :else (assoc-in acc [bucket k]
                                              (cond-> {:type ty :source :extern :extern/path path
                                                       :file (str f) :pos (or key-pos position) :complete? true}
                                                owner (assoc ::sidecar-owner owner)
                                                resource? (assoc :extern/resource name)))))
                          (catch Exception e
                            (swap! diags conj (diagnostic f (get (ex-data e) :code "TSP9003")
                                                           (str "invalid extern " (pr-str k) ": " (.getMessage e))
                                                           (or (:pos (ex-data e)) key-pos)))
                          acc))))
                    acc (sort-by (comp pr-str key) entries)))
                 (catch Exception e (error! f (str "cannot read extern: " (.getMessage e))) acc))))
           {:vars {} :specs {}} (let [automatic (set (map #(.getCanonicalFile (project-file root %)) (keys sidecars)))]
                                (concat (map (fn [[path owners]] [:sidecar path owners]) sidecars)
                                        (for [path paths
                                              :when (not (contains? automatic (.getCanonicalFile (project-file root path))))]
                                          [:file path])
                                        (map #(vector :resource %) resources))))
          (do (error! (io/file root "typespec.edn")
                      (cond
                        (not files-valid?) ":externs must be a vector of path strings"
                        (not resources-valid?) ":extern-resources must be a vector of relative resource names without dot segments or URL syntax"
                        :else "invalid :externs-core policy; use :error or :override"))
              {:vars {} :specs {}}))]
    (assoc result :diagnostics @diags)))

(defn normalize-contracts
  "Normalize operator references using both source and external spec declarations."
  [source-specs contracts]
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
          scope (fn [specs] {:specs (merge specs source-specs)})
          specs (normalize (scope (:specs contracts)) (:specs contracts))
          vars (normalize (scope specs) (:vars contracts))]
      (assoc contracts :specs specs :vars vars :diagnostics @diags ::normalized true))))

(defn- factory-signature? [arity ty]
  (let [ty (if (= :all (:t ty)) (:body ty) ty)
        arities (:arities ty)]
    (and (seq arities)
         (every? #(and (= arity (count (:params %))) (not (:rest %)) (not (:kwargs %))) arities))))

(defn- sidecar-plans [source external source-arities]
  (when (and source-arities (or (= :hints (:source source)) (:return-only? source)))
    (when-let [runtime (seq (source-arities source))]
      (let [declared (:type external)
            declared (if (= :all (:t declared)) (:body declared) declared)]
        (mapv #(t/dispatch-plan runtime %) (:arities declared))))))

(defn- sidecar-hint-conflict [env plans]
  (first (for [[body declared] (mapcat identity plans)
               [hint type] (conj (mapv vector (:params body) (:params declared)) [(:ret body) (:ret declared)])
               :when (not= t/unknown hint)
               :let [allowed (if (:platform hint) (t/remove-nil env type) type)]
               :when (= :mismatch (:status (t/contract-sub-result env allowed hint)))]
           [hint type])))

(defn- exact-scalar-spec? [env type seen]
  (and (not (::t/unchecked-contract (meta type)))
       (case (:t type)
         :ref (let [name (:name type)]
                (and (< (count seen) 64) (not (seen name))
                     (exact-scalar-spec? env (get-in env [:specs name :type]) (conj seen name))))
         :union (every? #(exact-scalar-spec? env % seen) (:types type))
         (:prim :lit :class :nil :any :some :never) true
         false)))

(defn- spec-refinement [source-env spec-env original external]
  (if (and (exact-scalar-spec? source-env original #{}) (exact-scalar-spec? spec-env external #{}))
    (let [type (t/resolve-t spec-env external)]
      {:type type :status (:status (t/contract-sub-result source-env type original))})
    {:status :inconclusive}))

(defn- fill-spec-arguments [source external]
  (when (:return-only? source)
    (let [result (get-in source [:type :arities 0 :ret])
          type (:type external)
          generic? (= :all (:t type))
          arities (:arities (if generic? (:body type) type))]
      (when (and result (seq arities)
                 (every? #(or (= t/unknown (:ret %)) (t/alpha-equivalent? result (:ret %))) arities))
        (let [arities (mapv #(assoc % :ret result) arities)]
          (-> source
              (merge (select-keys external [:extern/path :extern/resource :complete?]))
              (assoc :return-only? false
                     :type (if generic? (assoc-in type [:body :arities] arities) (assoc type :arities arities)))))))))

(defn merge-contracts
  "Merges externs with source declarations. Source contracts win conflicts.
  An unannotated source function keeps its body and receives the extern signature."
  [source-env externs & [source-arities]]
  (let [drop-invalid #(into {} (remove (comp operators/invalid? :type val)) %)
        externs (-> (normalize-contracts (:specs source-env) externs)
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
                           plans (when (and owner (= :vars bucket)) (sidecar-plans old ext source-arities))
                           [hint type] (sidecar-hint-conflict env plans)
                           combined (when (= :vars bucket) (fill-spec-arguments old ext))]
                       (cond
                         (and owner (= :vars bucket)
                              (not (contains? (get-in env [:ns-defs owner]) (symbol (name k)))))
                         (do (swap! diags conj (diagnostic (:file ext) "TSP9003"
                                                         (str "sidecar Var " k " has no declaration in checked source")
                                                         (:pos ext)))
                             env)
                         (and (some? factory-arity) (not (factory-signature? factory-arity (:type ext))))
                         (do (swap! diags conj (diagnostic (:file ext) "TSP2790"
                                                         (str "extern " k " must have the generated factory arity "
                                                              factory-arity) (:pos ext)))
                             env)
                         (some nil? plans)
                         (do (swap! diags conj (diagnostic (:file ext) "TSP2790"
                                                         (str "implementation of " k " does not accept every arity in "
                                                              (t/show (:type ext))) (:pos ext)))
                             env)
                         hint
                         (do (swap! diags conj (diagnostic (:file ext) "TSP2790"
                                                         (str "sidecar " k " declares " (t/show type)
                                                              " where the source hint requires " (t/show hint))
                                                         (:pos ext)))
                             env)
                         (and owner (= :specs bucket) (contains? old :spec-form)
                              (not (t/alpha-equivalent? (:type old) (:type ext))))
                         (let [{:keys [type status]} (spec-refinement source-env spec-env (:type old) (:type ext))]
                           (if (= :proved status)
                             (assoc-in env [bucket k]
                                       (assoc old :type type ::t/runtime-type (:type old)
                                                  :extern/path (:extern/path ext)))
                             (do (swap! diags conj (diagnostic (:file ext) "TSP2791"
                                                             (str "sidecar " k (if (= :mismatch status)
                                                                                 " is outside the source Spec in "
                                                                                 " cannot be verified against the source Spec in ")
                                                                  (:file old))
                                                             (:pos ext)))
                                 env)))
                         combined (assoc-in env [bucket k] combined)
                         source-contract?
                         (do (when (not (t/alpha-equivalent? (:type old) (:type ext)))
                               (swap! diags conj (diagnostic (:file ext) "TSP2790"
                                                            (str "extern " k " conflicts with source contract in " (:file old))
                                                            (:pos ext))))
                             env)
                         :else
                         (assoc-in env [bucket k]
                                   (if old
                                     (cond-> (merge old (select-keys ext [:type :source :extern/path :extern/resource :complete?]))
                                       owner (assoc :sidecar? true))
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
        [(assoc validated :key-nss (set (keep namespace (keys (:specs validated))))) @diags]))))
