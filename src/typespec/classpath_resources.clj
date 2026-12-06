(ns typespec.classpath-resources
  "Read an explicitly named resource from a unique local classpath entry."
  (:require [clojure.java.io :as io])
  (:import [java.net URI URL]
           [java.util.jar JarEntry JarFile]))

(defn relative-name? [resource]
  (and (string? resource)
       (boolean (re-matches #"[A-Za-z0-9_.-]+(?:/[A-Za-z0-9_.-]+)*" resource))
       (not-any? #{"." ".."} (.split ^String resource "/"))))

(defn- local-file [address kind]
  (let [uri (URI. address)]
    (when-not (and (= "file" (.getScheme uri))
                   (nil? (.getAuthority uri)) (nil? (.getQuery uri))
                   (nil? (.getFragment uri)))
      (throw (ex-info (str kind " resource must be a local file or local JAR") {})))
    (io/file uri)))

(defn read-local [resource kind read-stream]
  ;; Enumerate all matches and never invoke a URL handler to open the resource.
  (let [urls (vec (enumeration-seq (.getResources (clojure.lang.RT/baseLoader) resource)))]
    (when-not (= 1 (count urls))
      (throw (ex-info (if (empty? urls) (str kind " resource not found on classpath")
                         (str "duplicate " kind " resource: " (count urls) " classpath entries")) {})))
    (let [^URL url (first urls)
          address (.toExternalForm url)]
      (case (.getProtocol url)
        "file" (with-open [stream (io/input-stream (local-file address kind))]
                 (read-stream stream))
        "jar" (let [separator (.indexOf address "!/")]
                (when (neg? separator) (throw (ex-info "invalid local JAR resource URL" {})))
                (let [jar (local-file (subs address 4 separator) kind)
                      entry (.getPath (URI. (str "file:/" (subs address (+ separator 2)))))]
                  (when-not (= (str "/" resource) entry)
                    (throw (ex-info "JAR resource entry does not match requested name" {})))
                  (with-open [jf (JarFile. jar)]
                    (let [entries (filter #(= resource (.getName ^JarEntry %))
                                          (enumeration-seq (.entries jf)))]
                      (when-not (= 1 (count entries))
                        (throw (ex-info (str "missing or duplicate entry in " kind " JAR") {})))
                      (with-open [stream (.getInputStream jf (first entries))]
                        (read-stream stream))))))
        (throw (ex-info (str kind " resource must be a local file or local JAR") {}))))))
