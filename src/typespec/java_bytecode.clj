(ns typespec.java-bytecode
  "Small JVM method proofs from the bytecode of the class selected for checking."
  (:require [clojure.string :as str])
  (:import [org.objectweb.asm ClassReader ClassVisitor MethodVisitor Opcodes]
           [java.io InputStream]
           [java.lang ClassValue]
           [java.net JarURLConnection URL URLClassLoader]
           [java.nio.file Path]))

(defn- ordinary-loader? [^Class owner]
  (let [loader (.getClassLoader owner)]
    (or (nil? loader)
        (identical? loader (ClassLoader/getSystemClassLoader))
        (identical? loader (ClassLoader/getPlatformClassLoader))
        (= URLClassLoader (class loader)))))

(defn- class-resource [^Class owner name]
  (when (ordinary-loader? owner)
    (let [^URL resource (.getResource owner (str "/" name ".class"))
          ^URL source (some-> owner .getProtectionDomain .getCodeSource .getLocation)]
      (when resource
        (case (.getProtocol resource)
          "jrt" (when (= (str "/" (.getName (.getModule owner)) "/" name ".class") (.getPath resource))
                  resource)
          "file" (when (and source (= "file" (.getProtocol source))
                            (= (.normalize (Path/of (.toURI resource)))
                               (.normalize (.resolve (Path/of (.toURI source)) (str name ".class")))))
                   resource)
          "jar" (when (and source (= "file" (.getProtocol source))
                           (= (.toExternalForm source)
                              (.toExternalForm (.getJarFileURL ^JarURLConnection (.openConnection resource)))))
                  resource)
          nil)))))

(defn- receiver-return-visitor [accept!]
  (let [loaded-receiver? (volatile! false)
        saw-return? (volatile! false)
        rejected? (volatile! false)
        forget! #(vreset! loaded-receiver? false)]
    (proxy [MethodVisitor] [Opcodes/ASM9]
      (visitVarInsn [opcode slot]
        (when (and (zero? slot) (<= Opcodes/ISTORE opcode Opcodes/ASTORE))
          (vreset! rejected? true))
        (vreset! loaded-receiver? (and (= Opcodes/ALOAD opcode) (zero? slot))))
      (visitInsn [opcode]
        (when (= Opcodes/ARETURN opcode)
          (vreset! saw-return? true)
          (when-not @loaded-receiver? (vreset! rejected? true)))
        (forget!))
      (visitLabel [_] (forget!))
      (visitIntInsn [_ _] (forget!))
      (visitTypeInsn [_ _] (forget!))
      (visitFieldInsn [_ _ _ _] (forget!))
      (visitMethodInsn [_ _ _ _ _] (forget!))
      (visitInvokeDynamicInsn [_ _ _ _] (forget!))
      (visitJumpInsn [_ _] (forget!))
      (visitLdcInsn [_] (forget!))
      (visitIincInsn [_ _] (forget!))
      (visitTableSwitchInsn [_ _ _ _] (forget!))
      (visitLookupSwitchInsn [_ _ _] (forget!))
      (visitMultiANewArrayInsn [_ _] (forget!))
      (visitEnd []
        (when (and @saw-return? (not @rejected?)) (accept!))))))

(def ^:private max-class-bytes (* 1024 1024))

(defn- class-reader [^Class owner name]
  (when-let [^URL resource (class-resource owner name)]
    (let [connection (.openConnection resource)]
      (.setUseCaches connection false)
      (with-open [^InputStream input (.getInputStream connection)]
        (let [bytes (.readNBytes input (inc max-class-bytes))]
          (when (<= (alength bytes) max-class-bytes)
            (ClassReader. bytes)))))))

(defn- receiver-returns [^Class owner]
  (let [name (str/replace (.getName owner) "." "/")]
    (when-let [^ClassReader reader (class-reader owner name)]
      (when (= name (.getClassName reader))
        (let [returns-owner (str ")L" name ";")
              methods (volatile! #{})]
          (.accept reader
                   (proxy [ClassVisitor] [Opcodes/ASM9]
                     (visitMethod [access method descriptor _ _]
                       (when (and (zero? (bit-and access Opcodes/ACC_STATIC))
                                  (.endsWith ^String descriptor returns-owner))
                         (receiver-return-visitor #(vswap! methods conj [method descriptor])))))
                   (bit-or ClassReader/SKIP_DEBUG ClassReader/SKIP_FRAMES))
          @methods)))))

(def ^:private ^ClassValue receiver-returning-methods
  (proxy [ClassValue] []
    (computeValue [^Class owner]
      (try (or (receiver-returns owner) #{})
           (catch Exception _ #{})
           (catch LinkageError _ #{})))))

(defn returns-receiver? [^Class owner method descriptor]
  (contains? (.get receiver-returning-methods owner) [method descriptor]))
