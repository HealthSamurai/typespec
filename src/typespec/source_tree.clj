(ns typespec.source-tree
  "Walk source paths through links without revisiting an ancestor directory."
  (:import [java.nio.file FileSystemLoopException FileVisitOption FileVisitResult Files Path SimpleFileVisitor]
           [java.nio.file.attribute BasicFileAttributes]
           [java.util EnumSet]))

(def ^:private follow-links (EnumSet/of FileVisitOption/FOLLOW_LINKS))

(defn reduce-paths
  "Calls f for each readable entry and optionally reports failed visits."
  ([root f initial] (reduce-paths root f initial nil))
  ([^Path root f initial on-failure]
   (let [result (volatile! initial)
         failed (fn [path error]
                  (when (and on-failure (not (instance? FileSystemLoopException error)))
                    (on-failure path error))
                  FileVisitResult/CONTINUE)]
     (Files/walkFileTree
      root follow-links Integer/MAX_VALUE
      (proxy [SimpleFileVisitor] []
        (preVisitDirectory [path _]
          (vswap! result f path true)
          FileVisitResult/CONTINUE)
        (visitFile [path ^BasicFileAttributes attrs]
          (cond
            (.isRegularFile attrs) (vswap! result f path false)
            ;; With FOLLOW_LINKS, Java supplies the link's own attributes
            ;; when it cannot read the target's attributes.
            (and on-failure (.isSymbolicLink attrs))
            (on-failure path (ex-info "could not follow source link" {::unresolved-link true})))
          FileVisitResult/CONTINUE)
        (visitFileFailed [path error] (failed path error))
        (postVisitDirectory [path error]
          (if error (failed path error) FileVisitResult/CONTINUE))))
     @result)))
