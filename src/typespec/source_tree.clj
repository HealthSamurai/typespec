(ns typespec.source-tree
  "Walk source paths through links without revisiting an ancestor directory."
  (:import [java.nio.file FileVisitOption FileVisitResult Files Path SimpleFileVisitor]
           [java.nio.file.attribute BasicFileAttributes]
           [java.util EnumSet]))

(def ^:private follow-links (EnumSet/of FileVisitOption/FOLLOW_LINKS))

(defn reduce-paths
  "Calls f with the accumulator, path and directory flag for each readable entry."
  [^Path root f initial]
  (let [result (volatile! initial)]
    (Files/walkFileTree
     root follow-links Integer/MAX_VALUE
     (proxy [SimpleFileVisitor] []
       (preVisitDirectory [path _]
         (vswap! result f path true)
         FileVisitResult/CONTINUE)
       (visitFile [path ^BasicFileAttributes attrs]
         (when (.isRegularFile attrs)
           (vswap! result f path false))
         FileVisitResult/CONTINUE)
       ;; File-system loops arrive here as failed visits. Continue with siblings
       ;; just as for missing or unreadable entries during source discovery.
       (visitFileFailed [_ _] FileVisitResult/CONTINUE)
       (postVisitDirectory [_ _] FileVisitResult/CONTINUE)))
    @result))
