(ns typespec.regex
  "Capture counts and conservative match information for JVM regular expressions."
  (:require [clojure.set :as set])
  (:import [java.util.regex Pattern]))

(defn- required-captures [^String pattern groups]
  (when (and (pos? groups) (<= groups 64) (<= (count pattern) 2048))
    (let [size (.length pattern)
          position (volatile! 0)
          captures (volatile! 0)]
      (letfn [(at [i] (when (< i size) (.charAt pattern i)))
              (peek-char [] (at @position))
              (consume! [] (vswap! position inc))
              (escape! []
                (when-let [ch (at (inc @position))]
                  (when (or (not (Character/isLetterOrDigit ^char ch))
                            (#{\w \W \d \D \s \S \b \B \A \z \Z \G \t \n \r \f \a \e} ch))
                    (vswap! position + 2))))
              (character-class! []
                (consume!)
                (when (= \^ (peek-char)) (consume!))
                ;; A leading ] is a literal in a character class.
                (when-not (= \] (peek-char))
                  (loop []
                    (case (peek-char)
                      \] (consume!)
                      \[ nil
                      \\ (when (escape!) (recur))
                      nil nil
                      (do (consume!) (recur))))))
              (quantified! [present]
                (let [quantifier (peek-char)
                      minimum (case quantifier
                                (\? \*) (do (consume!) 0)
                                \+ (do (consume!) 1)
                                \{ (let [start (consume!)
                                         end (.indexOf pattern "}" (int start))]
                                     (when (pos? end)
                                       (when-let [[_ lower] (re-matches #"([0-9]+)(?:,[0-9]*)?"
                                                                        (.substring pattern start end))]
                                         (vreset! position (inc end))
                                         (if (every? #{\0} lower) 0 1))))
                                1)]
                  (when (some? minimum)
                    (when (and (#{\? \* \+ \{} quantifier) (#{\? \+} (peek-char)))
                      (consume!))
                    (if (zero? minimum) #{} present))))
              (group-prefix! []
                (consume!)
                (case (peek-char)
                  (\: \> \=) (do (consume!) false)
                  \! (do (consume!) :negative)
                  \< (do (consume!)
                         (case (peek-char)
                           \= (do (consume!) false)
                           \! (do (consume!) :negative)
                           (let [start @position
                                 end (.indexOf pattern ">" (int start))]
                             (when (and (pos? end)
                                        (re-matches #"[A-Za-z][A-Za-z0-9]*" (.substring pattern start end)))
                               (vreset! position (inc end))
                               (vswap! captures inc)))))
                  ;; COMMENTS mode changes how the source is parsed.
                  (when-let [flags (re-find #"^(?:[idmsuU]+(?:-[idmsuU]+)?|-[idmsuU]+)[:)]"
                                           (.substring pattern @position))]
                    (vswap! position + (count flags))
                    (if (= \) (last flags)) :flags false))))
              (group! [depth]
                (consume!)
                (when (pos? depth)
                  (when-some [captured (if (= \? (peek-char))
                                       (group-prefix!)
                                       (vswap! captures inc))]
                    (if (= :flags captured)
                      #{}
                      (when-let [present (expression! (dec depth))]
                        (when (= \) (peek-char))
                          (consume!)
                          (if (= :negative captured)
                            #{}
                            (cond-> present captured (conj captured)))))))))
              (atom! [depth]
                (case (peek-char)
                  \( (group! depth)
                  \[ (when (character-class!) #{})
                  \\ (when (escape!) #{})
                  (\? \* \+ \{ \} \] nil) nil
                  (do (consume!) #{})))
              (expression! [depth]
                (loop [present #{} common nil]
                  (case (peek-char)
                    (nil \)) (if common (set/intersection common present) present)
                    \| (do (consume!)
                           (recur #{} (if common (set/intersection common present) present)))
                    (when-let [atom (atom! depth)]
                      (when-let [required (quantified! atom)]
                        (recur (into present required) common))))))]
        (let [present (expression! 32)]
          (when (and (= @position size) (= @captures groups)) present))))))

(defn- total-dotall-pattern? [^String pattern flags]
  (when (and (<= (.length pattern) 256) (zero? (bit-and flags (bit-not Pattern/DOTALL))))
    (let [inline? (.startsWith pattern "(?s)")]
      (when (or inline? (= flags Pattern/DOTALL))
        ;; Repeated character classes may consume nothing. The final DOTALL
        ;; wildcard then matches the entire remainder, including line endings.
        (boolean
         (re-matches #"(?:\((?:\?:)?\[(?:[^\\\[\]]|\\[tnrfasSdDwW\\\[\]-])+\]\*\))*(?:\.\*|\((?:\?:)?\.\*\))"
                     (if inline? (.substring pattern 4) pattern)))))))

(defn capture-facts
  ([pattern] (capture-facts pattern 0))
  ([pattern flags]
   (try
     (let [groups (.groupCount (.matcher (Pattern/compile pattern (int flags)) ""))
           present (when (zero? (bit-and flags Pattern/COMMENTS))
                     (required-captures pattern groups))]
       (cond-> {:regex-groups groups}
         (seq present) (assoc :regex-required-groups present)
         (total-dotall-pattern? pattern flags) (assoc :regex-total? true)))
     (catch IllegalArgumentException _ nil)
     (catch StackOverflowError _ nil))))
