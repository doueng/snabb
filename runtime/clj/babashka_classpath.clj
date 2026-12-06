;; babashka.classpath as bb has it: the classpath is the -cp entries, and
;; add-classpath appends to it (lib_fs.zig), so a later require finds what
;; it adds.
(ns babashka.classpath
  (:require [clojure.string :as str]))

(defn split-classpath
  "Returns the classpath as a seq of strings, split by the platform
  specific path separator."
  ([^String cp] (vec (.split cp (System/getProperty "path.separator")))))

(defn get-classpath
  "Returns the current classpath as set by --classpath, BABASHKA_CLASSPATH
  and add-classpath, or nil when it is empty."
  []
  (let [cp (snabb.impl/classpath*)]
    (when (seq cp) (str/join (System/getProperty "path.separator") cp))))

(defn add-classpath
  "Adds extra-classpath, a string as for example returned by clojure
  -Spath, to the current classpath."
  [extra-classpath]
  (snabb.impl/add-classpath* extra-classpath)
  nil)
