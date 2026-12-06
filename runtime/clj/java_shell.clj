;; clojure.java.shell as Clojure 1.12 has it, over snabb's ProcessBuilder
;; (clj/process.clj): :in goes to the child by a pump, :out and :err are
;; collected by pumps while it runs, as Clojure's futures collect them.
(ns clojure.java.shell
  (:require [clojure.java.io :as io]))

(def ^:dynamic *sh-dir* nil)
(def ^:dynamic *sh-env* nil)

(defmacro with-sh-dir
  "Sets the directory for use with sh, see sh for details."
  [dir & forms]
  `(binding [*sh-dir* ~dir] ~@forms))

(defmacro with-sh-env
  "Sets the environment for use with sh, see sh for details."
  [env & forms]
  `(binding [*sh-env* ~env] ~@forms))

(defn- parse-args [args]
  (let [default-encoding "UTF-8"
        default-opts {:out-enc default-encoding :in-enc default-encoding :dir *sh-dir* :env *sh-env*}
        [cmd opts] (split-with string? args)]
    [cmd (merge default-opts (apply hash-map opts))]))

(defn- env-map [env]
  (if (map? env)
    (into {} (map (fn [[k v]] [(if (keyword? k) (name k) (str k)) (str v)])) env)
    (into {} (map #(vec (.split (str %) "=" 2))) env)))

(defn- input-bytes [in enc]
  (cond (string? in) (.getBytes ^String in (str enc))
        (bytes? in) in
        :else (with-open [s (io/input-stream in)] (.readAllBytes s))))

(defn sh
  "Passes the given strings to Runtime.exec() to launch a sub-process.

  Options are

  :in      may be given followed by any legal input source for
           clojure.java.io/copy, e.g. InputStream, Reader, File, byte[],
           or String, to be fed to the sub-process's stdin.
  :in-enc  option may be given followed by a String, used as a character
           encoding name (for example \"UTF-8\" or \"ISO-8859-1\") to
           convert the input string specified by the :in option to the
           sub-process's stdin.  Defaults to UTF-8.
           If the :in option provides a byte array, then the bytes are passed
           unencoded, and this option is ignored.
  :out-enc option may be given followed by :bytes or a String. If a
           String is given, it will be used as a character encoding
           name (for example \"UTF-8\" or \"ISO-8859-1\") to convert
           the sub-process's stdout to a String which is returned.
           If :bytes is given, the sub-process's stdout will be stored
           in a byte array and returned.  Defaults to UTF-8.
  :env     override the process env with a map (or the underlying Java
           String[] if you are a masochist).
  :dir     override the process dir with a String or java.io.File.

  You can bind :env or :dir for multiple operations using with-sh-env
  and with-sh-dir.

  sh returns a map of
    :exit => sub-process's exit code
    :out  => sub-process's stdout (as byte[] or String)
    :err  => sub-process's stderr (String via platform default encoding)"
  {:added "1.2"}
  [& args]
  (let [[cmd opts] (parse-args args)
        {:keys [in in-enc out-enc dir env]} opts
        pb (ProcessBuilder. (vec cmd))]
    (when dir (.directory pb (io/file dir)))
    (when env (doto (.environment pb) (.clear) (.putAll (env-map env))))
    (let [proc (.start pb)
          stdin (snabb.process/take-fd! (.getOutputStream proc))]
      (if in
        (snabb.impl/pump-feed* stdin (input-bytes in in-enc))
        (snabb.impl/fd-close* stdin))
      (let [o (snabb.impl/pump-capture* (snabb.process/take-fd! (.getInputStream proc)))
            e (snabb.impl/pump-capture* (snabb.process/take-fd! (.getErrorStream proc)))
            code (.waitFor proc)
            ob (snabb.impl/pump-take* o)
            eb (snabb.impl/pump-take* e)]
        {:exit code
         :out (if (= out-enc :bytes) ob (String. ^bytes ob (str out-enc)))
         :err (String. ^bytes eb "UTF-8")}))))
