;; bb's command line, the parts written in Clojure: a bb.edn (--config, or
;; bb.edn in the working directory) adds its :paths to the classpath, as
;; bb's does, and -m calls a namespace's -main. main.zig parses the flags,
;; sets babashka.file and babashka.config, and calls these only when needed,
;; since a start that runs none stays small (bench :idle).
(ns snabb.cli
  (:require [clojure.edn :as edn]))

(def ^:private config-file (atom nil))

(defn config!
  "Reads the bb.edn at abs, an absolute path (main.zig finds it, and has
  babashka.config name it): its :paths, relative to its directory, join the
  classpath. Returns the config."
  [abs]
  (let [dir (.getParentFile (java.io.File. ^String abs))
        cfg (edn/read-string (slurp abs))]
    (reset! config-file [abs cfg])
    (doseq [p (:paths cfg)]
      (snabb.impl/add-classpath* (str (java.io.File. dir ^String p))))
    cfg))

(defn task!
  "bb's NAME when no file NAME exists: `tasks` lists bb.edn's tasks, `run
  TASK` and `TASK` run one (babashka.tasks, clj/tasks.clj). False when NAME
  is none of these, so main.zig reports the missing file."
  [name args]
  (let [[path cfg] @config-file
        tasks? (boolean (:tasks cfg))]
    (when (or tasks? (#{"tasks" "run"} name))
      (require 'babashka.tasks)
      (let [f (fn [s] @(ns-resolve 'babashka.tasks s))]
        (when path ((f '-config!) path cfg))
        (cond
          (= name "tasks") (do ((f '-list-tasks)) true)
          (= name "run") (do (alter-var-root #'*command-line-args* (constantly (next args)))
                             ((f '-run-task) (first args))
                             true)
          ((f '-task?) name) (do ((f '-run-task) name) true)
          :else false)))))

(defn property!
  "bb's -Dkey=value: sets system property key."
  [k v]
  (System/setProperty k v))

(def ^:private input-form
  (delay (edn/read {:eof nil} (java.io.PushbackReader. *in*))))

(defn input
  "bb's *input*: the first EDN form on stdin, read once, when first used."
  []
  @input-form)

(intern 'user '*input* nil)

(defn main!
  "bb -m: requires ns and applies its -main, or the fn ns/f names, to args."
  [target args]
  (let [s (symbol target)
        ns-sym (symbol (or (namespace s) (name s)))
        f-sym (if (namespace s) (symbol (name s)) '-main)]
    (require ns-sym)
    (let [f (or (ns-resolve ns-sym f-sym)
                (throw (ex-info (str "Unable to resolve symbol: " ns-sym "/" f-sym) {:type :sci/error})))]
      (apply f args))))
