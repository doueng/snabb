(ns snabb.verify
  "snabb verify: the Quint checks of model/quint (quint.checks: typecheck, quint
  test, a seeded quint run, then TLC over every state, failing when a
  model's state count drifts from checks.edn). quint.checks is a separate
  harness, not part of this repository: SNABB_QUINT_SRC or config.edn's
  :quint-src (snabb.local) names its source directory. Without either, bb
  verify says so and skips, exit 0; a named directory that is missing fails."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]
            [snabb.local :as local]))

(defn quint-src []
  (or (not-empty (System/getenv "SNABB_QUINT_SRC")) (local/config :quint-src nil)))

(defn -main [& args]
  (if-let [src (quint-src)]
    (do (when-not (fs/directory? src)
          (binding [*out* *err*] (println "snabb verify: no quint harness at" src))
          (System/exit 1))
        (cp/add-classpath src)
        (require 'quint.checks)
        (apply (resolve 'quint.checks/-main) "model/quint" args))
    (println "skip quint models: no quint harness configured (SNABB_QUINT_SRC or :quint-src, see snabb.local)")))
