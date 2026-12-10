;; `snabb tasks` lists a bb.edn's tasks in the order written, as bb does:
;; more than eight, so hash order would differ, with a private one and one
;; starting with - left out.
;;   build/snabb test/runtime/tasks_order.clj build/snabb
(require '[babashka.fs :as fs] '[babashka.process :as p] '[clojure.string :as str])

(let [snabb (str (fs/absolutize (or (first *command-line-args*) "build/snabb")))
      d (fs/create-temp-dir {:prefix "snabb-tasks."})
      names '[zeta alpha mid -hidden beta omega gamma delta epsilon kappa secret lambda]]
  (try
    (spit (str (fs/path d "bb.edn"))
          (str "{:paths [] :tasks {"
               (str/join "\n " (for [n names]
                                   (str n " {:doc \"" n " doc\"" (when (= n 'secret) " :private true") " :task (println 1)}")))
               "}}"))
    (let [out (:out (p/sh {:dir (str d)} snabb "tasks"))
          listed (keep #(second (re-find #"^(\S+)\s+\S+ doc$" %)) (str/split-lines out))
          want (map str (remove '#{-hidden secret} names))]
      (if (= want listed)
        (println "tasks_order: ok" (count listed) "tasks in file order")
        (do (println "tasks_order: FAIL" (pr-str listed)) (System/exit 1))))
    (finally (fs/delete-tree d))))
