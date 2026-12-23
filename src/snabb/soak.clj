(ns snabb.soak
  "snabb soak [N]: looks for what check.sh must not depend on, N rounds of
  it. Each round runs the property tests whose seed check.sh fixes at a new
  seed, and the effects cases on build/snabb under load. A new seed can find a
  bug that is not the change under test, which in a gate looks like a
  flaky failure; here it is the point. Needs what
  check.sh builds: build/snabb, build/snabb-gc-stress and build/facts-daemon."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [snabb.compat :as compat]
            [snabb.diff :as diff]))

(def daemon (str (fs/absolutize "build/facts-daemon")))

(defn- commands [seed]
  [["build/snabb" "test/runtime/facts_gc.clj" "build/snabb" daemon (str seed)]
   ["build/snabb" "test/runtime/gc_roots_props.clj" "build/snabb-gc-stress" daemon (str seed)]])

(defn- loaded-failures
  "The effects cases CS that differ from GOLDEN on build/snabb under load."
  [cs golden]
  (:failing (compat/report cs golden (diff/run-all-loaded (diff/runtime :snabb) cs))))

(defn -main [& [n]]
  (diff/hermetic! "soak" n)
  (let [n (if n (parse-long n) 20)
        start (System/currentTimeMillis)
        cs (filterv #(= :effects (:layer %)) (compat/cases))
        golden (compat/golden cs)
        failed (vec (for [i (range n)
                          cmd (commands (+ start i))
                          :when (not (zero? (:exit (apply p/shell {:continue true} cmd))))]
                      cmd))
        slow (frequencies (mapcat (fn [_] (loaded-failures cs golden)) (range n)))]
    (doseq [cmd failed] (println "soak FAIL, replay:" cmd))
    (doseq [[id k] slow] (println (str "soak FAIL under load: " (name id) ", " k " of " n " runs")))
    (println "soak:" n "seeds," (count cs) "effects cases under load," (+ (count failed) (count slow)) "failing")
    (when (or (seq failed) (seq slow)) (System/exit 1))))
