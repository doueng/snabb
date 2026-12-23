(ns snabb.soak
  "snabb soak [N]: looks for what check.sh must not depend on, N rounds of
  it. Each round runs the property tests whose seed check.sh fixes at a new
  seed, and the effects cases on build/snabb under load. A new seed can find a
  bug that is not the change under test, which in a gate looks like a
  flaky failure; here it is the point. Needs what
  check.sh builds: build/snabb, build/snabb-gc-stress and build/facts-daemon."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [snabb.compat :as compat]
            [snabb.diff :as diff]))

(def ^:private required-bins
  ["build/snabb" "build/snabb-gc-stress" "build/facts-daemon"])

(def daemon (str (fs/absolutize "build/facts-daemon")))

(defn- check-prereqs! []
  (let [missing (vec (remove fs/exists? required-bins))]
    (when (seq missing)
      (binding [*out* *err*]
        (println "soak: missing required binaries:" (str/join ", " missing))
        (println "  build them with: zig build -p build --release && zig build facts-daemon -p build && zig build -Dgc-stress -p build --release"))
      (System/exit 1)))
  ;; Fail fast if SNABB_ORACLE is missing or resolves to snabb (needed by snabb pbt).
  (diff/runtime :bb))

(defn- commands [seed]
  [["build/snabb" "test/runtime/facts_gc.clj" "build/snabb" daemon (str seed)]
   ["build/snabb" "test/runtime/gc_roots_props.clj" "build/snabb-gc-stress" daemon (str seed)]
   ["build/snabb" "test/runtime/vm_jit_gc_props.clj" "build/snabb" (str seed)]
   ["snabb" "pbt" "snabb" "20" (str seed)]])

(defn- loaded-failures
  "The effects cases CS that differ from GOLDEN on build/snabb under load."
  [cs golden]
  (:failing (compat/report cs golden (diff/run-all-loaded (diff/runtime :snabb) cs))))

(defn -main [& [n]]
  (diff/hermetic! "soak" n)
  (check-prereqs!)
  (let [n (if n (parse-long n) 20)
        start (System/currentTimeMillis)
        cs (compat/repo-cases :effects)
        golden (edn/read-string (slurp "corpus/golden.edn"))
        failed (vec (for [i (range n)
                          cmd (commands (+ start i))
                          :when (not (zero? (:exit (apply p/shell {:continue true} cmd))))]
                      cmd))
        slow (frequencies (mapcat (fn [_] (loaded-failures cs golden)) (range n)))]
    (doseq [cmd failed] (println "soak FAIL, replay:" cmd))
    (doseq [[id k] slow] (println (str "soak FAIL under load: " (name id) ", " k " of " n " runs")))
    (println "soak:" n "seeds," (count cs) "effects cases under load," (+ (count failed) (count slow)) "failing")
    (when (or (seq failed) (seq slow)) (System/exit 1))))
