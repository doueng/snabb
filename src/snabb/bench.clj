(ns snabb.bench
  "Benchmarks: wall time with hyperfine, peak RSS with bench/bin/peakrss, and
  private memory of an idle process from /proc. Results are EDN maps keyed by
  workload id. Budgets (bench/budgets.edn) are checked against them."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.pprint]
            [clojure.string :as str]
            [snabb.local :as local]))

(def runs-max 50)

(defn read-edn [path] (edn/read-string (slurp path)))

(def ^:private checked-oracles (atom #{}))
(def ^:private resolved-oracle (atom ::unset))

(defn- binary-exists? [bin]
  (and (not (str/blank? bin))
       (or (fs/exists? bin) (some? (fs/which bin)))))

(defn- snabb-binary?
  "True when BIN executes as snabb itself rather than Babashka."
  [bin]
  (let [r (p/shell {:out :discard :err :discard :continue true}
                   bin "-e" "(System/exit (if (or (find-ns 'snabb.impl) (find-ns 'fastbb.impl)) 0 1))")]
    (zero? (:exit r))))

(defn verify-oracle!
  "Verifies that BIN exists and is a real Babashka, never snabb itself.
  Fails loudly otherwise so snabb can never silently judge itself."
  [bin]
  (when-not (@checked-oracles bin)
    (when-not (binary-exists? bin)
      (throw (ex-info (str "oracle binary not found: " bin
                           " (set SNABB_ORACLE to a real Babashka)")
                      {:bin bin})))
    (when (snabb-binary? bin)
      (throw (ex-info (str "the oracle (" bin ") is snabb, not Babashka: "
                           "set SNABB_ORACLE to a real Babashka (or source "
                           (local/path "env.sh") ")")
                      {:bin bin})))
    (swap! checked-oracles conj bin))
  bin)

(defn oracle-bin
  "Resolves the Babashka oracle binary from SNABB_ORACLE, snabb.local's
  config.edn (:oracle), or bb/bb-real on PATH."
  []
  (let [env (System/getenv "SNABB_ORACLE")]
    (cond
      (not (str/blank? env)) env
      (not= ::unset @resolved-oracle) @resolved-oracle
      :else
      (let [cfg (local/config :oracle nil)
            cand (cond
                   (not (str/blank? cfg)) cfg
                   (and (binary-exists? "bb") (not (snabb-binary? "bb"))) "bb"
                   (binary-exists? "bb-real") (str (fs/which "bb-real"))
                   :else "bb")]
        (reset! resolved-oracle cand)
        cand))))

(defn runtimes
  "bench/runtimes.edn, with the oracle's bb, there and in :mutant, replaced
  by the resolved Babashka oracle."
  []
  (let [rs (read-edn "bench/runtimes.edn")
        oracle (oracle-bin)]
    (reduce (fn [rs id] (-> rs (assoc-in [id :cmd 0] oracle) (assoc-in [id :bin] oracle)))
            rs [:bb :mutant])))

(defn runtime
  "Entry ID from (runtimes). For :bb and :mutant, verifies the binary is a
  real Babashka, never snabb itself."
  [id]
  (let [rt (get (runtimes) id)]
    (assert rt (str "unknown runtime " id))
    (when (#{:bb :mutant} id)
      (verify-oracle! (:bin rt)))
    rt))

(defn available?
  [{:keys [bin]}]
  (or (fs/exists? bin) (some? (fs/which bin))))

(defn argv
  "The command that runs WORKLOAD on RUNTIME, or nil when this runtime does
  not run it."
  [runtime-id runtime {:keys [file cp cmd args only]}]
  (cond
    (and only (not= only runtime-id)) nil
    cmd cmd
    args (vec (concat (:cmd runtime) args))
    :else (vec (concat (:cmd runtime) (when cp ["-cp" cp]) [file]))))

(defn- quote-arg [s] (str "'" (str/replace s "'" "'\\''") "'"))

(defn- median [xs]
  (assert (seq xs))
  (let [v (vec (sort xs))] (nth v (quot (count v) 2))))

(defn wall-ms
  "Median wall time of ARGV over RUNS runs after one warmup, in ms."
  [argv dir runs]
  (assert (<= 1 runs runs-max))
  (let [out (str (fs/create-temp-file {:prefix "snabb-hf" :suffix ".json"}))
        cmd (str/join " " (map quote-arg argv))
        r (p/shell {:dir dir :out :string :err :string :continue true}
                   "hyperfine" "-N" "--warmup" "1" "--runs" (str runs)
                   "--export-json" out cmd)]
    (assert (zero? (:exit r)) (str "hyperfine failed: " (:err r)))
    (let [res (-> (slurp out) (json/parse-string true) :results first)
          ;; hyperfine 2 (schema 2) lists each measurement; 1.x had :times.
          times (or (seq (map #(get-in % [:time_wall_clock :value]) (:measurements res))) (:times res))]
      (fs/delete out)
      (assert (= runs (count times)))
      {:median-ms (* 1000.0 (median times)) :min-ms (* 1000.0 (apply min times))})))

(defn peak-rss-mb
  "Median peak RSS of ARGV over three runs, in MB."
  [argv dir]
  (median
   (for [_ (range 3)]
     (let [r (apply p/shell {:dir dir :out :string :err :string :continue true}
                    (str (fs/absolutize "bench/bin/peakrss")) argv)
           m (edn/read-string (last (str/split-lines (:err r))))]
       (assert (zero? (:exit m)) (str "workload failed: " argv " " (:err r)))
       (/ (:maxrss-kb m) 1024.0)))))

(defn- private-kb [pid]
  (let [rollup (String. (java.nio.file.Files/readAllBytes (fs/path (str "/proc/" pid "/smaps_rollup"))))
        field (fn [k] (some-> (re-find (re-pattern (str k ":\\s+(\\d+)")) rollup) second parse-long))]
    {:rss-kb (field "Rss") :private-kb (+ (field "Private_Clean") (field "Private_Dirty"))}))

(defn- drop-cached!
  "Drops file F's pages from the page cache, as dd's nocache does with
  POSIX_FADV_DONTNEED. Private memory counts the file pages a process maps,
  and the kernel maps a whole 64 KB window around each page it faults in when
  the rest of the window is cached: warm, the count follows what the page
  cache happens to hold (a fresh build holds all of it) more than what the
  runtime touches."
  [f]
  (when (fs/regular-file? f)
    (p/shell {:continue true :out :discard :err :discard} "dd" (str "if=" f) "iflag=nocache" "count=0" "status=none")))

(defn idle-memory
  "RSS and private memory of RUNTIME idling in bench/programs/idle.clj, or
  PROGRAM after ARGS, read after MS (600) ms, in MB, started cold
  (drop-cached!). It runs in an empty directory: a bb.edn in the working
  directory, as this repo has, is read at start by bb and snabb alike, which
  is a script's work, not an idle process's."
  [runtime & [{:keys [program args ms] :or {program "bench/programs/idle.clj" ms 600}}]]
  (let [dir (str (fs/create-temp-dir {:prefix "snabb-idle"}))
        exe (fn [c] (if (fs/exists? c) (str (fs/absolutize c)) c))
        _ (some-> (first (:cmd runtime)) exe fs/which str drop-cached!)
        proc (apply p/process {:out :discard :err :discard :dir dir}
                    (concat (map exe (:cmd runtime)) args [(str (fs/absolutize program))]))]
    (Thread/sleep ms)
    (let [m (private-kb (.pid (:proc proc)))]
      (p/destroy-tree proc)
      (fs/delete-tree dir)
      {:rss-mb (/ (:rss-kb m) 1024.0) :private-mb (/ (:private-kb m) 1024.0)})))

(defn- loaded-idle-memory
  "Private memory of a process idling with a program's namespaces loaded: a
  workload {:idle {:args ARGS :require FORM :program FILE}}, where ARGS is
  bb's command line before the program, such as --config, and FORM the
  require the program also does. snabb's comes from its namespace image, so
  a first run with FORM builds that (FBB_NS_IMAGE_SYNC) before the one
  measured."
  [runtime {:keys [args program] req :require}]
  (let [exe (fn [c] (if (fs/exists? c) (str (fs/absolutize c)) c))]
    (apply p/shell {:out :discard :err :discard :continue true :extra-env {"FBB_NS_IMAGE_SYNC" "1"}}
           (concat (map exe (:cmd runtime)) args ["-e" req]))
    (idle-memory runtime {:program program :args args :ms 1500})))

(defn workloads
  "bench/workloads.edn and the local ones (snabb.local)."
  []
  (vec (concat (read-edn "bench/workloads.edn") (local/present (local/read-edn "bench/workloads.edn" [])))))

(defn- budgets
  "bench/budgets.edn with the local budgets merged in, per runtime; a local
  budget whose workload was skipped (snabb.local/present) is left out."
  [workloads]
  (let [ids (conj (set (map :id workloads)) :idle)
        mine (into {} (for [[rt b] (:runtimes (local/read-edn "bench/budgets.edn" {}))] [rt (select-keys b ids)]))]
    (update (read-edn "bench/budgets.edn") :runtimes #(merge-with merge % mine))))

(defn measure
  "Results for RUNTIME-ID over WORKLOADS, keyed by workload id."
  [runtime-id workloads {:keys [runs] :or {runs 10}}]
  (let [rt (runtime runtime-id)]
    (assert (available? rt) (str "runtime not built: " runtime-id))
    (into {:idle (idle-memory rt)}
          (for [w workloads
                :let [a (when-not (:idle w) (argv runtime-id rt w))]
                :when (or a (:idle w))
                :let [dir (or (:dir w) ".")]]
            (do (binding [*out* *err*] (println "bench" (name runtime-id) (name (:id w))))
                [(:id w) (if (:idle w)
                           (loaded-idle-memory rt (:idle w))
                           (merge (wall-ms a dir runs) {:peak-rss-mb (peak-rss-mb a dir)}))])))))

(defn- load-factor
  "How much slower than idle the machine is now: bb's hello and fib against
  the baseline's, the larger ratio, never below 1. Budgets for wall time scale
  by it. hello is mostly start-up, which other work on the efficiency cores
  hardly slows; fib is CPU-bound, so it shows when the performance cores are
  taken."
  [baseline]
  (let [bb (first (:cmd (runtime :bb)))
        ratio (fn [id file] (/ (:median-ms (wall-ms [bb file] "." 10)) (get-in baseline [id :median-ms])))]
    (max 1.0 (ratio :hello "bench/programs/hello.clj") (ratio :fib "bench/programs/fib.clj"))))

(defn check-budgets
  "Problems where RESULTS break BUDGETS, a map of workload id to
  {:max-ms :max-rss-mb}; :idle takes {:max-private-mb}. Wall times scale by
  FACTOR."
  [results budgets factor]
  (vec
   (for [[id b] budgets
         :let [r (get results id)]
         problem [(when-not r (str (name id) ": no result"))
                  (when (and r (:max-ms b) (> (:median-ms r) (* factor (:max-ms b))))
                    (format "%s: %.1f ms over %.1f ms (x%.2f load)" (name id) (:median-ms r) (* factor (:max-ms b)) factor))
                  (when (and r (:max-rss-mb b) (> (:peak-rss-mb r) (:max-rss-mb b)))
                    (format "%s: peak RSS %.1f MB over %.1f MB" (name id) (:peak-rss-mb r) (double (:max-rss-mb b))))
                  (when (and r (:max-private-mb b) (> (:private-mb r) (:max-private-mb b)))
                    (format "%s: private %.1f MB over %.1f MB" (name id) (:private-mb r) (double (:max-private-mb b))))]
         :when problem]
     problem)))

(defn -main [& args]
  (let [[cmd & more] args
        workloads (workloads)]
    (case cmd
      "baseline"
      ;; The local workloads' numbers go to the local baseline.
      (let [res (measure :bb workloads {:runs 15})
            mine (set (map :id (local/read-edn "bench/workloads.edn" [])))
            write (fn [f m]
                    (fs/create-dirs (fs/parent (fs/absolutize f)))
                    (spit f (str ";; bb's numbers on this machine, from snabb bench baseline. Times in ms, memory in MB.\n"
                                 (with-out-str (clojure.pprint/pprint (into (sorted-map) m))))))]
        (write "bench/baseline-bb.edn"
               (assoc (into {} (remove (comp mine key)) res)
                      :measured-at (str (java.time.LocalDate/now))
                      :bb-version (str/trim (:out (p/shell {:out :string} (first (:cmd (runtime :bb))) "--version")))))
        (when (seq mine)
          (write (local/path "bench/baseline-bb.edn") (into {} (filter (comp mine key)) res)))
        (println "wrote bench/baseline-bb.edn"))

      "check"
      ;; Each available runtime against its budgets; a runtime not built yet is skipped.
      ;; A machine shared with other work slows a run now and then, which one
      ;; load factor at the start can miss: a runtime whose budgets fail is
      ;; measured once more, on the workloads that failed, with the load
      ;; measured again, and fails only if they fail again.
      (let [budgets (budgets workloads)
            baseline (merge (read-edn "bench/baseline-bb.edn") (local/read-edn "bench/baseline-bb.edn" {}))
            factor (load-factor baseline)
            check-rt (fn [rt-id b factor]
                       (let [ids (set (keys b))]
                         (check-budgets (measure rt-id (filter #(ids (:id %)) workloads) {:runs 5}) b factor)))
            failed-ids (fn [b ps] (set (filter (fn [id] (some #(str/starts-with? % (str (name id) ":")) ps)) (keys b))))
            problems (vec (for [[rt-id b] (:runtimes budgets)
                                :let [rt (get (runtimes) rt-id)]
                                :when (available? rt)
                                :let [ps (check-rt rt-id b factor)
                                      ps (if (empty? ps)
                                           ps
                                           (let [f2 (load-factor baseline)
                                                 b2 (select-keys b (failed-ids b ps))]
                                             (binding [*out* *err*] (println (format "bench: %s again, load factor %.2f: %s" (name rt-id) f2 (str/join "; " ps))))
                                             (check-rt rt-id b2 f2)))]
                                p ps]
                            (str (name rt-id) " " p)))]
        (println (format "bench: load factor %.2f" factor))
        (doseq [p problems] (println "bench FAIL" p))
        (when (seq problems) (System/exit 1))
        (println "bench: budgets hold"))

      (do (println "usage: snabb bench baseline|check") (System/exit 2)))))
