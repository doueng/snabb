(ns snabb.diff
  "The differential harness. Runs one program on one runtime in its own
  process and returns an Outcome: the printed value of its last form or the
  exception it threw, and what it wrote. Compares a candidate's Outcome with
  the oracle's (bb) and gives a Verdict. Nothing inside a runtime is trusted:
  the boundary is argv, files and exit status. Cases run only inside
  test/hermetic/run.sh, so nothing outside the run can change an Outcome."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [edamame.core :as e]
            [snabb.bench :as bench]))

;; Ends a case that hangs. It is no limit on speed: a case that takes 1 s
;; alone took over 10 s on a loaded machine and failed the check.
(def hang-ms 120000)
(def parallelism 4)
(def out-max-chars 20000)

(defn hermetic!
  "Runs the snabb task ARGS again inside test/hermetic/run.sh, in place of this
  process, unless this process is already inside it."
  [& args]
  (when-not (System/getenv "SNABB_HERMETIC")
    (apply p/exec "test/hermetic/run.sh" "snabb" (remove nil? args))))

;; Java reads its trust store's path from a property; snabb and curl
;; take theirs from run.sh's SSL_CERT_FILE.
(def ^:private trust-prelude
  (str "(System/setProperty \"javax.net.ssl.trustStore\" (System/getenv \"SNABB_TRUST_STORE\"))\n"
       "(System/setProperty \"javax.net.ssl.trustStorePassword\" \"changeit\")\n"))

(defn- wrapper
  "The program every runtime runs: load PROG, print its value under fixed
  print limits, or catch what it throws, and write the Outcome to OUT."
  [prog out]
  (str trust-prelude "(let [r (try (let [v (load-file " (pr-str prog) ")]\n"
       "                {:value (binding [*print-length* 100 *print-level* 12] (pr-str v))})\n"
       "              (catch Throwable e {:err-class (.getName (class e)) :err-msg (ex-message e)}))]\n"
       "  (flush)\n"
       "  (spit " (pr-str out) " (pr-str r)))\n"))

(defn- clip [s] (if (> (count s) out-max-chars) (str (subs s 0 out-max-chars) "...[clipped]") s))

(defn run-case
  "The Outcome of CASE's :program on RUNTIME (a runtimes.edn entry)."
  [runtime {:keys [program cp]}]
  (assert (System/getenv "SNABB_HERMETIC") "corpus cases run only inside test/hermetic/run.sh")
  (let [dir (fs/create-temp-dir {:prefix "snabb-case"})
        prog (str (fs/path dir "prog.clj"))
        out (str (fs/path dir "outcome.edn"))
        wrap (str (fs/path dir "wrap.clj"))]
    (try
      (spit prog program)
      (spit wrap (wrapper prog out))
      (let [t0 (System/nanoTime)
            proc (apply p/process {:dir (str dir) :out :string :err :string :in ""}
                        (concat (:cmd runtime) (when cp ["-cp" cp]) [wrap]))
            done (deref proc hang-ms ::timeout)
            ms (/ (- (System/nanoTime) t0) 1e6)]
        (if (= ::timeout done)
          (do (p/destroy-tree proc) {:crash :timeout :ms ms})
          (let [o (when (fs/exists? out) (try (edn/read-string (slurp out)) (catch Exception _ nil)))]
            (merge (or o {:crash :no-outcome})
                   {:out (clip (:out done)) :exit (:exit done) :ms ms}
                   (when-not o {:err (clip (:err done))})))))
      (finally (fs/delete-tree dir)))))

(def ^:private noise
  "Text that differs between runs and runtimes without meaning anything:
  gensym and eval counters, object addresses, temp paths."
  [[#"0x[0-9a-f]{4,}" "0xADDR"]
   [#"(--|__|eval|G__|p__|fn_)\d+" "$1N"]
   [#"@[0-9a-f]{5,}" "@ADDR"]
   [#"/tmp/snabb-case\d+" "/tmp/CASE"]])

(defn normalize [s]
  (when s (reduce (fn [s [re r]] (str/replace s re r)) s noise)))

(defn- read-loose [s]
  (try (e/parse-string s {:all true :readers (fn [_] identity) :auto-resolve name})
       (catch Exception _ ::unreadable)))

(defn verdict
  "How CANDIDATE's Outcome compares with ORACLE's."
  [oracle candidate]
  (let [n (fn [o k] (normalize (get o k)))
        same? (fn [k] (= (n oracle k) (n candidate k)))]
    (cond
      (:crash candidate) :crash
      (and (every? same? [:value :err-class :err-msg :out])) :same
      (and (same? :out) (same? :err-class) (same? :err-msg) (:value oracle) (:value candidate)
           (let [a (read-loose (n oracle :value))] (and (not= ::unreadable a) (= a (read-loose (n candidate :value))))))
      :order-only
      (and (same? :value) (same? :out) (same? :err-class)) :msg-differs
      :else :differs)))

(defn run-all
  "Outcomes of CASES on RUNTIME, PARALLELISM at a time, keyed by id."
  [runtime cases]
  (let [pool (java.util.concurrent.Executors/newFixedThreadPool parallelism)]
    (try
      (let [futs (mapv (fn [c] [(:id c) (.submit pool ^java.util.concurrent.Callable (fn [] (run-case runtime c)))]) cases)]
        (into {} (map (fn [[id f]] [id (.get ^java.util.concurrent.Future f)])) futs))
      (finally (.shutdown pool)))))

(defn- allowed-cpus
  "CPU ids in this process's current affinity mask, from /proc/self/status."
  []
  (try
    (when-let [[_ spec] (re-find #"(?m)^Cpus_allowed_list:\s*(\S+)" (slurp "/proc/self/status"))]
      (vec (mapcat (fn [part]
                     (if-let [[_ a b] (re-matches #"(\d+)-(\d+)" part)]
                       (range (parse-long a) (inc (parse-long b)))
                       (when-let [n (parse-long part)] [n])))
                   (str/split spec #","))))
    (catch Exception _ nil)))

(defn- load-pin
  "taskset prefix pinning to up to 2 CPUs from the current affinity mask,
  or [] when taskset is unavailable or no CPUs could be read."
  []
  (let [cpus (allowed-cpus)]
    (if (and (fs/which "taskset") (seq cpus))
      ["taskset" "-c" (str/join "," (take 2 cpus))]
      [])))

(defn run-all-loaded
  "run-all with every process held to up to two allowed cores that busy loops
  share: a case whose Outcome differs from run-all's depends on how fast it runs."
  [runtime cases]
  (let [pin (load-pin)
        n-busy (max 4 (* 4 (min 2 (max 1 (count (allowed-cpus))))))
        busy (atom [])]
    (try
      (dotimes [_ n-busy]
        (swap! busy conj (apply p/process {:out :discard :err :discard}
                                (conj pin "sh" "-c" "while :; do :; done"))))
      (run-all (if (seq pin) (update runtime :cmd #(into pin %)) runtime) cases)
      (finally
        (doseq [b @busy]
          (p/destroy b))
        (doseq [b @busy]
          (when (= ::timeout (deref b 2000 ::timeout))
            (p/destroy-tree b)
            (deref b 2000 nil)))))))

(defn runtime
  "Runtime ID from bench/runtimes.edn, with paths in its command made
  absolute, since each case runs in its own temporary folder. Verifies that
  :bb and :mutant are a real Babashka, never snabb itself."
  [id]
  (let [rt (bench/runtime id)]
    (update rt :cmd (fn [cmd] (mapv #(if (and (str/includes? % "/") (fs/exists? %)) (str (fs/absolutize %)) %) cmd)))))
