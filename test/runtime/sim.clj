;; snabb-sim (zig build -Dsim=true): under snabb.sim a program's time and
;; randomness come from the seed alone, and what the simulation cannot
;; answer (a socket, a child process, a thread) throws instead of reaching
;; the machine.
;;
;; Property: for random seeds and programs of clock moves, waits, wall-clock
;; jumps, draws, hashes and forbidden calls,
;;   - after every step each clock a program can read equals a model's;
;;   - a forbidden call throws its :sim/... error;
;;   - the same seed and program give the same trace, and another seed
;;     another one;
;;   - a forked stream's draws depend on the seed and its name, whatever else
;;     the program does between them.
;;
;;   build/snabb-sim test/runtime/sim.clj [SEED]
;;
;; A FAIL line has the seed and the shrunk program. With --reach, prints how
;; many of 1000 runs' programs would miss each kind of step.
(require '[babashka.http-client :as http]
         '[babashka.process :as p]
         '[clojure.string :as str]
         '[clojure.test.check :as tc]
         '[clojure.test.check.generators :as gen]
         '[clojure.test.check.properties :as prop]
         '[snabb.pty :as pty]
         '[snabb.sim :as sim])

(def syscall ":sim/unmocked-syscall")
(def thread ":sim/thread-forbidden")

;; Were one let through, each fails or ends at once: nothing listens on
;; port 1, and no such socket path exists.
(def traps
  {:connect [syscall #(java.net.Socket. "127.0.0.1" 1)]
   :listen [syscall #(java.net.ServerSocket. 0)]
   :http [syscall #(http/get "http://127.0.0.1:1/")]
   :unix-connect [syscall #(java.nio.channels.SocketChannel/open (java.net.UnixDomainSocketAddress/of "/nonexistent/s"))]
   :unix-listen [syscall #(.bind (java.nio.channels.ServerSocketChannel/open java.net.StandardProtocolFamily/UNIX)
                                 (java.net.UnixDomainSocketAddress/of "/nonexistent/s"))]
   ;; No pipes: a watched one never reports its end while time stands still.
   :process [syscall #(p/process {:in :inherit :out :inherit :err :inherit} "true")]
   :pty [syscall #(pty/close (pty/spawn ["true"]))]
   :thread [thread #(.start (Thread. (fn [])))]})

(def trap-kinds (vec (sort (keys traps))))
(def domains ["net" "disk" "é"])

;; 2025-12-16T00:00:00Z, where virke.sim's wall clock starts.
(def epoch-ms 1765843200000)

(defn secure-bytes [n]
  (let [b (byte-array n)]
    (.nextBytes (java.security.SecureRandom.) b)
    (vec b)))

(defn run-program
  "Runs OPS under SEED: what each step gave, and the steps where a clock,
  a range or a trap was wrong."
  [seed ops]
  (sim/with-sim seed
    (fn []
      (let [rngs (into {} (map (fn [d] [d (sim/fork-rng d)])) domains)]
        (loop [ops ops mono 0 skew 0 trace [] bad []]
          (if-let [[[op a b c :as cmd] & more] (seq ops)]
            (let [out (case op
                        :advance (sim/advance! a)
                        :wait (deref (promise) a :timeout)
                        :jump (do (sim/inject-fault! {:kind :wall-jump :delta-ms a}) nil)
                        :rand (rand)
                        :uuid (str (random-uuid))
                        :secure (secure-bytes a)
                        :u64 (sim/next-u64 (rngs a))
                        :range (sim/rand-range (rngs a) b (+ b c))
                        :hash (do (sim/update-hash! a) (sim/state-hash!))
                        :trap (try ((second (traps a))) :let-through
                                   (catch Throwable e (str (ex-message e)))))
                  mono (if (#{:advance :wait} op) (+ mono a) mono)
                  skew (if (= op :jump) (+ skew a) skew)
                  wall (+ epoch-ms mono skew)
                  clocks [(sim/now-ms) (System/currentTimeMillis) (.toEpochMilli (java.time.Instant/now))]
                  ok (and (= [wall wall wall] clocks)
                          (= (* mono 1000000) (sim/monotonic-ns))
                          (case op
                            :rand (and (<= 0.0 out) (< out 1.0))
                            :range (and (<= b out) (< out (+ b c)))
                            :wait (= :timeout out)
                            :trap (str/starts-with? out (first (traps a)))
                            true))]
              (recur more mono skew (conj trace [cmd out]) (if ok bad (conj bad [cmd out clocks wall]))))
            {:trace trace :bad bad}))))))

(def gen-ms
  (gen/frequency [[3 (gen/elements [0 1 999 1000 1001 59999 60000 86400000])] [1 (gen/choose 0 1000000000)]]))

(def gen-domain (gen/elements domains))

(def op-gens
  {:advance (gen/let [ms gen-ms] [:advance ms])
   :wait (gen/let [ms gen-ms] [:wait ms])
   :jump (gen/let [ms gen-ms back gen/boolean] [:jump (if back (- ms) ms)])
   :rand (gen/return [:rand])
   :uuid (gen/return [:uuid])
   :secure (gen/let [n (gen/elements [0 1 7 8 9 32])] [:secure n])
   :u64 (gen/let [d gen-domain] [:u64 d])
   :range (gen/let [d gen-domain
                    lo (gen/elements [0 1 1000])
                    n (gen/frequency [[1 (gen/elements [1 2])] [1 (gen/choose 1 1000000)]])]
            [:range d lo n])
   :hash (gen/let [s gen/string] [:hash s])
   :trap (gen/let [k (gen/elements trap-kinds)] [:trap k])})

(def gen-program
  (gen/let [active (gen/not-empty (gen/set (gen/elements (vec (sort (keys op-gens))))))
            weights (gen/vector (gen/choose 1 10) (count active))
            n (gen/frequency [[1 (gen/choose 0 3)] [3 (gen/choose 4 40)] [1 (gen/choose 41 200)]])]
    (gen/vector (gen/frequency (mapv (fn [w k] [w (op-gens k)]) weights (sort active))) n)))

(defn labels [ops] (into #{} (map (fn [[op a]] (if (= op :trap) [:trap a] op))) ops))
(def all-labels (into (disj (set (keys op-gens)) :trap) (map #(vector :trap %)) trap-kinds))

(defn draws-of
  "The steps of a trace that draw from stream D."
  [d trace]
  (filterv (fn [[[op a]]] (and (#{:u64 :range} op) (= a d))) trace))

(defn problems [seed ops]
  (let [{:keys [trace bad]} (run-program seed ops)
        again (:trace (run-program seed ops))
        ;; 64 bits or more drawn: another seed gives the same ones by
        ;; chance once in 2^64.
        wide (filterv (fn [[op a]] (or (#{:u64 :uuid} op) (and (= op :secure) (>= a 8)))) ops)]
    (cond-> []
      (seq bad) (conj [:wrong-step (first bad)])
      (not= trace again) (conj [:not-replayed (first (remove (fn [[x y]] (= x y)) (map vector trace again)))])
      (and (seq wide) (= (:trace (run-program seed wide)) (:trace (run-program (bit-xor seed 1) wide))))
      (conj [:seed-ignored])
      :always (into (for [d domains
                          :let [mine (draws-of d trace)
                                alone (:trace (run-program seed (mapv first mine)))]
                          :when (not= mine alone)]
                      [:stream-not-isolated d]))
      (sim/active?) (conj [:still-active]))))

(def trials 100)

(let [[a] *command-line-args*]
  (when-not (sim/enabled?)
    (println "FAIL snabb.sim: this snabb was built without -Dsim=true")
    (System/exit 1))
  (if (= a "--reach")
    (let [runs (vec (for [seed (range 1000)]
                      (into #{} (mapcat #(labels (gen/generate gen-program 50 (+ (* 1000 seed) %)))) (range trials))))]
      (prn (into {} (for [l all-labels] [l (count (remove #(contains? % l) runs))]))))
    (let [seed (if a (parse-long a) 811)
          reached (atom #{})
          r (tc/quick-check trials
                            (prop/for-all [s gen/large-integer
                                           ops gen-program]
                              (swap! reached into (labels ops))
                              (empty? (problems s ops)))
                            :seed seed :max-size 50)
          unreached (when (:pass? r) (vec (remove @reached all-labels)))
          [s ops] (get-in r [:shrunk :smallest])]
      (cond
        (not (:pass? r)) (println "FAIL snabb.sim is deterministic and traps what it cannot simulate"
                                  (pr-str {:seed seed :sim-seed s :ops ops :problems (problems s ops)}))
        (seq unreached) (println "FAIL snabb.sim: steps never drawn" (pr-str {:seed seed :unreached unreached}))
        :else (println "ok   snabb.sim is deterministic and traps what it cannot simulate"
                       (pr-str {:seed seed :trials (:num-tests r)})))
      (System/exit (if (and (:pass? r) (empty? unreached)) 0 1)))))
