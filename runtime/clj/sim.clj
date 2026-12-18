(ns snabb.sim
  "Native deterministic simulation interface backed by virke.sim inside snabb-sim
  (zig build -Dsim=true). When active, System/currentTimeMillis, java.time.Instant/now,
  Thread/sleep, rand, random-uuid, and SecureRandom all read from the bound SimKernel,
  while unmocked network sockets and OS threads throw immediately.")

(defonce ^:private scheduler-state
  (atom {:seq 0 :queue [] :faults {} :reach {}}))

(defn enabled?
  "True when this snabb binary was built with -Dsim=true."
  []
  (snabb.impl/sim-enabled?*))

(defn active?
  "True when a SimKernel is currently bound."
  []
  (snabb.impl/sim-active?*))

(defn init!
  "Initialize and bind a fresh SimKernel for SEED (and optional OPTS map)."
  ([seed] (init! seed nil))
  ([seed opts]
   (snabb.impl/sim-init!* (long seed))
   (reset! scheduler-state {:seq 0 :queue [] :faults (or (:faults opts) {}) :reach {}})
   true))

(defn stop!
  "Unbind and destroy the active SimKernel."
  []
  (reset! scheduler-state {:seq 0 :queue [] :faults {} :reach {}})
  (snabb.impl/sim-stop!*))

(defn now-ms
  "Current virtual epoch time in milliseconds."
  []
  (snabb.impl/sim-now-ms*))

(defn monotonic-ns
  "Current virtual monotonic time in nanoseconds."
  []
  (snabb.impl/sim-monotonic-ns*))

(defn advance!
  "Advance virtual time by MS milliseconds without sleeping."
  [ms]
  (snabb.impl/sim-advance!* (long ms)))

(defn fork-rng
  "Fork an isolated domain-separated SplitMix64 PRNG stream from the active SimKernel."
  [domain]
  (snabb.impl/sim-fork-rng* (name domain)))

(defn next-u64
  "Draw the next 64-bit integer from forked RNG handle."
  [rng]
  (snabb.impl/sim-rng-u64* rng))

(defn rand-range
  "Draw a uniform integer in [lo, hi-excl) from forked RNG handle."
  [rng lo hi-excl]
  (snabb.impl/sim-rng-range* rng (long lo) (long hi-excl)))

(defn inject-fault!
  "Apply a fault specification map (e.g. {:kind :wall-jump :delta-ms -60000} or
  fault rate overrides merged into the active fault table)."
  [spec]
  (when (= :wall-jump (:kind spec))
    (snabb.impl/sim-wall-jump!* (long (or (:delta-ms spec) 0))))
  (swap! scheduler-state update :faults merge spec)
  spec)

(defn faults []
  (:faults @scheduler-state))

(defn update-hash!
  "Fold canonical string representation of X into the SimKernel's rolling xxHash64."
  [x]
  (snabb.impl/sim-hash-update!* (if (string? x) x (pr-str x))))

(defn state-hash!
  "Return the current rolling xxHash64 state digest."
  []
  (snabb.impl/sim-state-hash*))

(defn reach!
  "Record a mandatory 'sometimes' reach hit for TAG."
  [tag]
  (swap! scheduler-state update-in [:reach tag] (fnil inc 0))
  tag)

(defn reach-counts []
  (:reach @scheduler-state))

(defn schedule!
  "Schedule callback F to run after DELAY-MS virtual milliseconds.
  Ties break strictly by monotonic sequence id."
  [delay-ms f]
  (let [due (+ (now-ms) (long delay-ms))
        {:keys [seq]} (swap! scheduler-state
                             (fn [s]
                               (let [id (inc (:seq s))
                                     ev {:due due :seq id :f f}]
                                 (-> s
                                     (assoc :seq id)
                                     (update :queue conj ev)))))]
    seq))

(defn- pop-earliest! []
  (let [chosen (atom nil)]
    (swap! scheduler-state
           (fn [{:keys [queue] :as s}]
             (if (empty? queue)
               (do (reset! chosen nil) s)
               (let [best (reduce (fn [a b]
                                    (if (or (< (:due a) (:due b))
                                            (and (= (:due a) (:due b))
                                                 (< (:seq a) (:seq b))))
                                      a b))
                                  queue)]
                 (reset! chosen best)
                 (assoc s :queue (into [] (remove #(= (:seq %) (:seq best))) queue))))))
    @chosen))

(defn step-until!
  "Pop and run scheduled events in strict (due, seq) order, jumping virtual time
  directly to each deadline (zero sleeps), until (PRED) is truthy, MAX-STEPS
  events have executed, or the queue is empty. Returns steps executed."
  [pred max-steps]
  (loop [steps 0]
    (if (or (>= steps max-steps) (and pred (pred)))
      steps
      (if-let [{:keys [due f]} (pop-earliest!)]
        (let [cur (now-ms)]
          (when (> due cur) (advance! (- due cur)))
          (f)
          (recur (inc steps)))
        steps))))

(defn with-sim
  "Run zero-arg thunk F with a freshly initialized SimKernel for SEED, ensuring stop! on exit."
  ([seed f] (with-sim seed nil f))
  ([seed opts f]
   (init! seed opts)
   (try
     (f)
     (finally
       (stop!)))))
