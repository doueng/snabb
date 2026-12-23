;; snabb.facts results survive collections (f117): range, entity and q
;; gathered their result maps in a page_allocator list the conservative
;; collector never scans, so a collection mid-scan freed the maps already
;; gathered, and the next read panicked with 'switch on corrupt value'.
;;
;; Property: for random datoms (strings, big and small longs, doubles,
;; keywords, compound EDN) committed to a scratch factd, part sealed and
;; part hot, every read returns exactly the [e a v] multiset written.
;; The reads run in a child snabb with a small collector budget, so
;; collections land mid-scan, and a crash there still stops the daemon:
;;
;;   build/snabb test/runtime/facts_gc.clj build/snabb build/facts-daemon [SEED]
;;
;; The seed is fixed, so one commit gives one answer; `snabb soak` draws new
;; ones.
;;
;; The second property holds what it read. Strings and big longs point into
;; the segment's mapping, which refresh! after a seal or a compaction, and
;; close!, once unmapped at once: the next look at such a value was a
;; SIGSEGV. For random commits, seals (each rolls finished days up,
;; as factd does), forgets, opens, refreshes, closes, reads, drops and forced
;; collections, every value still held equals the one written, after every
;; command; and once all is dropped and closed, the mappings are gone.
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[clojure.test.check :as tc]
         '[clojure.test.check.generators :as gen]
         '[clojure.test.check.properties :as prop])

(defn eav [d] [(:e d) (:a d) (:v d)])

(defn read-back
  "The child: reads the store at dir and prints which reads differ from
  the [e a v] multiset in want-file."
  [dir want-file]
  (let [want (edn/read-string (slurp want-file))
        h (snabb.facts/open dir)
        ;; Two full reads held at once, then sets over both: the shape
        ;; that panicked (f117).
        all (snabb.facts/range h {:limit 100000000})
        again (snabb.facts/range h {:since 0 :limit 100000000})
        ta (set (map :tx all))
        tb (set (map :tx again))
        by-entity (mapcat #(snabb.facts/entity h %) (distinct (map first (keys want))))
        by-q (snabb.facts/q h '{:find [?e ?a ?v] :where [[?e ?a ?v]]})]
    (prn (vec (remove nil?
                      [(when (not= want (frequencies (map eav all))) :range)
                       (when (not= want (frequencies (map eav again))) :range-again)
                       (when (not= ta tb) :tx-sets)
                       (when (not= want (frequencies (map eav by-entity))) :entity)
                       (when (not= (set (keys want)) (set (map eav by-q))) :q)])))))

(defn gen-val [rint]
  (case (rint 7)
    0 (str "s-" (rint 100000))
    1 (+ (bit-shift-left 1 61) (rint 1000000))
    2 (rint 1000)
    3 (+ 0.5 (rint 1000))
    4 (keyword "k" (str "v" (rint 50)))
    5 [(rint 10) (str "x" (rint 10)) {:n (rint 10)}]
    6 {:a (rint 100) :b [(str "y" (rint 10))]}))

(defn gen-batches [rint]
  (let [n-entities (+ 5 (rint 20))
        es (vec (repeatedly n-entities #(+ (bit-shift-left 1 62) (rint 1000000000))))
        t (atom 1000)]
    (vec (for [_ (range (+ 8 (rint 8)))]
           (vec (for [_ (range (+ 100 (rint 200)))]
                  {:e (nth es (rint n-entities))
                   :a (keyword "test" (str "a" (rint 5)))
                   :v (gen-val rint)
                   :t (swap! t inc)}))))))

(defn wait-ready
  "Blocks until factd prints its ready line, ends, or 30 s pass. Its socket
  file exists before it listens, so the file is no sign that a write will be
  answered."
  [daemon]
  (let [rd (io/reader (:out daemon))
        line (deref (future (.readLine rd)) 30000 ::timeout)]
    (when-not (= "factd: ready" line)
      (p/destroy daemon)
      (let [done (deref daemon 2000 nil)]
        (throw (ex-info (if (= ::timeout line)
                          "factd did not print its ready line within 30 s"
                          "factd ended before its ready line")
                        {:line line :exit (:exit done) :err (:err done)}))))))

(def this-file *file*)

(defn with-store
  "Calls (f {:root :dir :sock}) with a scratch store daemon running."
  [factd f]
  (let [root (str (fs/create-temp-dir {:prefix "snabb-facts-gc-"}))
        state-dir (str root "/state")
        run-dir (str root "/run")
        _ (fs/create-dirs state-dir)
        _ (fs/create-dirs run-dir)
        daemon (p/process [factd "serve"]
                          {:extra-env {"VIRKE_FACTS_DIR" state-dir "VIRKE_FACTS_RUNTIME_DIR" run-dir}
                           :err :string})]
    (try
      (wait-ready daemon)
      (f {:root root :dir state-dir :sock (str run-dir "/factd.sock")})
      (catch Throwable e
        (p/destroy daemon)
        (let [err (:err (deref daemon 2000 nil))]
          (when-not (str/blank? err)
            (binding [*out* *err*] (println "factd stderr:" err))))
        (throw e))
      (finally
        (p/destroy daemon)
        @daemon
        (fs/delete-tree root)))))

(defn child
  "What this file run as `snabb FILE ARGS...` with a small collector budget
  prints, read as EDN, or how it died."
  [snabb & args]
  (let [r @(p/process (into [snabb this-file] args)
                      {:extra-env {"FBB_GC_BUDGET_KB" "64"} :out :string :err :string})]
    (if (zero? (:exit r))
      (edn/read-string (:out r))
      [{:exit (:exit r) :err (subs (:err r) 0 (min 2000 (count (:err r))))}])))

(defn drive [snabb factd seed]
  (let [rnd (java.util.Random. seed)
        rint (fn [n] (.nextInt rnd (int n)))
        batches (gen-batches rint)
        n-sealed (rint (count batches))]
    (with-store factd
      (fn [{:keys [root dir sock]}]
        (let [want-file (str root "/want.edn")]
          (doseq [[i b] (map-indexed vector batches)]
            (snabb.facts/emit-sync! sock b)
            (when (= (inc i) n-sealed) (snabb.facts/seal! sock)))
          (spit want-file (pr-str (frequencies (map eav (apply concat batches)))))
          {:seed seed :datoms (reduce + (map count batches)) :sealed-batches n-sealed
           :bad (child snabb "--read" dir want-file)})))))

(defn value-of
  "The value a descriptor stands for, on the heap: what a held one is compared
  with never comes from a mapping."
  [[kind n salt]]
  (case kind
    :str (let [unit (str salt "é☃")]
           (subs (str/join (repeat (inc (quot n (count unit))) unit)) 0 n))
    :long (+ (bit-shift-left 1 61) (* 1000 n) salt)
    :edn {:n n :s (str "x" salt)}))

(def max-handles 8)

(defn pick [xs i] (when (seq xs) (nth xs (mod i (count xs)))))

(defn plan
  "The commands with their indices resolved (entity ids, handles), those that
  have nothing to act on dropped, and the risky states they reach.
  Handles and entities are numbered as they are made. The states come from
  this alone, so a generator is measured without a store."
  [cmds]
  (loop [cmds cmds
         s {:n 0 :live {} :gen 0 :hot false :sealed 0 :handles {} :opened 0 :held {} :reads 0}
         out []
         reach #{}]
    (if-let [[[op a b c] & more] (seq cmds)]
      (let [{:keys [n live gen hot sealed handles opened held reads]} s
            h (pick (vec (sort (keys handles))) (if (int? a) a 0))
            stale (fn [h] (filter #(and (= h (:h %)) (:leaf %)) (vals held)))
            step (fn [s cmd & labels] [s cmd (set (remove nil? labels))])
            [s cmd labels]
            (case op
              :commit (step (assoc s :n (+ n (count a)) :hot true
                                   :live (into live (map-indexed (fn [i d] [(+ n i) d]) a)))
                            [:commit n a])
              :seal (if hot
                      (step (assoc s :gen (inc gen) :hot false :sealed (inc sealed)) [:seal])
                      [s nil nil])
              :forget (if-let [e (pick (vec (sort (keys live))) a)]
                        (step (assoc s :live (dissoc live e) :gen (inc gen) :hot false :sealed (inc sealed))
                              [:forget e])
                        [s nil nil])
              :open (if (< (count handles) max-handles)
                      (step (assoc s :handles (assoc handles opened gen) :opened (inc opened)) [:open opened])
                      [s nil nil])
              :refresh (if h
                         (let [moved (< (handles h) gen)
                               at-risk (when moved (seq (stale h)))]
                           (step (assoc-in s [:handles h] gen) [:refresh h]
                                 (when at-risk :held-over-refresh)
                                 (when (some #(and (pos? (:sealed %)) (< (:sealed %) sealed)) at-risk)
                                   :held-over-compaction)
                                 (when (some :fiber at-risk) :fiber-held-over-unmap)))
                         [s nil nil])
              :close (if h
                       (let [at-risk (seq (stale h))]
                         (step (update s :handles dissoc h) [:close h]
                               (when at-risk :held-over-close)
                               (when (some :fiber at-risk) :fiber-held-over-unmap)))
                       [s nil nil])
              :read (if h
                      (step (assoc s :reads (inc reads)
                                   :held (assoc held reads {:h h :sealed sealed :fiber (= c :fiber)
                                                            :leaf (some #(#{:str :long} (first %)) (vals live))}))
                            [:read h reads b c])
                      [s nil nil])
              :drop (if-let [r (pick (vec (sort (keys held))) a)]
                      (step (assoc s :held (dissoc held r)) [:drop r])
                      [s nil nil])
              :churn (step s [:churn]))]
        (recur more s (cond-> out cmd (conj cmd)) (into reach labels)))
      {:cmds out :reach reach})))

(def reach-labels #{:held-over-refresh :held-over-compaction :held-over-close :fiber-held-over-unmap})

(def gen-desc
  (gen/let [kind (gen/frequency [[4 (gen/return :str)] [2 (gen/return :long)] [1 (gen/return :edn)]])
            ;; Empty, around a word, around a collector line, past a 16 KB page.
            n (gen/frequency [[3 (gen/elements [0 1 7 8 9 127 128 129 16383 16384 16385])] [2 (gen/choose 0 40000)]])
            salt (gen/choose 0 999)]
    [kind n salt]))

(def cmd-gens
  {:commit (gen/let [ds (gen/vector gen-desc 1 12)] [:commit ds])
   :seal (gen/return [:seal])
   :forget (gen/let [i gen/nat] [:forget i])
   :open (gen/return [:open])
   :refresh (gen/let [i gen/nat] [:refresh i])
   :close (gen/let [i gen/nat] [:close i])
   :read (gen/let [i gen/nat
                   how (gen/elements [:range :entity :q :as-of])
                   where (gen/elements [:heap :closure :fiber])]
           [:read i how where])
   :drop (gen/let [i gen/nat] [:drop i])
   :churn (gen/return [:churn])})

(defn gen-weighted [active n]
  (gen/let [weights (gen/vector (gen/choose 1 10) (count active))
            cmds (gen/vector (gen/frequency (mapv (fn [w a] [w (cmd-gens a)]) weights active)) n)]
    cmds))

(def gen-cmds
  "Commands from a set of kinds and weights drawn per case. Three cases in
  four keep the kinds an unmap needs, or most would hold nothing."
  (gen/let [some-kinds (gen/not-empty (gen/set (gen/elements (vec (sort (keys cmd-gens))))))
            whole (gen/frequency [[3 (gen/return true)] [1 (gen/return false)]])
            sealed (gen/return [[:commit [[:str 100 1] [:long 3 1]]] [:seal] [:open]])
            read (cmd-gens :read)
            commit (cmd-gens :commit)
            ;; The last holds a sealed segment's values over its compaction,
            ;; which random commands alone seldom line up.
            start (gen/elements [[] [[:open]] sealed (conj sealed read commit [:seal] [:refresh 0])])
            n (gen/frequency [[1 (gen/choose 0 8)] [3 (gen/choose 9 60)] [2 (gen/choose 61 150)]])
            cmds (gen-weighted (vec (sort (if whole (into some-kinds [:commit :seal :open :refresh :close :read :churn])
                                              some-kinds)))
                               n)]
    (into start cmds)))

(defn churn!
  "Allocates some megabytes and drops them: collections, at the child's budget."
  []
  (dotimes [i 4000] (vec (range i (+ i 40)))))

(defn mappings [dir]
  (count (filter #(str/includes? % dir) (str/split-lines (slurp "/proc/self/maps")))))

(defn read-rows
  "[entity-number value] of every datom h sees, read the HOW way."
  [h how eids]
  (let [no (into {} (map-indexed (fn [i e] [e i]) eids))
        rows (fn [ds] (mapv (fn [d] [(no (:e d)) (:v d)]) (filter #(= :test/a (:a %)) ds)))]
    (case how
      :range (rows (snabb.facts/range h {:since 0 :limit 100000000}))
      :entity (rows (mapcat #(snabb.facts/entity h %) eids))
      :q (mapv (fn [{:keys [e v]}] [(no e) v]) (snabb.facts/q h '{:find [?e ?v] :where [[?e :test/a ?v]]}))
      :as-of (vec (keep-indexed (fn [i e] (when-some [v (snabb.facts/as-of h e :test/a)] [i v])) eids)))))

(defn hold-all
  "Runs the planned commands: the values that changed while held, with the
  command after which they had. Closes and drops everything."
  [dir sock cmds-file]
  (let [cmds (edn/read-string (slurp cmds-file))
        eids (atom []) values (atom []) handles (atom {}) held (atom {}) bad (atom [])
        wrong (fn [rows] (vec (keep (fn [[i v]] (when-not (and i (= v (nth @values i))) i)) rows)))
        check! (fn [at rows] (when-let [w (seq (wrong rows))] (swap! bad conj {:after at :entities (vec (take 5 w))})))
        release! (fn [at {:keys [rows go fiber]}]
                   (if fiber
                     (do (deliver go true) (check! at @fiber))
                     (check! at (rows))))
        run! (fn [[op a b c d :as cmd]]
               (case op
                 :commit (let [es (mapv #(+ (bit-shift-left 1 62) a %) (range (count b)))]
                           (snabb.facts/emit-sync! sock (mapv (fn [e x i] {:e e :a :test/a :v (value-of x) :t (+ 1000 a i)})
                                                              es b (range)))
                           (swap! eids into es)
                           (swap! values into (map value-of) b))
                 :seal (snabb.facts/seal! sock)
                 :forget (snabb.facts/forget! sock (nth @eids a))
                 :open (swap! handles assoc a (snabb.facts/open dir))
                 :refresh (snabb.facts/refresh! (@handles a))
                 :close (do (snabb.facts/close! (@handles a)) (swap! handles dissoc a))
                 :read (let [h (@handles a) es @eids]
                         (swap! held assoc b
                                (case d
                                  :heap (let [rows (read-rows h c es)] {:rows (constantly rows)})
                                  :closure (let [fs (mapv (fn [[i v]] (fn [] [i v])) (read-rows h c es))]
                                             {:rows #(mapv (fn [f] (f)) fs)})
                                  ;; Only the parked fiber's stack points at these.
                                  :fiber (let [ready (promise) go (promise)
                                               fiber (future (let [rows (read-rows h c es)]
                                                               (deliver ready true)
                                                               @go
                                                               rows))]
                                           @ready
                                           {:go go :fiber fiber}))))
                 :drop (do (release! cmd (@held a)) (swap! held dissoc a))
                 :churn (churn!)))]
    (doseq [cmd cmds :while (empty? @bad)]
      (run! cmd)
      (doseq [{:keys [rows]} (vals @held) :when rows] (check! cmd (rows))))
    (doseq [h (vals @handles)] (snabb.facts/close! h))
    (reset! handles {})
    (churn!)
    (doseq [x (vals @held)] (release! :end x))
    @bad))

(def max-still-mapped
  "The collector is conservative: a stale word may keep a mapping or two past
  the last real reference."
  2)

(defn collect-below!
  "Runs a full collection from DEPTH calls down, writing over what earlier
  calls left on the stack. (The collection after an unmap is a full one.)"
  [dir depth]
  (if (pos? depth)
    (let [r (collect-below! dir (dec depth))] (conj r depth))
    (do (snabb.facts/close! (snabb.facts/open dir)) (churn!) [])))

(defn hold-child
  "The child: prints what hold-all found and how many mappings outlived it."
  [dir sock cmds-file]
  ;; On a fiber: the collector never scans a finished one's stack, where a
  ;; stale word would keep all that was held.
  (let [bad @(future (hold-all dir sock cmds-file))]
    (loop [depth 0]
      (when (and (< depth 40) (> (mappings dir) max-still-mapped))
        (collect-below! dir depth)
        (recur (inc depth))))
    (prn {:bad bad :still-mapped (mappings dir)})))

(defn hold-case [snabb factd cmds]
  (with-store factd
    (fn [{:keys [root dir sock]}]
      (let [f (str root "/cmds.edn")]
        (spit f (pr-str (:cmds (plan cmds))))
        (child snabb "--hold" dir sock f)))))

(defn held-ok? [r] (and (map? r) (empty? (:bad r)) (<= (:still-mapped r) max-still-mapped)))

(def hold-regressions
  "Shrunk cases that died of SIGSEGV when refresh! and close! unmapped."
  [[[:commit [[:str 1 0]]] [:open] [:read 0 :range :heap] [:seal] [:refresh 0]]
   [[:commit [[:str 1 0]]] [:open] [:read 0 :range :heap] [:close 0]]])

(defn hold-prop [snabb factd reached]
  (prop/for-all [cmds (gen/no-shrink gen-cmds)]
    (swap! reached into (:reach (plan cmds)))
    (held-ok? (hold-case snabb factd cmds))))

(defn shrink
  "XS without the runs of elements, longest first, that FAILS? does without.
  test.check would redraw the commands behind gen/let as it shrinks: thousands
  of cases, each with a store of its own."
  [fails? xs]
  (loop [xs xs n (quot (count xs) 2)]
    (if (zero? n)
      xs
      (if-let [ys (some (fn [i]
                          (let [ys (into (subvec xs 0 i) (subvec xs (min (count xs) (+ i n))))]
                            (when (fails? ys) ys)))
                        (range 0 (count xs) n))]
        (recur ys (min n (count ys)))
        (recur xs (quot n 2))))))

(def hold-trials 25)

(defn drive-held [snabb factd seed]
  (let [reached (atom #{})
        old (vec (remove #(held-ok? (hold-case snabb factd %)) hold-regressions))
        r (when (empty? old) (tc/quick-check hold-trials (hold-prop snabb factd reached) :seed seed :max-size 60))
        smallest (when (false? (:pass? r))
                   (shrink #(not (held-ok? (hold-case snabb factd %))) (vec (first (:fail r)))))]
    (cond-> {:seed seed :trials (:num-tests r)
             :bad (cond (seq old) old
                        (not (:pass? r)) [{:cmds smallest :result (hold-case snabb factd smallest)}]
                        :else [])
             :unreached (when (:pass? r) (vec (sort (remove @reached reach-labels))))})))

(defn report [title r]
  (let [ok (and (empty? (:bad r)) (empty? (:unreached r)))]
    (println (if ok "ok  " "FAIL") title (pr-str r))
    ok))

(let [[a b c d] *command-line-args*]
  (case a
    "--read" (read-back b c)
    "--hold" (hold-child b c d)
    ;; How many of 1000 runs' cases would miss each label, with no store.
    "--reach" (let [runs (for [seed (range 1000)]
                           (into #{} (mapcat #(:reach (plan %)))
                                 (map #(gen/generate gen-cmds 60 (+ (* 1000 seed) %)) (range hold-trials))))]
                (prn (into {} (for [l reach-labels] [l (count (remove l runs))]))))
    (let [snabb (or a "build/snabb")
          factd (or b "build/facts-daemon")
          seed (if c (parse-long c) 117)
          oks [(report "snabb.facts results survive collections" (drive snabb factd seed))
               (report "snabb.facts values outlive refresh! and close!" (drive-held snabb factd seed))]]
      (System/exit (if (every? true? oks) 0 1)))))
