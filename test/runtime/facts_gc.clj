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
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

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

(defn drive [snabb factd seed]
  (let [rnd (java.util.Random. seed)
        rint (fn [n] (.nextInt rnd (int n)))
        root (str (fs/create-temp-dir {:prefix "snabb-facts-gc-"}))
        state-dir (str root "/state")
        run-dir (str root "/run")
        sock (str run-dir "/factd.sock")
        want-file (str root "/want.edn")
        _ (fs/create-dirs state-dir)
        _ (fs/create-dirs run-dir)
        daemon (p/process [factd "serve"]
                          {:extra-env {"VIRKE_FACTS_DIR" state-dir "VIRKE_FACTS_RUNTIME_DIR" run-dir}
                           :err :string})]
    (try
      (wait-ready daemon)
      (let [batches (gen-batches rint)
            n-sealed (rint (count batches))]
        (doseq [[i b] (map-indexed vector batches)]
          (snabb.facts/emit-sync! sock b)
          (when (= (inc i) n-sealed) (snabb.facts/seal! sock)))
        (spit want-file (pr-str (frequencies (map eav (apply concat batches)))))
        (let [r @(p/process [snabb *file* "--read" state-dir want-file]
                            {:extra-env {"FBB_GC_BUDGET_KB" "64"} :out :string :err :string})
              bad (if (zero? (:exit r))
                    (edn/read-string (:out r))
                    [{:exit (:exit r) :err (subs (:err r) 0 (min 2000 (count (:err r))))}])]
          {:seed seed :datoms (reduce + (map count batches)) :sealed-batches n-sealed :bad bad}))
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

(let [[a b c] *command-line-args*]
  (if (= a "--read")
    (read-back b c)
    (let [r (drive (or a "build/snabb") (or b "build/facts-daemon")
                   (if c (parse-long c) 117))
          ok (empty? (:bad r))]
      (println (if ok "ok  " "FAIL") "snabb.facts results survive collections" (pr-str r))
      (System/exit (if ok 0 1)))))
