;; Values a native holds while it allocates survive a collection at every
;; allocation. A native that gathered values in page_allocator
;; memory, which the conservative collector never scans, lost them to a
;; collection mid-gather: snabb.facts' result lists and lib_flat's
;; cloneToHeap, which decodes snabb.facts' EDN values onto the heap.
;; runtime/raw.zig now refuses such allocations at compile time; this
;; property is the run-time side of the same promise.
;;
;; Property: for each case, a child snabb built with -Dgc-stress (it
;; collects at every allocation) computes snabb.facts reads, snabb.flat
;; and gzip round trips and core collection operations on generated
;; values. The parent, collecting normally, checks them against what was
;; written (facts: the [e a v] multiset; flat, zip: the input) and
;; against its own answers (collections). Each case draws which of the
;; four areas it exercises and how large its collections are (sizes from
;; a menu at the growth points: ValueList 16, array map 8, vector tail
;; 32). Zip inputs stay at 2 KB or less: gzip allocates about four times
;; per byte, so a 32 KB input took minutes at every allocation, and
;; lib_zip holds bytes, not Values. The child is gc_roots_child.clj.
;;
;;   build/snabb test/runtime/gc_roots_props.clj STRESS_SNABB [FACTD|-] [SEED] [CASES]
;;
;; A FAIL line names the seed and the case; the same SEED replays the run.
;; Without SEED it is fixed, so one commit gives one answer; `snabb soak`
;; draws new ones.
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.edn :as edn]
         '[clojure.string :as str]
         '[clojure.walk])

(def child-file (str (fs/parent *file*) "/gc_roots_child.clj"))
(load-file child-file)


(defn rint [^java.util.Random r n] (.nextInt r (int n)))
(defn pick [r xs] (nth xs (rint r (count xs))))
(defn weighted [r pairs]
  (let [total (reduce + (map first pairs))]
    (loop [x (rint r total) [[w v] & more] pairs]
      (if (< x w) v (recur (- x w) more)))))

;; Collection sizes: each side of the growth points the natives cross.
(def size-menu [0 1 2 7 8 9 15 16 17 31 32 33 64 65])

(defn gen-size [r policy]
  (case policy
    :tiny (rint r 4)
    :menu (pick r size-menu)
    :wide (weighted r [[3 (pick r size-menu)] [1 (+ 66 (rint r 200))]])))

(def kws [:a :b :ns/c :d-e :f? :g/h])

(defn gen-leaf [r]
  (case (int (rint r 10))
    0 nil
    1 (zero? (rint r 2))
    2 (- (rint r 2000) 1000)
    ;; Past the fixnum range: a boxed long, its own heap object.
    3 (+ (bit-shift-left 1 61) (rint r 1000))
    4 (+ 0.5 (rint r 1000))
    5 (str "s" (rint r 100) (when (zero? (rint r 3)) "é☃"))
    6 (pick r kws)
    7 (symbol (str "sym" (rint r 5)))
    8 (keyword "k" (str "v" (rint r 40)))
    9 (str/join (repeat (rint r 40) "x"))))

(declare gen-value*)

(defn gen-value
  "A nested value of at most `budget` nodes in all; `facts?` keeps to what
  snabb.facts stores as EDN. Sizes multiply with depth, and a collection
  at every allocation costs a scan of the live heap, so the budget keeps a
  case to seconds."
  ([r policy depth facts?] (gen-value r policy depth facts? (atom 600)))
  ([r policy depth facts? budget]
   (gen-value* r policy depth facts? budget)))

(defn gen-value* [r policy depth facts? budget]
  (if (or (zero? depth) (neg? (swap! budget dec)))
    (gen-leaf r)
    (let [n (min (gen-size r policy) (max 0 @budget))
          _ (swap! budget - n)
          sub #(gen-value* r (if facts? :tiny policy) (dec depth) facts? budget)]
      (case (int (rint r (if facts? 4 6)))
        0 (gen-leaf r)
        1 (vec (repeatedly n sub))
        2 (into {} (repeatedly n #(vector (gen-leaf r) (sub))))
        3 (set (repeatedly n #(gen-leaf r)))
        4 (apply list (repeatedly n sub))
        5 (with-meta (vec (repeatedly n sub)) {:line (rint r 100)})))))

(def areas [:facts :flat :zip :coll])

(defn gen-case [seed facts-ok?]
  (let [r (java.util.Random. seed)
        avail (if facts-ok? areas (remove #{:facts} areas))
        ;; Each area in 3 of 4 cases, so 12 cases reach every label; facts
        ;; matter most, as compound facts values are the only path through
        ;; lib_flat/cloneToHeap, the native that lost values before.
        active (loop [] (let [s (set (filter (fn [_] (< (rint r 4) 3)) avail))] (if (seq s) s (recur))))
        policy (weighted r [[1 :tiny] [3 :menu] [2 :wide]])]
    {:seed seed
     :policy policy
     :active active
     :coll (when (active :coll)
             ;; Half the time past the vector tail (32), so a run reaches the tree.
             {:xs (vec (repeatedly (if (zero? (rint r 2)) (gen-size r policy) (+ 33 (rint r 40))) #(gen-leaf r)))
              :v (gen-value r policy 3 false)})
     :flat (when (active :flat) (gen-value r (if (= policy :tiny) :menu policy) 4 false))
     ;; Up to 2 KB of bytes, compressible or not.
     :zip (when (active :zip)
            (let [n (weighted r [[1 0] [1 (rint r 300)] [3 (+ 301 (rint r 1700))]])
                  noisy (zero? (rint r 2))]
              {:n n :noisy noisy :seed (rint r 1000000)}))
     :facts (when (active :facts)
              (let [es (vec (repeatedly (inc (rint r 6)) #(+ (bit-shift-left 1 62) (rint r 1000000000))))
                    batches (vec (for [_ (range (inc (rint r 4)))]
                                   (vec (for [_ (range (inc (rint r 10)))]
                                          {:e (pick r es)
                                           :a (keyword "test" (str "a" (rint r 4)))
                                           :v ;; The outer collection takes the case's size and the inner ones
                                           ;; stay tiny: one datom must fit a factd frame.
                                           (if (zero? (rint r 3)) (gen-leaf r) (gen-value r policy 2 true))}))))
                    t (atom 1000)]
                {:batches (mapv (fn [b] (mapv #(assoc % :t (swap! t inc)) b)) batches)
                 ;; Mostly some sealed and some hot; sometimes none or all sealed.
                 :sealed (if (and (> (count batches) 1) (pos? (rint r 4)))
                           (inc (rint r (dec (count batches))))
                           (rint r (inc (count batches))))}))}))

(defn zip-bytes [{:keys [n noisy seed]}]
  (let [r (java.util.Random. seed)]
    (byte-array (for [i (range n)] (unchecked-byte (if noisy (rint r 256) (mod (quot i 7) 13)))))))




(def reached (atom #{}))
(defn reached! [label] (swap! reached conj label))

(defn wait-ready
  "Blocks until `factd serve` prints its ready line (its socket listens by
  then), ends, or 30 s pass."
  [daemon]
  (let [out (java.io.BufferedReader. (java.io.InputStreamReader. (:out daemon)))
        line (deref (future (.readLine out)) 30000 ::timeout)]
    (when-not (= "factd: ready" line)
      (p/destroy daemon)
      (let [done (deref daemon 2000 nil)]
        (throw (ex-info (if (= ::timeout line)
                          "factd did not print its ready line within 30 s (a factd older than the ready line?)"
                          "factd ended before its ready line")
                        {:line line :exit (:exit done) :err (:err done)}))))))

(defn with-factd
  "Commits the case's batches to a scratch factd, sealing the first
  `sealed` of them, and calls f with the store's directory."
  [factd root {:keys [batches sealed]} f]
  (let [state-dir (str root "/state") run-dir (str root "/run") sock (str run-dir "/factd.sock")
        _ (fs/create-dirs state-dir)
        _ (fs/create-dirs run-dir)
        daemon (p/process [factd "serve"] {:extra-env {"VIRKE_FACTS_DIR" state-dir "VIRKE_FACTS_RUNTIME_DIR" run-dir}
                                           :err :string})]
    (try
      (wait-ready daemon)
      (doseq [[i b] (map-indexed vector batches)]
        (snabb.facts/emit-sync! sock b)
        (when (= (inc i) sealed) (snabb.facts/seal! sock)))
      (f state-dir)
      (catch Throwable e
        (p/destroy daemon)
        (let [err (:err (deref daemon 2000 nil))]
          (when-not (str/blank? err)
            (binding [*out* *err*] (println "factd stderr:" err))))
        (throw e))
      (finally (p/destroy daemon) @daemon))))

(defn widest [v]
  (if (coll? v) (apply max (count v) (map widest (if (map? v) (mapcat identity v) v))) 0))

(defn slurp-edn
  "The child's answer for area k; text that does not read as EDN (a lost
  Value prints as #<object>) comes back as {:unreadable text}, which fails
  every comparison."
  [dir k]
  (let [f (str dir "/" (name k) ".edn")]
    (when (fs/exists? f)
      (let [s (slurp f)]
        (try (edn/read-string s)
             (catch Exception _ {:unreadable (subs s 0 (min 300 (count s)))}))))))

(defn check-case [stress factd c]
  (let [root (str (fs/create-temp-dir {:prefix "snabb-gc-roots-"}))
        case-file (str root "/case.edn")
        run (fn [extra]
              (spit case-file (binding [*print-meta* true] (pr-str (merge c extra))))
              (when-let [z (:zip c)] (fs/write-bytes (str root "/zip.in") (zip-bytes z)))
              ;; A child whose heap a lost value corrupted can spin forever;
              ;; past 600 s it counts as a failure (a passing case takes seconds).
              (let [pr (p/process [stress child-file "--child" case-file root]
                                  {:out :string :err :string :extra-env {"FBB_STATS" "1"}})]
                (or (deref pr 600000 nil)
                    (do (p/destroy-tree pr) {:exit :timeout :err "child ran past 600 s"}))))]
    (try
      (let [r (if-let [fc (:facts c)]
                (with-factd factd root fc #(run {:facts-dir %}))
                (run {}))
            colls (some->> (re-seq #"(\d+) collections" (:err r)) last second parse-long)
            bad (transient [])
            bad! (fn [k detail] (conj! bad [k detail]))]
        (when (and colls (>= colls 1000)) (reached! :child-collected-1000))
        (if-not (= 0 (:exit r))
          (bad! :child-exit {:exit (:exit r) :err (subs (:err r) 0 (min 1500 (count (:err r))))})
          (do
            (when-let [cc (:coll c)]
              (let [got (slurp-edn root :coll) want (coll-ops cc)]
                (doseq [k (keys want) :when (not= (get got k) (edn/read-string (pr-str (get want k))))]
                  (bad! [:coll k] {:got (get got k) :want (get want k)}))
                (when (> (count (:into-map want)) 8) (reached! :coll-hash-map))
                (when (> (count (:transient-vec want)) 32) (reached! :coll-vector-tree))))
            (when-let [v (:flat c)]
              (let [got (slurp-edn root :flat)
                    want (binding [*print-meta* true] (pr-str v))]
                (when (not= (:file got) want) (bad! :flat-file {:got (:file got) :want want}))
                (when (not= (:memfd got) want) (bad! :flat-memfd {:got (:memfd got) :want want}))
                (when (not= (:eq got) [true true true]) (bad! :flat-eq (:eq got)))
                (when (and (= (:file got) want) (> (widest v) 32)) (reached! :flat-wide))))
            (when-let [z (:zip c)]
              (let [bs (zip-bytes z)
                    gz (fs/read-all-bytes (str root "/zip.gz"))
                    back (fs/read-all-bytes (str root "/zip.back"))]
                (when-not (= (seq bs) (seq back)) (bad! :zip-round-trip {:n (:n z) :back (count back)}))
                (when-not (= (seq bs) (seq (gunzip gz))) (bad! :zip-gzip {:n (:n z)}))
                (when (and (> (:n z) 300) (= (seq bs) (seq back))) (reached! :zip-wide))))
            (when-let [fc (:facts c)]
              (let [got (slurp-edn root :facts)
                    datoms (mapcat identity (:batches fc))
                    want (frequencies (map eav datoms))]
                (doseq [k [:range :entity] :when (not= want (get got k))] (bad! [:facts k] {:got (get got k) :want want}))
                (when (not= (set (keys want)) (set (map eav (:q got)))) (bad! [:facts :q] {:got (:q got)}))
                (let [pv (:q-const-v got)
                      want-const (set (for [d datoms :when (= (:v d) pv)] {:e (:e d) :a (:a d)}))]
                  (when (not= want-const (:q-const got))
                    (bad! [:facts :q-const] {:got (:q-const got) :want want-const})))
                (when (and (= want (:range got)) (some #(> (widest (:v %)) 16) datoms)) (reached! :facts-wide-edn-read))
                (when (< 0 (:sealed fc) (count (:batches fc))) (reached! :facts-sealed-and-hot))))))
        (persistent! bad))
      (finally (fs/delete-tree root)))))

(defn main [[stress factd seed cases]]
  (let [factd (when (and factd (not= factd "-") (or (fs/exists? factd) (fs/which factd))) factd)
        seed (if seed (parse-long seed) 707)
        n (if cases (parse-long cases) 12)
        r (java.util.Random. seed)
        failures (vec (for [i (range n)
                            :let [cs (.nextLong r)
                                  c (gen-case cs (boolean factd))
                                  bad (check-case stress factd c)]
                            :when (seq bad)]
                        {:case i :case-seed cs :active (:active c) :policy (:policy c) :bad bad}))
        want (cond-> #{:child-collected-1000 :coll-hash-map :coll-vector-tree :flat-wide :zip-wide}
               factd (into #{:facts-wide-edn-read :facts-sealed-and-hot}))
        missed (remove @reached want)]
    (doseq [f failures] (println "FAIL seed" seed (pr-str (update f :bad #(mapv (fn [[k d]] [k (subs (pr-str d) 0 (min 600 (count (pr-str d))))]) %)))))
    (when (seq missed) (println "FAIL seed" seed "never reached" (vec missed)))
    (when-not factd (println "skip facts: no factd"))
    (if (or (seq failures) (seq missed))
      (System/exit 1)
      (println "ok   values natives hold survive a collection at every allocation"
               (pr-str {:seed seed :cases n :reached (vec (sort @reached))})))))

(main *command-line-args*)
