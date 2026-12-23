(ns snabb.compat
  "Compatibility runs over the corpora. snabb golden records bb's Outcome for
  every case, twice, and marks cases whose two runs differ as
  nondeterministic; the local cases (snabb.local) are recorded anew in each
  check, as the code they run is live. snabb diff RUNTIME runs every case on
  RUNTIME, compares with the golden Outcomes and reports a percentage per
  layer, checked against the stage's minimums in corpus/gates.edn."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [snabb.diff :as diff]
            [snabb.local :as local]))

(def corpora ["corpus/core.edn" "corpus/mined.edn" "corpus/generated.edn" "corpus/model.edn" "corpus/effects.edn"])

(def sci-core-files
  #{"test/sci/core_test.cljc" "test/sci/destructure_test.cljc" "test/sci/vars_test.cljc"
    "test/sci/namespaces_test.cljc" "test/sci/multimethods_test.cljc" "test/sci/protocols_test.cljc"
    "test/sci/core_protocols_test.cljc" "test/sci/hierarchies_test.cljc" "test/sci/defrecords_and_deftype_test.cljc"
    "test/sci/read_test.cljc" "test/sci/impl/binding_array_refactor_test.cljc" "test/sci/repl_test.cljc"})

(defn- layer-of [c]
  (or (:layer c)
      (cond (sci-core-files (:from c)) :core
            (str/includes? (str (:from c)) "test/sci/") :interop
            :else :builtins)))

;; run.sh's /tmp, so this lasts one check: every runtime of that check is held
;; to the same copy of the local sources, and the next check copies them anew.
(def ^:private run-dir "/tmp/snabb-local")

(defn- snapshot
  "Local case C with its :cp roots copied under run-dir. The originals are
  live checkouts: an edit there, even mid-run, looked like a snabb failure."
  [c]
  (cond-> c
    (:cp c) (update :cp (fn [cp]
                          (str/join ":" (for [root (str/split cp #":")
                                              :let [to (str run-dir "/cp" root)]]
                                          (do (when-not (fs/exists? to) (fs/copy-tree root to)) to)))))))

(defn repo-cases
  "The repo's corpus cases, with no local cases and no filesystem side effects.
  With LAYER, only cases belonging to that layer."
  ([]
   (vec (for [f corpora :when (fs/exists? f) c (edn/read-string (slurp f))]
          (assoc c :layer (layer-of c)))))
  ([layer]
   (let [layer (keyword layer)]
     (filterv #(= layer (:layer %)) (repo-cases)))))

(defn local-cases
  "The local corpus cases (snabb.local), marked :local, without copying trees."
  []
  (vec (for [c (local/present (for [f (local/corpora) c (edn/read-string (slurp f))] c))]
         (assoc c :layer (layer-of c) :local true))))

(defn snapshot-cases
  "Snapshots any :local cases in CS by copying their :cp roots under run-dir."
  [cs]
  (mapv #(if (:local %) (snapshot %) %) cs))

(defn cases
  "Every case: the repo's corpora, then the local ones (snabb.local), each
  of those marked :local. Pure: call snapshot-cases before running local cases."
  []
  (vec (concat (repo-cases) (local-cases))))

(defn- strip [o] (dissoc o :ms))

(defn- skip-reason
  "Why bb's own Outcome makes a case useless as a test, or nil."
  [c o1 o2]
  (cond
    (:crash o1) :bb-crashed
    (not= (diff/normalize (pr-str (strip o1))) (diff/normalize (pr-str (strip o2)))) :nondeterministic
    (and (:expect-src c) (not (str/starts-with? (:expect-src c) "thrown"))
         (re-find #"Unable to resolve|Could not resolve" (str (:err-msg o1)))) :needs-suite-bindings
    :else nil))

(defn- record
  "bb's Outcome of each case, run twice, returning {:outcomes map :flaky vec}.
  RUN-AGAIN is diff/run-all or diff/run-all-loaded."
  [cs run-again]
  (assert (System/getenv "SNABB_HERMETIC") "corpus cases run only inside test/hermetic/run.sh")
  (let [rt (diff/runtime :bb)
        a (diff/run-all rt cs)
        b (run-again rt cs)
        flaky (volatile! [])
        outcomes (into (sorted-map)
                       (for [c cs
                             :let [id (:id c)
                                   o1 (strip (get a id))
                                   o2 (strip (get b id))
                                   why (skip-reason c (get a id) (get b id))]]
                         (do
                           (when (#{:nondeterministic :bb-crashed} why)
                             (vswap! flaky conj {:id id :layer (:layer c) :reason why :run1 o1 :run2 o2}))
                           [id (if why (assoc o1 :skip why) o1)])))]
    {:outcomes outcomes :flaky @flaky}))

(defn- live-golden!
  "bb's Outcomes for the local cases CS (already snapshotted), recorded by the
  check's first run. Returns {:golden map :fresh? bool}; does nothing when CS
  is empty."
  [cs]
  (if (empty? cs)
    {:golden {} :fresh? false}
    (let [f (str run-dir "/golden.edn")]
      (if (fs/exists? f)
        {:golden (edn/read-string {:default (fn [_ v] v)} (slurp f)) :fresh? false}
        (do
          (fs/create-dirs run-dir)
          (let [{:keys [outcomes]} (record cs diff/run-all)
                skipped (update-vals (filter (comp :skip val) outcomes) :skip)]
            ;; A local source that no longer loads would else drop out unseen.
            (when (seq skipped) (println "local cases skipped:" (count skipped) "of" (count outcomes) (pr-str skipped)))
            (spit f (pr-str outcomes))
            {:golden outcomes :fresh? true}))))))

(defn read-golden
  "Reads corpus/golden.edn (and cached local golden if present) with no side effects."
  []
  (let [repo (edn/read-string (slurp "corpus/golden.edn"))
        f (str run-dir "/golden.edn")]
    (if (fs/exists? f)
      (merge repo (edn/read-string {:default (fn [_ v] v)} (slurp f)))
      repo)))

(defn golden
  "bb's Outcomes for CS: corpus/golden.edn's for the repo's cases, and for
  any :local cases in CS, bb's answers now."
  [cs]
  (let [repo (edn/read-string (slurp "corpus/golden.edn"))
        local-cs (filterv :local cs)]
    (if (seq local-cs)
      (merge repo (:golden (live-golden! (snapshot-cases local-cs))))
      repo)))

(defn golden!
  "bb's Outcomes into corpus/golden.edn: for every repo case, or with LAYER only
  for that layer's cases, keeping the others' as they were. The second run is
  under load; any nondeterminism or bb crash is a hard failure so flaky cases
  are never silently dropped from corpus/golden.edn."
  [& [layer]]
  (let [all (repo-cases)
        cs (if layer (filterv #(= (keyword layer) (:layer %)) all) all)
        old (if layer (edn/read-string (slurp "corpus/golden.edn")) {})
        {:keys [outcomes flaky]} (record cs diff/run-all-loaded)]
    (if (seq flaky)
      (do
        (binding [*out* *err*]
          (println "golden FAIL:" (count flaky) "case(s) nondeterministic or crashed under load; corpus/golden.edn NOT updated")
          (doseq [{:keys [id layer reason run1 run2]} flaky]
            (println "  " (name id) (name layer) (name reason) "\n    run1:" (pr-str run1) "\n    run2:" (pr-str run2))))
        false)
      (let [g (into (into (sorted-map) (select-keys old (map :id all))) outcomes)]
        (spit "corpus/golden.edn"
              (str ";; bb's Outcome for every case, by snabb golden. A case with :skip is not counted.\n"
                   (with-out-str (pp/pprint g))))
        (println "golden:" (count g) "cases," (count (filter :skip (vals g))) "skipped"
                 (frequencies (keep :skip (vals g))))
        true))))

(defn excluded
  "The ids corpus/divergences.edn leaves out of the comparison: those that
  do not follow bb."
  []
  (set (keep #(when (not= :bb (:follow %)) (:case %)) (edn/read-string (slurp "corpus/divergences.edn")))))

(defn report
  "Verdict counts and the compatible share per layer."
  [cs golden outcomes]
  (let [out (excluded)
        rows (for [c cs :let [g (get golden (:id c))] :when (and g (not (:skip g)) (not (out (:id c))))]
               {:id (:id c) :layer (:layer c) :verdict (diff/verdict g (get outcomes (:id c)))})]
    {:layers (into (sorted-map)
                   (for [[layer rs] (group-by :layer rows)
                         :let [n (count rs) same (count (filter #(= :same (:verdict %)) rs))]]
                     [layer {:cases n :same same :pct (if (pos? n) (/ (Math/round (* 1000.0 (/ same n))) 10.0) 0.0)
                             :verdicts (frequencies (map :verdict rs))}]))
     :failing (vec (sort (map :id (remove #(= :same (:verdict %)) rows))))}))

(defn diff! [runtime-id]
  (assert (System/getenv "SNABB_HERMETIC") "corpus cases run only inside test/hermetic/run.sh")
  (let [cs (snapshot-cases (cases))
        local-cs (filterv :local cs)
        repo-cs (filterv (complement :local) cs)
        repo-golden (edn/read-string (slurp "corpus/golden.edn"))
        {local-golden :golden fresh-local? :fresh?} (live-golden! local-cs)
        golden (merge repo-golden local-golden)
        gates (edn/read-string (slurp "corpus/gates.edn"))
        ;; Avoid running bb a third time on local cases live-golden! just recorded.
        outcomes (if (and (= :bb runtime-id) fresh-local? (seq local-cs))
                   (merge local-golden (diff/run-all (diff/runtime runtime-id) repo-cs))
                   (diff/run-all (diff/runtime runtime-id) cs))
        r (report cs golden outcomes)
        mins (get-in gates [:min runtime-id] {})
        ;; A layer with no cases here, such as :real without a local
        ;; corpus, has nothing to hold to its gate.
        below (for [[layer pct] mins :when (get-in r [:layers layer]) :let [got (get-in r [:layers layer :pct])] :when (< got pct)]
                (format "%s %s: %.1f%% compatible, gate is %s%%" (name runtime-id) (name layer) got pct))]
    (fs/create-dirs "results")
    (spit (str "results/diff-" (name runtime-id) ".edn") (with-out-str (pp/pprint (assoc r :outcomes (into (sorted-map) (map (fn [[k v]] [k (strip v)])) outcomes)))))
    (doseq [[layer {:keys [cases same pct]}] (:layers r)]
      (println (format "diff %-7s %-9s %4d/%-4d %5.1f%%" (name runtime-id) (name layer) same cases pct)))
    (doseq [b below] (println "diff FAIL" b))
    (when (seq (:failing r)) (println "failing:" (str/join " " (map name (take 20 (:failing r))))))
    ;; The next run overwrites results/, and a rare failure may not come back.
    (when (seq below)
      (let [short-layer (set (for [[layer pct] mins :when (< (get-in r [:layers layer :pct] 100.0) pct)] layer))]
        (doseq [c cs :when (and (short-layer (:layer c)) (some #{(:id c)} (:failing r)))]
          (println "diff FAIL" (name (:id c)) "want" (pr-str (strip (get golden (:id c)))) "got" (pr-str (strip (get outcomes (:id c))))))))
    (empty? below)))

(defn capped!
  "Whether RUNTIME-ID's results (snabb under an address-space cap, after
  snabb diff RUNTIME-ID) are snabb's, but for corpus/capped.edn's cases, which
  must not crash."
  [runtime-id]
  (let [read (fn [f] (edn/read-string {:default (fn [_ v] v)} (slurp f)))
        plain (read "results/diff-snabb.edn")
        capped (read (str "results/diff-" (name runtime-id) ".edn"))
        allowed (get (edn/read-string (slurp "corpus/capped.edn")) runtime-id {})
        golden (read-golden)
        verdict (fn [r id] (diff/verdict (get golden id) (get-in r [:outcomes id])))
        problems (concat
                  (for [id (sort (set (concat (:failing plain) (:failing capped))))
                        :when (not (allowed id))
                        :when (not= (verdict plain id) (verdict capped id))]
                    (str (name id) ": " (name (verdict plain id)) " uncapped, " (name (verdict capped id)) " under the cap"))
                  (for [id (sort (keys allowed))
                        :let [o (get-in capped [:outcomes id])]
                        :when (:crash o)]
                    (str (name id) ": " (pr-str (:crash o)) " under the cap, which must fail cleanly if at all")))]
    (doseq [p problems] (println "capped FAIL" (name runtime-id) p))
    (when (empty? problems)
      (println (format "capped %s: snabb's results, %d cases excused (corpus/capped.edn)" (name runtime-id)
                       (count (filter (set (:failing capped)) (keys allowed))))))
    (empty? problems)))

(defn -main [& [cmd rt]]
  (diff/hermetic! cmd rt)
  (case cmd
    "golden" (when-not (golden! rt) (System/exit 1))
    "diff" (when-not (diff! (keyword (or rt "bb"))) (System/exit 1))
    "capped" (when-not (capped! (keyword rt)) (System/exit 1))
    (do (println "usage: snabb golden [LAYER] | snabb diff [RUNTIME] | snabb capped RUNTIME") (System/exit 2))))
