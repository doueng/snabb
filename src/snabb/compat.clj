(ns snabb.compat
  "Compatibility runs over the corpora. snabb golden records bb's Outcome for
  every case, twice, and marks cases whose two runs differ as
  nondeterministic. snabb diff RUNTIME runs every case on RUNTIME, compares with
  the golden Outcomes and reports a percentage per layer, checked against
  the stage's minimums in corpus/gates.edn."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [snabb.diff :as diff]
            [snabb.local :as local]))

(def corpora ["corpus/core.edn" "corpus/mined.edn" "corpus/generated.edn" "corpus/model.edn" "corpus/effects.edn"])

(def local-golden "corpus/golden.edn")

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

(defn cases
  "Every case: the repo's corpora, then the local ones (snabb.local), each
  of those marked :local."
  []
  (vec (concat
        (for [f corpora :when (fs/exists? f) c (edn/read-string (slurp f))] (assoc c :layer (layer-of c)))
        (for [c (local/present (for [f (local/corpora) c (edn/read-string (slurp f))] c))] (assoc c :layer (layer-of c) :local true)))))

(defn golden
  "bb's Outcomes: the repo's corpus/golden.edn and the local one."
  []
  (merge (edn/read-string (slurp "corpus/golden.edn")) (local/read-edn local-golden {})))

(defn- spit-golden! [f g]
  (fs/create-dirs (fs/parent (fs/absolutize f)))
  (spit f (str ";; bb's Outcome for every case, by snabb golden. A case with :skip is not counted.\n"
               (with-out-str (pp/pprint g)))))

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

(defn golden!
  "bb's Outcomes into corpus/golden.edn: for every case, or with LAYER only
  for that layer's cases, keeping the others' as they were."
  [& [layer]]
  (let [all (cases)
        cs (if layer (filterv #(= (keyword layer) (:layer %)) all) all)
        old (if layer (golden) {})
        rt (diff/runtime :bb)
        a (diff/run-all rt cs) b (diff/run-all rt cs)
        g (into (into (sorted-map) (select-keys old (map :id all)))
                (for [c cs :let [id (:id c) o (strip (get a id))]]
                  [id (if-let [why (skip-reason c (get a id) (get b id))] (assoc o :skip why) o)]))]
    (let [mine (set (map :id (filter :local all)))]
      (spit-golden! "corpus/golden.edn" (into (sorted-map) (remove (comp mine key)) g))
      (when (seq mine)
        (spit-golden! (local/path local-golden) (into (sorted-map) (filter (comp mine key)) g))))
    (println "golden:" (count g) "cases," (count (filter :skip (vals g))) "skipped"
             (frequencies (keep :skip (vals g))))))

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
  (let [cs (cases)
        golden (golden)
        gates (edn/read-string (slurp "corpus/gates.edn"))
        outcomes (diff/run-all (diff/runtime runtime-id) cs)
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
        golden (golden)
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
  (case cmd
    "golden" (golden! rt)
    "diff" (when-not (diff! (keyword (or rt "bb"))) (System/exit 1))
    "capped" (when-not (capped! (keyword rt)) (System/exit 1))
    (do (println "usage: snabb golden [LAYER] | snabb diff [RUNTIME] | snabb capped RUNTIME") (System/exit 2))))
