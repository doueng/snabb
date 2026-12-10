(ns snabb.corpus.mine
  "Mine test programs from SCI's and bb's own test suites. Each assertion
  shaped (is (= EXPECTED (eval* PROGRAM))), (is (thrown? C (eval* PROGRAM))) and
  the like gives one case whose :program is PROGRAM's exact source text. The
  expected value in the suite is kept as :expect-src, a hint only: the harness
  judges every runtime against bb itself."
  (:require [babashka.fs :as fs]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [edamame.core :as e]
            [snabb.local :as local]))

;; Checkouts of github.com/babashka/sci and github.com/babashka/babashka,
;; at the versions bb bundles; config.edn's :sci-root and :bb-root in
;; snabb.local override where they are.
(def sci-root (local/config :sci-root (str (fs/path (fs/home) ".cache/checkouts/github.com/babashka/sci"))))
(def bb-root (local/config :bb-root (str (fs/path (fs/home) ".cache/checkouts/github.com/babashka/babashka"))))

(def cases-max 5000)

(def eval-heads
  "Calls in the suites that evaluate their one argument as a program."
  '#{eval* tu/eval* sci/eval-string bb test-utils/bb})

(defn- read-file [path]
  (e/parse-string-all (slurp path)
                      {:all true :read-cond :allow :features #{:clj}
                       :auto-resolve (fn [a] (if (= :current a) 'current a))
                       :readers (fn [_] identity) :syntax-quote true}))

(defn- line-offsets [^String text]
  (vec (cons 0 (keep-indexed (fn [i c] (when (= c \newline) (inc i))) text))))

(defn- source-of
  "The exact text of FORM in TEXT, from edamame's location metadata."
  [text offsets form]
  (let [{:keys [row col end-row end-col]} (meta form)]
    (when (and row end-row)
      (subs text (+ (offsets (dec row)) (dec col)) (+ (offsets (dec end-row)) (dec end-col))))))

(defn- program-text
  "The program an eval call runs: a string literal as it is, a quoted form as
  its source text without the quote."
  [text offsets arg]
  (cond
    (string? arg) arg
    (and (seq? arg) (= 'quote (first arg))) (some->> (second arg) (source-of text offsets))
    :else nil))

(defn- eval-call
  "PROGRAM text when X is a one-argument eval call, else nil. bb's
  (bb nil PROGRAM) takes its input first."
  [text offsets x]
  (when (and (seq? x) (eval-heads (first x)))
    (case (count x)
      2 (program-text text offsets (second x))
      3 (when (and (#{'bb 'test-utils/bb} (first x)) (nil? (second x)))
          (program-text text offsets (nth x 2)))
      nil)))

(defn- case-of
  "A case from one (is ...) body, or nil."
  [text offsets body]
  (when (seq? body)
    (let [[op a b c] body
          ev (partial eval-call text offsets)]
      (cond
        (and (= '= op) (= 3 (count body)) (ev b)) {:program (ev b) :expect-src (source-of text offsets a)}
        (and (= '= op) (= 3 (count body)) (ev a)) {:program (ev a) :expect-src (source-of text offsets b)}
        (and ('#{nil? true? false?} op) (ev a)) {:program (ev a) :expect-src (str op)}
        (and (= 'thrown? op) (ev b)) {:program (ev b) :expect-src (str "thrown " a)}
        (and (= 'thrown-with-msg? op) (ev c)) {:program (ev c) :expect-src (str "thrown " a)}
        (ev body) {:program (ev body) :expect-src "truthy"}
        :else nil))))

(defn- walk-is
  "Every (is BODY) in FORMS, depth first, with a step bound."
  [forms f]
  (let [stack (java.util.ArrayDeque.)]
    (doseq [x forms :when (some? x)] (.push stack x))
    (loop [steps 0]
      (assert (< steps 5000000))
      (when-not (.isEmpty stack)
        (let [x (.pop stack)]
          (when (and (seq? x) ('#{is clojure.test/is} (first x)) (second x)) (f (second x)))
          (when (coll? x) (doseq [y (if (map? x) (mapcat identity x) x) :when (some? y)] (.push stack y))))
        (recur (inc steps))))))

(defn mine-file [root path]
  (let [text (slurp path) offsets (line-offsets text) acc (volatile! [])]
    (walk-is (read-file path)
             (fn [body] (when-let [c (case-of text offsets body)]
                          (vswap! acc conj (assoc c :from (str (fs/relativize root path)))))))
    @acc))

(defn suite-files []
  (concat (map #(vector sci-root (str %)) (fs/glob (str sci-root "/test/sci") "**.{clj,cljc}"))
          (map #(vector bb-root (str %)) (fs/glob (str bb-root "/test/babashka") "**.clj"))))

(defn- hash-id [s] (format "%08x" (bit-and 0xffffffff (hash s))))

(defn mine []
  (let [cases (->> (suite-files)
                   (mapcat (fn [[root f]] (try (mine-file root f) (catch Exception _ []))))
                   (remove #(str/blank? (:program %)))
                   (reduce (fn [seen c] (if (contains? (:by seen) (:program c)) seen
                                            (-> seen (update :v conj c) (assoc-in [:by (:program c)] true))))
                           {:v [] :by {}})
                   :v)]
    (assert (< (count cases) cases-max))
    (mapv #(assoc % :id (keyword (str "mined-" (hash-id (:program %))))) cases)))

(defn -main [& _]
  (let [cases (mine)]
    (spit "corpus/mined.edn"
          (str ";; Programs mined from SCI's and bb's test suites by snabb mine. :expect-src is the\n"
               ";; suite's expected value as text, a hint only; bb's own outcome is the oracle.\n"
               (with-out-str (pp/pprint cases))))
    (println "mined" (count cases) "cases from" (count (distinct (map :from cases))) "files")))
