;; A daemon-like workload for test/runtime/memcap.sh, run under memory caps:
;; the libraries a daemon loads, child processes, futures, files, JSON and EDN,
;; garbage enough to collect in the smallest heap, recursion past the
;; stack, and an OutOfMemoryError that is caught. Prints :ok when all hold.
(require '[babashka.fs :as fs] '[babashka.process :as p] '[cheshire.core :as json]
         '[clojure.edn :as edn] '[clojure.string :as str] '[clojure.java.io :as io])

(def dir (fs/create-temp-dir {:prefix "snabb-memcap"}))
(def checks (atom []))
(defn check! [k ok] (swap! checks conj [k (boolean ok)]))

(check! :shell (= "hi\n" (:out (p/shell {:out :string} "echo" "hi"))))
(check! :process (= 0 (:exit @(p/process ["true"]))))
(check! :futures (= (range 16) (sort (map deref (doall (for [i (range 16)] (future (Thread/sleep 5) i)))))))
(let [f (fs/file dir "x.json")]
  (spit f (json/generate-string {:a [1 2 3] :b "x"}))
  (check! :json (= {:a [1 2 3] :b "x"} (json/parse-string (slurp f) true))))
(let [f (str (fs/path dir "x.edn"))]
  (spit f (pr-str {:k (range 100)}))
  (check! :edn (= (range 100) (:k (edn/read-string (slurp f))))))
(check! :lines (= 1000 (count (str/split-lines (str/join "\n" (map str (range 1000)))))))
;; About 600 MB of garbage in short-lived vectors: collects in any heap.
(check! :garbage (= 500 (count (reduce (fn [acc i] (conj (if (zero? (mod i 500)) [] acc) (vec (range 4000)))) [] (range 20000)))))
(defn deep [n] (if (zero? n) 0 (inc (deep (dec n)))))
(check! :deep (= 5000 (deep 5000)))
(check! :stack-overflow (= :so (try (deep 1000000) (catch StackOverflowError _ :so))))
(check! :stack-overflow-in-future (= :so @(future (try (deep 1000000) (catch StackOverflowError _ :so)))))
(check! :oom (= :oom (try (loop [acc []] (recur (conj acc (vec (range 100000))))) (catch OutOfMemoryError _ :oom))))
(check! :after-oom (= 4950 (reduce + (range 100))))
(fs/delete-tree dir)
(let [bad (remove second @checks)]
  (if (seq bad)
    (do (println "failed:" (mapv first bad)) (System/exit 1))
    (println :ok)))
