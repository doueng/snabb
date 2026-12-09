;; The collector at every allocation: check.sh runs this with FBB_GC_STRESS=1
;; (and again with FBB_GC_VERIFY=1), so a value held where the collector does
;; not look, or a young value stored into an old object with no write
;; barrier, fails here at once rather than one run in thousands.
;;
;;   FBB_GC_STRESS=1 build/snabb test/runtime/gc_stress.clj
(require '[clojure.string :as str])

(def checks (atom 0))
(def failures (atom []))

(defn check [label actual expected]
  (swap! checks inc)
  (when (not= actual expected)
    (swap! failures conj [label actual expected])))

;; Old objects that receive young values: an atom's map, a volatile's
;; vector, an object array, a StringBuilder.
(def a (atom {}))
(dotimes [i 150] (swap! a assoc i (str "v" i)))
(check "atom map" [(count @a) (get @a 149) (get @a 0)] [150 "v149" "v0"])

(def vol (volatile! []))
(dotimes [i 150] (vswap! vol conj {:i i :s (str i)}))
(check "volatile vector" [(count @vol) (:s (peek @vol)) (:i (first @vol))] [150 "149" 0])

(def arr (object-array 100))
(dotimes [i 100] (aset arr i (str "x" i)))
(check "object array" [(aget arr 0) (aget arr 99)] ["x0" "x99"])

(def sb (StringBuilder.))
(dotimes [i 100] (.append sb (str i ",")))
(check "string builder" (count (str/split (str sb) #",")) 100)

;; Transients, maps of maps, sets, lazy and chunked seqs.
(check "transient vector" (reduce + (persistent! (reduce conj! (transient []) (range 300)))) 44850)
(check "transient map" (count (persistent! (reduce #(assoc! %1 %2 (str %2)) (transient {}) (range 120)))) 120)
(def nested (into {} (map (fn [i] [(keyword (str "k" i)) {:i i :s (str i) :v [i (inc i)]}]) (range 120))))
(check "nested maps" [(get-in nested [:k99 :s]) (get-in nested [:k7 :v 1])] ["99" 8])
(check "set" (count (into #{} (map str (range 150)))) 150)
(check "lazy seq" (nth (map #(* % %) (range 200)) 199) 39601)
(check "group-by" (count (get (group-by #(mod % 3) (range 150)) 0)) 50)
(check "frequencies" (get (frequencies (map #(mod % 5) (range 100))) 4) 20)
(check "sort-by" (:i (first (sort-by :i > (map (fn [i] {:i i}) (range 100))))) 99)
(check "str join" (count (str/join " " (map str (range 100)))) 289)
(check "re-seq" (count (re-seq #"\d+" (str/join "," (range 80)))) 80)

;; A closure over young values, called after many collections.
(def adders (mapv (fn [i] (let [s (str i)] (fn [] (str s "!")))) (range 60)))
(check "closures" ((nth adders 59)) "59!")

(if (seq @failures)
  (do (doseq [f @failures] (println "FAIL" (pr-str f)))
      (System/exit 1))
  (println (str "ok   gc stress (" @checks " checks)")))
