(ns snabb.corpus.generate
  "Write corpus/generated.edn: programs from the test.check generators at a
  fixed seed, so every runtime sees the same ones. snabb gen [N]."
  (:require [clojure.pprint :as pp]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.random :as random]
            [clojure.test.check.rose-tree :as rose]
            [snabb.gens.builtins :as builtins]))

(def seed 249)

(defn sample-at
  "N values of G, the same for the same seed, sizes cycling 0..30."
  [g n seed]
  (loop [r (random/make-random seed) i 0 acc []]
    (if (= i n) acc
        (let [[r1 r2] (random/split r)]
          (recur r2 (inc i) (conj acc (rose/root (gen/call-gen g r1 (mod i 31)))))))))

(defn -main [& [n]]
  (let [n (if n (parse-long n) 400)
        progs (distinct (sample-at builtins/program n seed))
        cases (vec (map-indexed (fn [i p] {:id (keyword (format "gen-%04d" i)) :layer :builtins :program p}) progs))]
    (spit "corpus/generated.edn"
          (str ";; Built-in calls from snabb.gens.builtins at seed " seed ", by snabb gen. Regenerate, do not edit.\n"
               (with-out-str (pp/pprint cases))))
    (println "generated" (count cases) "programs")))
