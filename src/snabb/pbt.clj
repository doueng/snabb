(ns snabb.pbt
  "snabb pbt CANDIDATE [TRIALS]: test.check over snabb.gens.builtins/program
  with the property snabb.props.diff/check, oracle bb. A failure is shrunk
  by test.check and printed. With CANDIDATE bb it checks the harness itself:
  bb must agree with bb."
  (:require [clojure.test.check :as tc]
            [clojure.test.check.properties :as prop]
            [snabb.diff :as diff]
            [snabb.gens.builtins :as gens]
            [snabb.props.diff :as props]))

(defn -main [& [candidate trials seed]]
  (diff/hermetic! "pbt" candidate trials seed)
  (let [candidate (keyword (or candidate "bb"))
        n (if trials (parse-long trials) 50)
        s (if seed (parse-long seed) 249)
        r (tc/quick-check n (prop/for-all [p gens/program] (empty? (props/check :bb candidate p))) :seed s)]
    (prn (select-keys r [:pass? :num-tests :seed]))
    (when-not (:pass? r)
      (prn (get-in r [:shrunk :smallest]))
      (System/exit 1))))
