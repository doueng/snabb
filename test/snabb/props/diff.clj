(ns snabb.props.diff
  "Properties only: a program is compatible when the candidate runtime gives
  bb's Outcome. check returns problems ([] when it holds); observe labels what
  a run reached, for agentic generator rounds. Generators
  live in snabb.gens and never judge; this file never generates."
  (:require [snabb.diff :as diff]))

(defn check
  "Problems with PROGRAM on CANDIDATE against ORACLE (runtime ids)."
  [oracle candidate program]
  (let [o (diff/run-case (diff/runtime oracle) {:program program})
        c (diff/run-case (diff/runtime candidate) {:program program})
        v (diff/verdict o c)]
    (if (= :same v) [] [{:verdict v :program program :oracle (dissoc o :ms) :candidate (dissoc c :ms)}])))

(defn observe
  "Labels for one run: which built-ins the program called and how it ended."
  [program outcome]
  {:labels (into #{(cond (:crash outcome) :crash (:err-class outcome) [:threw (:err-class outcome)] :else :value)}
                 (map (fn [[_ f]] [:calls f]) (re-seq #"\((?:->> \S+ \()?([a-z][\w.\-/?!<>=*+]*)" program)))})
