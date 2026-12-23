(ns snabb.local
  "What this machine adds to the harness, kept outside the repository:
  corpus layers of your own code, benchmark workloads, the paths of tools
  the harness borrows. It lives in SNABB_LOCAL, by default
  $XDG_CONFIG_HOME/snabb or ~/.config/snabb, laid out like the repo:

    corpus/*.edn         more corpus cases (layer :real for your own code);
                         each check records bb's outcomes for them anew
    bench/workloads.edn  more benchmark workloads
    bench/budgets.edn    their budgets, merged into bench/budgets.edn's
    config.edn           {:quint-src DIR :usage-roots [DIR ...]
                          :sci-root DIR :bb-root DIR}
    env.sh               sourced by check.sh, e.g. to set SNABB_ORACLE

  Every part is optional: without it the harness runs on the repo alone."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(defn dir
  "The local directory: SNABB_LOCAL, else ~/.config/snabb."
  []
  (or (not-empty (System/getenv "SNABB_LOCAL"))
      (str (fs/path (or (not-empty (System/getenv "XDG_CONFIG_HOME")) (fs/path (fs/home) ".config")) "snabb"))))

(defn path
  "PARTS joined under the local directory, as a string."
  [& parts]
  (str (apply fs/path (dir) parts)))

(defn read-edn
  "The EDN file at PATH under the local directory, or DEFAULT when absent."
  [rel default]
  (let [f (path rel)]
    (if (fs/exists? f) (edn/read-string (slurp f)) default)))

(defn config
  "config.edn's value for K, or DEFAULT."
  [k default]
  (get (read-edn "config.edn" {}) k default))

(defn- paths-of
  "The files and directories item X names: its :cp roots, :dir and :file,
  and its :idle :program."
  [x]
  (concat (some-> (:cp x) (str/split #":"))
          (keep x [:dir :file])
          (some-> (get-in x [:idle :program]) list)))

(defn present
  "The local ITEMS (corpus cases or workloads) whose paths all exist. The
  rest are left out with a warning on stderr, so a checkout moved or deleted
  since the local files were written skips its cases rather than fails them."
  [items]
  (vec (for [x items
             :let [gone (vec (remove fs/exists? (paths-of x)))]
             :when (or (empty? gone)
                       (binding [*out* *err*]
                         (println "WARNING: snabb.local: skipped" (:id x) "- missing" (str/join ", " gone))))]
         x)))

(defn corpora
  "The local corpus files. golden.edn is not one: it held bb's outcomes
  before each check recorded them."
  []
  (let [d (path "corpus")]
    (if (fs/directory? d)
      (vec (sort (for [f (fs/glob d "*.edn") :when (not= "golden.edn" (str (fs/file-name f)))] (str f))))
      [])))
