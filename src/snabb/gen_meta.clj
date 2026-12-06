(ns snabb.gen-meta
  "Writes runtime/clj/meta.edn: bb's metadata for the public vars of the
  namespaces snabb builds in, so (meta #'inc) can answer as bb does. The
  runtime adds :ns and :name and fills a var's metadata on first read.
  Values that are host objects (SCI's inlined fns) are dropped."
  (:require [clojure.edn :as edn]
            [clojure.pprint :as pp]
            [clojure.set]
            [clojure.string]
            [clojure.walk]))

(def namespaces '[clojure.core clojure.string clojure.set clojure.walk])

(defn- plain? [v]
  (or (nil? v) (string? v) (number? v) (keyword? v) (symbol? v) (boolean? v)
      (and (coll? v) (every? plain? v))))

(defn- var-meta [v]
  (into {} (for [[k x] (dissoc (meta v) :ns :name) :when (plain? x)] [k x])))

(defn table []
  (into (sorted-map)
        (for [n namespaces]
          [n (into (sorted-map) (for [[s v] (ns-publics n)] [s (var-meta v)]))])))

(defn -main [& _]
  (let [t (table)]
    (assert (= t (edn/read-string (pr-str t))) "metadata must round-trip through EDN")
    (spit "runtime/clj/meta.edn" (pr-str t))
    (println "runtime/clj/meta.edn:" (reduce + (map count (vals t))) "vars")))
