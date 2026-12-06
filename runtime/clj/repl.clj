;; clojure.repl: bb's functions over snabb's var metadata. source and
;; source-fn read a var's :file at its :line, when the file exists.
(ns clojure.repl
  (:require [clojure.string :as str]))

(defn demunge [fn-name]
  (str/replace (str/replace fn-name #"\$" "/") "_" "-"))

(defn- print-doc [{n :ns nm :name :as m}]
  (println "-------------------------")
  (println (or (:spec m) (str (when n (str (ns-name n) "/")) nm)))
  (when (:forms m) (doseq [f (:forms m)] (print "  ") (prn f)))
  (when (:arglists m) (prn (:arglists m)))
  (cond (:special-form m) (println "Special Form")
        (:macro m) (println "Macro"))
  (when-let [d (:doc m)] (println " " d)))

(defmacro doc [name]
  (if-let [ns (find-ns name)]
    `(#'print-doc (assoc (meta ~ns) :name '~name))
    (when-let [v (resolve name)]
      (when (var? v) `(#'print-doc (meta (var ~(symbol (str (ns-name (:ns (meta v)))) (str (:name (meta v)))))))))))

(defn find-doc [re-string-or-pattern]
  (let [re (re-pattern re-string-or-pattern)]
    (doseq [ns (all-ns)
            v (sort-by (comp :name meta) (vals (ns-interns ns)))
            :let [m (meta v)]
            :when (and (:doc m) (or (re-find re (:doc m)) (re-find re (str (:name m)))))]
      (print-doc m))))

(defn dir-fn [ns]
  (sort (map first (ns-publics (the-ns ns)))))

(defmacro dir [nsname]
  `(doseq [v# (dir-fn '~nsname)] (println v#)))

(defn apropos [str-or-pattern]
  (let [matches? (if (instance? java.util.regex.Pattern str-or-pattern)
                   #(re-find str-or-pattern (str %))
                   #(str/includes? (str %) (str str-or-pattern)))]
    (sort (mapcat (fn [ns]
                    (let [ns-name (str ns)]
                      (map #(symbol ns-name (str %)) (filter matches? (keys (ns-publics ns))))))
                  (all-ns)))))

(defn source-fn [x]
  (when-let [v (resolve x)]
    (let [{:keys [file line]} (meta v)]
      (when (and file line (.exists (java.io.File. file)))
        (let [lines (drop (dec line) (str/split-lines (slurp file)))
              text (str/join "\n" lines)
              rdr (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. text))]
          (second (read+string rdr)))))))

(defmacro source [n]
  `(println (or (source-fn '~n) (str "Source not found"))))

(defn stack-element-str [el] (str el))

(defn pst
  ([] (pst *e 12))
  ([e-or-depth] (if (instance? Throwable e-or-depth) (pst e-or-depth 12) (pst *e e-or-depth)))
  ([e depth]
   (when e
     (binding [*out* *err*]
       (println (str (.getName (class e)) ": " (ex-message e)))))))

(defn set-break-handler! ([] nil) ([f] nil))
