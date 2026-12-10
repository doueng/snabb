(ns snabb.usage
  "Which built-ins real Clojure code uses. Reads every .clj, .bb and
  .cljc file and every bb shebang script under the roots (snabb usage DIR...,
  else config.edn's :usage-roots in snabb.local, else .) with edamame, resolves
  aliases and refers from ns and require forms, and counts each var by
  occurrences and by files. Writes usage/usage.edn, the list that scopes layer
  (b) of the model and stage 3 of the roadmap."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [babashka.process]
            [edamame.core :as e]
            [snabb.local :as local]))

(defn roots
  "The directories to scan: ARGS, else the local :usage-roots, else the
  working directory."
  [args]
  (vec (or (seq args) (local/config :usage-roots nil) ["."])))

(def skip-dirs #{".git" ".jj" "node_modules" "target" ".cpcache" ".clj-kondo" ".lsp"
                 "snabb" ".shadow-cljs" "out"})

(def files-max 20000)

(def specials
  '#{def if do let* letfn* quote var fn* loop* recur throw try catch finally
     monitor-enter monitor-exit new set! . case* deftype* reify* import*})

(defn- bb-script? [f]
  (and (fs/regular-file? f) (not (str/includes? (str (fs/file-name f)) "."))
       (< (fs/size f) 2000000)
       (with-open [r (clojure.java.io/reader (fs/file f))]
         (let [l (.readLine ^java.io.BufferedReader r)]
           (boolean (and l (str/starts-with? l "#!") (str/includes? l "bb")))))))

(defn source-files [roots]
  (let [acc (volatile! [])]
    (doseq [root roots]
      (fs/walk-file-tree root
        {:pre-visit-dir (fn [d _] (if (skip-dirs (str (fs/file-name d))) :skip-subtree :continue))
         :visit-file (fn [f _]
                       (when (or (#{"clj" "bb" "cljc"} (fs/extension f)) (bb-script? f))
                         (vswap! acc conj (str f)))
                       (assert (< (count @acc) files-max) "too many files")
                       :continue)}))
    @acc))

(def core-publics (set (map str (keys (ns-publics 'clojure.core)))))

(defn- read-forms [path]
  (try
    (e/parse-string-all (slurp path)
                        {:all true :read-cond :allow :features #{:bb :clj}
                         :auto-resolve (fn [a] (if (= :current a) 'user a))
                         :readers (fn [_] identity) :syntax-quote true})
    (catch Exception _ ::unreadable)))

(defn- libspec-aliases
  "[alias->ns refer->ns] from one require libspec."
  [spec]
  (cond
    (symbol? spec) [{} {}]
    (sequential? spec)
    (let [[lib & opts] spec
          lib (if (and (seq? lib) (= 'quote (first lib))) (second lib) lib)
          m (apply hash-map (if (odd? (count opts)) (butlast opts) opts))]
      (if (symbol? lib)
        [(if-let [a (:as m)] {(str a) (str lib)} {})
         (if (sequential? (:refer m)) (into {} (map (fn [s] [(str s) (str lib)]) (:refer m))) {})]
        [{} {}]))
    :else [{} {}]))

(defn- unquote* [x] (if (and (seq? x) (= 'quote (first x))) (second x) x))

(defn- file-env
  "Aliases and refers declared anywhere in FORMS (ns or top-level require)."
  [forms]
  (reduce
   (fn [env form]
     (let [specs (cond
                   (and (seq? form) (= 'ns (first form)))
                   (mapcat rest (filter #(and (seq? %) (#{:require :use} (first %))) form))
                   (and (seq? form) (= 'require (first form))) (map unquote* (rest form))
                   :else nil)]
       (reduce (fn [env s] (let [[a r] (libspec-aliases s)] (-> env (update :alias merge a) (update :refer merge r))))
               env specs)))
   {:alias {"str" "clojure.string"} :refer {}} forms))

(defn- classify
  "The key one symbol counts under, or nil."
  [env sym]
  (let [ns (namespace sym) n (name sym)]
    (cond
      (contains? specials sym) [:special n]
      (and ns (re-matches #"[A-Z].*|.*\.[A-Z].*" ns)) [:interop (str ns "/" n)]
      ns [:var (str (get-in env [:alias ns] ns) "/" n)]
      (and (str/starts-with? n ".") (> (count n) 1) (not= n "..")) [:interop n]
      (and (str/ends-with? n ".") (re-matches #"[A-Z].*|.*\.[A-Z].*" n)) [:interop n]
      (get-in env [:refer n]) [:var (str (get-in env [:refer n]) "/" n)]
      (core-publics n) [:var (str "clojure.core/" n)]
      :else nil)))

(defn- walk-symbols [form f]
  (let [stack (java.util.ArrayDeque.)]
    (.push stack form)
    (loop [steps 0]
      (assert (< steps 10000000))
      (when-not (.isEmpty stack)
        (let [x (.pop stack)]
          (cond
            (symbol? x) (f x)
            (map? x) (doseq [kv x] (some->> (key kv) (.push stack)) (some->> (val kv) (.push stack)))
            (coll? x) (doseq [y x :when (some? y)] (.push stack y))))
        (recur (inc steps))))))

(defn scan [roots]
  (let [files (source-files roots)
        counts (volatile! {}) file-sets (volatile! {}) unreadable (volatile! [])]
    (doseq [f files]
      (let [forms (read-forms f)]
        (if (= ::unreadable forms)
          (vswap! unreadable conj f)
          (let [env (file-env forms) seen (volatile! #{})]
            (doseq [form forms]
              (walk-symbols form (fn [s] (when-let [k (classify env s)]
                                           (vswap! counts update k (fnil inc 0))
                                           (vswap! seen conj k)))))
            (doseq [k @seen] (vswap! file-sets update k (fnil inc 0)))))))
    {:files (count files) :unreadable @unreadable :counts @counts :file-counts @file-sets}))

(defn- coverage-points
  "How many distinct vars cover each share of all var occurrences."
  [ranked]
  (let [total (reduce + (map second ranked))]
    (into (sorted-map)
          (for [share [0.5 0.8 0.9 0.95 0.99 1.0]]
            [share (inc (count (take-while #(< % (* share total)) (reductions + (map second ranked)))))]))))

(defn builtin-namespaces
  "Which of NSS a bare bb, run from an empty folder with no classpath, can
  require: the namespaces bb itself provides."
  [nss]
  (let [dir (str (fs/create-temp-dir {:prefix "snabb-usage"}))
        code (str "(prn (vec (filter #(try (require (symbol %)) true (catch Throwable _ false)) " (pr-str (vec nss)) ")))")
        r (babashka.process/shell {:dir dir :out :string :err :string :extra-env {"BABASHKA_CLASSPATH" ""}} "bb" "-e" code)]
    (fs/delete-tree dir)
    (set (edn/read-string (:out r)))))

(defn report [{:keys [counts file-counts] :as s}]
  (let [by-kind (group-by (comp first key) counts)
        rank (fn [kind] (->> (get by-kind kind) (map (fn [[[_ n] c]] [n c (get file-counts [kind n])])) (sort-by (comp - second)) vec))
        ns-of (fn [v] (first (str/split v #"/" 2)))
        all-vars (rank :var)
        builtin (builtin-namespaces (distinct (map (comp ns-of first) all-vars)))
        vars (filterv (comp builtin ns-of first) all-vars)]
    {:files (:files s)
     :unreadable (count (:unreadable s))
     :builtin-namespaces (vec (sort builtin))
     :distinct-vars (count vars)
     :var-occurrences (reduce + (map second vars))
     :vars-to-cover (coverage-points vars)
     :namespaces (->> vars (group-by (comp ns-of first))
                      (map (fn [[ns vs]] [ns {:vars (count vs) :uses (reduce + (map second vs))}]))
                      (sort-by (comp - :uses second)) vec)
     :specials (rank :special)
     :vars vars
     :interop (vec (take 300 (rank :interop)))}))

(defn -main [& args]
  (let [roots (roots args)
        r (report (scan roots))]
    (fs/create-dirs "usage")
    (spit "usage/usage.edn"
          (str ";; Built-in use across " (count roots) " source trees, by snabb usage on " (java.time.LocalDate/now) ".\n"
               ";; Only vars of namespaces bb itself provides count. Each entry is [name occurrences files]. :vars-to-cover maps a share of all var\n"
               ";; occurrences to how many distinct vars, most used first, reach it.\n"
               (with-out-str (pp/pprint r))))
    (println (select-keys r [:files :unreadable :distinct-vars :var-occurrences :vars-to-cover]))
    (println "top namespaces" (take 25 (:namespaces r)))))
