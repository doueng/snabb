;; babashka.tasks and the task runner behind `bb TASK`, `bb run TASK` and
;; `bb tasks`, as bb's babashka.impl.tasks does it: the top-level and every
;; task's :requires in user, then :init, then each task of the target's
;; :depends order (each once, dependencies first) def'd in user under its
;; name, its body run with *task* bound to its map. Not here: :parallel
;; (tasks run one after another), :enter and :leave, :extra-paths and
;; :extra-deps, the `clojure` task (no JVM), and babashka.cli's :cmd and
;; :exec-fn dispatch; exec parses `--key value` and `:key value` pairs only.
(ns babashka.tasks
  (:require [babashka.process :as p]
            [clojure.string :as str]))

(def ^:dynamic *task* nil)
(def ^:dynamic *-log-level* :error)
(def current-state (atom {}))

(defn current-task
  "The running task's map: its bb.edn entry with :name."
  []
  *task*)

(defn- log-info [& strs]
  (when (identical? :info *-log-level*)
    (binding [*out* *err*]
      (println (format "[bb %s]" (:name *task*)) (str/join " " strs)))))

(defn- handle-non-zero [proc opts]
  (when proc
    (when-let [proc (deref proc)]
      (let [exit-code (:exit proc)
            continue (:continue opts)
            continue? (if continue
                        (or (true? continue) (continue proc))
                        (zero? exit-code))
            info {:proc proc :task *task* :babashka/exit exit-code}]
        (if continue?
          proc
          (if-let [err-fn (:error-fn opts)]
            (err-fn info)
            (throw (ex-info (str "Error while executing task: " (:name *task*)) info))))))))

(def ^:private default-opts
  {:in :inherit :out :inherit :err :inherit :shutdown p/destroy-tree})

(defn shell
  "babashka.process/shell for tasks: a non-zero exit ends bb with that
  code and 'Error while executing task: NAME', unless :continue says not."
  [& args]
  (let [{:keys [prev cmd opts]} (p/parse-args args)
        opts (merge default-opts opts)]
    (binding [*-log-level* (or (:log-level opts) *-log-level*)]
      (apply log-info args)
      (handle-non-zero (p/process* {:opts opts :cmd cmd :prev prev}) opts))))

(defn clojure
  "bb runs the JVM's clojure here; snabb has no JVM."
  [& _]
  (throw (ex-info "babashka.tasks/clojure is not supported by snabb (no JVM)" {:babashka/exit 1})))

;; The bb.edn the runner read: {:tasks ... :order [the tasks map's keys]
;; :path}. `tasks` lists them in the file's order, as bb does.
(def ^:private config (atom nil))

(defn- key-order
  "The symbols naming tasks in bb.edn's source, in the order written: bb's
  babashka.impl.tasks/key-order, over rewrite-clj."
  [edn]
  (require 'rewrite-clj.parser 'rewrite-clj.node 'rewrite-clj.zip)
  (let [parse-string-all (resolve 'rewrite-clj.parser/parse-string-all)
        tag (resolve 'rewrite-clj.node/tag)
        z (fn [f] @(resolve (symbol "rewrite-clj.zip" (name f))))
        forms (parse-string-all edn)
        the-map (some #(when (= :map (tag %)) %) (:children forms))
        loc (-> ((z 'edn) the-map) ((z 'down)) ((z 'find-value) :tasks) ((z 'right)) ((z 'down)))]
    (into []
          (comp (take-nth 2)
                (take-while #(not ((z 'end?) %)))
                (filter (z 'sexpr-able?))
                (map (z 'sexpr))
                (filter symbol?))
          (iterate (z 'right) loc))))

(defn- task-map [tasks name]
  (let [t (get tasks name)]
    (if (map? t) (assoc t :name name) {:name name :task t})))

(defn- target-order
  "name's :depends closure, dependencies first, each once."
  [tasks name]
  (loop [todo [[name false]] seen #{} out [] path #{}]
    (if-let [[n expanded?] (peek todo)]
      (let [todo (pop todo)]
        (cond
          expanded? (recur todo seen (conj out n) (disj path n))
          (seen n) (recur todo seen out path)
          (path n) (throw (ex-info (str "Cyclic task: " n) {:babashka/exit 1}))
          (not (contains? tasks n))
          (throw (ex-info (str "No such task: " n) {:babashka/exit 1}))
          :else (let [deps (:depends (task-map tasks n))]
                  (recur (into (conj todo [n true]) (map (fn [d] [d false]) (reverse deps)))
                         (conj seen n) out (conj path n)))))
      out)))

(defn- in-user [form]
  (binding [*ns* (the-ns 'user)]
    (eval form)))

(defn- run* [name]
  (let [tasks (:tasks @config)
        order (target-order tasks name)
        tms (map #(task-map tasks %) order)
        reqs (concat (:requires tasks) (mapcat :requires tms))]
    (in-user '(refer 'babashka.tasks :exclude '[-config! -task? -list-tasks -run-task]))
    (when (seq reqs)
      (in-user (cons 'require (map (fn [r] (list 'quote r)) reqs))))
    (when-let [init (:init tasks)]
      (in-user init))
    (reduce (fn [_ tm]
              (in-user (list 'def (:name tm)
                             (list 'binding ['babashka.tasks/*task* (list 'quote tm)]
                                   (:task tm)))))
            nil tms)
    @(ns-resolve 'user name)))

(defn run
  "Runs task name, with its :depends first."
  ([name] (run name nil))
  ([name _opts] (run* (symbol name))))

(defn- coerce [s]
  (cond (re-matches #"-?\d+" s) (parse-long s)
        (re-matches #"-?\d+\.\d+" s) (parse-double s)
        (= s "true") true
        (= s "false") false
        :else s))

(defn- parse-opts [args]
  (loop [args args m {}]
    (if-let [[a & more] (seq args)]
      (if-let [k (or (second (re-matches #"--(.+)" a)) (second (re-matches #":(.+)" a)))]
        (if (or (empty? more) (str/starts-with? (first more) "-") (str/starts-with? (first more) ":"))
          (recur more (assoc m (keyword k) true))
          (recur (rest more) (assoc m (keyword k) (coerce (first more)))))
        (recur more m))
      m)))

(defn exec
  "Calls the fn sym names with *command-line-args* parsed into options,
  merged over the task's and the fn's :exec-args."
  ([sym] (exec sym nil))
  ([sym extra]
   (let [v (requiring-resolve sym)
         _ (when-not v
             (throw (ex-info (str "Could not resolve sym to a function: " sym) {:babashka/exit 1})))
         m (meta v)]
     (v (merge (:exec-args (:org.babashka/cli (meta (:ns m))))
               (:exec-args (:org.babashka/cli m))
               (:exec-args *task*)
               (:exec-args extra)
               (parse-opts *command-line-args*))))))

;; The runner, called by main.zig.

(defn -config!
  "Notes the bb.edn at path for the runner. True when it has :tasks."
  [path cfg]
  (let [order (keys (:tasks cfg))
        tasks (reduce-kv (fn [m k v]
                           (if (and (symbol? k) (map? v) (vector? (:doc v)))
                             (assoc m k (update v :doc #(str/join "\n" %)))
                             (assoc m k v)))
                         {} (:tasks cfg))]
    (reset! config {:tasks tasks :order order :path path})
    (boolean (seq tasks))))

(defn -task?
  [name]
  (contains? (:tasks @config) (symbol name)))

(defn -list-tasks []
  (let [tasks (:tasks @config)
        names (->> (or (try (some-> (:path @config) str slurp key-order not-empty)
                            (catch Exception _ nil))
                       (:order @config))
                   (filter symbol?)
                   (map str)
                   (remove #(str/starts-with? % "-"))
                   (remove #(:private (get tasks (symbol %)))))]
    (if (seq names)
      (let [fmt (str "%1$-" (apply max (map count names)) "s")]
        (println "The following tasks are available:")
        (println)
        (doseq [k names
                :let [t (get tasks (symbol k))
                      d (when (map? t) (:doc t))]]
          (println (str (format fmt k)
                        (when d (str "  " (first (str/split-lines d))))))))
      (println "No tasks found."))))

(defn -run-task [name]
  (if (-task? name)
    (do (run* (symbol name)) nil)
    (throw (ex-info (str "No such task: " name) {:babashka/exit 1}))))
