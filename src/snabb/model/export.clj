(ns snabb.model.export
  "Turn a core-subset Clojure form into the node table of
  model/quint/eval.qnt, and bb's answer for it into the Quint value the
  machine must reach. Macros of the subset (when, and, or) are expanded here
  as Clojure expands them, so this file is also the subset's macroexpansion."
  (:require [clojure.string :as str]))

(def nodes-max 2000)

(def prims '#{+ - * < = not inc ex-info ex-message})

(defn- q [s] (str "\"" s "\""))

(defn- node-text [{:keys [op n s a b c kids names] :or {n 0 s "" a -1 b -1 c -1 kids [] names []}}]
  (format "{ op: %s, n: %d, s: %s, a: %d, b: %d, c: %d, kids: [%s], names: [%s] }"
          (q op) n (q s) a b c (str/join ", " kids) (str/join ", " (map q names))))

(defn expand
  "One macro step of the subset, or the form itself."
  [form gensym!]
  (if-not (seq? form) form
          (let [[h & args] form]
            (case h
              when (list 'if (first args) (cons 'do (rest args)) nil)
              and (cond (empty? args) true
                        (= 1 (count args)) (first args)
                        :else (let [t (gensym!)] (list 'let [t (first args)] (list 'if t (cons 'and (rest args)) t))))
              or (cond (empty? args) nil
                       (= 1 (count args)) (first args)
                       :else (let [t (gensym!)] (list 'let [t (first args)] (list 'if t t (cons 'or (rest args))))))
              form))))

(defn table
  "[root nodes] for FORM: nodes is a vector of node maps, ids are indexes."
  [form]
  (let [nodes (volatile! []) counter (volatile! 0)
        gensym! (fn [] (symbol (str "t__" (vswap! counter inc))))
        add! (fn [n] (assert (< (count @nodes) nodes-max)) (vswap! nodes conj n) (dec (count @nodes)))
        body (fn [go xs] (if (= 1 (count xs)) (go (first xs)) (go (cons 'do xs))))]
    (letfn [(go [f]
              (let [f (loop [f f n 0]
                        (assert (< n 100) "macro expansion does not settle")
                        (let [g (expand f gensym!)] (if (identical? f g) f (recur g (inc n)))))]
                (cond
                  (int? f) (add! {:op "int" :n f})
                  (string? f) (add! {:op "str" :s f})
                  (keyword? f) (add! {:op "kw" :s (str f)})
                  (nil? f) (add! {:op "nil"})
                  (boolean? f) (add! {:op "bool" :n (if f 1 0)})
                  (symbol? f) (add! {:op "local" :s (name f)})
                  (map? f) (add! {:op "nil"})  ; the data map of ex-info, unused by the subset
                  (seq? f)
                  (let [[h & args] f]
                    (case h
                      if (let [[c t e] args] (add! {:op "if" :a (go c) :b (go t) :c (if (= 3 (count args)) (go e) -1)}))
                      do (add! {:op "do" :kids (mapv go args)})
                      (let loop) (let [[bv & bs] args pairs (partition 2 bv)]
                                   (add! {:op (name h) :names (mapv (comp name first) pairs)
                                          :kids (mapv (comp go second) pairs) :a (body go bs)}))
                      fn (let [[nm & more] args [nm params bs] (if (symbol? nm) [nm (first more) (rest more)] [nil nm more])]
                           (add! {:op "fn" :s (if nm (name nm) "") :names (mapv name params) :a (body go bs)}))
                      recur (add! {:op "recur" :kids (mapv go args)})
                      throw (add! {:op "throw" :a (go (first args))})
                      println (add! {:op "println" :kids (mapv go args)})
                      try (let [catch (first (filter #(and (seq? %) (= 'catch (first %))) args))
                                fin (first (filter #(and (seq? %) (= 'finally (first %))) args))
                                bs (remove #(and (seq? %) ('#{catch finally} (first %))) args)]
                            (add! {:op "try" :a (body go bs)
                                   :s (if catch (name (nth catch 2)) "")
                                   :b (if catch (body go (drop 3 catch)) -1)
                                   :c (if fin (body go (rest fin)) -1)}))
                      (if (prims h)
                        (add! {:op "prim" :s (name h) :kids (mapv go args)})
                        (add! {:op "call" :a (go h) :kids (mapv go args)}))))
                  :else (throw (ex-info "outside the subset" {:form f})))))]
      (let [root (go form)] [root @nodes]))))

(defn prog-text
  "A Quint Prog literal for FORM, and its root id."
  [form]
  (let [[root nodes] (table form)]
    [root (str "Map(" (str/join ",\n    " (map-indexed (fn [i n] (str i " -> " (node-text n))) nodes)) ")")]))

(defn- token-val
  "The Quint Val one printed word of println output stands for. The
  generator keeps strings to words that cannot be read as anything else."
  [w]
  (cond (re-matches #"-?\d+" w) (str "VInt(" w ")")
        (= w "nil") "VNil"
        (#{"true" "false"} w) (str "VBool(" w ")")
        (str/starts-with? w ":") (str "VKw(" (q w) ")")
        :else (str "VStr(" (q w) ")")))

(defn- value-val
  "The Quint Val for bb's printed value, or nil when the subset has none."
  [s]
  (cond (re-matches #"-?\d+" s) (str "VInt(" s ")")
        (= s "nil") "VNil"
        (#{"true" "false"} s) (str "VBool(" s ")")
        (re-matches #":[a-z-]+" s) (str "VKw(" (q s) ")")
        (re-matches #"\"[a-z]*\"" s) (str "VStr(" s ")")
        :else nil))

(defn expectation
  "A Quint boolean: the machine finished with bb's OUTCOME."
  [{:keys [value err-msg out]}]
  (let [lines (if (str/blank? out) [] (str/split-lines out))
        out-text (str "[" (str/join ", " (map (fn [l] (str "[" (str/join ", " (map token-val (str/split l #" "))) "]")) lines)) "]")
        ctl (cond value (if-let [v (value-val value)] (str "m.ctl == Ret(" v ")") "isClo(m.ctl)")
                  err-msg (str "m.ctl == Raise(VExc(" (q err-msg) "))"))]
    (str "m.stack == [] and " ctl " and m.out == " out-text)))
