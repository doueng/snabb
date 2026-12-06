; clojure.core's Clojure part for snabb, loaded at start into clojure.core.
; The natives (runtime/builtins.zig and lib_*.zig) are already defined; this
; file adds the macros and the long tail. Until destructure is defined, the
; code below uses only fn*, let* and loop*.

(def defmacro
  (fn* defmacro [&form &env name & decl]
    (let* [doc (if (string? (first decl)) (first decl) nil)
           decl (if doc (next decl) decl)
           attr (if (map? (first decl)) (first decl) nil)
           decl (if attr (next decl) decl)
           arities (if (vector? (first decl)) (list decl) decl)
           add-env (fn* [arity] (cons (vec (list* '&form '&env (first arity))) (rest arity)))]
      (list 'do
            (list 'def (with-meta name (if doc {:doc doc} nil)) (cons 'fn* (cons name (map add-env arities))))
            (list 'snabb.impl/set-macro* (list 'var name))
            (list 'var name)))))
(snabb.impl/set-macro* (var defmacro))

(defmacro comment [& body] nil)
(defmacro when [test & body] (list 'if test (cons 'do body)))
(defmacro when-not [test & body] (list 'if test nil (cons 'do body)))
(defmacro if-not ([test then] (list 'if test nil then)) ([test then else] (list 'if test else then)))
(defmacro fn [& sigs] (cons 'fn* sigs))
(defmacro let [bindings & body] (cons 'let* (cons bindings body)))
(defmacro loop [bindings & body] (cons 'loop* (cons bindings body)))
(defmacro defn [name & fdecl]
  (let* [doc (if (string? (first fdecl)) (first fdecl) nil)
         fdecl (if doc (next fdecl) fdecl)]
    (list 'def name (cons 'fn* (cons name fdecl)))))

(defmacro cond [& clauses]
  (when clauses
    (if (next clauses)
      (list 'if (first clauses) (second clauses) (cons 'clojure.core/cond (next (next clauses))))
      (throw (new IllegalArgumentException "cond requires an even number of forms")))))

(defmacro and
  ([] true)
  ([x] x)
  ([x & next]
   (let* [g (gensym "and__")]
     (list 'let* [g x] (list 'if g (cons 'clojure.core/and next) g)))))

(defmacro or
  ([] nil)
  ([x] x)
  ([x & next]
   (let* [g (gensym "or__")]
     (list 'let* [g x] (list 'if g g (cons 'clojure.core/or next))))))

(defmacro lazy-seq [& body] (list 'snabb.impl/lazy-seq* (list* 'fn* [] body)))
(defmacro delay [& body] (list 'snabb.impl/delay* (list* 'fn* [] body)))
(def merge-meta* (fn* [a b] (if a (if b (reduce (fn* [m e] (assoc m (key e) (val e))) a b) a) b)))
(def vary-meta* (fn* [x m] (with-meta x (merge-meta* (meta x) m))))
(defmacro declare [& names] (cons 'do (map (fn* [n] (list 'def (vary-meta* n {:declared true}))) names)))

(defn identity [x] x)
(defn ffirst [x] (first (first x)))
(defn nfirst [x] (next (first x)))
(defn fnext [x] (first (next x)))
(defn nnext [x] (next (next x)))
(defn boolean [x] (if x true false))
(defn constantly [x] (fn* [& args] x))
(defn complement [f]
  (fn* ([] (not (f))) ([x] (not (f x))) ([x y] (not (f x y))) ([x y & zs] (not (apply f x y zs)))))
(defn any? [x] true)
(defn bytes? [x] (instance? (class (byte-array 0)) x))
(defn nat-int? [x] (and (int? x) (not (neg? x))))
(defn pos-int? [x] (and (int? x) (pos? x)))
(defn neg-int? [x] (and (int? x) (neg? x)))
(defn not-empty [coll] (when (seq coll) coll))
(defn vary-meta [obj f & args] (with-meta obj (apply f (meta obj) args)))
(defn alter-meta! [ref f & args] (reset-meta! ref (apply f (meta ref) args)))

(defn spread [arglist]
  (cond (nil? arglist) nil
        (nil? (next arglist)) (seq (first arglist))
        :else (cons (first arglist) (spread (next arglist)))))

(defn reverse [coll] (reduce conj () coll))
(defn butlast [s] (loop* [ret [] s s] (if (next s) (recur (conj ret (first s)) (next s)) (seq ret))))
(defn mapv
  ([f coll] (persistent! (reduce (fn* [v o] (conj! v (f o))) (transient []) coll)))
  ([f c1 c2] (into [] (map f c1 c2)))
  ([f c1 c2 c3] (into [] (map f c1 c2 c3)))
  ([f c1 c2 c3 & colls] (into [] (apply map f c1 c2 c3 colls))))
(defn filterv [pred coll] (persistent! (reduce (fn* [v o] (if (pred o) (conj! v o) v)) (transient []) coll)))

(defn mapcat
  ([f] (comp (map f) cat))
  ([f & colls] (apply concat (apply map f colls))))

(defn every-pred [& ps]
  (fn* [& args] (every? (fn* [p] (every? p args)) ps)))
(defn some-fn [& ps]
  (fn* [& args] (some (fn* [p] (some p args)) ps)))

(defn comp
  ([] identity)
  ([f] f)
  ([f g] (fn* ([] (f (g))) ([x] (f (g x))) ([x y] (f (g x y))) ([x y z] (f (g x y z))) ([x y z & args] (f (apply g x y z args)))))
  ([f g & fs] (reduce comp (list* f g fs))))

(defn partial
  ([f] f)
  ([f a] (fn* ([] (f a)) ([x] (f a x)) ([x y] (f a x y)) ([x y z] (f a x y z)) ([x y z & args] (apply f a x y z args))))
  ([f a b] (fn* ([] (f a b)) ([x] (f a b x)) ([x y] (f a b x y)) ([x y z & args] (apply f a b x y z args))))
  ([f a b c] (fn* ([] (f a b c)) ([x] (f a b c x)) ([x & args] (apply f a b c x args))))
  ([f a b c & more] (fn* [& args] (apply f a b c (concat more args)))))

(defn juxt
  ([f] (fn* ([] [(f)]) ([x] [(f x)]) ([x y] [(f x y)]) ([x y & args] [(apply f x y args)])))
  ([f g] (fn* ([] [(f) (g)]) ([x] [(f x) (g x)]) ([x y] [(f x y) (g x y)]) ([x y & args] [(apply f x y args) (apply g x y args)])))
  ([f g & fs] (let* [fs (list* f g fs)] (fn* [& args] (reduce (fn* [acc f] (conj acc (apply f args))) [] fs)))))

(defn fnil
  ([f x] (fn* ([a] (f (if (nil? a) x a))) ([a b] (f (if (nil? a) x a) b)) ([a b c] (f (if (nil? a) x a) b c)) ([a b c & ds] (apply f (if (nil? a) x a) b c ds))))
  ([f x y] (fn* ([a b] (f (if (nil? a) x a) (if (nil? b) y b))) ([a b c] (f (if (nil? a) x a) (if (nil? b) y b) c)) ([a b c & ds] (apply f (if (nil? a) x a) (if (nil? b) y b) c ds))))
  ([f x y z] (fn* ([a b] (f (if (nil? a) x a) (if (nil? b) y b))) ([a b c] (f (if (nil? a) x a) (if (nil? b) y b) (if (nil? c) z c))) ([a b c & ds] (apply f (if (nil? a) x a) (if (nil? b) y b) (if (nil? c) z c) ds)))))

(defn partition
  ([n coll] (partition n n coll))
  ([n step coll]
   (lazy-seq
     (let* [s (seq coll)]
       (when s
         (let* [p (doall (take n s))]
           (when (= n (count p))
             (cons p (partition n step (nthrest s step)))))))))
  ([n step pad coll]
   (lazy-seq
     (let* [s (seq coll)]
       (when s
         (let* [p (doall (take n s))]
           (if (= n (count p))
             (cons p (partition n step pad (nthrest s step)))
             (list (take n (concat p pad))))))))))

(defmacro -> [x & forms]
  (loop* [x x forms forms]
    (if forms
      (let* [form (first forms)
             threaded (if (seq? form)
                        (with-meta (concat (list (first form) x) (next form)) (meta form))
                        (list form x))]
        (recur threaded (next forms)))
      x)))

(defmacro ->> [x & forms]
  (loop* [x x forms forms]
    (if forms
      (let* [form (first forms)
             threaded (if (seq? form)
                        (with-meta (concat (list (first form)) (next form) (list x)) (meta form))
                        (list form x))]
        (recur threaded (next forms)))
      x)))

(def vswap!* (fn* [v f] (vreset! v (f @v))))
(defn take-nth
  ([n] (fn* [rf] (let* [iv (volatile! -1)] (fn* ([] (rf)) ([result] (rf result)) ([result input] (let* [i (vswap!* iv inc)] (if (zero? (rem i n)) (rf result input) result)))))))
  ([n coll] (lazy-seq (let [s (seq coll)] (when s (cons (first s) (take-nth n (drop n s))))))))
(defn interleave
  ([] ())
  ([c1] (lazy-seq c1))
  ([c1 c2] (lazy-seq (let [s1 (seq c1) s2 (seq c2)] (when (and s1 s2) (cons (first s1) (cons (first s2) (interleave (rest s1) (rest s2))))))))
  ([c1 c2 & colls] (lazy-seq (let [ss (map seq (conj colls c2 c1))] (when (every? identity ss) (concat (map first ss) (apply interleave (map rest ss))))))))

;; ---------------------------------------------------------------- destructuring

(def destructure-map*
  (fn* [x]
    (if (seq? x)
      (if (next x)
        (loop* [m {} s (seq x)]
          (if s
            (if (next s)
              (recur (assoc m (first s) (second s)) (nnext s))
              (if (map? (first s)) (reduce (fn* [m e] (assoc m (key e) (val e))) m (first s))
                (throw (new IllegalArgumentException (str "No value supplied for key: " (pr-str (first s)))))))
            m))
        (if (seq x) (first x) {}))
      x)))

(def seq-to-map-for-destructuring (fn* seq-to-map-for-destructuring [s] (destructure-map* s)))

;; bb 1.13's map destructuring, ported from SCI's sci.impl.destructure
;; (Clojure's destructure plus :keys!/:syms!/:strs! required keys, keys
;; after & in a directive, :all, :select, :excess and :missing).
(def req!
  (fn* [m k]
    (if (contains? m k) (get m k)
      (throw (new IllegalArgumentException (str "Missing required key: " (pr-str k)))))))

(def destructure-error* (fn* [msg] (throw (new Exception msg))))

(def destructure-dir*
  (fn* [mk]
    (let* [n (name mk)]
      (cond (and (>= (count n) 4) (= "keys" (subs n 0 4))) :keys
            (and (>= (count n) 4) (= "syms" (subs n 0 4))) :syms
            (and (>= (count n) 4) (= "strs" (subs n 0 4))) :strs
            :else nil))))

(def destructure-zipmap*
  (fn* [ks vs] (loop* [m {} ks (seq ks) vs (seq vs)] (if (and ks vs) (recur (assoc m (first ks) (first vs)) (next ks) (next vs)) m))))

(def destructure-req?* (fn* [n] (= "!" (subs n (dec (count n))))))

(def destvec*
  (fn* [pb bvec b val]
    (let* [gvec (gensym "vec__")
           gseq (gensym "seq__")
           gfirst (gensym "first__")
           has-rest (some (fn* [x] (= x '&)) b)]
      (loop* [ret (let* [ret (conj bvec gvec val)]
                    (if has-rest (conj ret gseq (list 'clojure.core/seq gvec)) ret))
              n 0
              bs b
              seen-rest? false]
        (if (seq bs)
          (let* [firstb (first bs)]
            (cond
              (= firstb '&) (recur (pb ret (second bs) gseq) n (nnext bs) true)
              (= firstb :as) (pb ret (second bs) gvec)
              :else (if seen-rest?
                      (destructure-error* "Unsupported binding form, only :as can follow & parameter")
                      (recur (pb (if has-rest
                                   (conj ret gfirst (list 'clojure.core/first gseq) gseq (list 'clojure.core/next gseq))
                                   ret)
                                 firstb
                                 (if has-rest gfirst (list 'clojure.core/nth gvec n nil)))
                             (inc n) (next bs) seen-rest?))))
          ret)))))

(def destmap*
  (fn* [pb bvec b v]
    (let* [gmap (gensym "map__")
           gtemp (gensym "temp__")
           defaults (:or b)
           select (:select b)
           all (:all b)
           excess (:excess b)
           missing (:missing b)
           gnotfound (when missing (gensym "notfound__"))
           gnotfound? (when missing (gensym "notfound?__"))
           new-or-code (and defaults (or select all))
           gdefaults (when new-or-code (destructure-zipmap* (keys defaults) (map (fn* [_] (gensym "default__")) (keys defaults))))
           defexpr (fn* [k] (if gdefaults (gdefaults k) (defaults k)))
           xf (fn* [mk]
                (let* [mkns (namespace mk) d (destructure-dir* mk)]
                  (cond (= d :keys) (fn* [x] (keyword (or (namespace x) mkns) (name x)))
                        (= d :syms) (fn* [x] (list 'quote (symbol (or (namespace x) mkns) (name x))))
                        (= d :strs) str
                        :else (destructure-error* (str "Unsupported map directive: " mk)))))
           xfk (fn* [mk]
                 (let* [mkns (namespace mk)]
                   (if (and (= :keys (destructure-dir* mk)) mkns)
                     (fn* [x] (if (keyword? x) (keyword (or (namespace x) mkns) (name x)) x))
                     identity)))
           ret (reduce (fn* [ret e] (conj ret (val e) (defaults (key e)))) bvec gdefaults)
           ret (-> ret (conj gmap) (conj v)
                   (conj gmap)
                   (conj (list 'if (list 'clojure.core/seq? gmap)
                               (list 'clojure.core/seq-to-map-for-destructuring gmap)
                               gmap)))
           ret (if (:as b) (conj ret (:as b) gmap) ret)
           ret (if missing (conj ret missing nil gnotfound '(new java.lang.Object)) ret)
           bes (dissoc b :as :or :select :all :excess :missing)
           localize (fn* [bb] (if (or (symbol? bb) (keyword? bb)) (with-meta (symbol nil (name bb)) (meta bb)) bb))
           push1 (fn* [ret bb bk req?]
                   (let* [local (localize bb)
                          local-default? (contains? defaults local)
                          key-default? (contains? defaults bk)
                          bv (if (or local-default? key-default?)
                               (if (and local-default? key-default?)
                                 (destructure-error* (str "Multiple :or defaults for same key: " bk " '" local "'"))
                                 (if req?
                                   (destructure-error* (str "Can't supply default value for required key: " bk))
                                   (list 'clojure.core/get gmap bk (defexpr (if local-default? local bk)))))
                               (if req?
                                 (if missing
                                   (list 'clojure.core/get gmap bk gnotfound)
                                   (list 'clojure.core/req! gmap bk))
                                 (list 'clojure.core/get gmap bk)))
                          ident? (or (keyword? bb) (symbol? bb))]
                     (if (and req? missing)
                       (let* [ret (conj ret
                                        gtemp bv
                                        gnotfound? (list 'clojure.core/identical? gtemp gnotfound)
                                        missing (list 'if gnotfound? (list 'clojure.core/assoc missing bk nil) missing)
                                        (if ident? local gtemp) (list 'if gnotfound? nil gtemp))]
                         (if ident? ret (pb ret bb gtemp)))
                       (if ident?
                         (conj ret local bv)
                         (pb ret bb bv)))))
           retsel
           (loop* [ret ret sel [] bes (seq bes) b->k {} subs nil suba nil subexcess nil submissing nil]
             (if (seq bes)
               (let* [be (first bes) bb (key be) bk (val be)]
                 (if (keyword? bb)
                   (let* [dir bb
                          tr (xf bb)
                          trk (xfk bb)
                          nm (name bb)
                          req? (destructure-req?* nm)
                          retsel
                          (loop* [ret ret sel sel bbs (seq bk) preamp? true b->k b->k]
                            (if (seq bbs)
                              (let* [bb (first bbs)]
                                (if (= bb '&)
                                  (if preamp?
                                    (recur ret sel (next bbs) false b->k)
                                    (destructure-error* (str "& can only appear once in " dir)))
                                  (let* [_ (when (and (not preamp?) (symbol? bb))
                                             (destructure-error* (str "'" bb "' - binding symbols can only appear before '&', use keys after")))
                                         bk (if preamp? (tr bb) (trk bb))]
                                    (recur (if (or preamp? req?)
                                             (push1 ret (if preamp? bb gtemp) bk req?)
                                             ret)
                                           (if (some (fn* [x] (= x bk)) sel) sel (conj sel bk))
                                           (next bbs) preamp?
                                           (if preamp? (assoc b->k (localize bb) bk) b->k)))))
                              [ret sel b->k]))]
                     (recur (nth retsel 0) (nth retsel 1) (next bes) (nth retsel 2) subs suba subexcess submissing))
                   (let* [subsel? (and select (map? bb))
                          bb (if (or (not subsel?) (:select bb)) bb (assoc bb :select (gensym "select__")))
                          subs (if subsel? (assoc subs bk (:select bb)) subs)
                          suball? (and all (map? bb))
                          bb (if (or (not suball?) (:all bb)) bb (assoc bb :all (gensym "all__")))
                          suba (if suball? (assoc suba bk (:all bb)) suba)
                          subexcess? (and excess (map? bb))
                          bb (if (or (not subexcess?) (:excess bb)) bb (assoc bb :excess (gensym "excess__")))
                          subexcess (if subexcess? (assoc subexcess bk (:excess bb)) subexcess)
                          submissing? (and missing (map? bb))
                          bb (if (or (not submissing?) (:missing bb)) bb (assoc bb :missing (gensym "missing__")))
                          submissing (if submissing? (assoc submissing bk (:missing bb)) submissing)
                          b->k (if (symbol? bb) (assoc b->k bb bk) b->k)]
                     (recur (push1 ret bb bk false) (if (some (fn* [x] (= x bk)) sel) sel (conj sel bk)) (next bes) b->k subs suba subexcess submissing))))
               {:ret ret :sel sel :b->k b->k :subs subs :suba suba :subexcess subexcess :submissing submissing}))
           ret (:ret retsel) sel (:sel retsel) b->k (:b->k retsel)
           bkf (fn* [x]
                 (if (symbol? x)
                   (let* [k (b->k x)]
                     (when (and new-or-code (not k))
                       (destructure-error* (str "symbol " x " in :or does not refer to a binding")))
                     k)
                   x))
           dm (when defaults (destructure-zipmap* (map bkf (keys gdefaults)) (vals gdefaults)))
           _ (and new-or-code (not= (count (select-keys dm sel)) (count defaults))
                  (destructure-error* (str "keys " (apply disj (set (keys dm)) sel) " appear only in :or")))
           dm (if (empty? dm) nil dm)
           merged (fn* [subs] (list 'clojure.core/merge dm gmap (list 'clojure.core/some-vals subs)))
           ret (if select
                 (let* [mm (gensym "mm__")]
                   (conj ret select (list 'clojure.core/when-let [mm (merged (:subs retsel))]
                                          (list 'clojure.core/select-keys mm sel))))
                 ret)
           ret (if all (conj ret all (merged (:suba retsel))) ret)
           ret (if excess
                 (conj ret excess (list 'clojure.core/merge
                                        (list 'clojure.core/not-empty (list 'clojure.core/apply 'clojure.core/dissoc gmap sel))
                                        (list 'clojure.core/some-vals (:subexcess retsel))))
                 ret)
           ret (if missing
                 (conj ret missing (list 'clojure.core/merge missing (list 'clojure.core/some-vals (:submissing retsel))))
                 ret)]
      ret)))

(defn destructure [bindings]
  (let* [bents (partition 2 bindings)
         pb (fn* pb [bvec b v]
              (cond
                (symbol? b) (-> bvec (conj (if (namespace b) (symbol (name b)) b)) (conj v))
                (keyword? b) (-> bvec (conj (symbol (name b))) (conj v))
                (vector? b) (destvec* pb bvec b v)
                (map? b) (destmap* pb bvec b v)
                :else (destructure-error* (str "Unsupported binding form: " b))))
         process-entry (fn* [bvec b] (pb bvec (first b) (second b)))]
    (if (every? symbol? (map first bents))
      bindings
      (let* [kwbs (seq (filter (fn* [e] (keyword? (first e))) bents))]
        (if kwbs
          (destructure-error* (str "Unsupported binding key: " (ffirst kwbs)))
          (reduce process-entry [] bents))))))

(defmacro let [bindings & body]
  (when-not (vector? bindings) (throw (ex-info "let requires a vector for its binding" {:type :sci/error})))
  (when-not (even? (count bindings)) (throw (ex-info "let requires an even number of forms in binding vector" {:type :sci/error})))
  (list* 'let* (destructure bindings) body))

(defn maybe-destructured* [params body]
  (if (every? symbol? params)
    (cons params body)
    (loop* [params params new-params (with-meta [] (meta params)) lets []]
      (if params
        (if (symbol? (first params))
          (recur (next params) (conj new-params (first params)) lets)
          (let* [gparam (gensym "p__")]
            (recur (next params) (conj new-params gparam) (-> lets (conj (first params)) (conj gparam)))))
        (list new-params (list* 'clojure.core/let lets body))))))

(defn fn-arity* [sig]
  (let* [params (first sig)
         _ (when-not (vector? params)
             (throw (ex-info (cond (seq? (first sig)) (str "Parameter declaration " (first (first sig)) " should be a vector")
                                   (empty? sig) "Parameter declaration  should be a vector"
                                   :else "Parameter declaration missing") {:type :sci/error})))
         body (next sig)
         conds (when (and (next body) (map? (first body))) (first body))
         body (if conds (next body) body)
         pre (:pre conds)
         post (:post conds)
         body (if post (list (list* 'clojure.core/let ['% (if (next body) (cons 'do body) (first body))]
                                    (concat (map (fn* [c] (list 'clojure.core/assert c)) post) '(%))))
                body)
         body (if pre (concat (map (fn* [c] (list 'clojure.core/assert c)) pre) body) body)]
    (maybe-destructured* params body)))

(defmacro fn [& sigs]
  (let* [name (if (symbol? (first sigs)) (first sigs) nil)
         sigs (if name (next sigs) sigs)
         sigs (if (vector? (first sigs)) (list sigs) (if (seq? (first sigs)) sigs (throw (ex-info (if (nil? (first sigs)) "Parameter declaration missing" (str "Parameter declaration " (first sigs) " should be a vector")) {:type :sci/error}))))
         new-sigs (map fn-arity* sigs)]
    (with-meta (if name (list* 'fn* name new-sigs) (cons 'fn* new-sigs)) (meta &form))))

;; defmacro again, now that fn destructures its parameters.
(def defmacro
  (fn* defmacro [&form &env name & decl]
    (let* [doc (if (string? (first decl)) (first decl) nil)
           decl (if doc (next decl) decl)
           attr (if (map? (first decl)) (first decl) nil)
           decl (if attr (next decl) decl)
           arities (if (vector? (first decl)) (list decl) decl)
           add-env (fn* [arity] (cons (vec (list* '&form '&env (first arity))) (rest arity)))]
      (list 'do
            (list 'def (with-meta name (merge-meta* (merge-meta* (assoc (assoc (or (meta name) {}) :macro true) :arglists (list 'quote (map first arities))) (if doc {:doc doc} nil)) attr)) (cons 'clojure.core/fn (cons name (map add-env arities))))
            (list 'snabb.impl/set-macro* (list 'var name))
            (list 'var name)))))
(snabb.impl/set-macro* (var defmacro))

(defmacro loop [bindings & body]
  (when-not (vector? bindings) (throw (ex-info "let requires a vector for its binding" {:type :sci/error})))
  (when-not (even? (count bindings)) (throw (ex-info "let requires an even number of forms in binding vector" {:type :sci/error})))
  (let* [db (destructure bindings)]
    (if (= db bindings)
      (list* 'loop* bindings body)
      (let* [vs (take-nth 2 (drop 1 bindings))
             bs (take-nth 2 bindings)
             gs (map (fn* [b] (if (symbol? b) b (gensym))) bs)
             bfs (reduce (fn* [ret bvg]
                           (let* [b (first bvg) v (second bvg) g (nth bvg 2)]
                             (if (symbol? b) (conj ret g v) (conj ret g v b g))))
                         [] (map vector bs vs gs))]
        (list 'clojure.core/let bfs
              (list* 'loop* (vec (interleave gs gs))
                     (list (list* 'clojure.core/let (vec (interleave bs gs)) body))))))))

(defmacro defn [name & fdecl]
  (when-not (symbol? name) (throw (new IllegalArgumentException "First argument to defn must be a symbol")))
  (let [doc (when (string? (first fdecl)) (first fdecl))
        fdecl (if doc (next fdecl) fdecl)
        attr (when (map? (first fdecl)) (first fdecl))
        fdecl (if attr (next fdecl) fdecl)
        fdecl (if (vector? (first fdecl)) (list fdecl) fdecl)
        attr2 (when (map? (last fdecl)) (last fdecl))
        fdecl (if attr2 (butlast fdecl) fdecl)
        ;; Clojure's order: the name's metadata, :arglists, :doc, the attr maps.
        m (merge-meta* (merge-meta* (merge-meta* (assoc (or (meta name) {}) :arglists (list 'quote (map first fdecl))) (if doc {:doc doc} nil)) attr) attr2)]
    (list 'def (with-meta name m) (with-meta (cons 'clojure.core/fn (cons name fdecl)) (meta &form)))))

(defmacro defn- [name & decls]
  (list* 'clojure.core/defn (vary-meta name assoc :private true) decls))

(defmacro definline
  "A function whose body is the expansion of EXPR, a template over ARGS, as
  Clojure's definline makes it."
  [name & decl]
  (let [[pre [args expr]] (split-with (comp not vector?) decl)]
    (list* 'clojure.core/defn name (concat pre [args (apply (eval (list 'clojure.core/fn args expr)) args)]))))


;; ---------------------------------------------------------------- control macros

(defmacro if-let
  ([bindings then] (list 'clojure.core/if-let bindings then nil))
  ([bindings then else & oldform]
   (when-not (vector? bindings) (throw (ex-info "if-let requires a vector for its binding" {:type :sci/error})))
   (when-not (= 2 (count bindings)) (throw (ex-info "if-let requires exactly 2 forms in binding vector" {:type :sci/error})))
   (let [form (bindings 0) tst (bindings 1) temp (gensym "temp__")]
     (list 'clojure.core/let [temp tst]
           (list 'if temp (list 'clojure.core/let [form temp] then) else)))))

(defmacro when-let [bindings & body]
  (when-not (vector? bindings) (throw (ex-info "when-let requires a vector for its binding" {:type :sci/error})))
  (when-not (= 2 (count bindings)) (throw (ex-info "when-let requires exactly 2 forms in binding vector" {:type :sci/error})))
  (let [form (bindings 0) tst (bindings 1) temp (gensym "temp__")]
    (list 'clojure.core/let [temp tst]
          (list 'clojure.core/when temp (list* 'clojure.core/let [form temp] body)))))

(defmacro if-some
  ([bindings then] (list 'clojure.core/if-some bindings then nil))
  ([bindings then else]
   (when-not (vector? bindings) (throw (ex-info "if-some requires a vector for its binding" {:type :sci/error})))
   (when-not (= 2 (count bindings)) (throw (ex-info "if-some requires exactly 2 forms in binding vector" {:type :sci/error})))
   (let [form (bindings 0) tst (bindings 1) temp (gensym "temp__")]
     (list 'clojure.core/let [temp tst]
           (list 'if (list 'clojure.core/nil? temp) else (list 'clojure.core/let [form temp] then))))))

(defmacro when-some [bindings & body]
  (when-not (vector? bindings) (throw (ex-info "when-some requires a vector for its binding" {:type :sci/error})))
  (when-not (= 2 (count bindings)) (throw (ex-info "when-some requires exactly 2 forms in binding vector" {:type :sci/error})))
  (let [form (bindings 0) tst (bindings 1) temp (gensym "temp__")]
    (list 'clojure.core/let [temp tst]
          (list 'if (list 'clojure.core/nil? temp) nil (list* 'clojure.core/let [form temp] body)))))

(defmacro when-first [bindings & body]
  (let [[x xs] bindings xs# (gensym)]
    `(when-let [~xs# (seq ~xs)] (let [~x (first ~xs#)] ~@body))))

(defmacro condp [pred expr & clauses]
  (let [gpred (gensym "pred__") gexpr (gensym "expr__")
        emit (fn emit [pred expr args]
               (let [[[a b c :as clause] more] (split-at (if (= :>> (second args)) 3 2) args)
                     n (count clause)]
                 (cond
                   (= 0 n) `(throw (new IllegalArgumentException (str "No matching clause: " ~expr)))
                   (= 1 n) a
                   (= 2 n) `(if (~pred ~a ~expr) ~b ~(emit pred expr more))
                   :else `(if-let [p# (~pred ~a ~expr)] (~c p#) ~(emit pred expr more)))))]
    `(let [~gpred ~pred ~gexpr ~expr] ~(emit gpred gexpr clauses))))

(defmacro case [e & clauses]
  (let [ge (gensym "case__")
        default? (odd? (count clauses))
        default (when default? (last clauses))
        pairs (partition 2 (if default? (butlast clauses) clauses))
        spread (mapcat (fn [[k v]] (if (seq? k) (map (fn [kk] [kk v]) k) [[k v]])) pairs)
        ks (map first spread)]
    (when-not (= (count ks) (count (set ks)))
      (throw (new IllegalArgumentException (str "Duplicate case test constant: " (first (filter (fn [k] (< 1 (count (filter #(= k %) ks)))) ks))))))
    `(let [~ge ~e] (case* ~ge ~(if default? true nil) ~default ~@(apply concat spread)))))

(defmacro some-> [expr & forms]
  (let [g (gensym)
        steps (map (fn [step] `(if (nil? ~g) nil (-> ~g ~step))) forms)]
    `(let [~g ~expr ~@(interleave (repeat g) (butlast steps))]
       ~(if (empty? steps) g (last steps)))))

(defmacro some->> [expr & forms]
  (let [g (gensym)
        steps (map (fn [step] `(if (nil? ~g) nil (->> ~g ~step))) forms)]
    `(let [~g ~expr ~@(interleave (repeat g) (butlast steps))]
       ~(if (empty? steps) g (last steps)))))

(defmacro cond-> [expr & clauses]
  (let [g (gensym)
        steps (map (fn [[test step]] `(if ~test (-> ~g ~step) ~g)) (partition 2 clauses))]
    `(let [~g ~expr ~@(interleave (repeat g) (butlast steps))]
       ~(if (empty? steps) g (last steps)))))

(defmacro cond->> [expr & clauses]
  (let [g (gensym)
        steps (map (fn [[test step]] `(if ~test (->> ~g ~step) ~g)) (partition 2 clauses))]
    `(let [~g ~expr ~@(interleave (repeat g) (butlast steps))]
       ~(if (empty? steps) g (last steps)))))

(defmacro as-> [expr name & forms]
  `(let [~name ~expr ~@(interleave (repeat name) (butlast forms))]
     ~(if (empty? forms) name (last forms))))

(defmacro doto [x & forms]
  (let [gx (gensym)]
    `(let [~gx ~x]
       ~@(map (fn [f] (if (seq? f) `(~(first f) ~gx ~@(next f)) `(~f ~gx))) forms)
       ~gx)))

(defmacro .. ([x form] `(. ~x ~form)) ([x form & more] `(.. (. ~x ~form) ~@more)))

(defmacro dotimes [bindings & body]
  (let [i (first bindings) n (second bindings)]
    `(let [n# (long ~n)]
       (loop [~i 0]
         (when (< ~i n#) ~@body (recur (unchecked-inc ~i)))))))

(defmacro while [test & body] `(loop [] (when ~test ~@body (recur))))

(defmacro doseq [seq-exprs & body]
  (when-not (vector? seq-exprs) (throw (new IllegalArgumentException "doseq requires a vector for its binding")))
  (when-not (even? (count seq-exprs)) (throw (new IllegalArgumentException "doseq requires an even number of forms in binding vector")))
  (let [step (fn step [recform exprs]
               (if-not exprs
                 [true `(do ~@body)]
                 (let [k (first exprs) v (second exprs)]
                   (if (keyword? k)
                     (let [steppair (step recform (nnext exprs))
                           needrec (steppair 0) subform (steppair 1)]
                       (cond
                         (= k :let) [needrec `(let ~v ~subform)]
                         (= k :while) [false `(when ~v ~subform ~@(when needrec [recform]))]
                         (= k :when) [false `(if ~v (do ~subform ~@(when needrec [recform])) ~recform)]))
                     (let [seq- (gensym "seq_")
                           recform `(recur (next ~seq-))
                           steppair (step recform (nnext exprs))
                           needrec (steppair 0) subform (steppair 1)]
                       [true `(loop [~seq- (seq ~v)]
                                (when ~seq-
                                  (let [~k (first ~seq-)]
                                    ~subform
                                    ~@(when needrec [recform]))))])))))]
    (nth (step nil (seq seq-exprs)) 1)))

(defmacro for [seq-exprs body-expr]
  (when-not (vector? seq-exprs) (throw (ex-info "for requires a vector for its binding" {:type :sci/error})))
  (when-not (even? (count seq-exprs)) (throw (ex-info "for requires an even number of forms in binding vector" {:type :sci/error})))
  (let [to-groups (fn [seq-exprs]
                    (reduce (fn [groups [k v]]
                              (if (keyword? k)
                                (conj (pop groups) (conj (peek groups) [k v]))
                                (conj groups [k v])))
                            [] (partition 2 seq-exprs)))
        emit-bind
        (fn emit-bind [[[bind expr & mod-pairs] & [[_ next-expr] :as next-groups]]]
          (let [giter (gensym "iter__")
                gxs (gensym "s__")
                do-mod (fn do-mod [[[k v :as pair] & etc]]
                         (cond
                           (= k :let) `(let ~v ~(do-mod etc))
                           (= k :while) `(when ~v ~(do-mod etc))
                           (= k :when) `(if ~v ~(do-mod etc) (recur (rest ~gxs)))
                           (keyword? k) (throw (new IllegalArgumentException (str "Invalid 'for' keyword " k)))
                           next-groups
                           `(let [iterys# ~(emit-bind next-groups)
                                  fs# (seq (iterys# ~next-expr))]
                              (if fs#
                                (concat fs# (~giter (rest ~gxs)))
                                (recur (rest ~gxs))))
                           :else `(cons ~body-expr (~giter (rest ~gxs)))))]
            (if next-groups
              `(fn ~giter [~gxs]
                 (lazy-seq
                   (loop [~gxs ~gxs]
                     (when-first [~bind ~gxs]
                       ~(do-mod mod-pairs)))))
              (let [gi (gensym "i__")
                    gb (gensym "b__")
                    do-cmod (fn do-cmod [[[k v :as pair] & etc]]
                              (cond
                                (= k :let) `(let ~v ~(do-cmod etc))
                                (= k :while) `(when ~v ~(do-cmod etc))
                                (= k :when) `(if ~v ~(do-cmod etc) (recur (unchecked-inc ~gi)))
                                (keyword? k) (throw (new IllegalArgumentException (str "Invalid 'for' keyword " k)))
                                :else `(do (chunk-append ~gb ~body-expr) (recur (unchecked-inc ~gi)))))]
                `(fn ~giter [~gxs]
                   (lazy-seq
                     (loop [~gxs ~gxs]
                       (when-let [~gxs (seq ~gxs)]
                         (if (chunked-seq? ~gxs)
                           (let [c# (chunk-first ~gxs)
                                 size# (int (count c#))
                                 ~gb (chunk-buffer size#)]
                             (if (loop [~gi (int 0)]
                                   (if (< ~gi size#)
                                     (let [~bind (nth c# ~gi)]
                                       ~(do-cmod mod-pairs))
                                     true))
                               (chunk-cons (chunk ~gb) (~giter (chunk-rest ~gxs)))
                               (chunk-cons (chunk ~gb) nil)))
                           (let [~bind (first ~gxs)]
                             ~(do-mod mod-pairs)))))))))))]
    `(let [iter# ~(emit-bind (to-groups seq-exprs))]
       (iter# ~(second seq-exprs)))))

(defmacro binding [bindings & body]
  (when-not (vector? bindings)
    (throw (ex-info "binding requires a vector for its bindings" {})))
  (when-not (even? (count bindings))
    (throw (ex-info "binding requires an even number of forms in binding vector" {})))
  (let [var-ize (fn [var-vals]
                  (loop [ret [] vvs (seq var-vals)]
                    (if vvs
                      (recur (conj (conj ret `(var ~(first vvs))) (second vvs)) (next (next vvs)))
                      (seq ret))))]
    `(let []
       (push-thread-bindings (hash-map ~@(var-ize bindings)))
       (try ~@body (finally (pop-thread-bindings))))))

(defn- sorted-key* [sc e] (if (map? sc) (key e) e))
(defn- seq-from* [sc k asc]
  ;; Clojure's Sorted.seqFrom: from the first entry at or past k, walking
  ;; the order (asc) or against it. A linear walk: snabb's sorted
  ;; collections are sorted arrays without a seek.
  (if asc
    (seq (drop-while #(neg? (snabb.impl/sorted-compare* sc (sorted-key* sc %) k)) (seq sc)))
    (seq (drop-while #(pos? (snabb.impl/sorted-compare* sc (sorted-key* sc %) k)) (rseq sc)))))
(defn- mk-bound-fn [sc test key]
  (fn [e] (test (snabb.impl/sorted-compare* sc (sorted-key* sc e) key) 0)))
(defn subseq
  ([sc test key]
   (let [include (mk-bound-fn sc test key)]
     (if (#{> >=} test)
       (when-let [[e :as s] (seq-from* sc key true)] (if (include e) s (next s)))
       (take-while include (seq sc)))))
  ([sc start-test start-key end-test end-key]
   (when-let [[e :as s] (if (#{> >=} start-test) (seq-from* sc start-key true) (seq sc))]
     (take-while (mk-bound-fn sc end-test end-key)
                 (if ((mk-bound-fn sc start-test start-key) e) s (next s))))))
(defn rsubseq
  ([sc test key]
   (let [include (mk-bound-fn sc test key)]
     (if (#{< <=} test)
       (when-let [[e :as s] (seq-from* sc key false)] (if (include e) s (next s)))
       (take-while include (rseq sc)))))
  ([sc start-test start-key end-test end-key]
   (when-let [[e :as s] (if (#{< <=} end-test) (seq-from* sc end-key false) (rseq sc))]
     (take-while (mk-bound-fn sc start-test start-key)
                 (if ((mk-bound-fn sc end-test end-key) e) s (next s))))))
(defn xml-seq [root] (tree-seq (complement string?) (comp seq :content) root))
(defn with-redefs-fn [binding-map func]
  (let [olds (into {} (map (fn [v] [v (.getRawRoot v)]) (keys binding-map)))]
    (try (doseq [[v x] binding-map] (.bindRoot v x))
         (func)
         (finally (doseq [[v x] olds] (.bindRoot v x))))))
(defn load-reader [rdr] (load-string (slurp rdr)))
(defn print-simple [o w] (.write w (str o)))
(defmacro with-redefs [bindings & body]
  (let [names (take-nth 2 bindings)
        vals (take-nth 2 (drop 1 bindings))
        olds (map (fn [_] (gensym "old__")) names)]
    `(let [~@(interleave olds (map (fn [n] `(.getRawRoot (var ~n))) names))]
       (try
         ~@(map (fn [n v] `(.bindRoot (var ~n) ~v)) names vals)
         ~@body
         (finally ~@(map (fn [n o] `(.bindRoot (var ~n) ~o)) names olds))))))

(defmacro with-out-str [& body]
  `(let [s# (snabb.impl/new-writer*)]
     (binding [*out* s#] ~@body)
     (snabb.impl/writer-string* s#)))

(defmacro with-in-str [s & body] `(binding [*in* (snabb.impl/string-reader* ~s)] ~@body))

(defmacro time [expr]
  `(let [start# (snabb.impl/system-nanoTime)
         ret# ~expr]
     (prn (str "Elapsed time: " (/ (double (- (snabb.impl/system-nanoTime) start#)) 1000000.0) " msecs"))
     ret#))

(defmacro assert
  ([x] `(when-not ~x (throw (new AssertionError (str "Assert failed: " (pr-str '~x))))))
  ([x message] `(when-not ~x (throw (new AssertionError (str "Assert failed: " ~message "\n" (pr-str '~x)))))))

(defmacro defonce [name expr]
  `(let [v# (def ~name)]
     (when-not (.hasRoot v#) (def ~name ~expr))))

(defmacro letfn [fnspecs & body]
  `(letfn* ~(vec (mapcat (fn [spec] [(first spec) (cons 'clojure.core/fn spec)]) fnspecs)) ~@body))

(defmacro future [& body] `(future-call (fn [] ~@body)))
;; A future runs in a fiber of its own: cancelling one that has not ended
;; interrupts it, as bb's thread; a java.util.concurrent.Future is asked.
(defn- as-future* [f]
  (when-not (or (future? f) (instance? java.util.concurrent.Future f))
    (throw (ClassCastException. (str (.getName (class f)) " cannot be cast to java.util.concurrent.Future"))))
  f)
(defn future-cancel [f] (if (future? (as-future* f)) (snabb.impl/future-cancel* f) (.cancel f true)))
(defn future-cancelled? [f] (if (future? (as-future* f)) (snabb.impl/future-cancelled?* f) (.isCancelled f)))
;; No agent threads run here, so there are none to stop.
(defn shutdown-agents [] nil)
(defmacro io! [& body] `(do ~@body))
(defmacro locking [x & body]
  `(let [lockee# ~x]
     (snabb.impl/monitor-enter* lockee#)
     (try ~@body (finally (snabb.impl/monitor-exit* lockee#)))))
(defmacro memfn [name & args] `(fn [target# ~@args] (. target# (~name ~@args))))
(defmacro vswap! [vol f & args] `(let [v# ~vol] (vreset! v# (~f (deref v#) ~@args))))
(defmacro with-open [bindings & body]
  (cond
    (= (count bindings) 0) `(do ~@body)
    (symbol? (bindings 0)) `(let ~(subvec bindings 0 2)
                              (try (with-open ~(subvec bindings 2) ~@body)
                                   (finally (. ~(bindings 0) close))))
    :else (throw (new IllegalArgumentException "with-open only allows Symbols in bindings"))))
(defmacro import [& import-symbols-or-lists]
  (let [specs (map (fn [x] (if (and (seq? x) (= 'quote (first x))) (second x) x)) import-symbols-or-lists)]
    (cons 'do (map (fn [c] (list 'clojure.core/import* c))
                   (reduce (fn [v spec]
                             (if (symbol? spec)
                               (conj v (name spec))
                               (into v (map (fn [c] (str (first spec) "." c)) (rest spec)))))
                           [] specs)))))
(defmacro with-local-vars [name-vals-vec & body]
  (when-not (vector? name-vals-vec)
    (throw (ex-info "with-local-vars requires a vector for its bindings" {:type :sci/error})))
  (when-not (even? (count name-vals-vec))
    (throw (ex-info "with-local-vars requires an even number of forms in binding vector" {:type :sci/error})))
  ;; Real vars, unnamed in a hidden namespace, bound for the body as
  ;; Clojure's are, so var-get and var-set work.
  `(let [~@(interleave (take-nth 2 name-vals-vec)
                       (repeat '(.setDynamic (clojure.core/intern (clojure.core/create-ns 'snabb.locals) (gensym "local")))))]
     (push-thread-bindings (hash-map ~@(mapcat (fn [[n v]] [n v]) (partition 2 name-vals-vec))))
     (try ~@body (finally (pop-thread-bindings)))))
(defmacro refer-clojure [& filters] `(snabb.impl/refer* 'clojure.core (hash-map ~@filters)))
(defmacro trampoline* [& body] `(do ~@body))

;; ---------------------------------------------------------------- seq library

(defn second* [x] (first (next x)))
(defn last* [x] (last x))
(defn drop-last ([s] (drop-last 1 s)) ([n s] (map (fn [x _] x) s (drop n s))))
(defn take-last [n coll]
  (loop [s (seq coll) lead (seq (drop n coll))]
    (if lead (recur (next s) (next lead)) s)))
(defn split-at [n coll] [(take n coll) (drop n coll)])
(defn split-with [pred coll] [(take-while pred coll) (drop-while pred coll)])
(defn repeatedly
  ([f] (lazy-seq (cons (f) (repeatedly f))))
  ([n f] (take n (repeatedly f))))
(defn cycle [coll]
  (let [s (seq coll)]
    (if s
      (let [step (fn step [c] (lazy-seq (if-let [c (seq c)] (cons (first c) (step (rest c))) (step s))))]
        (step s))
      ())))
(defn keep
  ([f] (fn [rf] (fn ([] (rf)) ([result] (rf result)) ([result input] (let [v (f input)] (if (nil? v) result (rf result v)))))))
  ([f coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (if (chunked-seq? s)
         (let [c (chunk-first s) size (count c) b (chunk-buffer size)]
           (dotimes [i size] (let [x (f (nth c i))] (when-not (nil? x) (chunk-append b x))))
           (chunk-cons (chunk b) (keep f (chunk-rest s))))
         (let [x (f (first s))]
           (if (nil? x) (keep f (rest s)) (cons x (keep f (rest s))))))))))
(defn keep-indexed
  ([f] (fn [rf] (let [iv (volatile! -1)] (fn ([] (rf)) ([result] (rf result)) ([result input] (let [i (vswap! iv inc) v (f i input)] (if (nil? v) result (rf result v))))))))
  ([f coll]
   (letfn [(keepi [idx coll]
             (lazy-seq
               (when-let [s (seq coll)]
                 (let [x (f idx (first s))]
                   (if (nil? x) (keepi (inc idx) (rest s)) (cons x (keepi (inc idx) (rest s))))))))]
     (keepi 0 coll))))
(defn map-indexed
  ([f] (fn [rf] (let [i (volatile! -1)] (fn ([] (rf)) ([result] (rf result)) ([result input] (rf result (f (vswap! i inc) input)))))))
  ([f coll]
   (letfn [(mapi [idx coll]
             (lazy-seq
               (when-let [s (seq coll)]
                 (if (chunked-seq? s)
                   (let [c (chunk-first s) size (count c) b (chunk-buffer size)]
                     (dotimes [i size] (chunk-append b (f (+ idx i) (nth c i))))
                     (chunk-cons (chunk b) (mapi (+ idx size) (chunk-rest s))))
                   (cons (f idx (first s)) (mapi (inc idx) (rest s)))))))]
     (mapi 0 coll))))
(defn partition-all
  ([n] (fn [rf]
         (let [a (volatile! [])]
           (fn ([] (rf))
             ([result] (let [result (if (empty? @a) result (let [v @a] (vreset! a []) (unreduced (rf result v))))] (rf result)))
             ([result input] (vswap! a conj input) (if (= n (count @a)) (let [v @a] (vreset! a []) (rf result v)) result))))))
  ([n coll] (partition-all n n coll))
  ([n step coll]
   (lazy-seq (when-let [s (seq coll)] (let [seg (doall (take n s))] (cons seg (partition-all n step (nthrest s step))))))))
(defn partition-by
  ([f] (fn [rf]
         (let [a (volatile! []) pv (volatile! ::none)]
           (fn ([] (rf))
             ([result] (let [result (if (empty? @a) result (let [v @a] (vreset! a []) (unreduced (rf result v))))] (rf result)))
             ([result input]
              (let [pval @pv val (f input)]
                (vreset! pv val)
                (if (or (identical? pval ::none) (= val pval))
                  (do (vswap! a conj input) result)
                  (let [v @a] (vreset! a []) (let [ret (rf result v)] (when-not (reduced? ret) (vswap! a conj input)) ret)))))))))
  ([f coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (let [fst (first s) fv (f fst) run (cons fst (take-while #(= fv (f %)) (next s)))]
         (cons run (partition-by f (lazy-seq (drop (count run) s)))))))))
(defn interpose
  ([sep] (fn [rf] (let [started (volatile! false)] (fn ([] (rf)) ([result] (rf result)) ([result input] (if @started (let [sepr (rf result sep)] (if (reduced? sepr) sepr (rf sepr input))) (do (vreset! started true) (rf result input))))))))
  ([sep coll] (drop 1 (interleave (repeat sep) coll))))
(defn distinct
  ([] (fn [rf] (let [seen (volatile! #{})] (fn ([] (rf)) ([result] (rf result)) ([result input] (if (contains? @seen input) result (do (vswap! seen conj input) (rf result input))))))))
  ([coll]
   (let [step (fn step [xs seen]
                (lazy-seq
                  ((fn [[f :as xs] seen]
                     (when-let [s (seq xs)]
                       (if (contains? seen f) (recur (rest s) seen) (cons f (step (rest s) (conj seen f))))))
                   xs seen)))]
     (step coll #{}))))
(defn distinct? [& xs] (= (count xs) (count (set xs))))
(defn dedupe
  ([] (fn [rf] (let [pv (volatile! ::none)] (fn ([] (rf)) ([result] (rf result)) ([result input] (let [prior @pv] (vreset! pv input) (if (= prior input) result (rf result input))))))))
  ([coll] (sequence (dedupe) coll)))
(defn frequencies [coll] (persistent! (reduce (fn [counts x] (assoc! counts x (inc (get counts x 0)))) (transient {}) coll)))
(defn group-by [f coll] (persistent! (reduce (fn [ret x] (let [k (f x)] (assoc! ret k (conj (get ret k []) x)))) (transient {}) coll)))
(defn flatten [x] (filter (complement sequential?) (rest (tree-seq sequential? seq x))))
(defn tree-seq [branch? children root]
  (let [walk (fn walk [node] (lazy-seq (cons node (when (branch? node) (mapcat walk (children node))))))]
    (walk root)))
(defn file-seq [dir] (tree-seq (fn [f] (.isDirectory f)) (fn [d] (seq (.listFiles d))) dir))
(defn not-any? [pred coll] (not (some pred coll)))
(defn not-every? [pred coll] (not (every? pred coll)))
(defn max-key ([k x] x) ([k x y] (if (> (k x) (k y)) x y)) ([k x y & more] (reduce #(max-key k %1 %2) (max-key k x y) more)))
(defn min-key ([k x] x) ([k x y] (if (< (k x) (k y)) x y)) ([k x y & more] (reduce #(min-key k %1 %2) (min-key k x y) more)))
(defn rand-nth [coll] (nth coll (rand-int (count coll))))
(defn run! [proc coll] (reduce (fn [_ x] (proc x)) nil coll) nil)
(defn trampoline ([f] (let [ret (f)] (if (fn? ret) (recur ret) ret))) ([f & args] (trampoline #(apply f args))))
(defn memoize [f]
  (let [mem (atom {})]
    (fn [& args]
      (if-let [e (find @mem args)]
        (val e)
        (let [ret (apply f args)] (swap! mem assoc args ret) ret)))))
(defn replace
  ([smap] (map #(if-let [e (find smap %)] (val e) %)))
  ([smap coll] (if (vector? coll)
                 (reduce (fn [v i] (if-let [e (find smap (nth v i))] (assoc v i (val e)) v)) coll (range (count coll)))
                 (map #(if-let [e (find smap %)] (val e) %) coll))))
(defn iteration [step & {:keys [somef vf kf initk] :or {vf identity kf identity somef some? initk nil}}]
  ((fn next [k] (lazy-seq (let [ret (step k)] (when (somef ret) (cons (vf ret) (when-some [k (kf ret)] (next k))))))) initk))

;; ---------------------------------------------------------------- maps

(defn merge [& maps]
  (when (some identity maps)
    (reduce (fn [m1 m2] (if m2 (if m1 (conj m1 m2) m2) m1)) maps)))
(defn merge-with [f & maps]
  (when (some identity maps)
    (let [merge-entry (fn [m e] (let [k (key e) v (val e)] (if (contains? m k) (assoc m k (f (get m k) v)) (assoc m k v))))
          merge2 (fn [m1 m2] (reduce merge-entry (or m1 {}) (seq m2)))]
      (reduce merge2 maps))))
(defn select-keys [map keyseq]
  (loop [ret {} keys (seq keyseq)]
    (if keys
      (let [e (find map (first keys))]
        (recur (if e (conj ret e) ret) (next keys)))
      (with-meta ret (meta map)))))
(defn zipmap [keys vals]
  (loop [map {} ks (seq keys) vs (seq vals)]
    (if (and ks vs)
      (recur (assoc map (first ks) (first vs)) (next ks) (next vs))
      map)))
(defn get-in
  ([m ks] (reduce get m ks))
  ([m ks not-found]
   (loop [sentinel (new Object) m m ks (seq ks)]
     (if ks
       (let [m (get m (first ks) sentinel)]
         (if (identical? sentinel m) not-found (recur sentinel m (next ks))))
       m))))
(defn assoc-in [m [k & ks] v]
  (if ks (assoc m k (assoc-in (get m k) ks v)) (assoc m k v)))
(defn update
  ([m k f] (assoc m k (f (get m k))))
  ([m k f x] (assoc m k (f (get m k) x)))
  ([m k f x y] (assoc m k (f (get m k) x y)))
  ([m k f x y z] (assoc m k (f (get m k) x y z)))
  ([m k f x y z & more] (assoc m k (apply f (get m k) x y z more))))
(defn update-keys [m f] (with-meta (persistent! (reduce-kv (fn [acc k v] (assoc! acc (f k) v)) (transient {}) m)) (meta m)))
(defn update-vals [m f] (with-meta (persistent! (reduce-kv (fn [acc k v] (assoc! acc k (f v))) (if (instance? clojure.lang.IEditableCollection m) (transient m) (transient {})) m)) (meta m)))
(defn find-keyword* [x] x)

;; ---------------------------------------------------------------- transducers

(defn completing ([f] (completing f identity)) ([f cf] (fn ([] (f)) ([x] (cf x)) ([x y] (f x y)))))
(defn map-xf [f]
  (fn [rf] (fn ([] (rf)) ([result] (rf result)) ([result input] (rf result (f input))) ([result input & inputs] (rf result (apply f input inputs))))))
(defn filter-xf [pred]
  (fn [rf] (fn ([] (rf)) ([result] (rf result)) ([result input] (if (pred input) (rf result input) result)))))
(defn remove-xf [pred] (filter-xf (complement pred)))
(defn take-xf [n]
  (fn [rf] (let [nv (volatile! n)]
             (fn ([] (rf)) ([result] (rf result))
               ([result input] (let [n @nv nn (vswap! nv dec) result (if (pos? n) (rf result input) result)] (if (not (pos? nn)) (ensure-reduced result) result)))))))
(defn take-while-xf [pred]
  (fn [rf] (fn ([] (rf)) ([result] (rf result)) ([result input] (if (pred input) (rf result input) (reduced result))))))
(defn drop-xf [n]
  (fn [rf] (let [nv (volatile! n)] (fn ([] (rf)) ([result] (rf result)) ([result input] (let [n @nv] (vswap! nv dec) (if (pos? n) result (rf result input))))))))
(defn drop-while-xf [pred]
  (fn [rf] (let [dv (volatile! true)] (fn ([] (rf)) ([result] (rf result)) ([result input] (let [drop? @dv] (if (and drop? (pred input)) result (do (vreset! dv nil) (rf result input)))))))))
(defn cat [rf]
  (let [rrf (fn [r x] (let [ret (rf r x)] (if (reduced? ret) (reduced ret) ret)))]
    (fn ([] (rf)) ([result] (rf result)) ([result input] (reduce rrf result input)))))
(defn transduce
  ([xform f coll] (transduce xform f (f) coll))
  ([xform f init coll] (let [f (xform f) ret (reduce f init coll)] (f ret))))
(defn into-xf* [to xform from]
  (if (or (vector? to) (map? to) (set? to))
    (with-meta (persistent! (transduce xform conj! (transient to) from)) (meta to))
    (transduce xform conj to from)))
(defn sequence
  ([coll] (if (seq? coll) coll (or (seq coll) ())))
  ([xform coll] (or (seq (into-xf* [] xform coll)) ()))
  ([xform coll & colls] (or (seq (into-xf* [] xform (apply map vector coll colls))) ())))
(defn eduction [& xforms] (sequence (apply comp (butlast xforms)) (last xforms)))
;; Clojure's Eduction constructor; snabb's eduction is a lazy sequence.
(defn ->Eduction [xform coll] (sequence xform coll))
(defn halt-when
  ([pred] (halt-when pred nil))
  ([pred retf]
   (fn [rf]
     (fn ([] (rf))
       ([result] (if (and (map? result) (contains? result ::halt)) (::halt result) (rf result)))
       ([result input] (if (pred input) (reduced {::halt (if retf (retf (rf result) input) input)}) (rf result input)))))))
(defn range-repeat* [x] (repeat x))
(defn range-generic* [start end step]
  (let [cmp (if (pos? step) < >)]
    ((fn r [x] (lazy-seq (when (cmp x end) (cons x (r (+ x step)))))) start)))

;; ---------------------------------------------------------------- hierarchies

(defn make-hierarchy [] {:parents {} :descendants {} :ancestors {}})
(def global-hierarchy (atom (make-hierarchy)))
(defn- class-isa* [child parent]
  (and (class? child) (class? parent) (some #(= % parent) (snabb.impl/class-supers* child))))
(defn isa?
  ([child parent] (isa? @global-hierarchy child parent))
  ([h child parent]
   (or (= child parent)
       (class-isa* child parent)
       (contains? ((:ancestors h) child) parent)
       (and (class? child) (some #(contains? ((:ancestors h) %) parent) (snabb.impl/class-supers* child)))
       (and (vector? parent) (vector? child) (= (count parent) (count child))
            (loop [ret true i 0]
              (if (or (not ret) (= i (count parent))) ret (recur (isa? h (child i) (parent i)) (inc i))))))))
(defn parents ([tag] (parents @global-hierarchy tag)) ([h tag] (not-empty (get (:parents h) tag))))
(defn ancestors ([tag] (ancestors @global-hierarchy tag)) ([h tag] (not-empty (get (:ancestors h) tag))))
(defn descendants ([tag] (descendants @global-hierarchy tag)) ([h tag] (not-empty (get (:descendants h) tag))))
(defn derive
  ([tag parent] (swap! global-hierarchy derive tag parent) nil)
  ([h tag parent]
   (let [tp (:parents h) td (:descendants h) ta (:ancestors h)
         tf (fn [m source sources target targets]
              (reduce (fn [ret k] (assoc ret k (reduce conj (get targets k #{}) (cons target (targets target)))))
                      m (cons source (sources source))))]
     (or (when-not (contains? (tp tag) parent)
           (when (contains? (ta tag) parent) (throw (new Exception (str (pr-str tag) " already has " (pr-str parent) " as ancestor"))))
           (when (contains? (ta parent) tag) (throw (new Exception (str "Cyclic derivation:" (pr-str parent) "has" (pr-str tag) "as ancestor"))))
           {:parents (assoc (:parents h) tag (conj (get tp tag #{}) parent))
            :ancestors (tf (:ancestors h) tag td parent ta)
            ;; SCI records a deftype or record class among descendants as
            ;; its symbol, ns/Name.
            :descendants (tf (:descendants h) parent ta
                             (if (and (class? tag) (or (isa? tag clojure.lang.IRecord) (isa? tag clojure.lang.IType)))
                               (let [n (.getName tag) i (.lastIndexOf n ".")] (symbol (subs n 0 i) (subs n (inc i))))
                               tag)
                             td)})
         h))))
(defn underive
  ([tag parent] (swap! global-hierarchy underive tag parent) nil)
  ([h tag parent]
   (let [parent-map (:parents h)
         child-parents (if (parent-map tag) (disj (parent-map tag) parent) #{})
         new-parents (if (not-empty child-parents) (assoc parent-map tag child-parents) (dissoc parent-map tag))
         deriv-seq (flatten (map #(cons (key %) (interpose (key %) (val %))) (seq new-parents)))]
     (if (contains? (parent-map tag) parent)
       (reduce (fn [h [a b]] (derive h a b)) (make-hierarchy) (partition 2 deriv-seq))
       h))))

;; ---------------------------------------------------------------- multimethods

(defn multifn-state* [mf] (:snabb.impl/multifn (meta mf)))
(defn- dominates* [h prefers x y]
  (or (contains? (get prefers x) y) (isa? h x y)))
(defn- find-method* [state dv]
  (let [{:keys [methods prefers hierarchy default]} @state
        h (if (var? hierarchy) @hierarchy hierarchy)
        h (if (instance? clojure.lang.Atom h) @h h)]
    (or (get methods dv)
        (let [best (reduce (fn [best [k m]]
                             (if (isa? h dv k)
                               (if (or (nil? best) (dominates* h prefers k (first best)))
                                 [k m]
                                 (if (dominates* h prefers (first best) k)
                                   best
                                   (throw (new IllegalArgumentException
                                               (str "Multiple methods in multimethod '" (:name @state) "' match dispatch value: " (pr-str dv) " -> " (pr-str k) " and " (pr-str (first best)) ", and neither is preferred")))))
                               best))
                           nil methods)]
          (when best (second best)))
        (get methods default))))
(defn- multi-hierarchy* [s]
  (let [h (:hierarchy s) h (if (var? h) @h h)]
    (if (instance? clojure.lang.Atom h) @h h)))
(defn make-multifn* [name dispatch-fn default hierarchy]
  (let [state (atom {:name name :dispatch-fn dispatch-fn :default default :hierarchy hierarchy :methods {} :prefers {}})
        ;; The method found for each dispatch value, kept while the methods,
        ;; prefers and hierarchy it was found under are the same values, as
        ;; Clojure's MultiFn caches against its hierarchy.
        cache (volatile! [nil nil {}])
        lookup (fn [dv]
                 (let [s @state
                       h (multi-hierarchy* s)
                       c @cache
                       hit (if (and (identical? (nth c 0) s) (identical? (nth c 1) h)) (get (nth c 2) dv ::none) ::none)]
                   (if (identical? hit ::none)
                     (let [m (find-method* state dv)
                           known (if (and (identical? (nth c 0) s) (identical? (nth c 1) h)) (nth c 2) {})]
                       ;; Only methods found: multi-hit* reads nil as not cached.
                       (when m (vreset! cache [s h (assoc known dv m)]))
                       m)
                     hit)))
        no-method (fn [dv] (throw (new IllegalArgumentException (str "No method in multimethod '" name "' for dispatch value: " (pr-str dv)))))
        f (fn
            ([] (let [dv (dispatch-fn) m (lookup dv)] (if m (m) (no-method dv))))
            ([a] (let [dv (dispatch-fn a) m (or (snabb.impl/multi-hit* state cache dv) (lookup dv))] (if m (m a) (no-method dv))))
            ([a b] (let [dv (dispatch-fn a b) m (or (snabb.impl/multi-hit* state cache dv) (lookup dv))] (if m (m a b) (no-method dv))))
            ([a b c] (let [dv (dispatch-fn a b c) m (lookup dv)] (if m (m a b c) (no-method dv))))
            ([a b c & more] (let [dv (apply dispatch-fn a b c more) m (lookup dv)] (if m (apply m a b c more) (no-method dv)))))]
    (with-meta f {:snabb.impl/multifn state})))
(defmacro defmulti [mm-name & options]
  (let [docstring (if (string? (first options)) (first options) nil)
        options (if (string? (first options)) (next options) options)
        options (if (map? (first options)) (next options) options)
        dispatch-fn (first options)
        options (apply hash-map (rest options))
        default (get options :default :default)
        hierarchy (get options :hierarchy '#'clojure.core/global-hierarchy)]
    `(let [v# (def ~mm-name)]
       (when-not (and (.hasRoot v#) (multifn-state* (deref v#)))
         (def ~mm-name (make-multifn* '~mm-name ~dispatch-fn ~default ~hierarchy))))))
(defmacro defmethod [multifn dispatch-val & fn-tail]
  `(do (swap! (multifn-state* ~multifn) assoc-in [:methods ~dispatch-val] (fn ~@fn-tail)) ~multifn))
(defn methods [mf] (:methods @(multifn-state* mf)))

;; print-method and print-dup. The printer is native; once a script adds a
;; method to print-method, the watch below hands it print-hook*, which it
;; asks for each value it prints.
(defmulti print-method (fn [x writer] (let [t (get (meta x) :type)] (if (keyword? t) t (class x)))))
(defmethod print-method :default [x w] (snabb.impl/print-default* x w))
(defmulti print-dup (fn [x writer] (class x)))
(defmethod print-dup :default [x w] (binding [*print-length* nil *print-level* nil *print-meta* false] (print-method x w)))
(defn- print-hook* [x]
  (let [state (multifn-state* print-method)
        s @state
        m (find-method* state ((:dispatch-fn s) x nil))]
    (when-not (identical? m (get (:methods s) :default))
      (let [w (snabb.impl/new-writer*)]
        (m x w)
        (snabb.impl/writer-string* w)))))
(add-watch (multifn-state* print-method) :snabb/print-hook
           (fn [_ _ _ s]
             (let [ks (keys (dissoc (:methods s) :default))]
               ;; Methods only for record classes: the printer asks for those
               ;; records alone, and prints everything else natively.
               (snabb.impl/set-print-hook* (when (seq ks) print-hook*)
                                           (when (every? #(and (class? %) (isa? % clojure.lang.IRecord)) ks) (vec ks))))))
(defn get-method [mf dv] (find-method* (multifn-state* mf) dv))
(defn remove-method [mf dv] (swap! (multifn-state* mf) update :methods dissoc dv) mf)
(defn remove-all-methods [mf] (swap! (multifn-state* mf) assoc :methods {}) mf)
(defn prefer-method [mf x y] (swap! (multifn-state* mf) update-in [:prefers x] (fnil conj #{}) y) mf)
(defn prefers [mf] (:prefers @(multifn-state* mf)))

;; ---------------------------------------------------------------- protocols

(defn- protocol-impl* [proto mk x]
  (let [impls @(:impls proto)
        c (class x)]
    (or (snabb.impl/method* x mk)
        ;; An inline implementation (defrecord, deftype) wins over metadata.
        (when (contains? @(:inline proto) c) (get-in impls [c mk]))
        (when (:extend-via-metadata proto)
          (get (meta x) (symbol (str (:ns proto)) (name mk))))
        (when (nil? x) (get-in impls [nil mk]))
        (get-in impls [c mk])
        ;; Superclasses, then interfaces; Object only when nothing else has
        ;; it, as Clojure's protocol lookup goes.
        (some (fn [k] (when-not (identical? k java.lang.Object) (get-in impls [k mk]))) (snabb.impl/class-supers* c))
        (get-in impls [java.lang.Object mk]))))
(defn- protocol-cached* [proto mk x]
  ;; By class, while the protocol's impls and inline sets are the values it
  ;; was found under, as Clojure's MethodImplCache keeps it per class.
  (let [c (class x)
        impls @(:impls proto)
        inl @(:inline proto)
        cache (:cache proto)
        k @cache
        valid (and (identical? (nth k 0) impls) (identical? (nth k 1) inl))
        hit (if valid (get (get (nth k 2) mk) c ::none) ::none)]
    (if (identical? hit ::none)
      (let [f (protocol-impl* proto mk x)]
        (vreset! cache [impls inl (assoc-in (if valid (nth k 2) {}) [mk c] f)])
        f)
      hit)))
(defn protocol-dispatch* [proto mk pvar x]
  (or (if (or (:extend-via-metadata proto) (nil? (:cache proto)))
        (protocol-impl* proto mk x)
        (or (snabb.impl/method* x mk) (protocol-cached* proto mk x)))
      (throw (new IllegalArgumentException
                  (if (= 'clojure.core (:ns proto))
                    (str "No implementation of method: " mk " of protocol: " (pr-str pvar) " found for class: " (if (nil? x) "nil" (.getName (class x))))
                    (str "No implementation of method: " mk " of protocol: " (pr-str pvar) " found for: "
                         (cond (nil? x) ""
                               (or (instance? clojure.lang.IRecord x) (instance? clojure.lang.IType x)) (.getName (class x))
                               :else (str "class " (.getName (class x))))))))))
(defmacro defprotocol [pname & sigs]
  (let [doc (when (string? (first sigs)) (first sigs))
        sigs (if doc (next sigs) sigs)
        opts (loop [opts {} sigs sigs] (if (keyword? (first sigs)) (recur (assoc opts (first sigs) (second sigs)) (nnext sigs)) opts))
        sigs (drop-while #(not (seq? %)) sigs)
        pv (gensym "pvar__")]
    `(do
       (defonce ~pname {:name '~pname :ns '~(ns-name *ns*) :impls (atom {}) :inline (atom #{}) :cache (volatile! [nil nil {}])
                        :extend-via-metadata ~(:extend-via-metadata opts) :methods '~(vec (map first sigs)) :var (var ~pname)
                        :sigs '~(into {} (map (fn [[mname & more]]
                                                [(keyword (name mname))
                                                 {:name mname :arglists (apply list (filter vector? more)) :doc (first (filter string? more))}])
                                              sigs))})
       ~@(map (fn [[mname & arglists]]
                (let [arglists (filter vector? arglists)
                      mk (keyword (name mname))]
                  `(defn ~(with-meta mname {:protocol `(var ~pname)})
                     ~@(map (fn [args]
                              (let [as (vec (map (fn [_] (gensym "a")) args))]
                                `(~as (let [f# (snabb.impl/protocol-hit* ~pname ~mk ~(first as))]
                                        (if f# (f# ~@as) ((protocol-dispatch* ~pname ~mk (var ~pname) ~(first as)) ~@as))))))
                            arglists))))
              sigs)
       '~pname)))
(defn extend [atype & proto+mmaps]
  (doseq [[proto mmap] (partition 2 proto+mmaps)]
    (when-not (and (map? proto) (:impls proto))
      (throw (new IllegalArgumentException (str "Protocol not found: " proto))))
    (swap! (:impls proto) update atype merge mmap))
  nil)
(defn- emit-impl* [[p & fs]]
  [p (zipmap (map #(keyword (name (first %))) fs) (map #(cons 'clojure.core/fn (next %)) fs))])
(defn- parse-impls* [specs]
  (loop [ret {} s specs]
    (if (seq s)
      (recur (assoc ret (first s) (take-while seq? (next s))) (drop-while seq? (next s)))
      ret)))
(defn- protocol-sym?* [sym]
  (let [v (resolve sym)] (and (var? v) (map? @v) (:impls @v))))
(defmacro extend-type [t & specs]
  `(extend ~t ~@(mapcat (fn [[p fs]]
                          (if (protocol-sym?* p)
                            [p (into {} (map (fn [f] [(keyword (name (first f))) (cons 'clojure.core/fn (next f))]) fs))]
                            []))
                        (parse-impls* specs))))
(defmacro extend-protocol [p & specs]
  (let [impls (parse-impls* specs)]
    `(do ~@(map (fn [[t fs]] `(extend-type ~t ~p ~@fs)) impls) nil)))
(declare extends?)
(defn satisfies? [proto x] (boolean (or (extends? proto (class x)) (some #(protocol-impl* proto % x) (map keyword (:methods proto))))))
(declare satisfies?)
(defn extends? [proto atype] (boolean (or (get @(:impls proto) atype) (some #(get @(:impls proto) %) (snabb.impl/class-supers* atype)))))

;; clojure.core's Inst protocol; java.util.Date implements it.
(defprotocol Inst (inst-ms* [inst]))
(extend java.util.Date Inst {:inst-ms* (fn [d] (snabb.impl/date-ms* d))})
(defn inst-ms [inst] (inst-ms* inst))
(defn inst? [x] (satisfies? Inst x))

;; ---------------------------------------------------------------- records and types

(defn- munge-ns* [s] (apply str (map #(if (= % \-) \_ %) (str s))))
(defn- field-binds* [this fields]
  (mapcat (fn [f i] (when-not (or (:volatile-mutable (meta f)) (:unsynchronized-mutable (meta f)))
                      [(with-meta f nil) `(snabb.impl/field* ~this ~i)]))
          fields (range)))
(defn- mutable-walk*
  ;; A method body with a deftype's mutable fields read from, and set! into,
  ;; the instance itself, so a set! is seen by the next read. A local that
  ;; shadows a mutable field's name is not told apart.
  [this m form]
  (let [w #(mutable-walk* this m %)]
    (cond (and (seq? form) (= 'quote (first form))) form
          (and (seq? form) (= 'set! (first form)) (contains? m (second form)))
          `(snabb.impl/set-field!* ~this ~(m (second form)) ~(w (nth form 2)))
          (symbol? form) (if-let [i (m form)] `(snabb.impl/field* ~this ~i) form)
          ;; a macro call is expanded first, so a set! it writes is seen
          (and (seq? form) (symbol? (first form)) (not (m (first form)))
               (let [v (resolve (first form))] (and (var? v) (.isMacro ^clojure.lang.Var v))))
          (let [e (macroexpand-1 form)] (if (identical? e form) form (w e)))
          (seq? form) (with-meta (apply list (map w form)) (meta form))
          (map-entry? form) form
          (vector? form) (with-meta (mapv w form) (meta form))
          (map? form) (with-meta (into {} (map (fn [[k v]] [(w k) (w v)])) form) (meta form))
          (set? form) (with-meta (into #{} (map w) form) (meta form))
          :else form)))
(defn- method-body* [this fields body]
  (let [m (into {} (keep-indexed (fn [i f] (when (or (:volatile-mutable (meta f)) (:unsynchronized-mutable (meta f)))
                                             [(with-meta f nil) i]))
                                 fields))]
    `(let [~@(field-binds* this fields)]
       ~@(if (seq m) (map #(mutable-walk* this m %) body) body))))
(defn- emit-type-impls* [cname fields specs]
  (mapcat (fn [[p fs]]
            (if (protocol-sym?* p)
              [`(swap! (:inline ~p) conj ~cname)
               `(extend ~cname ~p
                  ~(into {} (map (fn [[mname params & body]]
                                   (let [this (first params)
                                         this (if (= this '_) (gensym "this") this)]
                                     [(keyword (name mname))
                                      `(fn [~this ~@(rest params)]
                                         ~(method-body* this fields body))]))
                                 fs)))]
              []))
          (parse-impls* specs)))
(defn- iface-methods* [fields specs]
  ;; {:method (fn ([this ...] body) ...)} for the specs that are not protocols:
  ;; Object, IFn, IDeref and the other interfaces, every arity in one fn.
  (let [ms (mapcat (fn [[p fs]] (when-not (protocol-sym?* p) fs)) (parse-impls* specs))]
    (into {} (map (fn [[mname arities]]
                    [(keyword (name mname))
                     `(fn ~@(map (fn [[_ params & body]]
                                   (let [this (first params)
                                         this (if (= this '_) (gensym "this") this)]
                                     `([~this ~@(rest params)]
                                       ~(method-body* this fields body))))
                                 arities))])
                  (group-by first ms)))))
(defn- check-impls* [specs]
  ;; SCI implements these as protocols it does not have. bb compiles
  ;; babashka.process, whose Process record has it (clj/babashka_process.clj).
  (doseq [p (keys (parse-impls* specs))
          :when (and (#{'clojure.lang.IBlockingDeref 'IBlockingDeref} p)
                     (not= 'babashka.process (ns-name *ns*)))]
    (throw (ex-info (str "Protocol not found: clojure.lang.IBlockingDeref") {:type :sci/error}))))
(def ^:private map-inherent-ifaces*
  ;; APersistentMap's interfaces and IObj's: bb's deftype allows these with
  ;; IPersistentMap (babashka.impl.deftype).
  #{"clojure.lang.IPersistentMap" "java.util.Map" "java.lang.Iterable" "java.io.Serializable"
    "clojure.lang.MapEquivalence" "clojure.lang.IHashEq" "clojure.lang.IFn" "java.util.concurrent.Callable"
    "java.lang.Runnable" "clojure.lang.Associative" "clojure.lang.ILookup" "clojure.lang.IPersistentCollection"
    "clojure.lang.Seqable" "clojure.lang.Counted" "clojure.lang.IMeta" "clojure.lang.IObj"
    "clojure.lang.IKVReduce" "clojure.lang.IMapIterable" "clojure.lang.Reversible"})
(defn- check-map-type* [specs]
  (let [names (remove #{"java.lang.Object"} (keep (fn [p] (let [r (resolve p)] (when (class? r) (.getName r)))) (keys (parse-impls* specs))))
        has (set names)]
    (cond (has "clojure.lang.IPersistentMap")
          (when-let [novel (seq (remove map-inherent-ifaces* names))]
            (throw (ex-info (str "Babashka supports deftype with map interfaces, but " (pr-str (set novel)) " is not supported.") {:type :sci/error})))
          (or (has "clojure.lang.ILookup") (has "clojure.lang.Associative"))
          (let [reifiable (filter #{"clojure.lang.ILookup" "clojure.lang.Associative" "clojure.lang.IFn" "clojure.lang.Seqable" "clojure.lang.Counted" "clojure.lang.IDeref" "java.lang.Iterable" "clojure.lang.IPersistentCollection" "clojure.lang.IMeta" "clojure.lang.IObj" "java.lang.Comparable"} names)]
            (throw (ex-info (str "Babashka's deftype supports full map types (add IPersistentMap to the interface list)."
                                 (when (seq reifiable)
                                   (str " Alternatively, use reify for individual interfaces like "
                                        (clojure.string/join ", " (map #(subs % (inc (clojure.string/last-index-of % "."))) reifiable)) ".")))
                            {:type :sci/error}))))))
(defn- iface-classes* [specs]
  (vec (keep (fn [p] (let [r (resolve p)] (when (class? r) r))) (keys (parse-impls* specs)))))
(defmacro defrecord [rname fields & specs]
  (check-impls* specs)
  (let [cname (symbol (str (munge-ns* (ns-name *ns*)) "." rname))
        fields (vec (map #(with-meta % nil) fields))]
    `(do
       (snabb.impl/def-class* '~rname (snabb.impl/make-record-class* '~cname '~fields true ~(iface-classes* specs)))
       ;; After the class, so a method can name its own type.
       (snabb.impl/set-methods* ~rname ~(iface-methods* fields specs))
       ~@(emit-type-impls* rname fields specs)
       (defn ~(symbol (str "->" rname)) [~@fields] (new ~rname ~@fields))
       (defn ~(symbol (str "map->" rname)) [m#] (snabb.impl/record-from-map* ~rname m#))
       ~rname)))
(defmacro deftype [tname fields & specs]
  (check-impls* specs)
  (check-map-type* specs)
  (let [cname (symbol (str (munge-ns* (ns-name *ns*)) "." tname))
        mfields fields
        fields (vec (map #(with-meta % nil) fields))]
    `(do
       (snabb.impl/def-class* '~tname (snabb.impl/make-record-class* '~cname '~fields false ~(iface-classes* specs)))
       (snabb.impl/set-methods* ~tname ~(iface-methods* mfields specs))
       ~@(emit-type-impls* tname mfields specs)
       (defn ~(symbol (str "->" tname)) [~@fields] (new ~tname ~@fields))
       ~tname)))
(defmacro reify [& specs]
  ;; One class per reify site, made at expansion; each instance holds its own
  ;; methods, protocol and interface alike, since they close over locals.
  (let [impls (parse-impls* specs)
        ifaces (vec (keep (fn [p] (let [r (resolve p)] (when (class? r) r))) (keys impls)))
        ;; bb's reify implements one Java interface; IDeref and IAtom are
        ;; protocols in SCI, so they do not count.
        _ (when (< 1 (count (remove #{clojure.lang.IDeref clojure.lang.IAtom} ifaces)))
            (throw (UnsupportedOperationException. "babashka reify only supports implementing a single interface")))
        cls (snabb.impl/make-reify-class* (gensym (str (munge-ns* (ns-name *ns*)) "$reify__")) ifaces)
        ms (mapcat val impls)]
    (doseq [p (keys impls) :when (protocol-sym?* p)]
      (extend cls @(resolve p) {})
      (swap! (:inline @(resolve p)) conj cls))
    `(snabb.impl/reify* ~cls
                         ~(into {} (map (fn [[mname arities]]
                                          [(keyword (name mname))
                                           `(fn ~@(map (fn [[_ params & body]] `(~params ~@body)) arities))])
                                        (group-by first ms))))))
(defmacro definterface [name & sigs]
  `(snabb.impl/def-class* '~name (snabb.impl/host-class* ~(str (munge-ns* (ns-name *ns*)) "." name) nil [] [] {})))
(defn Throwable->map
  "Constructs a data representation for a Throwable with keys:
  :cause, :via, :trace and :data."
  [o]
  (let [via (loop [via [] t o]
              (if t
                (recur (conj via (cond-> {:type (symbol (.getName (class t))) :message (ex-message t)}
                                   (ex-data t) (assoc :data (ex-data t))))
                       (ex-cause t))
                via))
        root (peek via)]
    (cond-> {:via via :trace [] :cause (:message root)}
      (:data root) (assoc :data (:data root)))))
(defn- hex-string* [n] (format "%x" n))
(defmacro proxy
  "A reify whose methods see the instance as this, and whose bodies leave
  out the this parameter, as Clojure's proxy."
  [class-and-interfaces args & fs]
  (if (and (= 1 (count class-and-interfaces))
           (let [r (resolve (first class-and-interfaces))] (and (class? r) (= "java.lang.ThreadLocal" (.getName r))))
           (= '[initialValue] (map first fs)))
    ;; The ThreadLocal idiom: a reify would lack ThreadLocal's own get and set.
    `(ThreadLocal/withInitial (fn [] ~@(drop 2 (first fs))))
    (let [named (map #(if (symbol? %) % (symbol (str %))) class-and-interfaces)
          ifaces (vec (keep (fn [p] (let [r (resolve p)] (when (class? r) r))) named))
          cls (snabb.impl/make-reify-class* (gensym (str (munge-ns* (ns-name *ns*)) ".proxy$")) ifaces)
          arities (fn [f] (let [body (rest f)] (if (vector? (first body)) [body] body)))]
      (doseq [p named :when (protocol-sym?* p)]
        (extend cls @(resolve p) {})
        (swap! (:inline @(resolve p)) conj cls))
      `(snabb.impl/reify* ~cls
                           ~(into {} (map (fn [[mname fs]]
                                            [(keyword (name mname))
                                             `(fn ~@(map (fn [[params & body]] `([~'this ~@params] ~@body))
                                                         (mapcat arities fs)))])
                                          (group-by first fs)))))))
(defn proxy-super* [this meth args]
  (case meth
    "toString" (str (.getName (class this)) "@" (hex-string* (System/identityHashCode this)))
    "hashCode" (System/identityHashCode this)
    "equals" (identical? this (first args))
    "cons" (let [x (first args)]
             (if (map? x)
               (reduce (fn [m [k v]] (.assoc m k v)) this x)
               (.assoc this (nth x 0) (nth x 1))))
    (throw (UnsupportedOperationException. (str "proxy-super " meth)))))
(defmacro proxy-super [meth & args] `(proxy-super* ~'this ~(name meth) [~@args]))

;; ---------------------------------------------------------------- namespaces

(defn refer [ns-sym & filters] (snabb.impl/refer* ns-sym (apply hash-map filters)))
(defn- load-lib* [lib opts]
  (when-not (:as-alias opts) (snabb.impl/require* lib (:reload opts)))
  (when-let [a (:as opts)] (alias a lib))
  (when-let [a (:as-alias opts)] (create-ns lib) (alias a lib))
  (when-let [r (:refer opts)]
    (when-not (or (= r :all) (sequential? r))
      (throw (new Exception ":refer value must be a sequential collection of symbols")))
    (when-not (= r :all)
      (let [pubs (ns-publics lib)]
        (doseq [s r] (when-not (contains? pubs s) (throw (new Exception (str s " does not exist")))))))
    (if (= r :all)
      (snabb.impl/refer* lib {:rename (:rename opts)})
      (snabb.impl/refer* lib {:only r :rename (:rename opts)}))))
(defn require [& args]
  (let [flags (set (filter keyword? args))
        bad (remove #{:reload :reload-all :verbose} flags)]
    (when (seq bad)
      (throw (ex-info (str "Unsupported option(s) supplied: " (clojure.string/join "," bad)) {:type :sci/error})))
    (doseq [spec (remove keyword? args)]
      (cond
        (symbol? spec) (load-lib* spec {:reload (contains? flags :reload)})
        (and (vector? spec) (or (nil? (second spec)) (keyword? (second spec))))
        (load-lib* (first spec) (assoc (apply hash-map (rest spec)) :reload (contains? flags :reload)))
        (or (vector? spec) (seq? spec))
        (let [prefix (first spec)]
          (doseq [sub (rest spec)]
            (let [n (name (if (symbol? sub) sub (first sub)))]
              (when (clojure.string/includes? n ".")
                (throw (ex-info (str "Found lib name '" n "' containing period with prefix '" prefix "'.  lib names inside prefix lists must not contain periods") {:type :sci/error}))))
            (if (symbol? sub)
              (load-lib* (symbol (str prefix "." sub)) {})
              (load-lib* (symbol (str prefix "." (first sub))) (apply hash-map (rest sub))))))
        :else (throw (new Exception (str "Unsupported libspec: " spec)))))
    nil))
(defn use [& args]
  (doseq [spec (remove keyword? args)]
    (if (symbol? spec)
      (do (snabb.impl/require* spec false) (snabb.impl/refer* spec {}))
      (let [lib (first spec) opts (apply hash-map (rest spec))]
        (snabb.impl/require* lib false)
        (snabb.impl/refer* lib (select-keys opts [:only :exclude :rename]))))))
(defmacro ns [name & references]
  (when-not (symbol? name)
    (throw (new IllegalArgumentException (str "Namespace name must be symbol, got: " (pr-str name)))))
  (let [doc (when (string? (first references)) (first references))
        references (if doc (next references) references)
        attr (when (map? (first references)) (first references))
        references (if attr (next references) references)
        m (merge (meta name) attr (when doc {:doc doc}))
        process (fn [[kname & args]]
                  (case kname
                    :require `(require ~@(map #(list 'quote %) args))
                    :use `(use ~@(map #(list 'quote %) args))
                    :refer-clojure `(snabb.impl/refer* 'clojure.core (hash-map ~@(map #(list 'quote %) args)))
                    :import `(import ~@(map #(list 'quote %) args))
                    :gen-class nil
                    :load nil
                    nil))]
    `(do (in-ns '~name)
         (reset-meta! *ns* '~(not-empty m))
         ~@(map process references)
         nil)))

;; ---------------------------------------------------------------- misc

(defn print-method* [x w] (snabb.impl/write* w (pr-str x)))
(defn printf* [fmt & args] (print (apply format fmt args)))
(defn char-escape-string* [c] nil)
(defn ex-triage [x] x)
(defn num? [x] (number? x))
(defn instance-of* [c x] (instance? c x))
(def char-name-string {\newline "newline" \tab "tab" \space "space" \backspace "backspace" \formfeed "formfeed" \return "return"})
(def char-escape-string {\newline "\\n" \tab "\\t" \return "\\r" \" "\\\"" \\ "\\\\" \formfeed "\\f" \backspace "\\b"})
(defn bound-fn* [f] (let [bs (get-thread-bindings)] (fn [& args] (push-thread-bindings bs) (try (apply f args) (finally (pop-thread-bindings))))))
(defmacro bound-fn [& fntail] `(bound-fn* (fn ~@fntail)))
(defn abs* [x] (abs x))

;; ---------------------------------------------------------------- the long tail

(defmacro lazy-cat [& colls] `(concat ~@(map (fn [c] `(lazy-seq ~c)) colls)))
(defn some-vals [m]
  (let [r (reduce-kv (fn [acc k v] (if (nil? v) (dissoc acc k) acc)) m m)]
    (when (seq r) r)))
(defn with-bindings* [binding-map f & args]
  (push-thread-bindings binding-map)
  (try (apply f args) (finally (pop-thread-bindings))))
(defmacro with-bindings [binding-map & body] `(with-bindings* ~binding-map (fn [] ~@body)))
(defmacro amap [a idx ret expr]
  `(let [a# ~a l# (alength a#) ~ret (aclone a#)]
     (loop [~idx 0]
       (if (< ~idx l#) (do (aset ~ret ~idx ~expr) (recur (unchecked-inc ~idx))) ~ret))))
(defmacro areduce [a idx ret init expr]
  `(let [a# ~a l# (alength a#)]
     (loop [~idx 0 ~ret ~init]
       (if (< ~idx l#) (recur (unchecked-inc-int ~idx) ~expr) ~ret))))
(defn reductions
  ([f coll] (lazy-seq (if-let [s (seq coll)] (reductions f (first s) (rest s)) (list (f)))))
  ([f init coll]
   (if (reduced? init)
     (list @init)
     (cons init (lazy-seq (when-let [s (seq coll)] (reductions f (f init (first s)) (rest s))))))))
(defn partitionv
  ([n coll] (partitionv n n coll))
  ([n step coll]
   (lazy-seq (when-let [s (seq coll)]
               (let [p (into [] (take n) s)]
                 (when (= n (count p)) (cons p (partitionv n step (nthrest s step))))))))
  ([n step pad coll]
   (lazy-seq (when-let [s (seq coll)]
               (let [p (into [] (take n) s)]
                 (if (= n (count p))
                   (cons p (partitionv n step pad (nthrest s step)))
                   (list (into [] (take n) (concat p pad)))))))))
(defn partitionv-all
  ([n coll] (partitionv-all n n coll))
  ([n step coll]
   (lazy-seq (when-let [s (seq coll)]
               (let [seg (into [] (take n) s)]
                 (cons seg (partitionv-all n step (drop step s))))))))
(defn splitv-at [n coll] [(into [] (take n) coll) (drop n coll)])
(defn random-sample
  ([prob] (filter (fn [_] (< (rand) prob))))
  ([prob coll] (filter (fn [_] (< (rand) prob)) coll)))
(defn bounded-count [n coll]
  (if (counted? coll) (count coll)
    (loop [i 0 s (seq coll)] (if (and s (< i n)) (recur (inc i) (next s)) i))))
(defn replicate [n x] (take n (repeat x)))
(defn comparator [pred] (fn [x y] (cond (pred x y) -1 (pred y x) 1 :else 0)))
(defn clojure-version [] "1.12.6-SCI")
(defn munge [s]
  (let [m {\- "_" \? "_QMARK_" \! "_BANG_" \* "_STAR_" \+ "_PLUS_" \> "_GT_" \< "_LT_" \= "_EQ_"
           \/ "_SLASH_" \' "_SINGLEQUOTE_" \& "_AMPERSAND_" \% "_PERCENT_" \: "_COLON_" \. "_DOT_"}
        r (apply str (map (fn [c] (get m c c)) (str s)))]
    (if (symbol? s) (symbol r) r)))
(defn namespace-munge [ns] (.replace (str ns) \- \_))
(defn test [v] (let [f (:test (meta v))] (if f (do (f) :ok) :no-test)))
(defn requiring-resolve [sym]
  (if (qualified-symbol? sym)
    (or (resolve sym) (do (require (symbol (namespace sym))) (resolve sym)))
    (throw (new IllegalArgumentException (str "Not a qualified symbol: " sym)))))
(defn rationalize [x] (if (float? x) (let [s (str x)] (read-string (str (bigdec x)))) x))
(def ^:private taps (atom #{}))
(defn add-tap [f] (swap! taps conj f) nil)
(defn remove-tap [f] (swap! taps disj f) nil)
(defn tap> [x] (doseq [f @taps] (try (f x) (catch Throwable _ nil))) true)
;; Clojure's: futures kept ahead of the consumer by the processor count + 2.
;; No regex literal: one compiled at load reads pcre2's Unicode tables, 128 KB
;; of idle private memory.
(def ^:private ncpu*
  (delay (let [s (str "\n" (slurp "/proc/cpuinfo"))]
           (loop [i 0 n 0]
             (let [j (.indexOf s "\nprocessor" i)]
               (if (neg? j) (max 1 n) (recur (inc j) (inc n))))))))
(defn pmap
  ([f coll]
   (let [n (+ 2 @ncpu*)
         rets (map #(future (f %)) coll)
         step (fn step [[x & xs :as vs] fs]
                (lazy-seq
                 (if-let [s (seq fs)]
                   (cons (deref x) (step xs (rest s)))
                   (map deref vs))))]
     (step rets (drop n rets))))
  ([f coll & colls]
   (let [step (fn step [cs]
                (lazy-seq
                 (let [ss (map seq cs)]
                   (when (every? identity ss)
                     (cons (map first ss) (step (map rest ss)))))))]
     (pmap #(apply f %) (step (cons coll colls))))))
(defn pcalls [& fns] (pmap #(%) fns))
(defmacro pvalues [& exprs] `(pcalls ~@(map (fn [e] (list 'fn [] e)) exprs)))
(defn seque ([s] s) ([n-or-q s] s))
(defn iterator-seq [it]
  (if (snabb.impl/method* it :hasNext)
    (seq ((fn step [] (lazy-seq (when (.hasNext it) (cons (.next it) (step)))))))
    (seq it)))
(defn enumeration-seq [e] (seq e))
(defn supers [c] (when-let [s (seq (rest (snabb.impl/class-supers* c)))] (set s)))

(defn unchecked-inc-int [x] (unchecked-int (unchecked-inc x)))
(defn unchecked-dec-int [x] (unchecked-int (unchecked-dec x)))
(defn unchecked-add-int [x y] (unchecked-int (unchecked-add x y)))
(defn unchecked-subtract-int [x y] (unchecked-int (- x y)))
(defn unchecked-multiply-int [x y] (unchecked-int (unchecked-multiply x y)))
(defn unchecked-negate [x] (if (= x Long/MIN_VALUE) x (- x)))
(defn unchecked-negate-int [x] (unchecked-int (- x)))
(defn unchecked-divide-int [x y] (quot x y))
(defn unchecked-remainder-int [x y] (rem x y))
(defn unchecked-char [x] (char (bit-and (if (char? x) (int x) (long x)) 0xffff)))
(defn unchecked-double [x] (double x))
(defn unchecked-float [x] (float x))
(def ^:dynamic *1 nil)
(def ^:dynamic *2 nil)
(def ^:dynamic *3 nil)
(def ^:dynamic *e nil)
(def ^:dynamic *print-dup* false)
(def ^:dynamic *read-eval* true)
(def ^:dynamic *math-context* nil)
(def ^:dynamic *compile-files* false)
(def ^:dynamic *compile-path* nil)
(def ^:dynamic *compiler-options* nil)
(def ^:dynamic *source-path* nil)
(def ^:dynamic *repl* false)
(def ^:dynamic *reader-resolver* nil)
(def ^:dynamic *suppress-read* nil)
(def default-data-readers
  ;; bb's: the readers of #inst and #uuid, as vars in their namespaces
  {'inst (intern (create-ns 'clojure.instant) 'read-instant-date
                 (fn [s] (read-string (str "#inst " (pr-str s)))))
   'uuid (intern (create-ns 'clojure.uuid) (with-meta 'default-uuid-reader {:private true})
                 (fn [s]
                   (if (string? s)
                     (read-string (str "#uuid " (pr-str s)))
                     (throw (RuntimeException. "#uuid data reader expected string")))))})
(defn hash-combine [seed hash] (snabb.impl/hash-combine* seed hash))
(defn hash-ordered-coll [coll] (snabb.impl/hash-ordered* coll))
(defn hash-unordered-coll [coll] (snabb.impl/hash-unordered* coll))

;; clojure.pprint calls these private helpers of Clojure's core_print.clj.
(defn- strip-ns [named]
  (if (symbol? named) (symbol nil (name named)) (keyword nil (name named))))
(defn- lift-ns
  "Returns [lifted-ns lifted-map] or nil if m can't be lifted."
  [m]
  (when *print-namespace-maps*
    (loop [ns nil
           [[k v :as entry] & entries] (seq m)
           kvs []]
      (if entry
        (when (qualified-ident? k)
          (if ns
            (when (= ns (namespace k))
              (recur ns entries (conj kvs [(strip-ns k) v])))
            (when-let [new-ns (namespace k)]
              (recur new-ns entries (conj kvs [(strip-ns k) v])))))
        [ns (apply conj {} kvs)]))))

(defn agent-error [a] nil)

(declare unquote unquote-splicing)
