(ns snabb.gens.core
  "Generators only: programs in the core subset that model/quint/eval.qnt
  runs (ints, booleans, keywords, strings, nil, if, do, let, fn, loop/recur,
  try/catch/finally, throw, println, and, or, when). Typed, so every program
  is well formed by construction: arithmetic only on ints, println only on
  scalars, recur only in tail position, never across try. Forms are data;
  pr-str gives the source."
  (:require [clojure.test.check.generators :as gen]))

(def depth-max 4)

(def names '[a b c d x y z w u v])
(def words ["abc" "q" "zed" "hello"])

(defn- locals-of [env t] (vec (for [[s ty] env :when (= ty t)] s)))

(declare int-expr bool-expr)

(defn scalar-expr [env d]
  (gen/one-of [(int-expr env d) (bool-expr env d)
               (gen/elements [:k :done nil])
               (gen/elements words)
               (gen/return (list 'ex-message (list 'ex-info "m" {})))]))

(defn- leaf-int [env]
  (let [ls (locals-of env :int)]
    (if (seq ls) (gen/one-of [(gen/choose -5 20) (gen/elements ls)]) (gen/choose -5 20))))

(defn- fresh
  "A name not yet bound; the generator's depth bound keeps one free."
  [env]
  (let [free (remove (set (keys env)) names)]
    (assert (seq free))
    (gen/elements free)))

(defn int-expr [env d]
  (if (>= d depth-max)
    (leaf-int env)
    (let [d1 (inc d) sub (int-expr env d1)]
      (gen/frequency
       [[3 (leaf-int env)]
        [3 (gen/fmap (fn [[op a b]] (list op a b)) (gen/tuple (gen/elements '[+ - *]) sub sub))]
        [1 (gen/fmap #(list 'inc %) sub)]
        [2 (gen/fmap (fn [[c t e]] (list 'if c t e)) (gen/tuple (bool-expr env d1) sub sub))]
        [2 (gen/bind (fresh env)
                     (fn [s] (gen/fmap (fn [[init body]] (list 'let [s init] body))
                                       (gen/tuple sub (int-expr (assoc env s :int) d1)))))]
        [1 (gen/fmap (fn [[xs v]] (list 'do (cons 'println xs) v)) (gen/tuple (gen/vector (scalar-expr env (max 3 d1)) 1 3) sub))]
        [1 (gen/bind (gen/tuple (fresh env) (fresh env))
                     (fn [[p q]] (if (= p q) sub
                                     (gen/fmap (fn [[body x y]] (list (list 'fn [p q] body) x y))
                                               (gen/tuple (int-expr (assoc env p :int q :int) d1) sub sub)))))]
        [1 (gen/fmap (fn [[n start step]] (list 'loop ['i 0 'acc start] (list 'if (list '< 'i n) (list 'recur '(inc i) (list '+ 'acc step)) 'acc)))
                     (gen/tuple (gen/choose 0 6) sub (gen/elements '[i 1 2 (* i i)])))]
        [1 (gen/fmap (fn [[k]] (list 'let [(symbol "f") '(fn fact [n] (if (< n 1) 1 (* n (fact (- n 1)))))] (list 'f k)))
                     (gen/tuple (gen/choose 0 6)))]
        [1 (gen/fmap (fn [[body handler fin?]]
                       (concat (list 'try body (list 'catch 'Exception 'e handler))
                               (when fin? [(list 'finally '(println :finally))])))
                     (gen/tuple (gen/one-of [sub (gen/fmap (fn [[c v]] (list 'if c '(throw (ex-info "boom" {})) v))
                                                           (gen/tuple (bool-expr env d1) sub))])
                                sub gen/boolean))]
        [1 (gen/fmap (fn [[t e]] (list 'if (list 'when t true) e 0)) (gen/tuple (bool-expr env d1) sub))]]))))

(defn bool-expr [env d]
  (let [ls (locals-of env :bool)
        leaf (if (seq ls) (gen/one-of [gen/boolean (gen/elements ls)]) gen/boolean)]
    (if (>= d depth-max)
      leaf
      (let [d1 (inc d) i (int-expr env d1) b (bool-expr env d1)]
        (gen/frequency
         [[2 leaf]
          [3 (gen/fmap (fn [[op x y]] (list op x y)) (gen/tuple (gen/elements '[< =]) i i))]
          [1 (gen/fmap #(list 'not %) b)]
          [1 (gen/fmap (fn [[x y]] (list 'and x y)) (gen/tuple b b))]
          [1 (gen/fmap (fn [[x y]] (list 'or x y)) (gen/tuple b b))]])))))

(def program
  "A whole program: one expression, sometimes ending in an uncaught throw."
  (gen/frequency
   [[6 (int-expr {} 0)]
    [2 (scalar-expr {} 1)]
    [1 (gen/fmap (fn [v] (list 'do (list 'println v) '(throw (ex-info "top" {})))) (int-expr {} 2))]]))
