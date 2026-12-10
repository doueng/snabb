;; Vendored from clj-commons/rewrite-clj 1.3.58 (src/rewrite_clj/custom_zipper/switchable.cljc), the version bb bundles,
;; under the MIT License, Copyright (c) 2013-2018 Yannick Scherer and
;; contributors; its text is in runtime/clj/rewrite_clj.LICENSE.
;; Unchanged.

(ns ^:no-doc rewrite-clj.custom-zipper.switchable)

#?(:clj (set! *warn-on-reflection* true))

(defn ^:no-doc custom-zipper?
  [value]
  (:rewrite-clj.custom-zipper.core/custom? value))

(defmacro defn-switchable
  [sym docstring params & body]
  (let [placeholders (repeatedly (count params) gensym)
        arglists (list params)]
    `(defn ~sym
       ~docstring
       {:arglists '~arglists}
       [~@placeholders]
       (if (custom-zipper? ~(first placeholders))
         (let [~@(interleave params placeholders)]
           ~@body)
         (~(symbol "clojure.zip" (name sym)) ~@placeholders)))))
