;; Vendored from clj-commons/rewrite-clj 1.3.58 (src/rewrite_clj/parser/keyword.cljc), the version bb bundles,
;; under the MIT License, Copyright (c) 2013-2018 Yannick Scherer and
;; contributors; its text is in runtime/clj/rewrite_clj.LICENSE.
;; Unchanged.

(ns ^:no-doc rewrite-clj.parser.keyword
  (:require [rewrite-clj.node.keyword :as nkeyword]
            [rewrite-clj.reader :as reader]))

#?(:clj (set! *warn-on-reflection* true))

(defn parse-keyword
  [#?(:cljs ^not-native reader :default reader)]
  (reader/ignore reader)
  (if-let [c (reader/peek reader)]
    (if (= c \:)
      (do
        (reader/next reader)
        (nkeyword/keyword-node
         (reader/read-keyword reader)
         true))
      (nkeyword/keyword-node (reader/read-keyword reader)))
    (reader/throw-reader reader "unexpected EOF while reading keyword.")))
