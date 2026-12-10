;; Vendored from clj-commons/rewrite-clj 1.3.58 (src/rewrite_clj/node/extras.cljc), the version bb bundles,
;; under the MIT License, Copyright (c) 2013-2018 Yannick Scherer and
;; contributors; its text is in runtime/clj/rewrite_clj.LICENSE.
;; Unchanged.

(ns ^:no-doc rewrite-clj.node.extras
  (:require [rewrite-clj.node.comment :as ncomment]
            [rewrite-clj.node.whitespace :as nwhitespace]))

(defn whitespace-or-comment?
  "Check whether the given node represents whitespace or comment."
  [node]
  (or (nwhitespace/whitespace? node)
      (ncomment/comment? node)))
