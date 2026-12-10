;; Vendored from clj-commons/rewrite-clj 1.3.58 (src/rewrite_clj/parser/string.cljc), the version bb bundles,
;; under the MIT License, Copyright (c) 2013-2018 Yannick Scherer and
;; contributors; its text is in runtime/clj/rewrite_clj.LICENSE.
;; Unchanged.

(ns ^:no-doc rewrite-clj.parser.string
  (:require [clojure.string :as string]
            [rewrite-clj.node.stringz :as nstring]
            [rewrite-clj.parser.impl :as pimpl]))

#?(:clj (set! *warn-on-reflection* true))

(defn parse-string
  [#?(:cljs ^not-native reader :default reader)]
  (nstring/string-node (pimpl/read-string-data reader)))

(defn parse-regex
  [#?(:cljs ^not-native reader :default reader)]
  (let [h (pimpl/read-string-data reader)]
    (string/join "\n" h)))
