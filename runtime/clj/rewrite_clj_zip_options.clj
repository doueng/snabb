;; Vendored from clj-commons/rewrite-clj 1.3.58 (src/rewrite_clj/zip/options.cljc), the version bb bundles,
;; under the MIT License, Copyright (c) 2013-2018 Yannick Scherer and
;; contributors; its text is in runtime/clj/rewrite_clj.LICENSE.
;; Unchanged.

(ns ^:no-doc rewrite-clj.zip.options
  (:require [rewrite-clj.node.protocols :as protocols]))

#?(:clj (set! *warn-on-reflection* true))

(def default-zipper-opts
  {:track-position? false
   :auto-resolve protocols/default-auto-resolve})

(defn get-opts [zloc]
  (:rewrite-clj.zip/opts (meta zloc)))

(defn set-opts [zloc opts]
  (vary-meta zloc assoc :rewrite-clj.zip/opts (merge default-zipper-opts opts)))
