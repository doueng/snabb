;; Vendored from borkdude/edamame 1.6.44 (edamame/impl/macros.cljc), the version bb bundles,
;; under the Eclipse Public License 1.0, as its project.clj declares.
;; Changes: it reads through snabb's private tools.reader copy
;; (clojure.tools.reader.* renamed to snabb.tools-reader.*).

(ns ^:no-doc edamame.impl.macros
  #?(:cljs
     (:require-macros
      [edamame.impl.macros :refer [deftime ?]])))

(defmacro deftime
  "Private. deftime macro from https://github.com/cgrand/macrovich"
  [& body]
  (when #?(:cljs (when-let [n (and *ns* (ns-name *ns*))]
                   (re-matches #".*\$macros" (name n)))
           :cljd true
           :default (not (:ns &env)))
    `(do ~@body)))

(deftime
  (defmacro ?
    "Private. case macro from https://github.com/cgrand/macrovich"
    [& {:keys [cljs clj cljd]}]
    #?(:cljd cljd
       :default
       (if (contains? &env '&env)
         `(if (:ns ~'&env) ~cljs ~clj)
         (if #?(:cljs true :default (:ns &env))
           cljs
           clj)))))
