;; babashka.classes: the classes this runtime knows, built in and host.
(ns babashka.classes)

(defn all-classes [] (snabb.impl/all-classes*))
