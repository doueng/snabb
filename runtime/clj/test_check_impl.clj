;; Vendored from org.clojure/test.check 1.1.1 (clojure/test/check/impl.cljc), the version bb
;; bundles, under the Eclipse Public License 1.0 below.
;   Copyright (c) Rich Hickey, Reid Draper, and contributors.
;   All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file epl-v10.html at the root of this distribution.
;   By using this software in any fashion, you are agreeing to be bound by
;   the terms of this license.
;   You must not remove this notice, or any other, from this software.

(ns clojure.test.check.impl)

(defn get-current-time-millis []
  (System/currentTimeMillis))
