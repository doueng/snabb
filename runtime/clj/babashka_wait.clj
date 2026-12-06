;; babashka.wait: wait for a TCP port to accept or a path to exist.
(ns babashka.wait)

(defn wait-for-port
  "Waits for host:port to accept a connection: {:host :port :took} once it
  does, or :default after :timeout ms (nil without one). :pause is the
  wait between tries, 100 ms."
  ([host port] (wait-for-port host port nil))
  ([host port {:keys [timeout pause] :as opts}]
   (let [t0 (System/currentTimeMillis)
         pause (or pause 100)]
     (loop [i 0]
       (let [ok (try (snabb.impl/sock-close* (snabb.impl/sock-connect* host port (or timeout 0))) true
                     (catch java.io.IOException _ false))
             took (- (System/currentTimeMillis) t0)]
         (cond ok {:host host :port port :took took}
               (and timeout (>= took timeout)) (:default opts)
               (> i 100000000) (:default opts)
               :else (do (Thread/sleep (if timeout (max 0 (min pause (- timeout took))) pause)) (recur (inc i)))))))))

(defn wait-for-path
  "Waits for path to exist: {:path :timeout :took} once it does, or
  :default after :timeout ms."
  ([path] (wait-for-path path nil))
  ([path {:keys [timeout pause] :as opts}]
   (let [t0 (System/currentTimeMillis)
         pause (or pause 100)]
     (loop [i 0]
       (let [ok (.exists (java.io.File. (str path)))
             took (- (System/currentTimeMillis) t0)]
         (cond ok (cond-> {:path path} timeout (assoc :timeout timeout) true (assoc :took took))
               (and timeout (>= took timeout)) (:default opts)
               (> i 100000000) (:default opts)
               :else (do (Thread/sleep (if timeout (max 0 (min pause (- timeout took))) pause)) (recur (inc i)))))))))
