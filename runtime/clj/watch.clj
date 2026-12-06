;; Descriptors the script serves while it waits (lib_proc.zig): each watched
;; descriptor has a fn, called with it when it is ready to read. A server
;; (clj/httpkit_server.clj) watches its listening socket and connections.
(ns snabb.watch)

(def ^:private handlers (atom {}))

(defn- ready! [fd]
  (when-let [f (get @handlers fd)]
    (try (f fd)
         (catch Throwable e
           (binding [*out* *err*] (println "snabb: a watched socket's handler threw:" (ex-message e)))))))

(snabb.impl/set-watch-hook* ready!)

(defn watch!
  "Calls f with fd each time fd is ready to read, while the script waits."
  [fd f]
  (swap! handlers assoc fd f)
  (snabb.impl/watch-fd* fd))

(defn unwatch! [fd]
  (swap! handlers dissoc fd)
  (snabb.impl/unwatch-fd* fd))
