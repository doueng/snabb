;; A keep-alive connection whose server died must not be handed out again
;; (T261). std's http.Client pooled a connection whose request failed
;; before its response began, so once a GET hit a server killed under it,
;; every later GET to that port, a new server's included, failed with
;; WriteFailed: view's tests waited 30 s for a server that was up. Java's
;; HttpClient also sends an idempotent request again, once, on a new
;; connection. The race needs a real kill, so each round's servers are
;; children; five rounds caught the bug in 99% of runs.
;;   build/snabb test/runtime/http_pool.clj build/snabb
(require '[babashka.process :as p]
         '[clojure.java.io :as io]
         '[org.httpkit.client :as c])

(def snabb (or (first *command-line-args*) "build/snabb"))

(defn serve
  "A server child on port, once it listens."
  [port body]
  (let [child (p/process [snabb "-e" (str "(require '[org.httpkit.server :as s]) (s/run-server (fn [_] {:status 200 :body \"" body "\"}) {:ip \"127.0.0.1\" :port " port "}) (println :listening) @(promise)")])]
    (when-not (= ":listening" (.readLine (io/reader (:out child))))
      (throw (ex-info "the server did not start" {:port port :err (slurp (:err child))})))
    child))

(defn hit [url]
  (let [r @(c/get url {:as :text :timeout 60000})]
    (or (:body r) (str "error: " (some-> (:error r) ex-message)))))

(defn round
  "The answers after a second server took the port of a first one killed
  while this client kept a connection to it: all b's on Java's client. The
  port lies below the kernel's ephemeral range (32768 up): one inside it
  may be the source port of any connection on the machine, and then neither
  server can bind it."
  [port]
  (let [url (str "http://127.0.0.1:" port "/")
        a (serve port "a")]
    (try
      (hit url)
      (p/destroy a)
      (dorun (take-while #(= "a" %) (repeatedly #(hit url))))
      (finally
        (p/destroy a)
        @a))
    (let [b (serve port "b")]
      (try (vec (repeatedly 3 #(hit url)))
           (finally
             (p/destroy b)
             @b)))))

(let [rounds (vec (map round (range 21000 21005)))
      ok? (every? #(= ["b" "b" "b"] %) rounds)]
  (println (if ok? "ok  " "FAIL") "a dead server's keep-alive connection is not reused" (if ok? "" (pr-str rounds)))
  (System/exit (if ok? 0 1)))
