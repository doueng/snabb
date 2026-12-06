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
         '[org.httpkit.client :as c])

(def snabb (or (first *command-line-args*) "build/snabb"))

(defn serve [port body]
  (p/process [snabb "-e" (str "(require '[org.httpkit.server :as s]) (s/run-server (fn [_] {:status 200 :body \"" body "\"}) {:ip \"127.0.0.1\" :port " port "}) @(promise)")]))

(defn hit [url]
  (let [r @(c/get url {:as :text :timeout 2000})]
    (or (:body r) (str "error: " (some-> (:error r) ex-message)))))

(defn until [f]
  (loop [n 0] (let [v (f)] (if (or v (> n 100)) v (do (Thread/sleep 50) (recur (inc n)))))))

(defn round
  "The answers after a second server took the port of a first one killed
  while this client kept a connection to it: all b's on Java's client."
  []
  (let [port (+ 40000 (rand-int 20000))
        url (str "http://127.0.0.1:" port "/")
        a (serve port "a")]
    (until #(= "a" (hit url)))
    (hit url)
    (p/destroy a)
    (dorun (take-while #(= "a" %) (repeatedly #(hit url))))
    (let [b (serve port "b")]
      (until #(= "b" (hit url)))
      (try (vec (repeatedly 3 #(hit url)))
           (finally (p/destroy b))))))

(let [rounds (vec (repeatedly 5 round))
      ok? (every? #(= ["b" "b" "b"] %) rounds)]
  (println (if ok? "ok  " "FAIL") "a dead server's keep-alive connection is not reused" (if ok? "" (pr-str rounds)))
  (System/exit (if ok? 0 1)))
