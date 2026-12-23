;; Edge-case and stress tests for snabb's io_uring scheduler and proactive I/O
;; (runtime/uring.zig, lib_proc.zig, lib_fiber.zig, lib_net.zig, lib_io.zig,
;; lib_flat.zig). Run both with io_uring enabled and with FBB_NO_URING=1:
;;   build/snabb test/runtime/uring.clj
;;   FBB_NO_URING=1 build/snabb test/runtime/uring.clj
(require '[babashka.process :as p]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[org.httpkit.server :as http])

(def failures (atom 0))

;; Ends a wait that would hang; how long a passing one takes is the machine's
;; load, not a result.
(def hang-ms 60000)

(defn check [what ok? detail]
  (if ok?
    (println "ok  " what)
    (do (swap! failures inc) (println "FAIL" what detail))))

;; 1. Immediate port rebind after server-stop!: verifies unwatch-fd*/onCloseFd
;;    flushes ASYNC_CANCEL under DEFER_TASKRUN so the kernel drops its file ref
;;    before close(2).
(let [rebind-ok
      (try
        (dotimes [_ 10]
          (let [srv (http/run-server (fn [_] {:status 200 :body "ok"})
                                     {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
                port (http/server-port srv)
                ;; Arm and fire the watched listening socket at least once.
                c (java.net.Socket. "127.0.0.1" port)]
            (let [out (.getOutputStream c)
                  in (.getInputStream c)]
              (.write out (.getBytes "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"))
              (.flush out)
              (let [resp (slurp in)]
                (when-not (str/includes? resp "200 OK")
                  (throw (ex-info "unexpected response" {:resp resp})))))
            (.close c)
            ;; Stop and IMMEDIATELY rebind the same port with zero sleep.
            @(http/server-stop! srv)
            (let [ss (java.net.ServerSocket. port 16 (java.net.InetAddress/getByName "127.0.0.1"))]
              (.close ss))))
        true
        (catch Throwable e e))]
  (check "immediate port rebind after server-stop!" (true? rebind-ok) rebind-ok))

;; 2. Small pump-feed* closes child stdin promptly even when parent polls
;;    without parking in uringRound, and big bidirectional pipes transfer whole.
(let [proc (p/process ["cat"] {:in "instant-eof\n" :out :string})
      deadline (+ (System/currentTimeMillis) hang-ms)]
  ;; Busy poll .isAlive without calling Thread/sleep or waitFor first.
  (loop []
    (when (and (.isAlive ^java.lang.Process (:proc proc))
               (< (System/currentTimeMillis) deadline))
      (recur)))
  (let [exited-without-park (not (.isAlive ^java.lang.Process (:proc proc)))
        res @proc]
    (check "small pump-feed* closes stdin immediately"
           (and exited-without-park (= 0 (:exit res)) (= "instant-eof\n" (:out res)))
           {:exited-without-park exited-without-park :exit (:exit res) :out (:out res)})))

(let [big (apply str (repeat 4096 "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"))
      res (p/sh {:in big} "cat")]
  (check "256 KB bidirectional pump round-trip"
         (and (= 0 (:exit res)) (= (count big) (count (:out res))) (= big (:out res)))
         {:exit (:exit res) :len (count (:out res))}))

;; 3. Proactive sock-read* timeout cancellation and lossless subsequent reads.
;;    The writer waits for the timeout itself, not for a longer time: a process
;;    stopped past both saw the bytes before its read could time out.
(let [ss (java.net.ServerSocket. 0 16 (java.net.InetAddress/getByName "127.0.0.1"))
      port (.getLocalPort ss)
      timed-out-once (promise)
      srv-f (future
              (let [s (.accept ss)]
                (try
                  @timed-out-once
                  (let [out (.getOutputStream s)]
                    (.write out (.getBytes "after-timeout"))
                    (.flush out))
                  (finally (.close s)))))]
  (try
    (let [c (java.net.Socket. "127.0.0.1" port)]
      (try
        (.setSoTimeout c 20)
        (let [in (.getInputStream c)
              buf (byte-array 64)
              timed-out (try (.read in buf) false
                             (catch java.net.SocketTimeoutException _ true))]
          (deliver timed-out-once true)
          (.setSoTimeout c hang-ms)
          (let [n (.read in buf)
                got (when (pos? n) (String. buf 0 n "UTF-8"))]
            (check "sock-read* timeout cancels cleanly and preserves next bytes"
                   (and timed-out (= "after-timeout" got))
                   {:timed-out timed-out :got got})))
        (finally (.close c))))
    (deref srv-f hang-ms :timeout)
    (finally (.close ss))))

;; 4. Cancel race stress: writer sends right near the reader's timeout boundary;
;;    every byte written must be received (zero lost bytes across timeouts).
(let [ss (java.net.ServerSocket. 0 16 (java.net.InetAddress/getByName "127.0.0.1"))
      port (.getLocalPort ss)
      expected (apply str (for [i (range 40)] (format "%04d" i)))
      srv-f (future
              (let [s (.accept ss)]
                (try
                  (let [out (.getOutputStream s)]
                    (dotimes [i 40]
                      (Thread/sleep (if (even? i) 2 6))
                      (.write out (.getBytes (format "%04d" i)))
                      (.flush out)))
                  (finally (.close s)))))]
  (try
    (let [c (java.net.Socket. "127.0.0.1" port)]
      (try
        (.setSoTimeout c 4)
        (let [in (.getInputStream c)
              buf (byte-array 32)
              sb (StringBuilder.)]
          (loop [timeouts 0]
            (let [r (try (.read in buf)
                         (catch java.net.SocketTimeoutException _ :timeout))]
              (cond
                (= r :timeout) (when (< timeouts (quot hang-ms 4)) (recur (inc timeouts)))
                (neg? r) nil
                :else (do (.append sb (String. buf 0 r "UTF-8"))
                          (recur timeouts)))))
          (check "sock-read* timeout cancel race loses zero bytes"
                 (= expected (str sb))
                 {:expected-len (count expected) :got-len (.length sb)}))
        (finally (.close c))))
    (deref srv-f hang-ms :timeout)
    (finally (.close ss))))

;; 5. Closing socket from another fiber while a fiber is parked in sock-read*.
(let [ss (java.net.ServerSocket. 0 16 (java.net.InetAddress/getByName "127.0.0.1"))
      port (.getLocalPort ss)
      hold (promise)
      srv-f (future
              (let [s (.accept ss)]
                @hold
                (.close s)))]
  (try
    (let [c (java.net.Socket. "127.0.0.1" port)
          reader (future
                   (try
                     (.read (.getInputStream c) (byte-array 32))
                     :returned
                     (catch java.net.SocketException e (.getMessage e))))]
      (Thread/sleep 25)
      (.close c)
      (let [res (deref reader hang-ms :timeout)]
        (check "closing socket wakes fiber parked in sock-read*"
               (and (string? res) (str/includes? (str/lower-case res) "closed"))
               res)))
    (deliver hold true)
    (deref srv-f hang-ms :timeout)
    (finally (.close ss))))

;; 6. Concurrent fibers echoing 64 KB over 16 TCP connections simultaneously.
(defn- read-exact [^java.io.InputStream in n]
  (let [out (byte-array n)]
    (loop [off 0]
      (if (= off n)
        out
        (let [k (.read in out off (- n off))]
          (if (neg? k)
            (java.util.Arrays/copyOf out off)
            (recur (+ off k))))))))

(let [ss (java.net.ServerSocket. 0 64 (java.net.InetAddress/getByName "127.0.0.1"))
      port (.getLocalPort ss)
      n 16
      payload (apply str (repeat 2048 "0123456789abcdef0123456789abcdef"))
      plen (count payload)
      srv-f (future
              (let [handlers (doall
                              (for [_ (range n)]
                                (let [s (.accept ss)]
                                  (future
                                    (try
                                      (let [in (.getInputStream s)
                                            out (.getOutputStream s)
                                            bs (read-exact in plen)]
                                        (.write out bs)
                                        (.flush out))
                                      (finally (.close s)))))))]
                (run! #(deref % hang-ms :timeout) handlers)))]
  (try
    (let [clients (doall
                   (for [_ (range n)]
                     (future
                       (let [c (java.net.Socket. "127.0.0.1" port)]
                         (try
                           (let [out (.getOutputStream c)]
                             (.write out (.getBytes payload "UTF-8"))
                             (.flush out))
                           (String. (read-exact (.getInputStream c) plen) "UTF-8")
                           (finally (.close c)))))))
          results (mapv #(deref % hang-ms :timeout) clients)]
      (check "16 concurrent 64 KB TCP echoes"
             (every? #(= payload %) results)
             (mapv #(if (string? %) (count %) %) results)))
    (deref srv-f hang-ms :timeout)
    (finally (.close ss))))

;; 7. BufferedReader (lib_io.pull) over a pipe with sibling fibers active.
(let [proc (p/process ["sh" "-c" "for i in 1 2 3 4 5; do echo line-$i; done"])
      bg (future (Thread/sleep 10) :bg-done)
      lines (with-open [r (io/reader (:out proc))]
              (vec (line-seq r)))]
  @proc
  (check "BufferedReader over pipe with live sibling fiber"
         (and (= ["line-1" "line-2" "line-3" "line-4" "line-5"] lines)
              (= :bg-done (deref bg hang-ms :timeout)))
         {:lines lines :bg @bg}))

(when (pos? @failures) (System/exit 1))
(println "uring: all hold")
