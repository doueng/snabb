;; org.httpkit.server as bb has it, on one thread: run-server listens, and
;; the script's waits (Thread/sleep, a promise's deref, a child's output or
;; exit) accept and answer requests through snabb.watch, one at a time,
;; which bb's server does on its own threads. Responses close their
;; connection (Connection: close). An async channel (as-channel) stays open:
;; send! with close? false streams its body chunked, as http-kit's does, and
;; the client hanging up calls on-close. A WebSocket upgrade (RFC 6455) is
;; an async channel too: send! writes a text or binary frame, on-receive
;; gets each whole message (fragments joined), pings are answered, and a
;; close frame or the client hanging up calls on-close.
(ns org.httpkit.server
  (:require [clojure.string :as str]
            [snabb.watch :as watch]))

(def ^:private reasons
  {100 "Continue" 101 "Switching Protocols" 200 "OK" 201 "Created" 202 "Accepted" 204 "No Content"
   206 "Partial Content" 301 "Moved Permanently" 302 "Found" 303 "See Other" 304 "Not Modified"
   307 "Temporary Redirect" 308 "Permanent Redirect" 400 "Bad Request" 401 "Unauthorized" 403 "Forbidden"
   404 "Not Found" 405 "Method Not Allowed" 409 "Conflict" 413 "Request Entity Too Large"
   415 "Unsupported Media Type" 429 "Too Many Requests" 500 "Internal Server Error" 501 "Not Implemented"
   502 "Bad Gateway" 503 "Service Unavailable" 504 "Gateway Timeout"})

(def ^:private latin1 java.nio.charset.StandardCharsets/ISO_8859_1)

(defn- utf8 ^bytes [^String s] (.getBytes s "UTF-8"))

(defn- body-bytes
  "A ring body as bytes: a string, bytes, an InputStream, a File or a seq of
  strings."
  [body]
  (cond (nil? body) (byte-array 0)
        (string? body) (utf8 body)
        (bytes? body) body
        (instance? java.io.InputStream body) (with-open [in ^java.io.InputStream body] (.readAllBytes in))
        (instance? java.io.File body) (java.nio.file.Files/readAllBytes (.toPath ^java.io.File body))
        (seq? body) (utf8 (apply str body))
        :else (utf8 (str body))))

(defn- head-bytes [status headers extra]
  (let [sb (StringBuilder.)]
    (.append sb (str "HTTP/1.1 " status " " (get reasons status "Unknown") "\r\n"))
    (doseq [[k v] headers
            :let [k (name k)]
            :when (not (#{"content-length" "transfer-encoding" "connection"} (str/lower-case k)))
            v (if (sequential? v) v [v])]
      (.append sb (str k ": " v "\r\n")))
    (doseq [[k v] extra] (.append sb (str k ": " v "\r\n")))
    (.append sb "\r\n")
    (.getBytes (str sb) latin1)))

(defn- write! [fd ^bytes bs]
  (when (pos? (alength bs)) (snabb.impl/sock-write* fd bs)))

;; ---------------------------------------------------------------- channels

(defrecord AsyncChannel [fd state])

(defn- channel-open? [ch] (:open @(:state ch)))

(defn- ws? [ch] (boolean (:ws @(:state ch))))

(defn- u8 [^bytes bs i] (bit-and (aget bs i) 0xff))

(defn- ws-frame
  "An unmasked, final server frame of opcode op carrying payload."
  ^bytes [op ^bytes payload]
  (let [n (alength payload)
        b0 (bit-or 0x80 op)
        head (cond (< n 126) [b0 n]
                   (< n 65536) [b0 126 (bit-shift-right n 8) (bit-and n 0xff)]
                   :else (into [b0 127] (for [s (range 56 -1 -8)] (bit-and (bit-shift-right n s) 0xff))))]
    (byte-array (concat (map unchecked-byte head) payload))))

(defn- ws-parse
  "The first whole frame in buf, as {:fin :op :payload :end}, its payload
  unmasked, or nil until all of it has arrived."
  [^bytes buf]
  (let [n (alength buf)]
    (when (>= n 2)
      (let [b0 (u8 buf 0) b1 (u8 buf 1)
            masked (bit-test b1 7)
            len7 (bit-and b1 0x7f)
            [plen off] (cond (< len7 126) [len7 2]
                             (= len7 126) (when (>= n 4) [(bit-or (bit-shift-left (u8 buf 2) 8) (u8 buf 3)) 4])
                             :else (when (>= n 10) [(reduce (fn [a i] (bit-or (bit-shift-left a 8) (u8 buf i))) 0 (range 2 10)) 10]))]
        (when plen
          (let [moff off
                off (if masked (+ off 4) off)
                end (+ off plen)]
            (when (>= n end)
              (let [p (java.util.Arrays/copyOfRange buf off end)]
                (when masked
                  (dotimes [i plen]
                    (aset p i (unchecked-byte (bit-xor (aget p i) (aget buf (+ moff (mod i 4))))))))
                {:fin (bit-test b0 7) :op (bit-and b0 0x0f) :payload p :end end}))))))))

(defn- finish! [ch status]
  (let [st (:state ch)
        was (:open @st)]
    (when was
      (swap! st assoc :open false)
      (watch/unwatch! (:fd ch))
      (try (snabb.impl/sock-close* (:fd ch)) (catch Exception _))
      (when-let [f (:on-close @st)] (f ch status)))
    was))

(defn- chunk-bytes [^bytes bs]
  (let [h (.getBytes (str (format "%x" (alength bs)) "\r\n") latin1)]
    (byte-array (concat h bs (.getBytes "\r\n" latin1)))))

(declare close)

(defn send!
  "Sends data to channel ch: a ring response map, or body data. With
  close-after-send? true (the default, but false on a WebSocket) the response
  is whole and the connection closes; false starts or continues a chunked
  stream. On a WebSocket a string is a text frame and anything else a binary
  one. Returns false when the channel is closed."
  ([ch data] (send! ch data (not (ws? ch))))
  ([ch data close-after-send?]
   (if-not (channel-open? ch)
     false
     (let [st (:state ch) fd (:fd ch)
           resp (if (map? data) data {:status 200 :body data})]
       (try
         (cond
           (:ws @st)
           (let [d (if (map? data) (:body data) data)]
             (write! fd (if (string? d) (ws-frame 1 (utf8 d)) (ws-frame 2 (body-bytes d))))
             (when close-after-send? (close ch)))
           (:streaming @st)
           (let [bs (body-bytes (if (map? data) (:body data) data))]
             (when (pos? (alength bs)) (write! fd (chunk-bytes bs)))
             (when close-after-send?
               (write! fd (.getBytes "0\r\n\r\n" latin1))
               (finish! ch :server-close)))
           :else
           (let [bs (body-bytes (:body resp))
                 status (or (:status resp) 200)]
             (if close-after-send?
               (do (write! fd (head-bytes status (:headers resp) [["Content-Length" (alength bs)] ["Server" "http-kit"] ["Connection" "close"]]))
                   (write! fd bs)
                   (finish! ch :server-close))
               (do (write! fd (head-bytes status (:headers resp) [["Transfer-Encoding" "chunked"] ["Server" "http-kit"]]))
                   (when (pos? (alength bs)) (write! fd (chunk-bytes bs)))
                   (swap! st assoc :streaming true)))))
         true
         (catch java.net.SocketException _
           (finish! ch :client-close)
           false))))))

(defn close
  "Closes channel ch, ending a stream; false when it was already closed."
  [ch]
  (when (channel-open? ch)
    (cond (ws? ch) (try (write! (:fd ch) (ws-frame 8 (byte-array [3 -24]))) (catch Exception _))
          (:streaming @(:state ch)) (try (write! (:fd ch) (.getBytes "0\r\n\r\n" latin1)) (catch Exception _))))
  (finish! ch :server-close))

(defn open? [ch] (boolean (channel-open? ch)))
(defn websocket? [ch] (ws? ch))

(defn on-close
  "Calls (f status) when channel ch closes."
  [ch f]
  (swap! (:state ch) assoc :on-close (fn [_ status] (f status))))

(defn on-receive [ch f] (swap! (:state ch) assoc :on-receive f) nil)

(defn as-channel
  "Returns {:body ch} for a response that answers later through channel ch:
  :on-open is called with ch once the handler has returned, :on-close with ch
  and a status when it closes. On a WebSocket request it answers the
  upgrade, :on-receive gets ch and each message (a string for text, bytes
  for binary) and :on-ping ch and the ping's bytes."
  [ring-req {:keys [on-open on-close on-receive on-ping] :as opts}]
  (let [ch (:async-channel ring-req)]
    (when-not ch (throw (IllegalArgumentException. "as-channel needs a request from run-server")))
    (swap! (:state ch) assoc :on-close on-close :on-open on-open :on-receive on-receive :on-ping on-ping :async true)
    {:body ch}))

(defmacro with-channel
  "Deprecated in http-kit: as-channel with the body run when it opens."
  [request ch-name & body]
  `(as-channel ~request {:on-open (fn [~ch-name] ~@body)}))

;; ---------------------------------------------------------------- requests

(defn- index-of-crlf2 [^bytes bs]
  (let [n (alength bs)]
    (loop [i 0]
      (cond (> (+ i 4) n) nil
            (and (= 13 (aget bs i)) (= 10 (aget bs (+ i 1))) (= 13 (aget bs (+ i 2))) (= 10 (aget bs (+ i 3)))) i
            :else (recur (inc i))))))

(defn- parse-head [^String head]
  (let [[line & hs] (str/split head #"\r\n")
        [method target protocol] (str/split line #" ")
        [path q] (str/split (or target "/") #"\?" 2)
        headers (reduce (fn [m h]
                          (let [i (str/index-of h ":")]
                            (if i
                              (let [k (str/lower-case (str/trim (subs h 0 i))) v (str/trim (subs h (inc i)))]
                                (assoc m k (if-let [old (m k)] (str old "," v) v)))
                              m)))
                        {} hs)]
    {:method method :uri path :query-string q :protocol protocol :headers headers}))

(defn- ws-upgrade? [headers]
  (boolean (and (some-> (get headers "upgrade") str/lower-case (str/includes? "websocket"))
                (some-> (get headers "connection") str/lower-case (str/includes? "upgrade"))
                (get headers "sec-websocket-key"))))

(defn- ring-request [server-port {:keys [method uri query-string protocol headers]} ^bytes body ch]
  (let [host (get headers "host" "localhost")]
    (cond-> {:server-port server-port
             :server-name (first (str/split host #":"))
             :remote-addr "127.0.0.1"
             :uri uri
             :query-string query-string
             :scheme :http
             :request-method (keyword (str/lower-case method))
             :protocol protocol
             :headers headers
             :content-type (get headers "content-type")
             :content-length (some-> (get headers "content-length") parse-long)
             :character-encoding "utf8"
             :websocket? (ws-upgrade? headers)
             :start-time (System/nanoTime)
             :async-channel ch
             :body (when (pos? (alength body)) (java.io.ByteArrayInputStream. body))})))

(defn- ws-accept [key]
  (let [md (java.security.MessageDigest/getInstance "SHA-1")]
    (.encodeToString (java.util.Base64/getEncoder)
                     (.digest md (.getBytes (str key "258EAFA5-E914-47DA-95CA-C5AB0DC85B11") latin1)))))

(defn- respond! [ch resp]
  (cond
    (and (map? resp) (instance? AsyncChannel (:body resp)))
    (let [st (:state ch)]
      (when-let [key (:ws-key @st)]
        (write! (:fd ch) (head-bytes 101 (:headers resp) [["Upgrade" "websocket"] ["Connection" "Upgrade"]
                                                         ["Sec-WebSocket-Accept" (ws-accept key)]]))
        (swap! st assoc :ws true))
      (when-let [f (:on-open @st)] (f ch)))
    (nil? resp) (send! ch {:status 404 :body ""})
    :else (send! ch resp)))

(defn- handle! [server ch req]
  (let [resp (try ((:handler server) req)
                  (catch Throwable e
                    (binding [*out* *err*] (println "http-kit handler error:" (ex-message e)))
                    {:status 500 :body "Server error"}))]
    (respond! ch resp)))

(defn- callback [f & args]
  (when f
    (try (apply f args)
         (catch Throwable e (binding [*out* *err*] (println "http-kit callback error:" (ex-message e)))))))

(defn- ws-ready
  "Handles the frames that have arrived on WebSocket channel ch."
  [ch fd]
  (let [st (:state ch)]
    (loop []
      (when-let [{:keys [fin op payload end]} (and (channel-open? ch) (ws-parse (:buf @st)))]
        (swap! st update :buf (fn [^bytes b] (java.util.Arrays/copyOfRange b end (alength b))))
        (case op
          (0 1 2) (let [frag (update (if (zero? op) (or (:frag @st) {:op 2 :parts []}) {:op op :parts []})
                                     :parts conj payload)]
                    (if fin
                      (let [all (byte-array (apply concat (:parts frag)))]
                        (swap! st dissoc :frag)
                        (callback (:on-receive @st) ch (if (= 1 (:op frag)) (String. all "UTF-8") all)))
                      (swap! st assoc :frag frag)))
          8 (let [code (when (>= (alength payload) 2) (bit-or (bit-shift-left (u8 payload 0) 8) (u8 payload 1)))]
              (try (write! fd (ws-frame 8 (if code (java.util.Arrays/copyOfRange payload 0 2) (byte-array 0))))
                   (catch Exception _))
              (finish! ch (case code nil :normal 1000 :normal 1001 :going-away 1002 :protocol-error 1003 :unsupported :unknown)))
          9 (do (try (write! fd (ws-frame 10 payload)) (catch Exception _))
                (callback (:on-ping @st) ch payload))
          nil)
        (recur)))))

(defn- on-conn-ready [server ch fd]
  (let [st (:state ch)
        bs (try (snabb.impl/sock-read* fd 65536 0) (catch Exception _ nil))]
    (cond
      (nil? bs)
      (finish! ch :client-close)
      (:ws @st)
      (do (swap! st update :buf (fn [b] (byte-array (concat b bs))))
          (ws-ready ch fd))
      :else
      (when-not (:handled @st)
        (swap! st update :buf (fn [b] (byte-array (concat b bs))))
        (let [^bytes buf (:buf @st)]
          (when-let [i (index-of-crlf2 buf)]
            (let [head (parse-head (String. buf 0 i latin1))
                  n (or (some-> (get-in head [:headers "content-length"]) parse-long) 0)
                  start (+ i 4)]
              (cond
                (> n (:max-body server)) (do (swap! st assoc :handled true)
                                             (send! ch {:status 413 :body "Request Entity Too Large"}))
                (>= (- (alength buf) start) n)
                (let [req (ring-request (:port server) head (java.util.Arrays/copyOfRange buf start (+ start n)) ch)]
                  (swap! st assoc :handled true
                         :buf (java.util.Arrays/copyOfRange buf (+ start n) (alength buf))
                         :ws-key (when (:websocket? req) (get-in head [:headers "sec-websocket-key"])))
                  (handle! server ch req)
                  (when (:ws @st) (ws-ready ch fd)))))))))))

(defn- on-accept [server lfd]
  (when-let [fd (snabb.impl/sock-accept* lfd 0)]
    (let [ch (->AsyncChannel fd (atom {:open true :buf (byte-array 0)}))]
      (swap! (:conns server) conj ch)
      (watch/watch! fd (fn [fd] (on-conn-ready server ch fd))))))

;; ---------------------------------------------------------------- servers

(defrecord HttpServer [lfd port state handler max-body conns])

(defn server-port [s] (:port s))
(defn server-status [s] (:status @(:state s)))

(defn server-stop!
  "Stops server s: no new connections, and the open ones close. Returns a
  promise delivered once it has stopped."
  ([s] (server-stop! s {}))
  ([s _opts]
   (let [p (promise)]
     (when (= :running (:status @(:state s)))
       (swap! (:state s) assoc :status :stopped)
       (watch/unwatch! (:lfd s))
       (snabb.impl/sock-close* (:lfd s))
       (doseq [ch @(:conns s)] (finish! ch :server-close)))
     (deliver p true)
     p)))

(defn run-server
  "Starts a server for ring handler on :ip (0.0.0.0) and :port (8090; 0
  picks one). Returns a fn that stops it, with :local-port and :server in
  its metadata, or with :legacy-return-value? false the server, for
  server-port, server-status and server-stop!."
  ([handler] (run-server handler {}))
  ([handler {:keys [ip port max-body legacy-return-value?] :or {ip "0.0.0.0" port 8090 max-body 8388608 legacy-return-value? true}}]
   (let [lfd (snabb.impl/sock-listen* (if (= "localhost" ip) "127.0.0.1" ip) port 128)
         s (->HttpServer lfd (snabb.impl/sock-port* lfd true) (atom {:status :running}) handler max-body (atom #{}))]
     (watch/watch! lfd (fn [fd] (on-accept s fd)))
     (if legacy-return-value?
       (with-meta (fn stop-server [& {:keys [timeout] :or {timeout 100}}] (server-stop! s {:timeout timeout}) nil)
         {:local-port (:port s) :server s})
       s))))
