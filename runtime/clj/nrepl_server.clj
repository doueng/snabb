;; babashka.nrepl.server for snabb's one thread: the listening socket and
;; each connection are watched descriptors (snabb.watch), so requests are
;; answered while the script waits, as a script that starts a server and
;; then loops on (Thread/sleep 500) needs. An eval runs in a fiber of its own, after
;; the session's eval before it, as bb's server runs each on a thread: while
;; it waits (a sleep, a process, a socket) the server answers the other
;; sessions, as an interrupt needs to stop the sh an eval runs. Ops: clone,
;; close, describe, eval, load-file, ls-sessions, interrupt (which finds
;; nothing to stop), completions and complete, lookup, info and eldoc.
;; Each session has its own *ns*, *1, *2, *3 and *e, as in bb.
(ns babashka.nrepl.server
  (:require [bencode.core :as bencode]
            [clojure.string :as str]
            [snabb.watch :as watch]))

(def ^:private version "1.8.0")

(defn parse-opt [host+port]
  (let [parts (str/split host+port #":")
        [host port] (if (= 1 (count parts))
                      [nil (Integer/parseInt (first parts))]
                      [(first parts) (Integer/parseInt (second parts))])]
    {:host host :port port}))

(defn- decode [v]
  (cond (bytes? v) (String. ^bytes v "UTF-8")
        (sequential? v) (mapv decode v)
        (map? v) (into {} (map (fn [[k x]] [(decode k) (decode x)])) v)
        :else v))

(defn- send! [conn req m]
  (let [o (java.io.ByteArrayOutputStream.)]
    (bencode/write-bencode o (cond-> m
                               (get req "id") (assoc "id" (get req "id"))
                               (get req "session") (assoc "session" (get req "session"))))
    (snabb.impl/sock-write* (:fd conn) (.toByteArray o))))

(defn- stream-writer
  "A writer whose text goes to the client as KEY messages, at each flush
  and when the eval ends."
  [conn req key]
  (let [buf (StringBuilder.)
        flush! (fn [] (when (pos? (.length buf))
                        (let [s (str buf)] (.setLength buf 0) (send! conn req {key s}))))]
    [(proxy [java.io.Writer] []
       (write
         ([x] (if (integer? x) (.append buf (char x)) (.append buf (str x))))
         ([x off len] (.append buf (subs (if (string? x) x (String. ^chars x)) off (+ off len)))))
       (flush [] (flush!))
       (close [] (flush!)))
     flush!]))

(defn- session-ns [state req]
  (or (some-> (get req "ns") symbol find-ns) (:ns @state) (find-ns 'user)))

(defn- err-text [^Throwable e]
  (str (.getName (class e)) (when-let [m (ex-message e)] (str ": " m)) "\n"))

(defn- eval-op [conn req state load-file?]
  (let [[out flush-out!] (stream-writer conn req "out")
        [err flush-err!] (stream-writer conn req "err")
        code (get req (if load-file? "file" "code") "")
        rdr (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. code))
        {:strs [file-path]} req
        s @state]
    (binding [*ns* (session-ns state req)
              *1 (:*1 s) *2 (:*2 s) *3 (:*3 s) *e (:*e s)
              *out* out *err* err
              *file* (if load-file? (or file-path (get req "file-name")) *file*)]
      (try
        (loop [last-val nil]
          (let [form (read {:eof ::eof :read-cond :allow} rdr)]
            (if (= ::eof form)
              (when load-file?
                (flush-out!) (flush-err!)
                (send! conn req {"value" (pr-str last-val)}))
              (let [v (eval form)]
                (flush-out!) (flush-err!)
                (when-not load-file?
                  (set! *3 *2) (set! *2 *1) (set! *1 v)
                  (send! conn req {"ns" (str *ns*) "value" (pr-str v)}))
                (recur v)))))
        (send! conn req {"status" ["done"]})
        (catch Throwable e
          (set! *e e)
          (flush-out!) (flush-err!)
          (send! conn req {"err" (err-text e)})
          (send! conn req {"ex" (str "class " (.getName (class e))) "root-ex" (str "class " (.getName (class (or (last (take-while some? (iterate ex-cause e))) e)))) "status" ["eval-error"]})
          (send! conn req {"status" ["done"]}))
        (finally
          (when-not load-file? (swap! state assoc :ns *ns*))
          (swap! state assoc :*1 *1 :*2 *2 :*3 *3 :*e *e))))))

(defn- lookup-var [req]
  (let [ns (or (some-> (get req "ns") symbol find-ns) (find-ns 'user))
        sym (some-> (or (get req "sym") (get req "symbol")) symbol)]
    (when sym (try (ns-resolve ns sym) (catch Exception _ nil)))))

(defn- lookup-op [conn req op]
  (let [v (lookup-var req)
        m (when (var? v) (meta v))]
    (if-not m
      (send! conn req {"status" (cond-> ["done"] (= op "eldoc") (conj "no-eldoc"))})
      (let [base {"ns" (str (ns-name (:ns m))) "name" (str (:name m))}]
        (send! conn req
               (case op
                 "eldoc" (cond-> (assoc base "eldoc" (mapv #(mapv str %) (:arglists m))
                                        "type" (if (ifn? @v) "function" "variable") "status" ["done"])
                           (:doc m) (assoc "docstring" (:doc m)))
                 (let [info (cond-> (assoc base "arglists-str" (str/join "\n" (map pr-str (:arglists m))))
                              (:doc m) (assoc "doc" (:doc m))
                              (:file m) (assoc "file" (:file m))
                              (:line m) (assoc "line" (:line m)))]
                   (assoc (if (= op "lookup") {"info" info} info) "status" ["done"]))))))))

(defn- completions-op [conn req]
  (let [prefix (or (get req "prefix") (get req "symbol") "")
        ns (or (some-> (get req "ns") symbol find-ns) (find-ns 'user))
        [qual nm] (if-let [i (str/index-of prefix "/")] [(subs prefix 0 i) (subs prefix (inc i))] [nil prefix])
        cands (if qual
                (when-let [target (or (get (ns-aliases ns) (symbol qual)) (find-ns (symbol qual)))]
                  (for [[k v] (ns-publics target) :when (str/starts-with? (str k) nm)]
                    [(str qual "/" k) (str (ns-name target)) v]))
                (concat
                 (for [[k v] (ns-map ns) :when (and (var? v) (str/starts-with? (str k) nm))]
                   [(str k) (str (ns-name (:ns (meta v)))) v])
                 (for [n (all-ns) :let [s (str (ns-name n))] :when (str/starts-with? s nm)]
                   [s nil nil])))]
    (send! conn req {"completions" (vec (for [[c n v] (sort-by first (distinct cands))]
                                            (cond-> {"candidate" c}
                                              n (assoc "ns" n)
                                              v (assoc "type" (cond (:macro (meta v)) "macro" (fn? @v) "function" :else "var"))
                                              (nil? v) (assoc "type" "namespace"))))
                     "status" ["done"]})))

(def ^:private ops
  #{"clone" "close" "describe" "eval" "load-file" "ls-sessions" "interrupt"
    "complete" "completions" "lookup" "info" "eldoc" "ns-list"})

(defn- spawn-eval!
  "Run F in a fiber after the session's eval in flight, if any, ends."
  [state f]
  (let [prev (:running @state)
        run (future (when prev (try @prev (catch Throwable _ nil))) (f))]
    (swap! state assoc :running run)
    nil))

(defn- handle! [server conn req]
  (let [op (get req "op")
        sessions (:sessions server)
        state (or (get @sessions (get req "session")) (:state conn))]
    (case op
      "clone" (let [id (str (random-uuid))
                    from (get @sessions (get req "session"))]
                (swap! sessions assoc id (atom (if from (dissoc @from :running) {:ns (find-ns 'user)})))
                (send! conn req {"new-session" id "status" ["done"]}))
      "close" (do (swap! sessions dissoc (get req "session"))
                  (send! conn req {"status" ["done" "session-closed"]}))
      "describe" (send! conn req {"ops" (zipmap ops (repeat {}))
                                   "versions" {"nrepl" {"version-string" version}
                                               "clojure" (let [{:keys [major minor incremental]} *clojure-version*]
                                                           {"major" major "minor" minor "incremental" incremental
                                                            "version-string" (str major "." minor "." incremental "-SCI")})
                                               "babashka" (System/getProperty "babashka.version")}
                                   "aux" {"current-ns" (str (ns-name (:ns @state)))}
                                   "status" ["done"]})
      "eval" (spawn-eval! state #(eval-op conn req state false))
      "load-file" (spawn-eval! state #(eval-op conn req state true))
      "ls-sessions" (send! conn req {"sessions" (vec (keys @sessions)) "status" ["done"]})
      "interrupt" (send! conn req {"status" ["done" "session-idle"]})
      ("complete" "completions") (completions-op conn req)
      ("lookup" "info" "eldoc") (lookup-op conn req op)
      "ns-list" (send! conn req {"ns-list" (vec (sort (map (comp str ns-name) (all-ns)))) "status" ["done"]})
      (send! conn req {"op" op "status" ["done" "unknown-op" "error"]}))))

(defn- close-conn! [server conn]
  (watch/unwatch! (:fd conn))
  (try (snabb.impl/sock-close* (:fd conn)) (catch Exception _ nil))
  (swap! (:conns server) disj conn))

(defn- not-nrepl!
  "Close a connection that sent something other than a bencode map, as
  bb's server does, saying so on stderr in bb's words (a log that
  matches them sees one line), without bb's stack trace."
  [server conn ^bytes buf]
  (binding [*out* *err*]
    (println "ERROR: nil")
    (println (str "clojure.lang.ExceptionInfo: nREPL message must be a map.\nWrong first byte: "
                  (if (pos? (alength buf)) (bit-and (aget buf 0) 0xff) -1) " (must be 100). {}")))
  (close-conn! server conn))

(defn- on-readable [server conn fd]
  (let [bs (try (snabb.impl/sock-read* fd 65536 0) (catch Exception _ nil))]
    (if (nil? bs)
      (close-conn! server conn)
      (let [buf (vswap! (:buf conn) #(byte-array (concat % bs)))]
        ;; Every whole message in the buffer, in order; a partial one waits.
        (loop [^bytes buf buf]
          (let [in (java.io.ByteArrayInputStream. buf)
                msg (try (bencode/read-bencode (java.io.PushbackInputStream. in))
                         (catch java.io.EOFException _ ::partial)
                         (catch Exception _ ::bad))]
            (cond (= ::partial msg) (vreset! (:buf conn) buf)
                  (= ::bad msg) (not-nrepl! server conn buf)
                  :else (let [rest (java.util.Arrays/copyOfRange buf (- (alength buf) (.available in)) (alength buf))]
                          (vreset! (:buf conn) rest)
                          (let [req (decode msg)]
                            (if (map? req)
                              (try (handle! server conn req)
                                   (catch Exception e
                                     (binding [*out* *err*] (println "nREPL: a request failed:" (ex-message e)))))
                              (not-nrepl! server conn buf)))
                          (when (pos? (alength rest)) (recur rest))))))))))

(defn- on-accept [server lfd]
  (when-let [fd (snabb.impl/sock-accept* lfd 0)]
    (let [conn {:fd fd :buf (volatile! (byte-array 0)) :state (atom {:ns (find-ns 'user)})}]
      (swap! (:conns server) conj conn)
      (watch/watch! fd (fn [fd] (on-readable server conn fd))))))

(defn start-server!
  "Serves nREPL on host (0.0.0.0) and port (1667, 0 for any free one).
  Returns {:socket the ServerSocket :stop (fn [])}."
  [& args]
  (let [{:keys [host port quiet] :or {host "0.0.0.0" port 1667}} (last (filter map? args))
        addr (java.net.InetAddress/getByName host)
        ss (java.net.ServerSocket. (int port) 0 addr)
        lfd (:fd @(snabb.impl/field* ss 0))
        server {:sessions (atom {}) :conns (atom #{})}
        stop (fn []
               (watch/unwatch! lfd)
               (doseq [c @(:conns server)] (close-conn! server c))
               (.close ss))]
    (watch/watch! lfd (fn [fd] (on-accept server fd)))
    (when-not quiet
      (println (format "Started nREPL server at %s:%d" (.getHostAddress addr) (.getLocalPort ss))))
    {:socket ss :stop stop}))

(defn stop-server! [server] ((:stop server)))
