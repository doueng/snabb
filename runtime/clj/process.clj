;; java.lang.ProcessBuilder, Process, ProcessHandle and Runtime over
;; lib_proc's natives (fork and exec, pipes, pumps). A child's pipes are
;; descriptors; a stream over one reads or writes it directly, and the
;; pumps run whenever such a call waits, so the copies Java does on pool
;; threads never deadlock here (lib_proc.zig). Exit codes are Java's:
;; the status, or 128 plus the signal.
(ns snabb.process
  (:require [snabb.host :refer [defhost defenum new*]]))

;; ---------------------------------------------------------------- ProcessHandle
;; Any process, from /proc: its pid, parent and start time (clock ticks
;; since boot, at Linux's 100 per second, after btime).

(defn- proc-stat [pid]
  (when-let [s (try (slurp (str "/proc/" pid "/stat")) (catch Exception _ nil))]
    ;; Fields after the command, which is in parentheses and may hold spaces.
    (let [rest-fields (clojure.string/split (clojure.string/trim (subs s (+ 2 (clojure.string/last-index-of s ")")))) #" ")]
      {:pid (parse-long (first (clojure.string/split s #" ")))
       :state (first rest-fields)
       :ppid (parse-long (nth rest-fields 1))
       :start-ticks (parse-long (nth rest-fields 19))})))

(defn- boot-time []
  (some->> (slurp "/proc/stat") (re-find #"(?m)^btime (\d+)") second parse-long))

(defn- proc-file [pid f] (try (slurp (str "/proc/" pid "/" f)) (catch Exception _ nil)))

(defn- parents
  "Each live process's pid to its parent's, from one scan of /proc."
  []
  (into {} (keep (fn [d] (when (re-matches #"\d+" d)
                           (when-let [{:keys [pid ppid]} (proc-stat d)] [pid ppid]))))
        (snabb.impl/file-list* "/proc")))

(defhost ProcessHandleInfo "java.lang.ProcessHandleImpl$Info" [pid]
  {}
  (startInstant [_]
    (java.util.Optional/ofNullable
     (when-let [{:keys [start-ticks]} (proc-stat pid)]
       (when-let [bt (boot-time)]
         (java.time.Instant/ofEpochMilli (+ (* 1000 bt) (* 10 start-ticks)))))))
  (command [_] (java.util.Optional/ofNullable (snabb.impl/file-realpath* (str "/proc/" pid "/exe"))))
  (arguments [_] (java.util.Optional/ofNullable (some-> (proc-file pid "cmdline") (clojure.string/split #"\x00") rest (->> (into-array String)))))
  (user [_] (java.util.Optional/ofNullable (System/getProperty "user.name"))))

(declare ProcessHandleImpl)

(defn- handle [pid] (new* ProcessHandleImpl pid))

(defn- alive-pid? [pid] (when-let [{:keys [state]} (proc-stat pid)] (not= "Z" state)))

(defn- children-of [pid]
  (if (alive-pid? pid)
    (sort (keep (fn [[c p]] (when (= p pid) c)) (parents)))
    ()))

(defn- descendants-of
  "PID's descendants, breadth first: none once it has exited, since its
  children then belong to init."
  [pid]
  (if-not (alive-pid? pid)
    ()
    (let [table (parents)
          kids (fn [p] (sort (keep (fn [[c pp]] (when (= pp p) c)) table)))]
      (loop [queue (vec (kids pid)) out [] n 0]
        (if (or (empty? queue) (> n 100000))
          out
          (let [p (first queue)]
            (recur (into (subvec queue 1) (kids p)) (conj out p) (inc n))))))))

(defn- signal! [pid sig] (boolean (and (alive-pid? pid) (snabb.impl/proc-kill* pid sig))))

(defhost ProcessHandleImpl "java.lang.ProcessHandleImpl" [pid]
  {:ifaces [Comparable]}
  (pid [_] pid)
  (info [_] (new* ProcessHandleInfo pid))
  (isAlive [_] (boolean (alive-pid? pid)))
  (parent [_] (java.util.Optional/ofNullable (some->> (proc-stat pid) :ppid handle)))
  (children [_] (snabb.jdk/stream* (map handle (children-of pid))))
  (descendants [_] (snabb.jdk/stream* (map handle (descendants-of pid))))
  (destroy [_] (signal! pid 15))
  (destroyForcibly [_] (signal! pid 9))
  (supportsNormalTermination [_] true)
  (compareTo [_ o] (compare pid (.pid o)))
  (equals [_ o] (and (instance? ProcessHandleImpl o) (= pid (.pid o))))
  (hashCode [_] (hash pid))
  (toString [_] (str pid)))

(def ProcessHandle (snabb.host/interface* "java.lang.ProcessHandle"))

(snabb.impl/host-statics!*
 ProcessHandle
 {"current" (fn [] (handle (first (snabb.impl/proc-self*))))
  "of" (fn [pid] (java.util.Optional/ofNullable (when (proc-stat pid) (handle pid))))
  "allProcesses" (fn [] (snabb.jdk/stream* (map handle (sort (keys (parents))))))})

;; ---------------------------------------------------------------- streams

(defn- slice [arr off len]
  (if (and (zero? off) (= len (alength arr))) arr (java.util.Arrays/copyOfRange arr off (+ off len))))

;; A child's stdout or stderr. Reading past what has come waits, running
;; the pumps; readAllBytes reads to the end through one. BUF holds what
;; the pipe held when the child exited, once drain! closed it.
(defhost PipeInputStream "java.lang.ProcessImpl$ProcessPipeInputStream" [fd buf]
  {:super java.io.InputStream
   :ifaces [java.io.Closeable]}
  (read [this] (let [a (byte-array 1) n (.read this a 0 1)] (if (pos? n) (bit-and (aget a 0) 0xff) -1)))
  (read [this arr] (.read this arr 0 (alength arr)))
  (read [_ arr off len]
    (cond (zero? len) 0
          @buf (.read ^java.io.InputStream @buf arr off len)
          (neg? @fd) -1
          :else (loop [tries 0]
                  (let [c (snabb.impl/fd-read* @fd len)]
                    (cond (nil? c) -1
                          (and (zero? (alength c)) (< tries 1000000)) (recur (inc tries))
                          :else (do (System/arraycopy c 0 arr off (alength c)) (alength c)))))))
  (readAllBytes [_]
    (cond @buf (.readAllBytes ^java.io.InputStream @buf)
          (neg? @fd) (byte-array 0)
          :else (let [id (snabb.impl/pump-capture* @fd)]
                  (vreset! fd -1)
                  (snabb.impl/pump-take* id))))
  (available [_] (cond @buf (.available ^java.io.InputStream @buf) (neg? @fd) 0 :else (snabb.impl/fd-available* @fd)))
  (transferTo [this out] (let [b (.readAllBytes this)] (.write out b) (alength b)))
  (close [_] (vreset! buf nil) (when-not (neg? @fd) (snabb.impl/fd-close* @fd) (vreset! fd -1)) nil))

(defn- drain!
  "At the child's exit, as Java's reaper: an unread stdout or stderr keeps
  what the pipe holds and lets the pipe go, so a child whose output nobody
  reads costs no descriptor. A pipe a fiber is reading stays as it is."
  [s]
  (when (instance? PipeInputStream s)
    (let [fd (snabb.impl/field* s 0)]
      (when-not (neg? @fd)
        (when-let [bs (snabb.impl/fd-drain* @fd)]
          (vreset! fd -1)
          (vreset! (snabb.impl/field* s 1) (java.io.ByteArrayInputStream. bs)))))))

;; A child's stdin, unbuffered: each write goes to the pipe.
(defhost PipeOutputStream "java.lang.ProcessImpl$ProcessPipeOutputStream" [fd]
  {:super java.io.OutputStream
   :ifaces [java.io.Closeable]}
  (write [this x]
    (if (integer? x)
      (.write this (byte-array [(unchecked-byte x)]) 0 1)
      (.write this x 0 (alength x))))
  (write [_ arr off len]
    (when (neg? @fd) (throw (java.io.IOException. "Stream closed")))
    (when (pos? len) (snabb.impl/fd-write* @fd (slice arr off len)))
    nil)
  (flush [_] (when (neg? @fd) (throw (java.io.IOException. "Stream closed"))) nil)
  (close [_] (when-not (neg? @fd) (snabb.impl/fd-close* @fd) (vreset! fd -1)) nil))

(defhost NullInputStream "java.lang.ProcessBuilder$NullInputStream" []
  {:super java.io.InputStream
   :ifaces [java.io.Closeable]}
  (read [_] -1)
  (read [_ _arr] -1)
  (read [_ _arr _off _len] -1)
  (readAllBytes [_] (byte-array 0))
  (available [_] 0)
  (transferTo [_ _out] 0)
  (close [_] nil))

(defhost NullOutputStream "java.lang.ProcessBuilder$NullOutputStream" []
  {:super java.io.OutputStream
   :ifaces [java.io.Closeable]}
  (write [_ _x] (throw (java.io.IOException. "Stream closed")))
  (write [_ _arr _off _len] (throw (java.io.IOException. "Stream closed")))
  (flush [_] nil)
  (close [_] nil))

(def ^:private null-in (new* NullInputStream))
(def ^:private null-out (new* NullOutputStream))

(defn take-fd!
  "The descriptor under a child's pipe stream, now the caller's: the
  stream reads as ended. -1 when it is not a pipe or is closed."
  [stream]
  (if (or (instance? PipeInputStream stream) (instance? PipeOutputStream stream))
    (let [v (snabb.impl/field* stream 0) fd @v] (vreset! v -1) fd)
    -1))

;; ---------------------------------------------------------------- Process

(def Process (snabb.host/interface* "java.lang.Process"))

(declare ProcessImpl)

(defn- exited!
  "Records a child's exit code, once, and runs what waited on its exit.
  Its stdin pipe closes and unread output is drained, as Java's
  ProcessImpl does when its reaper sees the exit."
  [p code]
  (let [exit (snabb.impl/field* p 5) hooks (snabb.impl/field* p 6)]
    (when (nil? @exit)
      (vreset! exit code)
      (let [in (snabb.impl/field* p 2)]
        (when (instance? PipeOutputStream in) (.close ^java.io.Closeable in)))
      (drain! (snabb.impl/field* p 3))
      (drain! (snabb.impl/field* p 4))
      (let [hs @hooks]
        (vreset! hooks [])
        (run! #(% p) hs))))
  @(snabb.impl/field* p 5))

(defn- poll! [p]
  (or @(snabb.impl/field* p 5)
      (some->> (snabb.impl/proc-poll* (snabb.impl/field* p 0) (snabb.impl/field* p 1)) (exited! p))))

(defn- wait! [p ms]
  (or @(snabb.impl/field* p 5)
      (some->> (snabb.impl/proc-wait* (snabb.impl/field* p 0) (snabb.impl/field* p 1) ms) (exited! p))))

;; What onExit returns: a future of the process, completed at its exit. Its
;; own class name, so it does not shadow snabb.jdk's CompletableFuture.
(defhost ExitFuture "java.lang.ProcessImpl$ExitFuture" [p]
  {:ifaces [java.util.concurrent.Future]}
  (thenRun [this f] (.thenAccept this (fn [_] (if (fn? f) (f) (.run f)))))
  (thenAccept [this f]
    (let [g (fn [p] (if (fn? f) (f p) (.accept f p)))]
      (if (poll! p) (g p) (vswap! (snabb.impl/field* p 6) conj g)))
    this)
  (thenApply [this f] (.thenAccept this f))
  (get [_] (wait! p -1) p)
  (get [_ n unit] (wait! p (.toMillis unit n)) p)
  (join [_] (wait! p -1) p)
  (isDone [_] (some? (poll! p))))

(defhost ProcessImpl "java.lang.ProcessImpl" [pid pidfd stdin stdout stderr exit hooks]
  {:ifaces [Process]}
  (pid [_] pid)
  (getOutputStream [_] stdin)
  (getInputStream [_] stdout)
  (getErrorStream [_] stderr)
  (waitFor [this] (wait! this -1))
  (waitFor [this n unit] (some? (wait! this (max 0 (.toMillis unit n)))))
  (exitValue [this] (or (poll! this) (throw (IllegalThreadStateException. "process hasn't exited"))))
  (isAlive [this] (nil? (poll! this)))
  (destroy [this] (when (.isAlive this) (snabb.impl/proc-kill* pid 15)) nil)
  (destroyForcibly [this] (when (.isAlive this) (snabb.impl/proc-kill* pid 9)) this)
  (supportsNormalTermination [_] true)
  (toHandle [_] (handle pid))
  (info [_] (new* ProcessHandleInfo pid))
  (children [_] (.children (handle pid)))
  (descendants [_] (.descendants (handle pid)))
  (onExit [this] (new* ExitFuture this))
  (toString [_] (str "Process[pid=" pid ", exitValue=" (if-let [e @exit] e "\"not exited\"") "]")))

;; ---------------------------------------------------------------- ProcessBuilder

(defenum RedirectType "java.lang.ProcessBuilder$Redirect$Type" ["PIPE" "INHERIT" "READ" "WRITE" "APPEND"])

;; KIND is a Redirect$Type name, or FD: another child's pipe, for pipelines.
;; FILE is the path as a string (a java.io.File made at boot would not
;; survive the image), or the descriptor for FD.
(defhost Redirect "java.lang.ProcessBuilder$Redirect" [kind file]
  {}
  (type [_] (java.lang.ProcessBuilder$Redirect$Type/valueOf (if (= kind "FD") "PIPE" kind)))
  (file [_] (when (string? file) (java.io.File. file)))
  (equals [_ o] (and (instance? Redirect o) (= kind (snabb.impl/field* o 0)) (= file (.file o))))
  (hashCode [_] (hash [kind file]))
  (toString [_]
    (case kind
      ("PIPE" "INHERIT" "FD") kind
      "READ" (str "redirect to read from file \"" file "\"")
      "WRITE" (str "redirect to write to file \"" file "\"")
      "APPEND" (str "redirect to append to file \"" file "\""))))

(defn redirect-fd "A redirect to another child's pipe, given its descriptor." [fd] (new* Redirect "FD" fd))

(def ^:private redirects
  {"PIPE" (new* Redirect "PIPE" nil)
   "INHERIT" (new* Redirect "INHERIT" nil)
   "DISCARD" (new* Redirect "WRITE" "/dev/null")})

(defn- path-of [f] (if (instance? java.io.File f) (.getPath f) (str f)))

(snabb.impl/host-statics!*
 Redirect
 (assoc redirects
        "from" (fn [f] (new* Redirect "READ" (path-of f)))
        "to" (fn [f] (new* Redirect "WRITE" (path-of f)))
        "appendTo" (fn [f] (new* Redirect "APPEND" (path-of f)))))

(defn- redirect-code
  "The redirect as proc-spawn* takes it, and a descriptor opened for it
  that the caller closes once the child has it."
  [r]
  (let [kind (snabb.impl/field* r 0) f (snabb.impl/field* r 1)]
    (case kind
      "PIPE" [-1 nil]
      "INHERIT" [-2 nil]
      "FD" [f f]
      (let [fd (snabb.impl/fd-open* f (case kind "READ" 0 "WRITE" 1 "APPEND" 2))] [fd fd]))))

(defn- spawn
  "Starts the child ProcessBuilder state ST describes."
  [st]
  (let [{:keys [cmd dir env in out err merge]} st
        argv (vec cmd)
        _ (when (empty? argv) (throw (IndexOutOfBoundsException. "Index 0 out of bounds for length 0")))
        _ (when (some nil? argv) (throw (NullPointerException.)))
        argv (mapv str argv)
        codes (atom [])
        code (fn [r] (let [[c fd] (redirect-code r)] (when fd (swap! codes conj fd)) c))
        res (try (snabb.impl/proc-spawn* argv
                                          (when env (mapv (fn [[k v]] (str k "=" v)) env))
                                          (some-> dir str)
                                          (code in) (code out) (if merge -3 (code err)))
                 (finally (run! snabb.impl/fd-close* @codes)))
        [pid i o e pidfd] res]
    (new* ProcessImpl pid pidfd
          (if (neg? i) null-out (new* PipeOutputStream (volatile! i)))
          (if (neg? o) null-in (new* PipeInputStream (volatile! o) (volatile! nil)))
          (if (neg? e) null-in (new* PipeInputStream (volatile! e) (volatile! nil)))
          (volatile! nil) (volatile! []))))

(defn- as-redirect [x out?]
  (cond (instance? Redirect x) x
        (instance? java.io.File x) (new* Redirect (if out? "WRITE" "READ") (.getPath x))
        :else (throw (IllegalArgumentException. (str "Redirect invalid: " x)))))

(declare ProcessBuilder)

(defn- arg-list [args]
  (java.util.ArrayList.
   (vec (if (and (= 1 (count args)) (or (instance? java.util.List (first args)) (some-> (first args) class .isArray)))
          (seq (first args))
          args))))

(defhost ProcessBuilder "java.lang.ProcessBuilder" [st]
  {:new (fn [& args] (new* ProcessBuilder (volatile! {:cmd (arg-list args) :in (redirects "PIPE") :out (redirects "PIPE") :err (redirects "PIPE")})))}
  (command [_] (:cmd @st))
  (command [this & args]
    (vswap! st assoc :cmd (if (and (= 1 (count args)) (instance? java.util.List (first args))) (first args) (arg-list args)))
    this)
  (directory [_] (:dir @st))
  (directory [this d] (vswap! st assoc :dir (some-> d path-of java.io.File.)) this)
  (environment [_]
    (or (:env @st)
        (:env (vswap! st assoc :env (java.util.HashMap. (System/getenv))))))
  (redirectInput [_] (:in @st))
  (redirectInput [this r] (vswap! st assoc :in (as-redirect r false)) this)
  (redirectOutput [_] (:out @st))
  (redirectOutput [this r] (vswap! st assoc :out (as-redirect r true)) this)
  (redirectError [_] (:err @st))
  (redirectError [this r] (vswap! st assoc :err (as-redirect r true)) this)
  (redirectErrorStream [_] (boolean (:merge @st)))
  (redirectErrorStream [this b] (vswap! st assoc :merge (boolean b)) this)
  (inheritIO [this] (let [i (redirects "INHERIT")] (vswap! st assoc :in i :out i :err i)) this)
  (start [_] (spawn @st)))

(defn- start-pipeline
  "Starts each builder with its stdout piped to the next one's stdin."
  [pbs]
  (let [pbs (vec pbs)
        n (count pbs)]
    (loop [i 0 prev-out nil procs []]
      (if (= i n)
        (java.util.ArrayList. procs)
        (let [st @(snabb.impl/field* (nth pbs i) 0)
              st (cond-> st
                   prev-out (assoc :in (redirect-fd prev-out))
                   (< i (dec n)) (assoc :out (redirects "PIPE")))
              p (spawn st)]
          (recur (inc i) (when (< i (dec n)) (take-fd! (.getInputStream p))) (conj procs p)))))))

(snabb.impl/host-statics!* ProcessBuilder {"startPipeline" start-pipeline})

;; ---------------------------------------------------------------- Runtime

(def ^:private hooks (volatile! []))

(declare vm-signals!)

(defn run-shutdown-hooks!
  "Runs the hooks added with Runtime.addShutdownHook, once, as the JVM
  does at exit (main.zig calls this at the end and from System/exit)."
  []
  (let [hs @hooks]
    (vreset! hooks [])
    ;; Started together and waited for, as the JVM does.
    (doseq [h hs] (try (.start h) (catch Throwable _ nil)))
    (doseq [h hs] (try (.join h) (catch Throwable _ nil)))))

(defhost RuntimeImpl "java.lang.Runtime" []
  {}
  (availableProcessors [_] (max 1 (count (re-seq #"(?m)^processor" (slurp "/proc/cpuinfo")))))
  (addShutdownHook [_ t] (vswap! hooks conj t) (vm-signals!) nil)
  (removeShutdownHook [_ t] (let [had (some #(identical? t %) @hooks)] (vswap! hooks #(vec (remove (fn [h] (identical? t h)) %))) (boolean had)))
  (exit [_ code] (System/exit code))
  (halt [_ code] (System/exit code))
  (gc [_] nil)
  (totalMemory [_] (* 256 1024 1024))
  (freeMemory [_] (* 128 1024 1024))
  (maxMemory [_] (* 4096 1024 1024))
  (exec [_ cmd] (.start (new* ProcessBuilder (volatile! {:cmd (java.util.ArrayList. (if (string? cmd) (clojure.string/split cmd #"\s+") (vec cmd))) :in (redirects "PIPE") :out (redirects "PIPE") :err (redirects "PIPE")})))))

(def ^:private the-runtime (new* RuntimeImpl))

(snabb.impl/host-statics!* RuntimeImpl {"getRuntime" (fn [] the-runtime)})


;; ---------------------------------------------------------------- signals

(def ^:private signal-numbers
  {"HUP" 1 "INT" 2 "QUIT" 3 "ILL" 4 "TRAP" 5 "ABRT" 6 "BUS" 7 "FPE" 8 "USR1" 10 "SEGV" 11
   "USR2" 12 "PIPE" 13 "ALRM" 14 "TERM" 15 "CHLD" 17 "CONT" 18 "TSTP" 20 "TTIN" 21 "TTOU" 22
   "URG" 23 "XCPU" 24 "XFSZ" 25 "VTALRM" 26 "PROF" 27 "WINCH" 28 "IO" 29 "PWR" 30 "SYS" 31})

(def SignalHandler (snabb.host/interface* "sun.misc.SignalHandler"))

(defhost NativeSignalHandler "sun.misc.NativeSignalHandler" [ignore?]
  {:ifaces [SignalHandler]}
  (handle [_ _] (throw (UnsupportedOperationException. "invoking native signal handle not supported")))
  (toString [_] (if ignore? "SIG_IGN" "SIG_DFL")))

(def ^:private sig-dfl (new* NativeSignalHandler false))
(def ^:private sig-ign (new* NativeSignalHandler true))
(snabb.impl/host-statics!* SignalHandler {"SIG_DFL" sig-dfl "SIG_IGN" sig-ign})

(defhost Signal "sun.misc.Signal" [nm number]
  {:new (fn [nm]
          (let [n (signal-numbers nm)]
            (when-not n (throw (IllegalArgumentException. (str "Unknown signal: " nm))))
            (new* Signal nm n)))}
  (getName [_] nm)
  (getNumber [_] number)
  (equals [_ o] (and (instance? Signal o) (= number (.getNumber o))))
  (hashCode [_] number)
  (toString [_] (str "SIG" nm)))

;; Each signal's handler. A caught signal's number comes down the
;; self-pipe of lib_proc.zig, read at the script's next wait.
(def ^:private signal-handlers (volatile! {}))

(defn- signals-ready! [fd]
  (let [bs (snabb.impl/fd-read* fd 64)]
    (doseq [b (seq bs)
            :let [n (long b) h (get @signal-handlers n)]
            :when (and h (not (instance? NativeSignalHandler h)))]
      (.handle h (new* Signal (some (fn [[k v]] (when (= v n) k)) signal-numbers) n)))))

(defn- handle-signal [sig handler]
  (let [n (.getNumber sig)
        old (get @signal-handlers n sig-dfl)]
    (if (instance? NativeSignalHandler handler)
      (snabb.impl/signal-reset* n (snabb.impl/field* handler 0))
      ((requiring-resolve 'snabb.watch/watch!) (snabb.impl/signal-catch* n) signals-ready!))
    (vswap! signal-handlers assoc n handler)
    old))

;; The JVM's own handlers for HUP, INT and TERM: the shutdown hooks run and
;; the process exits 128 plus the signal, unless the script handles the
;; signal itself or it was ignored when the process started (nohup). Set
;; when the first hook is added, so a script without hooks keeps the
;; signals' default actions, which end it the same way.
(defhost VmShutdown "java.lang.Terminator$1" []
  {:ifaces [SignalHandler]}
  (handle [_ sig] (System/exit (+ 128 (.getNumber sig))))
  (toString [_] "Terminator"))

(def ^:private vm-signals-set (volatile! false))

(defn- vm-signals! []
  (when-not @vm-signals-set
    (vreset! vm-signals-set true)
    (doseq [n [1 2 15]
            :when (not (contains? @signal-handlers n))
            :when (not (snabb.impl/signal-ignored?* n))]
      (handle-signal (new* Signal (some (fn [[k v]] (when (= v n) k)) signal-numbers) n) (new* VmShutdown)))))

(snabb.impl/host-statics!* Signal {"handle" handle-signal
                                    ;; As Java, only a signal with a handler of its own can be raised.
                                    "raise" (fn [sig]
                                              (let [h (get @signal-handlers (.getNumber sig))]
                                                (when (or (nil? h) (instance? NativeSignalHandler h))
                                                  (throw (IllegalArgumentException. (str "Unhandled signal: " sig))))
                                                (snabb.impl/proc-kill* (first (snabb.impl/proc-self*)) (.getNumber sig))
                                                nil))})
