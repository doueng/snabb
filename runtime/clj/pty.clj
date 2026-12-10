;; Pseudo-terminals (lib_proc.zig): run a program on a terminal of its own,
;; as a terminal emulator does, and drive it: read what it draws, type into
;; it, resize it, hang up. For tests of interactive programs (shells,
;; editors, TUIs) and for tools that need a program to see a terminal.
;; bb has no counterpart; this namespace is snabb's own.
(ns snabb.pty
  (:refer-clojure :exclude [read]))

(def signals
  "Signal numbers by name, as Linux numbers them."
  {:hup 1 :int 2 :quit 3 :kill 9 :usr1 10 :usr2 12 :term 15 :cont 18 :stop 19 :tstp 20 :winch 28})

(defn spawn
  "Starts CMD (a seq of strings: the program and its arguments) on a new
  pseudo-terminal, in a session of its own whose controlling terminal it
  is. Options: :rows and :cols (default 24 by 80), :dir, :env (the whole
  environment, a map) or :extra-env (added to this process's). Returns
  the pty, a map: :pid, and :fd, the terminal's master end that read and
  write use. Throws IOException when the program cannot run."
  ([cmd] (spawn cmd {}))
  ([cmd {:keys [rows cols dir env extra-env] :or {rows 24 cols 80}}]
   (let [argv (mapv str cmd)
         env (cond env env
                   extra-env (merge (into {} (System/getenv)) extra-env))
         [pid fd pidfd] (snabb.impl/pty-spawn* argv
                                               (when env (mapv (fn [[k v]] (str k "=" v)) env))
                                               (some-> dir str)
                                               (long rows) (long cols))]
     {:pid pid :fd fd :pidfd pidfd :exit (volatile! nil)})))

(defn read
  "The next bytes the program wrote, as a byte array, once some come:
  at most :max (default 65536). With :timeout-ms, an empty array when
  none came in time. nil once the terminal has hung up: the program and
  everything else holding the terminal has exited."
  ([pty] (read pty {}))
  ([pty {:keys [max timeout-ms] :or {max 65536 timeout-ms -1}}]
   (snabb.impl/pty-read* (:fd pty) max timeout-ms)))

(defn write
  "Types X, a string (as UTF-8) or a byte array, into the terminal."
  [pty x]
  (snabb.impl/fd-write* (:fd pty) (if (string? x) (.getBytes ^String x "UTF-8") x))
  nil)

(defn resize
  "Makes the terminal ROWS by COLS; the program's foreground process
  group gets SIGWINCH. False when the size is not one a terminal has."
  [pty rows cols]
  (snabb.impl/pty-resize* (:fd pty) rows cols))

(defn kill
  "Sends a signal (a keyword of signals or a number, default :term) to the
  program. True when it was sent."
  ([pty] (kill pty :term))
  ([pty sig]
   (snabb.impl/proc-kill* (:pid pty) (if (keyword? sig) (signals sig) sig))))

(defn hangup
  "Closes the master end, as a terminal emulator does when its window
  closes: the session's leader gets SIGHUP and reads see end of file."
  [pty]
  (snabb.impl/fd-close* (:fd pty))
  nil)

(defn wait
  "The program's exit code once it has exited (128 + n when signal n
  killed it), or nil when :timeout-ms passes first."
  ([pty] (wait pty {}))
  ([pty {:keys [timeout-ms] :or {timeout-ms -1}}]
   (or @(:exit pty)
       (when-let [code (snabb.impl/proc-wait* (:pid pty) (:pidfd pty) timeout-ms)]
         (vreset! (:exit pty) code)))))

(defn close
  "Ends the session: kills the program unless it has exited, closes the
  terminal and returns the exit code."
  [pty]
  (when-not (wait pty {:timeout-ms 0})
    (kill pty :kill))
  (let [code (wait pty)]
    (try (hangup pty) (catch Exception _))
    code))
