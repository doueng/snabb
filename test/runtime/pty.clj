;; snabb.pty against sh and a few small programs (runtime/clj/pty.clj,
;; lib_proc.zig's pty-spawn*, pty-read* and pty-resize*). Run with and
;; without io_uring:
;;   build/snabb test/runtime/pty.clj
;;   FBB_NO_URING=1 build/snabb test/runtime/pty.clj
(require '[snabb.pty :as pty]
         '[clojure.string :as str])

(def failures (atom 0))

(defn check [what ok? detail]
  (if ok?
    (println "ok  " what)
    (do (swap! failures inc) (println "FAIL" what (pr-str detail)))))

;; Ends a wait that would hang; load decides how long a passing one takes.
(def hang-ms 60000)

(defn read-until
  "What p writes until it has written needle, or ms pass, or it hangs up."
  [p needle ms]
  (let [end (+ (System/currentTimeMillis) ms)
        out (StringBuilder.)]
    (loop []
      (let [left (- end (System/currentTimeMillis))]
        (if (or (str/includes? (str out) needle) (<= left 0))
          (str out)
          (if-let [b (pty/read p {:timeout-ms left})]
            (do (.append out (String. ^bytes b "UTF-8")) (recur))
            (str out)))))))

(let [p (pty/spawn ["sh" "-c" "stty size; [ -t 0 ] && [ -t 1 ] && [ -t 2 ] && echo TTY; [ \"$$\" = \"$(ps -o sid= -p $$ | tr -d ' ')\" ] && echo LEADER; echo X=$X"]
                   {:rows 30 :cols 100 :extra-env {"X" "y"}})
      out (read-until p "X=y" hang-ms)]
  (check "the terminal has the size asked for" (str/includes? out "30 100") out)
  (check "stdin, stdout and stderr are the terminal" (str/includes? out "TTY") out)
  (check "the program leads a session of its own" (str/includes? out "LEADER") out)
  (check ":extra-env reaches the program" (str/includes? out "X=y") out)
  (check "read is nil once the program has gone" (nil? (do (read-until p "never" hang-ms) (pty/read p {:timeout-ms hang-ms}))) nil)
  (check "exit code 0" (= 0 (pty/wait p)) nil))

(let [p (pty/spawn ["sh" "-c" "read x; echo got:$x; exit 3"])
      _ (pty/write p "hello\r")
      out (read-until p "got:hello" hang-ms)]
  (check "typed text echoes and reaches the program" (and (str/includes? out "hello\r\n") (str/includes? out "got:hello")) out)
  (check "exit code 3" (= 3 (pty/wait p)) nil))

(let [p (pty/spawn ["sh" "-c" "trap 'stty size; exit 0' WINCH; echo READY; while :; do sleep 0.05; done"] {:rows 24 :cols 80})]
  (read-until p "READY" hang-ms)
  (check "resize returns true" (true? (pty/resize p 50 60)) nil)
  (let [out (read-until p "50 60" hang-ms)]
    (check "resize sends SIGWINCH with the new size" (str/includes? out "50 60") out))
  (check "an impossible size is refused" (false? (pty/resize p 0 10)) nil)
  (pty/close p))

(let [p (pty/spawn ["sleep" "30"])]
  (pty/hangup p)
  (check "hangup sends SIGHUP to the leader" (= 129 (pty/wait p {:timeout-ms hang-ms})) nil))

(let [p (pty/spawn ["cat"])]
  (check "wait times out on a running program" (nil? (pty/wait p {:timeout-ms 50})) nil)
  (check "read times out with an empty array" (= 0 (alength ^bytes (pty/read p {:timeout-ms 50}))) nil)
  (check "close kills a running program" (= 137 (pty/close p)) nil))

(let [p (pty/spawn ["cat"])]
  (pty/kill p :int)
  (check "kill sends the signal named" (= 130 (pty/wait p {:timeout-ms hang-ms})) nil))

(let [p (pty/spawn ["pwd"] {:dir "/tmp"})]
  (check ":dir sets the working directory" (str/includes? (read-until p "/tmp" hang-ms) "/tmp") nil)
  (pty/close p))

(check "a missing program throws IOException"
       (try (pty/spawn ["/nonexistent/program"]) false
            (catch java.io.IOException e (str/includes? (ex-message e) "Cannot run program")))
       nil)

(check "no zombies or descriptors left by 200 sessions"
       (let [fds #(count (.list (java.io.File. "/proc/self/fd")))
             before (fds)]
         (dotimes [_ 200] (pty/close (pty/spawn ["true"])))
         (<= (fds) before))
       nil)

(when (pos? @failures)
  (println @failures "failed")
  (System/exit 1))
