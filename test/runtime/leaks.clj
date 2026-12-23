;; What a long-running snabb must give back (check.sh runs this with a small
;; collection budget, FBB_GC_BUDGET_KB=4096). snabb has no finalizers, and the
;; a long-running daemon grew by 150 MB an hour on snabb (83 MB flat on bb):
;;  - a compiled regex's PCRE2 code and match data are never freed (freeing
;;    the unmarked ones crashed a test suite), so they are kept small: one
;;    match data for all (a pattern's own held 20 KB of frames) and one
;;    compile per source and flags;
;;  - a child's stdin pipe stayed open after it exited (p/sh: one descriptor
;;    per call), and so did a stdout or stderr nobody read;
;;  - /proc/self/pagemap was opened without close-on-exec, so each child
;;    inherited it.
;;   build/snabb test/runtime/leaks.clj
(require '[babashka.process :as p]
         '[clojure.string :as str])

(def failures (atom 0))

(defn check [what ok? detail]
  (if ok?
    (println "ok  " what)
    (do (swap! failures inc) (println "FAIL" what detail))))

(defn rss-mb []
  (quot (parse-long (second (re-find #"VmRSS:\s+(\d+) kB" (slurp "/proc/self/status")))) 1024))

(defn fds [] (count (.listFiles (java.io.File. "/proc/self/fd"))))

;; Patterns that stay reachable must survive every collection the rest
;; causes, and keep matching.
(def kept (vec (for [i (range 500)] (re-pattern (str "k" i "(\\d*)")))))
(dorun (map #(re-matches % "k1") kept))

(let [before (rss-mb)]
  (dotimes [i 40000] (re-matches (re-pattern (str "a" (mod i 7) "b")) "xa1b"))
  (let [grew (- (rss-mb) before)]
    ;; Before: 40000 patterns of about 22 KB each, over 800 MB.
    (check "a repeated pattern shares its compiled code" (< grew 30) (str "RSS grew " grew " MB"))))

(let [before (rss-mb)]
  (dotimes [i 20000] (re-matches (re-pattern (str "a" i "b")) "xa1b"))
  (let [grew (- (rss-mb) before)]
    ;; About 1 KB each now; 22 KB with a match data of their own.
    (check "a distinct pattern costs its code alone" (< grew 60) (str "RSS grew " grew " MB"))))

(check "patterns share one match data safely"
       ;; The last: a replacement fn that matches again, inside the outer match.
       (= [["ac" "a" nil "c"] ["1" "22" "333"] "aXbX" ["a" "b" "" "c"] "x1[\"1\" \"1\"]y2[\"2\" \"2\"]"]
          [(re-matches #"(a)(b)?(c)" "ac") (re-seq #"\d+" "a1b22c333") (str/replace "a1b2" #"\d" "X")
           (str/split "a,b,,c" #",")
           (str/replace "x1y2" #"(\d)" (fn [[_ d]] (str (re-find #"\d" d) (re-find #"(\d)" (str d d)))))])
       "a match clobbered another's groups")

(check "live regexes still match"
       (and (= ["k7" ""] (re-matches (nth kept 7) "k7"))
            (= ["k499123" "123"] (re-matches (nth kept 499) "k499123"))
            (= 500 (count (filter identity (map-indexed #(re-matches %2 (str "k" %1)) kept)))))
       "a kept pattern stopped matching")

(let [before (fds)]
  (dotimes [_ 100] (p/sh "true"))
  (dotimes [_ 50] (:out @(p/process ["true"] {:out :string})))
  (dotimes [_ 50] (-> (p/process ["sh" "-c" "echo out; echo err >&2"]) deref :exit))
  (check "children's pipes close at their exit" (= before (fds))
         (str (- (fds) before) " descriptors more after 200 children")))

(let [pr (.start (ProcessBuilder. ["sh" "-c" "echo hi; echo there >&2"]))]
  (.waitFor pr)
  (check "output unread at exit is still read"
         (and (= "hi\n" (slurp (.getInputStream pr)))
              (= "there\n" (slurp (.getErrorStream pr))))
         "lost the child's output"))

;; A fiber reading the pipe keeps it: the exit does not take it away.
(let [proc (p/process ["sh" "-c" "for i in 1 2 3; do echo $i; sleep 0.05; done"])
      lines (future (vec (line-seq (clojure.java.io/reader (:out proc)))))]
  @proc
  (check "a reader fiber keeps its pipe" (= ["1" "2" "3"] (deref lines 60000 :timeout)) @lines))

;; Its own: what an older parent leaked may be inherited from further up.
(let [mine (str "/proc/" (.pid (ProcessHandle/current)) "/pagemap")
      listing (:out (p/sh "sh" "-c" "ls -l /proc/$$/fd"))]
  (check "children do not inherit snabb's /proc/self/pagemap" (not (str/includes? listing mine)) listing))

;; A descriptor ready now is no idle wait: fd-write* parks on it before each
;; write, and the idle collection there collected and gave pages back each
;; 8 MB a write loop allocated (image_pi.bb's 24 MB image took 20 s, not
;; 0.3). Only an idle collection releases pages, so this child releases none.
(let [self (.get (.command (.info (ProcessHandle/current))))
      prog (str "(let [live (byte-array 4096) o (java.io.FileOutputStream. \"/dev/null\")]"
                " (dotimes [i 4000] (.write o (.getBytes (apply str (repeat 512 (str (mod i 10) \"abcdefg\")))))) (alength live))")
      {:keys [err out]} (p/sh {:extra-env {"FBB_STATS" "1"}} "env" "-u" "FBB_GC_BUDGET_KB" self "-e" prog)
      released (some->> (re-find #"snabb exit:.* (\d+) KB released" err) second parse-long)]
  (check "a write loop does not collect at each write" (and (= "4096" (str/trim out)) (= 0 released)) err))

(when (pos? @failures) (System/exit 1))
(println "leaks: all hold")
