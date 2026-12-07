(ns rex-cli
  "snabb at a real terminal: a Rex pane on a throwaway Rex server (never your
  own), as a rexdrive scenario run inside Rex's Lua engine with Rex's key
  events and state waits, no fixed sleeps. read-line reads what is typed;
  Ctrl+C ends a running script by SIGINT, status 130; a child that
  babashka.process/shell starts gets the terminal, keys reach it and Ctrl+D
  ends it; and the terminal is left as the shell wants it.

  Run: bb test/rex_cli.clj [SNABB]. SNABB defaults to snabb on PATH.
  rexdrive comes from REXDRIVE, else ~/guix's desktop/build/rexdrive/src;
  exits 2 when there is none."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]))

(cp/add-classpath (or (System/getenv "REXDRIVE")
                      (let [d (str (fs/path (fs/home) "guix" "desktop" "build" "rexdrive" "src"))] (when (fs/exists? d) d))
                      (do (println "rex_cli: no rexdrive; set REXDRIVE to guix's desktop/build/rexdrive/src") (System/exit 2))))
(require '[rexdrive :as rd])

(def snabb (str (fs/absolutize (or (first *command-line-args*) (fs/which "snabb")))))

(def scenario
  {:name "cli" :cmd ["bash" "--norc" "--noprofile"] :size [120 30]
   :env {"PS1" "$ " "S" snabb}
   :steps [[:raw]
           [:type "$S -e '(println \"name?\") (println \"hi\" (read-line))'; echo code=$?"] [:key "enter"]
           [:screen "\nname?"] [:fg "snabb"] [:type "rex"] [:key "enter"] [:screen "\nhi rex\ncode=0"]
           ;; bash drops the rest of a ; list whose job SIGINT ended, so $? on its own line.
           [:type "$S -e '(println :ready) (Thread/sleep 60000)'"] [:key "enter"]
           [:screen "\n:ready"] [:key "ctrl+c"] [:fg "bash"] [:type "echo code=$?"] [:key "enter"] [:screen "\ncode=130"]
           [:type "$S -e \"(require '[babashka.process :as p]) (p/shell \\\"cat\\\") (println :child-done)\"; echo code=$?"] [:key "enter"]
           [:type "echo-me"] [:key "enter"] [:screen "echo-me\necho-me"] [:key "ctrl+d"] [:screen "\n:child-done\ncode=0"]
           [:fg "bash"] [:raw]]})

(let [srv (rd/server!)
      ok (try (rd/report (rd/run! srv scenario)) (finally (rd/stop! srv)))]
  (System/exit (if ok 0 1)))
