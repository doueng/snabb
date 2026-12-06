;; fs/create-dirs from several processes at once (T261): Java's
;; createDirectories takes a directory another made meanwhile as done;
;; snabb's threw NoSuchFileException or FileAlreadyExistsException with the
;; path, which failed bbh's Worker launches as "Launch failed: <wf run dir>".
;; Fibers never interleave a stat and a mkdir, so the racers are children.
;;   build/snabb test/runtime/mkdirs_race.clj build/snabb
(require '[babashka.fs :as fs] '[babashka.process :as p] '[clojure.string :as str])

(def snabb (or (first *command-line-args*) "build/snabb"))

(let [root (str (fs/create-temp-dir {:prefix "mkdirs-race"}))
      prog (str "(require '[babashka.fs :as fs]) (let [r " (pr-str root) "] (dotimes [i 40] (fs/create-dirs (str r \"/r\" i \"/a/b/c/d/e\"))))")
      kids (doall (for [_ (range 6)] (p/process [snabb "-e" prog] {:out :string :err :string})))
      errs (vec (keep (fn [k] (let [{:keys [exit err]} @k] (when-not (zero? exit) (str/join " " (filter #(re-find #"^(Type|Message):" %) (str/split-lines err)))))) kids))]
  (fs/delete-tree root)
  (let [ok? (empty? errs)]
    (println (if ok? "ok  " "FAIL") "fs/create-dirs races with itself across processes" (if ok? "" (pr-str (take 3 errs))))
    (System/exit (if ok? 0 1))))
