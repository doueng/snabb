;; snabb.flat (runtime/lib_flat.zig): plain values round-trip through a
;; file, equal, with equal hashes, keywords identical, sharing kept and
;; the result usable as a value (assoc, conj, get). Values come from a
;; fixed-seed generator. check.sh runs it plainly and with a 256 KB
;; collection budget, so a mapped value that a collection breaks shows.
;; Usage: build/snabb test/runtime/flat.clj [N]
(def n (parse-long (or (first *command-line-args*) "300")))
(def seed (atom 42))
(defn rnd [k] (swap! seed #(unchecked-add (unchecked-multiply % 6364136223846793005) 1442695040888963407)) (mod (bit-and (bit-shift-right @seed 16) 0xffffffffffff) k))
(def kws [:a :b :ns/c :d-e :f? :g/h])
(defn gen [depth]
  (let [leaf #(case (int (rnd 11))
                0 nil 1 true 2 false 3 (- (rnd 2000000) 1000000) 4 (* (rnd 1000) 1.5)
                5 (str "s" (rnd 100) (when (zero? (rnd 3)) "é\u2603")) 6 (kws (rnd (count kws)))
                7 (symbol (str "sym" (rnd 5))) 8 (char (+ 97 (rnd 26))) 9 (* (rnd 100) 1000000000000000000000N) 10 (/ (inc (rnd 9)) 11))]
    (if (zero? depth) (leaf)
      (case (int (rnd 7))
        0 (leaf)
        1 (vec (repeatedly (rnd (if (zero? (rnd 5)) 80 6)) #(gen (dec depth))))
        2 (apply list (repeatedly (rnd 5) #(gen (dec depth))))
        3 (into {} (repeatedly (rnd (if (zero? (rnd 4)) 40 5)) #(vector (gen 0) (gen (dec depth)))))
        4 (set (repeatedly (rnd 6) #(gen 0)))
        5 (first {(gen 0) (gen (dec depth))})
        6 (with-meta [(gen (dec depth))] {:line (rnd 100)})))))
(def path (str (System/getProperty "java.io.tmpdir") "/snabb-flat-test-" (System/nanoTime) ".flat"))
(def failures
  (vec (for [i (range n)
             :let [v (gen 4)
                   shared (gen 3)
                   v [v shared {:again shared}]
                   _ (snabb.flat/write path v)
                   w (snabb.flat/read path)
                   ok (and (= v w) (= (hash v) (hash w)) (= (pr-str v) (pr-str w))
                           (= (binding [*print-meta* true] (pr-str v)) (binding [*print-meta* true] (pr-str w)))
                           (identical? (nth w 1) (get-in w [2 :again]))
                           (= (conj w 1) (conj v 1)) (= (assoc w 0 :x) (assoc v 0 :x)))]
             :when (not ok)]
         {:i i :v v :w w})))
(fs/delete-if-exists path)
(def big (vec (range 100000)))
(snabb.flat/write path {:big big :m (zipmap (map #(keyword (str "k" %)) (range 5000)) (range))})
(def back (snabb.flat/read path))
(fs/delete-if-exists path)
(def mem-val {:rows (vec (for [i (range 200)] {:id i :name (str "row-" i) :ok (even? i)}))})
(def mfd (snabb.flat/memfd mem-val))
(def mem-back (snabb.flat/read-fd mfd))
(def mem-eq (= mem-val mem-back))
(def mem-mapped-before (snabb.flat/mapped-bytes))
(def mem-unmapped (snabb.flat/unmap! mem-back))
(def errs [(try (snabb.flat/write path {:f inc}) :no-error (catch IllegalArgumentException e (ex-message e)))
           (try (snabb.flat/read "/nonexistent/x.flat") :no-error (catch java.io.FileNotFoundException _ :not-found))
           (try (snabb.flat/read *file*) :no-error (catch java.io.IOException e :not-flat))])
(cond
  (seq failures) (do (println "flat: round trip failed for" (count failures) "of" n "values, first:" (pr-str (first failures))) (System/exit 1))
  (not (and (= big (:big back)) (= 4999 (get-in back [:m :k4999])))) (do (println "flat: big value differs") (System/exit 1))
  (not (and mem-eq (pos? mem-mapped-before) mem-unmapped)) (do (println "flat: memfd/unmap failed" [mem-eq mem-mapped-before mem-unmapped]) (System/exit 1))
  (not= errs ["snabb.flat/write: a native is not plain data" :not-found :not-flat]) (do (println "flat: errors differ:" errs) (System/exit 1))
  :else (println "flat:" n "values round-trip"))
