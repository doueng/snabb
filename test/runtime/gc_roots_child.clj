;; The child half of gc_roots_props.clj: build/snabb-gc-stress runs this
;; file, which stays small because every collection scans what loading it
;; left live. gc_roots_props.clj loads it too, for coll-ops and gunzip.
;;
;;   snabb-gc-stress test/runtime/gc_roots_child.clj --child CASE.edn OUT-DIR
(require '[babashka.fs :as fs]
         '[clojure.edn :as edn]
         '[clojure.walk])

(defn coll-ops
  "What the child computes on collections; the parent computes it too."
  [{:keys [xs v]}]
  {:into-map (into {} (map-indexed vector xs))
   :assoc-chain (reduce (fn [m [i x]] (assoc m (pr-str x) i)) {} (map-indexed vector xs))
   :transient-vec (persistent! (reduce conj! (transient []) xs))
   :transient-map (persistent! (reduce (fn [m x] (assoc! m (pr-str x) x)) (transient {}) xs))
   :set (into #{} xs)
   :sorted (vec (sort-by pr-str xs))
   :freq (frequencies xs)
   :group (group-by #(mod (hash %) 3) xs)
   :zipmap (zipmap (map pr-str xs) (reverse xs))
   :lazy (doall (map (fn [x] [x (pr-str x)]) xs))
   :mapcat (vec (mapcat (fn [x] [x x]) xs))
   :v v
   :v-str (pr-str v)
   :v-hash (hash v)
   :v-walk (clojure.walk/postwalk #(if (string? %) (str % "!") %) v)})

(defn gzip [^bytes bs]
  (let [bo (java.io.ByteArrayOutputStream.)]
    (with-open [g (java.util.zip.GZIPOutputStream. bo)] (.write g bs))
    (.toByteArray bo)))

(defn gunzip [^bytes bs]
  (with-open [g (java.util.zip.GZIPInputStream. (java.io.ByteArrayInputStream. bs))]
    (.readAllBytes g)))

(defn eav [d] [(:e d) (:a d) (:v d)])

(defn child
  "Runs one case at every-allocation collection; writes what it read."
  [case-file out-dir]
  (let [c (edn/read-string (slurp case-file))
        out (fn [k v] (spit (str out-dir "/" (name k) ".edn") (pr-str v)))]
    (when-let [cc (:coll c)] (out :coll (coll-ops cc)))
    (when-let [v (:flat c)]
      (let [path (str out-dir "/v.flat")]
        (snabb.flat/write path v)
        (let [w (snabb.flat/read path)
              m (snabb.flat/read-fd (snabb.flat/memfd v))]
          (out :flat {:file (binding [*print-meta* true] (pr-str w))
                      :memfd (binding [*print-meta* true] (pr-str m))
                      :eq [(= v w) (= v m) (= (hash v) (hash w))]}))))
    (when (:zip c)
      (let [bs (fs/read-all-bytes (str out-dir "/zip.in"))
            gz (gzip bs)]
        (fs/write-bytes (str out-dir "/zip.gz") gz)
        (fs/write-bytes (str out-dir "/zip.back") (gunzip gz))))
    (when-let [dir (:facts-dir c)]
      (let [h (snabb.facts/open dir)
            datoms (mapcat identity (:batches (:facts c)))
            es (distinct (map :e datoms))
            probe (or (first (filter #(coll? (:v %)) datoms)) (first datoms))]
        (out :facts {:range (frequencies (map eav (snabb.facts/range h {:limit 100000000})))
                     :entity (frequencies (map eav (mapcat #(snabb.facts/entity h %) es)))
                     :q (set (snabb.facts/q h '{:find [?e ?a ?v] :where [[?e ?a ?v]]}))
                     :q-const-v (:v probe)
                     :q-const (set (snabb.facts/q h {:find '[?e ?a] :where [['?e '?a (:v probe)]]}))})))))

(when (= "--child" (first *command-line-args*))
  (apply child (rest *command-line-args*)))
