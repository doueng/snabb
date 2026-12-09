;; Flags Zig that exports a C symbol named after a libc function (memchr,
;; memcpy, strlen and so on). Zig's bundled musl defines those, and two
;; strong definitions in one binary fail its link: T392's memchr in both
;; snabb and Tern broke Tern's build (T400). A faster routine is a
;; namespaced Zig function instead, which the C code never sees.
;;   bb test/libc_exports.bb LIBC_S DIR...
;; LIBC_S is musl's symbol list in the Zig toolchain the build uses:
;; <zig env's lib_dir>/libc/musl/libc.S. Exit 1 names each offence.
(require '[babashka.fs :as fs]
         '[clojure.string :as str])

(let [[libc-s & dirs] *command-line-args*
      libc (into #{} (map second) (re-seq #"(?m)^\.globl (\S+)" (slurp libc-s)))
      _ (when (< (count libc) 1000)
          (binding [*out* *err*] (println "libc_exports: too few symbols in" libc-s))
          (System/exit 2))
      ;; export fn NAME, export var NAME, export const NAME, and @export(..., .{ .name = "NAME" })
      patterns [#"\bexport\s+(?:fn|var|const)\s+@?\"?([A-Za-z_][A-Za-z0-9_]*)"
                #"@export\([^;]*?\.name\s*=\s*\"([^\"]+)\""]
      hits (for [dir dirs
                 f (sort (map str (fs/glob dir "**.zig")))
                 :let [lines (str/split-lines (slurp f))]
                 [i line] (map-indexed vector lines)
                 pat patterns
                 [_ sym] (re-seq pat line)
                 :when (libc sym)]
             (str f " line " (inc i) ": exports " sym ", a libc symbol; make it a namespaced Zig function"))]
  (doseq [h hits] (println h))
  (if (seq hits)
    (System/exit 1)
    (println "libc_exports: no libc names exported under" (str/join " " dirs))))
