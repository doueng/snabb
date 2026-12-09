;; PCRE2, SQLite and zlib compiled once for snabb's runtime, as Guix sees
;; it: build.zig's cdeps step (lib/libsnabbc.a) from Guix's sources of the
;; three, with build.zig's flags.  snabb's, Tern's and segel's packages pass
;; the archive as -Dcdeps instead of compiling the C in every build, which
;; took about 70 s of each ReleaseSafe package build (T388).  It depends on
;; build.zig and the three sources only, so a commit to the runtime leaves
;; it alone.  The file's value is a procedure of VIRKE, the package's virke
;; (build.zig imports it), and FLAGS, the zig build flags that set the CPU
;; as the package's own do, to the package for that target:
;;   ((primitive-load ".../snabb/cdeps.scm") virke '("-Dcpu=neoverse_n1"))
(use-modules (guix packages)
             (guix gexp)
             (guix build-system zig)
             ((guix licenses) #:prefix license:)
             (gnu packages compression)
             (gnu packages pcre)
             (gnu packages sqlite))

(let* ((dir (dirname (current-filename)))
       (zig (primitive-load (string-append dir "/zig.scm")))
       (zig-cache (primitive-load (string-append dir "/zig-cache.scm")))
       (source (local-file dir "snabb-build" #:recursive? #t
                           #:select? (lambda (file stat)
                                       (or (string=? file dir)
                                           (member (basename file)
                                                   '("build.zig" "build.zig.zon" "LICENSE")))))))
  (lambda (virke flags)
    (package
      (name "snabb-cdeps")
      (version (string-append (package-version pcre2) "-" (package-version sqlite-next)
                              "-" (package-version zlib)))
      (source source)
      (build-system zig-build-system)
      (arguments
       (list
        #:zig zig
        #:zig-build-target "aarch64-linux-musl"
        #:zig-release-type "safe"
        #:install-source? #f
        #:tests? #f
        ;; The cdeps step, not the default install of snabb.
        #:zig-build-flags
        #~(list #$@flags "-Dpcre2=/tmp/pcre2-src/pcre2-10.47" "-Dsqlite=/tmp/sqlite-src"
                "-Dzlib=/tmp/zlib-src" "cdeps")
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'unpack-c-sources
              (lambda _
                (mkdir-p "/tmp/pcre2-src")
                (invoke "tar" "xf" #$(package-source pcre2) "-C" "/tmp/pcre2-src")
                (mkdir-p "/tmp/zlib-src")
                (invoke "tar" "xf" #$(package-source zlib) "-C" "/tmp/zlib-src"
                        "--strip-components=1")
                (mkdir-p "/tmp/sqlite-src")
                (invoke "tar" "xf" #$(package-source sqlite-next) "-C" "/tmp/sqlite-src"
                        "--strip-components=1")))
            (add-after 'configure 'use-zig-musl
              (lambda _ (unsetenv "ZIG_LIBC")))
            (add-after 'configure 'warm-zig-cache
              (lambda _
                (copy-recursively #$zig-cache "/tmp/zig-cache" #:log (%make-void-port "w"))
                (for-each make-file-writable (find-files "/tmp/zig-cache" #:directories? #t))))
            ;; An archive for a static link: its symbols stay.
            (delete 'strip))))
      (native-inputs (list virke))
      (supported-systems '("aarch64-linux"))
      (home-page "https://github.com/doueng/snabb")
      (synopsis "PCRE2, SQLite and zlib as snabb's runtime compiles them")
      (description "lib/libsnabbc.a: PCRE2, SQLite and zlib compiled with the
flags of snabb's build.zig, for linking with -Dcdeps.")
      (license (list license:bsd-3 license:public-domain license:zlib)))))
