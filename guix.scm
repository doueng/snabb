;; snabb for Guix: guix build -f guix.scm  builds build/snabb from this
;; checkout as the package snabb, installed as bin/snabb. It is a static
;; aarch64 musl binary for Neoverse N1's instruction set (-Dcpu=neoverse_n1),
;; which the M1 and the Neoverse offload builder both run, with PCRE2, SQLite and
;; zlib's compressor compiled in from Guix's own pcre2, sqlite-next and zlib
;; sources, the versions build.zig expects. Installing it puts snabb on PATH;
;; nothing calls it in place of bb.
(use-modules (guix packages)
             (guix gexp)
             (guix git-download)
             (guix monads)
             (guix store)
             (guix platform)
             (guix search-paths)
             (guix build-system)
             (guix build-system gnu)
             (guix build-system zig)
             ((guix licenses) #:prefix license:)
             (gnu packages compression)
             (gnu packages pcre)
             (gnu packages sqlite))

(define %source-dir (dirname (current-filename)))

;; Zig 0.17.1, which Guix does not package yet (zig.scm), and its build
;; runner compiled once (zig-cache.scm).
(define zig-0.17 (primitive-load (string-append %source-dir "/zig.scm")))
(define zig-cache (primitive-load (string-append %source-dir "/zig-cache.scm")))

;; zig-build-system, but built here, never offloaded: the build runs snabb to
;; dump its core image, and a snabb compiled for the M1 (-Dcpu=apple_m1) died
;; of an illegal instruction on the Neoverse offload builder. The binary is
;; now compiled for neoverse_n1, which both run (as fast as apple_m1 here:
;; fib, loop-sum, maps, lazy, json within noise), so packages whose builds
;; run bb may offload; snabb itself stays local.
;; zig-build of (guix build-system zig) with #:local-build? #t, which the
;; daemon honours as preferLocalBuild.
(define* (local-zig-build name inputs
                          #:key source (tests? #t) (test-target #f)
                          (parallel-build? #t) (parallel-tests? #t)
                          (install-source? #t) (skip-build? #f)
                          (zig-build-target #f) (zig-build-flags ''())
                          (zig-test-flags ''()) (zig-release-type #f)
                          (phases '%standard-phases) (outputs '("out"))
                          (search-paths '()) (system (%current-system))
                          (guile #f)
                          (imported-modules `((guix build zig-build-system)
                                              (guix build zig-utils)
                                              ,@%default-gnu-imported-modules))
                          (modules '((guix build zig-build-system)
                                     (guix build utils))))
  (define builder
    (with-imported-modules imported-modules
      #~(begin
          (use-modules #$@(sexp->gexp modules))
          (zig-build #:name #$name
                     #:source #+source
                     #:system #$system
                     #:test-target #$test-target
                     #:parallel-build? #$parallel-build?
                     #:parallel-tests? #$parallel-tests?
                     #:install-source? #$install-source?
                     #:skip-build? #$skip-build?
                     #:zig-build-flags #$zig-build-flags
                     #:zig-build-target
                     (or #$zig-build-target
                         #$(platform-target (lookup-platform-by-system system)))
                     #:zig-test-flags #$zig-test-flags
                     #:zig-release-type #$zig-release-type
                     #:tests? #$(and tests? (not skip-build?))
                     #:phases #$phases
                     #:outputs #$(outputs->gexp outputs)
                     #:search-paths '#$(sexp->gexp
                                        (map search-path-specification->sexp
                                             search-paths))
                     #:inputs #$(input-tuples->gexp inputs)))))
  (mlet %store-monad ((guile (package->derivation
                              (or guile (@* (gnu packages commencement) guile-final))
                              system #:graft? #f)))
    (gexp->derivation name builder
                      #:system system
                      #:local-build? #t
                      #:guile-for-build guile)))

(define local-zig-build-system
  (build-system
    (inherit zig-build-system)
    (name 'local-zig)
    (lower (lambda args
             (let ((b (apply (build-system-lower zig-build-system) args)))
               (and b (bag (inherit b) (build local-zig-build))))))))

;; virke (github.com/doueng/virke), the Zig modules snabb shares with Tern,
;; segel and skal, at the commit build.zig.zon pins: its source under
;; src/zig, where zig-build-system's unpack-dependencies finds it and points
;; build.zig.zon at the store copy. virke's own guix.scm runs its tests.
(define virke
  (let ((commit "c6329026d0fa8f0aec6c1a96422534fced71a9c0"))
    (package
      (name "virke")
      (version "0.3.0")
      (source (origin
                (method git-fetch)
                (uri (git-reference (url "https://github.com/doueng/virke") (commit commit)))
                (file-name (git-file-name name version))
                (sha256 (base32 "0c1g5ijabd73pvpbvi5d94pvwwwpr2nhc1jcxs18gr805bkj1pcr"))))
      (build-system zig-build-system)
      (arguments (list #:zig zig-0.17 #:skip-build? #t #:tests? #f))
      (home-page "https://github.com/doueng/virke")
      (synopsis "Zig modules shared by snabb, Tern, segel and skal")
      (description "virke's source, for zig-build-system.")
      (license license:expat))))

;; What the build reads, and nothing else, so a commit to the docs, tests,
;; corpus or bench leaves the package (and Tern and segel, which embed
;; this list of snabb) alone.
(define (source-file? file stat)
  (or (string=? file %source-dir)
      (let ((rel (string-drop file (+ 1 (string-length %source-dir)))))
        (and (member (car (string-split rel #\/))
                     '("build.zig" "build.zig.zon" "runtime" "LICENSE"))
             (not (member (basename file) '(".zig-cache" "zig-out")))))))

;; PCRE2, SQLite and zlib, compiled once for snabb's CPU (cdeps.scm).
(define snabb-cdeps
  ((primitive-load (string-append %source-dir "/cdeps.scm")) virke '("-Dcpu=neoverse_n1")))

(define-public snabb
  (package
    (name "snabb")
    (version "0.5.0")
    (source (local-file %source-dir "snabb-checkout"
                        #:recursive? #t
                        #:select? source-file?))
    (build-system local-zig-build-system)
    (arguments
     (list
      #:zig zig-0.17
      #:zig-build-target "aarch64-linux-musl"
      #:zig-release-type "safe"
      #:install-source? #f
      #:zig-build-flags
      #~(list "-Dcpu=neoverse_n1" "-Dstrip=true" "-Dpcre2=/tmp/pcre2-src/pcre2-10.47"
              "-Dsqlite=/tmp/sqlite-src" "-Dzlib=/tmp/zlib-src"
              (string-append "-Dcdeps=" #$(file-append snabb-cdeps "/lib/libsnabbc.a")))
      ;; check.sh runs zig build test, and more, before a commit lands.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'unpack-pcre2
            (lambda _
              (mkdir-p "/tmp/pcre2-src")
              (invoke "tar" "xf" #$(package-source pcre2) "-C" "/tmp/pcre2-src")))
          (add-after 'unpack 'unpack-zlib
            (lambda _
              (mkdir-p "/tmp/zlib-src")
              (invoke "tar" "xf" #$(package-source zlib) "-C" "/tmp/zlib-src"
                      "--strip-components=1")))
          (add-after 'unpack 'unpack-sqlite
            (lambda _
              (mkdir-p "/tmp/sqlite-src")
              (invoke "tar" "xf" #$(package-source sqlite-next) "-C" "/tmp/sqlite-src"
                      "--strip-components=1")))
          ;; zig-build-system points Zig at glibc; snabb links Zig's own musl.
          (add-after 'configure 'use-zig-musl
            (lambda _ (unsetenv "ZIG_LIBC")))
          (add-after 'configure 'warm-zig-cache
            (lambda _
              (copy-recursively #$zig-cache "/tmp/zig-cache" #:log (%make-void-port "w"))
              (for-each make-file-writable (find-files "/tmp/zig-cache" #:directories? #t))))
          ;; The core image is appended to the binary, and strip would cut it
          ;; off; -Dstrip=true strips before the image goes on.
          (delete 'strip)
          ;; build.zig installs snabb at the prefix's top, as build/snabb.
          ;; patch-shebangs follows the install in both zig-build-systems:
          ;; 'install until Guix merged it into 'build+install (3 Nov 2026).
          (add-before 'patch-shebangs 'move-to-bin
            (lambda _
              (mkdir-p (string-append #$output "/bin"))
              (rename-file (string-append #$output "/snabb")
                           (string-append #$output "/bin/snabb")))))))
    (native-inputs (list virke))
    (supported-systems '("aarch64-linux"))
    (home-page "https://github.com/doueng/snabb")
    (synopsis "Babashka-compatible Clojure scripting runtime that starts in a millisecond")
    (description
     "snabb runs Babashka scripts on a Zig interpreter with a mapped core
image: bb's built-ins, babashka.fs, babashka.process, cheshire and
babashka.http-client, held to bb's behaviour by a differential corpus.")
    (license license:expat)))

snabb
