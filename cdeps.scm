;; SQLite compiled once for snabb's runtime, as Guix sees it:
;; build.zig's cdeps step (lib/libsnabbc.a) from Guix's sqlite-next source,
;; with build.zig's flags. snabb's package passes the archive as -Dcdeps
;; instead of compiling sqlite3.c in every build.
(use-modules (guix packages)
             (guix gexp)
             (guix build-system zig)
             ((guix licenses) #:prefix license:)
             (gnu packages sqlite))

(let* ((dir (dirname (current-filename)))
       (zig (primitive-load (string-append dir "/zig.scm")))
       (zig-cache (primitive-load (string-append dir "/zig-cache.scm")))
       (source (local-file dir "snabb-build" #:recursive? #t
                           #:select? (lambda (file stat)
                                       (or (string=? file dir)
                                           (member (basename file)
                                                   '("build.zig" "build.zig.zon" "LICENSE")))))))
  (lambda (virke-src flags)
    (package
      (name "snabb-cdeps")
      (version (package-version sqlite-next))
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
        #~(list #$@flags "-Dsqlite=/tmp/sqlite-src" "cdeps")
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack-dependencies 'add-local-virke
              (lambda _
                (unless (file-exists? "deps/virke")
                  (mkdir-p "deps")
                  (copy-recursively #$virke-src "deps/virke"
                                    #:log (%make-void-port "w")))))
            (add-after 'unpack 'unpack-c-sources
              (lambda _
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
      (supported-systems '("aarch64-linux"))
      (home-page "https://github.com/doueng/snabb")
      (synopsis "SQLite as snabb's runtime compiles it")
      (description "lib/libsnabbc.a: SQLite compiled with the flags of snabb's
build.zig, for linking with -Dcdeps.")
      (license license:public-domain))))
