;; Zig 0.17.1's build runner, compiled once, for zig-build-system packages
;; to copy into their empty /tmp/zig-cache (T388). Every Guix build of a Zig
;; package otherwise starts by compiling the runner from source, 134-149 s
;; and 1.5 GB on guix-builder, before it compiles any of the package; the
;; dev loop never pays it, since ~/.cache/zig keeps it.  The runner is the
;; same for every project and its cache entry still hits when copied to
;; another path, so one derivation serves snabb, Tern, segel and roder.  It
;; is a function of zig.scm and Guix's build environment alone, so it
;; rebuilds only when either changes.
;;
;; It is a zig-build-system package itself, so the runner is compiled in the
;; very environment the packages' builds have.  Zig keys the runner on the
;; libc it links, so there are two: one with Guix's glibc (ZIG_LIBC as
;; configure sets it, which segel keeps; compiled by zig fetch, as segel's
;; unpack-dependencies does) and one with Zig's own musl (snabb, Tern and
;; roder unset ZIG_LIBC).  The file's value is the package; a
;; package copies it in after configure:
;;   (add-after 'configure 'warm-zig-cache
;;     (lambda _
;;       (copy-recursively #$zig-cache "/tmp/zig-cache" #:log (%make-void-port "w"))
;;       (for-each make-file-writable (find-files "/tmp/zig-cache" #:directories? #t))))
(use-modules (guix packages)
             (guix gexp)
             (guix build-system zig)
             ((guix licenses) #:prefix license:))

(let ((zig (primitive-load (string-append (dirname (current-filename)) "/zig.scm"))))
  (package
    (name "zig-runner-cache")
    (version (package-version zig))
    (source #f)
    (build-system zig-build-system)
    (arguments
     (list
      #:zig zig
      ;; Nothing to build, test or install: the cache is the output.
      #:skip-build? #t
      #:tests? #f
      #:install-source? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda _
              (call-with-output-file "build.zig"
                (lambda (port)
                  (display "const std = @import(\"std\");
pub fn build(b: *std.Build) void {
    _ = b;
}
" port)))))
          (add-after 'unpack-dependencies 'compile-runners
            (lambda _
              ;; As unpack-dependencies runs it with configure's ZIG_LIBC, a
              ;; Zig 0.13-format file that only fetching tolerates (segel).
              (invoke "zig" "fetch" (getcwd))
              (unsetenv "ZIG_LIBC")
              (invoke "zig" "build" "--help")
              ;; tmp/ holds Zig's scratch files, named at random.
              (when (file-exists? "/tmp/zig-cache/tmp")
                (delete-file-recursively "/tmp/zig-cache/tmp"))
              (copy-recursively "/tmp/zig-cache" #$output)))
          ;; The cache's objects as Zig wrote them; the glibc runner has no
          ;; RUNPATH, as it never runs outside a build.
          (delete 'strip)
          (delete 'validate-runpath))))
    (supported-systems '("aarch64-linux"))
    (home-page "https://ziglang.org")
    (synopsis "Zig's build runner, compiled, as a Zig cache")
    (description "The global Zig cache after zig build --help in an empty
project, with Guix's glibc and with Zig's musl.")
    (license license:expat)))
