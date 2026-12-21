#!/usr/bin/env bash
# snabb's checks. Each step is a gate of the roadmap (docs/index.html):
#   1. the Quint models (typecheck, tests, a seeded run, TLC with state counts)
#   2. the core model computes bb's answer for every generated program
#   3. the differential harness: bb against its golden outcomes, then every
#      built runtime against them, held to corpus/gates.edn
#   4. the microbenchmarks (bench/main.zig): no case allocates past its
#      max (zig build check-allocations: counts, not times)
# FAST=1 skips TLC and the collector stress runs.
# Timings are not gated here: a machine loaded by other work fails them
# (T436). ./check.sh --perf runs them alone, by hand, on a quiet machine:
#   snabb bench check   the benchmark budgets of bench/budgets.edn
#   zig build perf      no microbenchmark regresses against
#                       bench/baseline.json, and a frame loop with 20k maps
#                       live keeps the collector's pause budget
set -euo pipefail
cd "$(dirname "$0")"
echo '== snabb only (snabb-only: no Python, no bb)'
# snabb-only comes from ~/guix (desktop/bin); elsewhere this step is skipped.
if command -v snabb-only >/dev/null; then snabb-only; else echo 'SKIPPED: no snabb-only on PATH'; fi

# This machine's additions (src/snabb/local.clj): local corpus layers,
# workloads, and an env.sh that may set SNABB_ORACLE.
SNABB_LOCAL=${SNABB_LOCAL:-${XDG_CONFIG_HOME:-$HOME/.config}/snabb}
if [ -f "$SNABB_LOCAL/env.sh" ]; then . "$SNABB_LOCAL/env.sh"; fi
export SNABB_LOCAL

# The oracle is Babashka: bb's answers are the golden ones. Where bb on PATH
# is snabb itself, SNABB_ORACLE must name a real Babashka.
oracle=${SNABB_ORACLE:-bb}
if "$oracle" -e "(System/exit (if (or (find-ns 'snabb.impl) (find-ns 'fastbb.impl)) 0 1))"; then
  echo "the oracle ($oracle) is snabb: set SNABB_ORACLE to a real Babashka"; exit 1
fi
export SNABB_ORACLE
echo "== oracle: ${SNABB_ORACLE:-bb}"

mkdir -p bench/bin
if [ ! bench/bin/peakrss -nt bench/peakrss.c ]; then
  gcc -O2 -Wall -Wextra -Werror -o bench/bin/peakrss bench/peakrss.c
fi

if command -v guix >/dev/null; then zig() { guix shell -e '(load "zig.scm")' -- zig "$@"; }; fi

if [ "${1:-}" = --perf ]; then
  echo '== benchmark budgets'
  snabb bench check
  # Instructions and allocations per op against the baseline, on a P-core
  # (~2 s), and gc/frame-pause's budget: CPU p90 under 1 ms, none over 4 ms.
  # A deliberate change: zig build bench -- --save-baseline.
  echo '== zig build perf (microbenchmarks vs bench/baseline.json)'
  zig build perf
  echo 'check.sh --perf: all perf gates hold'
  exit
fi
if [ -n "${1:-}" ]; then echo 'usage: ./check.sh [--perf]'; exit 2; fi

echo '== zig build test (runtime invariants; virke-guard: no reach into another project)'
zig build test

# Zig's bundled musl defines these names; a second strong one in the binary
# breaks the link (T400: runtime/memchr.zig and Tern's src/memchr.zig).
echo '== no libc names exported (test/libc_exports.bb; it flags test/libc_exports/bad)'
libc_s=$(zig env | sed -n 's/^ *\.lib_dir = "\(.*\)",$/\1/p')/libc/musl/libc.S
snabb test/libc_exports.bb "$libc_s" runtime bench
snabb test/libc_exports.bb "$libc_s" test/libc_exports/good
if snabb test/libc_exports.bb "$libc_s" test/libc_exports/bad >/dev/null; then
  echo 'libc_exports: passed test/libc_exports/bad'; exit 1
fi

# Tern embeds snabb: its Guix build (Tern's test/guix_link.sh) against this
# checkout, so a snabb change that breaks Tern's link fails here (T372, T400).
TERN_DIR=${TERN_DIR:-../tern}
echo "== Tern links against this snabb (TERN_DIR=$TERN_DIR)"
if [ -x "$TERN_DIR/test/guix_link.sh" ]; then "$TERN_DIR/test/guix_link.sh" "$PWD"
else echo "SKIPPED: no Tern checkout with test/guix_link.sh at $TERN_DIR"; fi

echo '== zig build check-allocations (hot paths allocate nothing)'
zig build check-allocations

echo '== quint models'
if [ "${FAST:-}" = 1 ]; then snabb verify --quick; else snabb verify; fi

echo '== model agrees with bb'
if command -v quint >/dev/null; then
  quint test --main generated --max-samples 1 model/quint/generated.qnt | grep -E 'passing|failed'
else
  echo 'skip: quint is not on PATH'
fi

echo '== differential harness'
snabb diff bb
if [ -x build/snabb ]; then
  # Namespace images (runtime/ns_image.zig) in a directory of this run's
  # own, built as each case first loads: the run under pressure below
  # then maps them, so the two runs also compare loading with mapping.
  FBB_NS_IMAGE_DIR=$(mktemp -d /tmp/snabb-ns-images.XXXXXX)
  export FBB_NS_IMAGE_DIR FBB_NS_IMAGE_SYNC=1
  trap 'rm -rf "$FBB_NS_IMAGE_DIR"' EXIT
  snabb diff snabb | tee /tmp/snabb-diff.txt
  echo "ns images: $(find "$FBB_NS_IMAGE_DIR" -name 'ns-*.img' | wc -l) built"
  # Under address-space caps (runtime/memcap.zig): 2 GB and
  # 512 MB give snabb's results but for corpus/capped.edn's cases; snabb
  # starts, runs daemon-like work and fails cleanly under 2 GB, 512 MB, 128 MB.
  for rt in snabb-2g snabb-512m; do
    snabb diff "$rt" > "/tmp/snabb-diff-$rt.txt"
    snabb capped "$rt"
  done
  test/runtime/memcap.sh
  # What a long-running snabb gives back: dead regexes, children's pipes.
  FBB_GC_BUDGET_KB=4096 build/snabb test/runtime/leaks.clj
  # io_uring scheduler and proactive I/O edge cases (and poll fallback parity).
  build/snabb test/runtime/uring.clj
  FBB_NO_URING=1 build/snabb test/runtime/uring.clj
  # snabb.pty: programs on a pseudo-terminal of their own (T404).
  build/snabb test/runtime/pty.clj >/dev/null
  FBB_NO_URING=1 build/snabb test/runtime/pty.clj >/dev/null
  # snabb tasks lists bb.edn's tasks in the file's order, as bb does.
  build/snabb test/runtime/tasks_order.clj build/snabb
  # A dead server's keep-alive connection is not handed out again.
  build/snabb test/runtime/http_pool.clj build/snabb
  # gzip and deflate responses of every shape, as Java inflates them (T316).
  build/snabb test/runtime/http_gzip.clj
  # fs/create-dirs from several processes at once.
  build/snabb test/runtime/mkdirs_race.clj build/snabb
  # The collector under pressure: a 256 KB budget collects thousands of
  # times a run, so a root it misses shows as a case that fails only here.
  if [ "${FAST:-}" != 1 ]; then
    FBB_GC_BUDGET_KB=256 snabb diff snabb > /tmp/snabb-diff-gc.txt
    if ! diff <(grep -E '^(diff|failing)' /tmp/snabb-diff.txt) <(grep -E '^(diff|failing)' /tmp/snabb-diff-gc.txt); then
      echo 'diff snabb: results differ when the collector runs often'; exit 1
    fi
    echo 'gc stress: same results with FBB_GC_BUDGET_KB=256, namespace images mapped'
    # Arena mode (FBB_ARENA=1, heap.zig): nothing collected, the same results.
    FBB_ARENA=1 snabb diff snabb > /tmp/snabb-diff-arena.txt
    if ! diff <(grep -E '^(diff|failing)' /tmp/snabb-diff.txt) <(grep -E '^(diff|failing)' /tmp/snabb-diff-arena.txt); then
      echo 'diff snabb: results differ in arena mode'; exit 1
    fi
    echo 'arena: same results with FBB_ARENA=1'
  fi
  # Flat values (lib_flat.zig) round-trip, and survive collections.
  build/snabb test/runtime/flat.clj
  FBB_GC_BUDGET_KB=256 build/snabb test/runtime/flat.clj
  # snabb.facts reads hold their results across collections (f117), from a
  # scratch factd; a FAIL line names the seed to replay.
  if command -v factd >/dev/null; then
    build/snabb test/runtime/facts_gc.clj build/snabb factd
  else
    echo 'skip facts_gc: no factd on PATH'
  fi
  # Property tests for VM/JIT parity, minor-GC write barriers, HostIC, flat and parallel.
  build/snabb test/runtime/vm_jit_gc_props.clj build/snabb
  FBB_GC_VERIFY=1 FBB_GC_BUDGET_KB=64 build/snabb test/runtime/vm_jit_gc_props.clj build/snabb
  # The collector at every allocation (FBB_GC_STRESS, ~11k collections in
  # a second), then with each minor collection checked against a full trace.
  FBB_GC_STRESS=1 build/snabb test/runtime/gc_stress.clj
  FBB_GC_VERIFY=1 FBB_GC_STRESS=1 build/snabb test/runtime/gc_stress.clj
  # -Dgc-stress binary: GC-root property test across facts, flat, zip, and core collections.
  if [ "${FAST:-}" != 1 ]; then
    zig build -Dgc-stress -p build --release
    # The facts areas wait on factd's ready line (guix's desktop/build/factd);
    # an installed factd from before that line would fail them, so it is skipped.
    factd_bin=$(command -v factd || echo -)
    if [ "$factd_bin" != - ] && ! "$factd_bin" --help 2>/dev/null | grep -q 'factd: ready'; then
      echo "skip gc_roots_props facts areas: $factd_bin predates its ready line (make home in ~/guix)"
      factd_bin=-
    fi
    build/snabb test/runtime/gc_roots_props.clj build/snabb-gc-stress "$factd_bin"
  fi
  # At a real terminal, a Rex pane (guix's desktop/build/rexdrive): read-line
  # reads what is typed, Ctrl+C ends a script with 130, a shell child gets
  # the terminal. Exit 2 means no rexdrive was found: skipped.
  status=0; snabb test/rex_cli.clj build/snabb || status=$?
  if [ $status = 2 ]; then echo 'skip rex_cli: no rexdrive (REXDRIVE)'; elif [ $status != 0 ]; then exit $status; fi
else
  echo 'diff snabb: not built (stage 1)'
fi
# The harness must catch a runtime that is wrong on purpose (bench/mutant.clj).
if snabb diff mutant > /tmp/snabb-mutant.txt; then
  echo 'diff mutant: the harness passed a broken runtime'; exit 1
fi
grep -E '^diff mutant' /tmp/snabb-mutant.txt | sed 's/^/caught: /'

echo 'check.sh: all gates hold'
