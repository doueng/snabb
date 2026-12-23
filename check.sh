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

echo '== build/snabb, from this checkout'
zig build -p build --release
zig build facts-daemon -p build
if [ "${FAST:-}" != 1 ]; then zig build -Dgc-stress -p build --release; fi

test/hermetic/run.sh test/runtimes.sh

echo 'check.sh: all gates hold'
