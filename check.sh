#!/usr/bin/env bash
# fastbb's checks. Each step is a gate of the roadmap (docs/index.html):
#   1. the Quint models (typecheck, tests, a seeded run, TLC with state counts)
#   2. the core model computes bb's answer for every generated program
#   3. the differential harness: bb against its golden outcomes, then every
#      built runtime against them, held to corpus/gates.edn
#   4. the benchmark budgets of bench/budgets.edn
# FAST=1 skips TLC and the benchmarks.
set -euo pipefail
cd "$(dirname "$0")"

# This machine's additions (src/fastbb/local.clj): local corpus layers,
# workloads, and an env.sh that may set FASTBB_ORACLE.
FASTBB_LOCAL=${FASTBB_LOCAL:-${XDG_CONFIG_HOME:-$HOME/.config}/fastbb}
if [ -f "$FASTBB_LOCAL/env.sh" ]; then . "$FASTBB_LOCAL/env.sh"; fi
export FASTBB_LOCAL

# The oracle is Babashka: bb's answers are the golden ones. Where bb on PATH
# is fastbb itself, FASTBB_ORACLE must name a real Babashka.
if [ -z "${FASTBB_ORACLE:-}" ] && bb -e "(System/exit (if (find-ns 'fastbb.impl) 0 1))"; then
  echo 'bb on PATH is fastbb: set FASTBB_ORACLE to a real Babashka'; exit 1
fi
export FASTBB_ORACLE
echo "== oracle: ${FASTBB_ORACLE:-bb}"

mkdir -p bench/bin
if [ ! bench/bin/peakrss -nt bench/peakrss.c ]; then
  gcc -O2 -Wall -Wextra -Werror -o bench/bin/peakrss bench/peakrss.c
fi

echo '== quint models'
if [ "${FAST:-}" = 1 ]; then bb verify --quick; else bb verify; fi

echo '== model agrees with bb'
if command -v quint >/dev/null; then
  quint test --main generated --max-samples 1 model/quint/generated.qnt | grep -E 'passing|failed'
else
  echo 'skip: quint is not on PATH'
fi

echo '== differential harness'
bb diff bb
if [ -x build/fbb ]; then
  # Namespace images (runtime/ns_image.zig) in a directory of this run's
  # own, built as each case first loads: the run under pressure below
  # then maps them, so the two runs also compare loading with mapping.
  FBB_NS_IMAGE_DIR=$(mktemp -d /tmp/fastbb-ns-images.XXXXXX)
  export FBB_NS_IMAGE_DIR FBB_NS_IMAGE_SYNC=1
  trap 'rm -rf "$FBB_NS_IMAGE_DIR"' EXIT
  bb diff fastbb | tee /tmp/fastbb-diff.txt
  echo "ns images: $(find "$FBB_NS_IMAGE_DIR" -name 'ns-*.img' | wc -l) built"
  # Under address-space caps (runtime/memcap.zig): 2 GB and
  # 512 MB give fastbb's results but for corpus/capped.edn's cases; fbb
  # starts, runs daemon-like work and fails cleanly under 2 GB, 512 MB, 128 MB.
  for rt in fastbb-2g fastbb-512m; do
    bb diff "$rt" > "/tmp/fastbb-diff-$rt.txt"
    bb capped "$rt"
  done
  test/runtime/memcap.sh
  # What a long-running fbb gives back: dead regexes, children's pipes.
  FBB_GC_BUDGET_KB=4096 build/fbb test/runtime/leaks.clj
  # A dead server's keep-alive connection is not handed out again.
  build/fbb test/runtime/http_pool.clj build/fbb
  # gzip and deflate responses of every shape, as Java inflates them (T316).
  build/fbb test/runtime/http_gzip.clj
  # fs/create-dirs from several processes at once.
  build/fbb test/runtime/mkdirs_race.clj build/fbb
  # The collector under pressure: a 256 KB budget collects thousands of
  # times a run, so a root it misses shows as a case that fails only here.
  if [ "${FAST:-}" != 1 ]; then
    FBB_GC_BUDGET_KB=256 bb diff fastbb > /tmp/fastbb-diff-gc.txt
    if ! diff <(grep -E '^(diff|failing)' /tmp/fastbb-diff.txt) <(grep -E '^(diff|failing)' /tmp/fastbb-diff-gc.txt); then
      echo 'diff fastbb: results differ when the collector runs often'; exit 1
    fi
    echo 'gc stress: same results with FBB_GC_BUDGET_KB=256, namespace images mapped'
    # Arena mode (FBB_ARENA=1, heap.zig): nothing collected, the same results.
    FBB_ARENA=1 bb diff fastbb > /tmp/fastbb-diff-arena.txt
    if ! diff <(grep -E '^(diff|failing)' /tmp/fastbb-diff.txt) <(grep -E '^(diff|failing)' /tmp/fastbb-diff-arena.txt); then
      echo 'diff fastbb: results differ in arena mode'; exit 1
    fi
    echo 'arena: same results with FBB_ARENA=1'
  fi
  # Flat values (lib_flat.zig) round-trip, and survive collections.
  build/fbb test/runtime/flat.clj
  FBB_GC_BUDGET_KB=256 build/fbb test/runtime/flat.clj
  # Property tests for VM/JIT parity, minor-GC write barriers, HostIC, flat and parallel.
  build/fbb test/runtime/vm_jit_gc_props.clj build/fbb
  FBB_GC_VERIFY=1 FBB_GC_BUDGET_KB=64 build/fbb test/runtime/vm_jit_gc_props.clj build/fbb
else
  echo 'diff fastbb: not built (stage 1)'
fi
# The harness must catch a runtime that is wrong on purpose (bench/mutant.clj).
if bb diff mutant > /tmp/fastbb-mutant.txt; then
  echo 'diff mutant: the harness passed a broken runtime'; exit 1
fi
grep -E '^diff mutant' /tmp/fastbb-mutant.txt | sed 's/^/caught: /'

if [ "${FAST:-}" != 1 ]; then
  echo '== benchmark budgets'
  bb bench check
fi
echo 'check.sh: all gates hold'
