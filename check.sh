#!/usr/bin/env bash
# snabb's checks. Each step is a gate of the roadmap (docs/index.html):
#   1. the Quint models (typecheck, tests, a seeded run, TLC with state counts)
#   2. the core model computes bb's answer for every generated program
#   3. the differential harness: bb against its golden outcomes, then every
#      built runtime against them, held to corpus/gates.edn
#   4. snabb-sim (zig build -Dsim=true): a simulated run depends on its seed
#      alone (test/runtime/sim.clj)
#   5. the microbenchmarks (bench/main.zig): no case allocates past its
#      max (zig build check-allocations: counts, not times)
# FAST=1 skips TLC and the collector stress runs.
# --fast (Tier 1): implies FAST=1, Debug build + zig build test + core model +
#   cached differential harness (skips TLC, ReleaseSafe, check-allocations,
#   Tern guix_link, and GC stress).
# --fresh / FRESH=1: bypass tool, cdeps, and oracle caches.
# Timings are not gated here: a machine loaded by other work fails them
# (T436). ./check.sh --perf runs them alone, by hand, on a quiet machine:
#   snabb bench check   the benchmark budgets of bench/budgets.edn
#   zig build perf      no microbenchmark regresses against
#                       bench/baseline.json, and a frame loop with 20k maps
#                       live keeps the collector's pause budget
set -euo pipefail
cd "$(dirname "$0")"

export ZIG_GLOBAL_CACHE_DIR="${ZIG_GLOBAL_CACHE_DIR:-${XDG_CACHE_HOME:-$HOME/.cache}/zig}"
export VARV_CACHE="${VARV_CACHE:-${XDG_CACHE_HOME:-$HOME/.cache}/varv}"

FAST_MODE=0
PERF_MODE=0
FRESH="${FRESH:-0}"
for arg in "$@"; do
  case "$arg" in
    --fast) FAST_MODE=1; export FAST=1 SNABB_FAST=1 ;;
    --perf) PERF_MODE=1 ;;
    --fresh) FRESH=1 ;;
    *) echo 'usage: ./check.sh [--fast] [--perf] [--fresh]'; exit 2 ;;
  esac
done
export FRESH

# Link deps/virke from sibling checkouts (also from .jj-workspaces/*).
if [ ! -e deps/virke ]; then
  for d in ../virke ../../../virke "$HOME/projects/virke"; do
    if [ -d "$d" ]; then mkdir -p deps && ln -sfn "$(cd "$d" && pwd)" deps/virke; break; fi
  done
fi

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

resolve_zig() {
  if [ -n "${ZIG:-}" ]; then
    ZIG_BIN="$ZIG"
    return
  fi
  local zig_scm="${1:-}"
  if [ -n "$zig_scm" ] && [ -e "$zig_scm" ] && command -v guix >/dev/null; then
    local scm_real hash cache_file cached
    scm_real=$(realpath "$zig_scm")
    hash=$(sha256sum "$scm_real" | cut -d' ' -f1)
    cache_file="$VARV_CACHE/tools/zig-$hash"
    if [ "$FRESH" != 1 ] && [ -f "$cache_file" ]; then
      cached=$(cat "$cache_file")
      if [ -x "$cached" ]; then
        ZIG_BIN="$cached"
        return
      fi
    fi
    cached=$(guix shell -e "(load \"$scm_real\")" -- sh -c 'command -v zig')
    if [ -x "$cached" ]; then
      mkdir -p "$(dirname "$cache_file")"
      local tmp="$cache_file.tmp.$$"
      printf '%s\n' "$cached" > "$tmp" && mv -f "$tmp" "$cache_file"
      ZIG_BIN="$cached"
      return
    fi
  fi
  ZIG_BIN=$(command -v zig)
}
resolve_zig "$PWD/zig.scm"
zig() { "$ZIG_BIN" "$@"; }

# Prebuilt C-deps (libsnabbc.a for sqlite3.c), cached by (arch, mode, sqlite3.c, zig, flags).
ensure_cdeps() {
  local mode="$1" # debug | release
  local sqlite_dir="${SNABB_SQLITE:-$HOME/.cache/snabb/src/sqlite-autoconf-3530400}"
  if [ ! -f "$sqlite_dir/sqlite3.c" ] || ! grep -q 'b\.option.*"cdeps"' build.zig; then
    return 0
  fi
  local zig_real key cache_dir lib tmp_dir
  zig_real=$(realpath "$ZIG_BIN")
  key=$({
    printf 'v1\n%s\nmusl\n%s\n%s\n' "$(uname -m)" "$mode" "$zig_real"
    sha256sum < "$sqlite_dir/sqlite3.c"
    sed -n '/^fn addSqlite/,/^}/p' build.zig
  } | sha256sum | cut -d' ' -f1)
  cache_dir="$VARV_CACHE/cdeps/snabb-$key"
  lib="$cache_dir/lib/libsnabbc.a"
  if [ "$FRESH" = 1 ] || [ ! -f "$lib" ]; then
    mkdir -p "$VARV_CACHE/cdeps"
    tmp_dir=$(mktemp -d "$VARV_CACHE/cdeps/.snabb-$key.tmp.XXXXXX")
    if [ "$mode" = release ]; then
      zig build cdeps -p "$tmp_dir" --release -Dsqlite="$sqlite_dir" >&2
    else
      zig build cdeps -p "$tmp_dir" -Dsqlite="$sqlite_dir" >&2
    fi
    if [ "$FRESH" = 1 ] && [ -e "$cache_dir" ]; then
      local old_dir="$VARV_CACHE/cdeps/.snabb-$key.old.$$.$RANDOM"
      mv "$cache_dir" "$old_dir" 2>/dev/null || true
      rm -rf "$old_dir" 2>/dev/null || true
    fi
    mv -T "$tmp_dir" "$cache_dir" 2>/dev/null || rm -rf "$tmp_dir"
  fi
  if [ -f "$lib" ]; then
    printf '%s' "$lib"
  fi
}

CDEPS_DBG=$(ensure_cdeps debug)
CDEPS_DBG_ARG=()
if [ -n "$CDEPS_DBG" ]; then CDEPS_DBG_ARG=("-Dcdeps=$CDEPS_DBG"); fi

if [ "$PERF_MODE" = 1 ]; then
  CDEPS_REL=$(ensure_cdeps release)
  CDEPS_REL_ARG=()
  if [ -n "$CDEPS_REL" ]; then CDEPS_REL_ARG=("-Dcdeps=$CDEPS_REL"); fi
  echo '== benchmark budgets'
  snabb bench check
  # Instructions and allocations per op against the baseline, on a P-core
  # (~2 s), and gc/frame-pause's budget: CPU p90 under 1 ms, none over 4 ms.
  # A deliberate change: zig build bench -- --save-baseline.
  echo '== zig build perf (microbenchmarks vs bench/baseline.json)'
  zig build perf "${CDEPS_REL_ARG[@]}"
  echo 'check.sh --perf: all perf gates hold'
  exit
fi

echo '== zig build test (runtime invariants; virke-guard: no reach into another project)'
zig build test "${CDEPS_DBG_ARG[@]}"

# No other gate compiles or runs the -Dsim=true code. Debug, so its asserts
# are on.
echo '== build/snabb-sim (-Dsim=true): seeded clock and randomness, no real syscalls'
zig build -Dsim=true -p build "${CDEPS_DBG_ARG[@]}"
timeout -k 5 120 build/snabb-sim test/runtime/sim.clj

# Zig's bundled musl defines these names; a second strong one in the binary
# breaks the link (T400: runtime/memchr.zig and Tern's src/memchr.zig).
echo '== no libc names exported (test/libc_exports.bb; it flags test/libc_exports/bad)'
libc_s=$(zig env | sed -n 's/^ *\.lib_dir = "\(.*\)",$/\1/p')/libc/musl/libc.S
snabb test/libc_exports.bb "$libc_s" runtime bench
snabb test/libc_exports.bb "$libc_s" test/libc_exports/good
if snabb test/libc_exports.bb "$libc_s" test/libc_exports/bad >/dev/null; then
  echo 'libc_exports: passed test/libc_exports/bad'; exit 1
fi

if [ "$FAST_MODE" = 1 ]; then
  echo '== model agrees with bb'
  if command -v quint >/dev/null; then
    quint_real=$(realpath "$(command -v quint)")
    model_key=$({ printf 'v1-qnt\n%s\n' "$quint_real"; for f in model/quint/*.qnt; do [ -f "$f" ] && printf '%s ' "$f" && sha256sum < "$f"; done; } | sha256sum | cut -d' ' -f1)
    model_cache="$VARV_CACHE/cas/snabb-model-$model_key.ok"
    if [ "$FRESH" != 1 ] && [ -f "$model_cache" ]; then
      cat "$model_cache"
      echo "(core model cached: snabb-model-${model_key:0:12})"
    else
      model_out=$(quint test --main generated --max-samples 1 model/quint/generated.qnt | grep -E 'passing|failed')
      printf '%s\n' "$model_out"
      mkdir -p "$VARV_CACHE/cas"
      printf '%s\n' "$model_out" > "$model_cache.tmp.$$" && mv -f "$model_cache.tmp.$$" "$model_cache"
    fi
  else
    echo 'skip: quint is not on PATH'
  fi

  echo '== build/snabb (Debug, --fast), from this checkout'
  zig build -p build "${CDEPS_DBG_ARG[@]}"
  zig build facts-daemon -p build

  test/hermetic/run.sh test/runtimes.sh
  echo 'check.sh --fast: all fast gates hold'
  exit 0
fi

CDEPS_REL=$(ensure_cdeps release)
CDEPS_REL_ARG=()
if [ -n "$CDEPS_REL" ]; then CDEPS_REL_ARG=("-Dcdeps=$CDEPS_REL"); fi

# Tern embeds snabb: its Guix build (Tern's test/guix_link.sh) against this
# checkout, so a snabb change that breaks Tern's link fails here (T372, T400).
TERN_DIR=${TERN_DIR:-../tern}
echo "== Tern links against this snabb (TERN_DIR=$TERN_DIR)"
if [ -x "$TERN_DIR/test/guix_link.sh" ]; then "$TERN_DIR/test/guix_link.sh" "$PWD"
else echo "SKIPPED: no Tern checkout with test/guix_link.sh at $TERN_DIR"; fi

echo '== zig build check-allocations (hot paths allocate nothing)'
zig build check-allocations "${CDEPS_REL_ARG[@]}"

echo '== quint models'
if [ "${FAST:-}" = 1 ]; then snabb verify --quick; else snabb verify; fi

echo '== model agrees with bb'
if command -v quint >/dev/null; then
  quint test --main generated --max-samples 1 model/quint/generated.qnt | grep -E 'passing|failed'
else
  echo 'skip: quint is not on PATH'
fi

echo '== build/snabb, from this checkout'
zig build -p build --release "${CDEPS_REL_ARG[@]}"
zig build facts-daemon -p build
if [ "${FAST:-}" != 1 ]; then zig build -Dgc-stress -p build --release "${CDEPS_REL_ARG[@]}"; fi

test/hermetic/run.sh test/runtimes.sh

echo 'check.sh: all gates hold'
