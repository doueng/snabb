#!/usr/bin/env bash
# The part of check.sh that runs programs: the corpus on every runtime, then
# build/snabb's own tests. check.sh runs it inside test/hermetic/run.sh, so
# /tmp is this run's own and nothing else can take a port or change a file.
#   test/hermetic/run.sh test/runtimes.sh     (FAST=1 as in check.sh)
set -euo pipefail
cd "$(dirname "$0")/.."
if [ -z "${SNABB_HERMETIC:-}" ]; then echo 'run it as: test/hermetic/run.sh test/runtimes.sh'; exit 2; fi

echo '== differential harness'
# Cache golden oracle outcomes per (corpus files + local corpus + oracle binary realpath).
# Bypassed when FRESH=1.
VARV_CACHE="${VARV_CACHE:-${XDG_CACHE_HOME:-$HOME/.cache}/varv}"
oracle_real=$(snabb -e '(require (quote [snabb.bench :as b])) (print (b/verify-oracle! (b/oracle-bin)))')
oracle_real=$(realpath "$oracle_real" 2>/dev/null || echo "$oracle_real")
oracle_key=$({
  printf 'v2\n%s\n' "$oracle_real"
  for f in corpus/core.edn corpus/mined.edn corpus/generated.edn corpus/model.edn corpus/effects.edn \
           corpus/golden.edn corpus/divergences.edn corpus/gates.edn \
           src/snabb/compat.clj src/snabb/diff.clj src/snabb/local.clj src/snabb/bench.clj bench/runtimes.edn \
           test/hermetic/run.sh test/hermetic/internet.mjs test/hermetic/certs/*; do
    if [ -f "$f" ]; then printf '%s ' "$f"; sha256sum < "$f"; fi
  done
  local_root="${SNABB_LOCAL:-${XDG_CONFIG_HOME:-$HOME/.config}/snabb}"
  if [ -f "$local_root/config.edn" ]; then
    printf '%s ' "$local_root/config.edn"; sha256sum < "$local_root/config.edn"
  fi
  local_dir="$local_root/corpus"
  if [ -d "$local_dir" ]; then
    local_files=()
    for lf in "$local_dir"/*.edn; do
      [ -f "$lf" ] || continue
      [ "$(basename "$lf")" = "golden.edn" ] && continue
      local_files+=("$lf")
      printf '%s ' "$lf"; sha256sum < "$lf"
    done
    if [ "${#local_files[@]}" -gt 0 ]; then
      # Hash referenced local :cp roots so edits to live checkouts invalidate the oracle cache.
      grep -hoE ':cp[[:space:]]+"[^"]+"' "${local_files[@]}" 2>/dev/null |
        sed -n 's/^:cp[[:space:]]*"\([^"]*\)"$/\1/p' | tr ':' '\n' | LC_ALL=C sort -u |
        while IFS= read -r cpdir; do
          [ -d "$cpdir" ] || continue
          find "$cpdir" -type f \( -name '*.clj' -o -name '*.cljc' -o -name '*.edn' \) 2>/dev/null |
            LC_ALL=C sort | while IFS= read -r sf; do
              printf '%s ' "$sf"; sha256sum < "$sf"
            done
        done
    fi
  fi
} | sha256sum | cut -d' ' -f1)

oracle_cache="$VARV_CACHE/cas/snabb-oracle-$oracle_key"
if [ "${FRESH:-0}" != 1 ] && [ -f "$oracle_cache/ok" ]; then
  cat "$oracle_cache/summary.txt"
  echo "(oracle cached: snabb-oracle-${oracle_key:0:12})"
  if [ -f "$oracle_cache/local-golden.edn" ]; then
    mkdir -p /tmp/snabb-local
    cp -f "$oracle_cache/local-golden.edn" /tmp/snabb-local/golden.edn
  fi
  if [ -f "$oracle_cache/diff-bb.edn" ]; then
    mkdir -p results
    cp -f "$oracle_cache/diff-bb.edn" results/diff-bb.edn
  fi
else
  tmp_oracle=$(mktemp -d)
  snabb diff bb | tee "$tmp_oracle/summary.txt"
  if [ -f /tmp/snabb-local/golden.edn ]; then cp -f /tmp/snabb-local/golden.edn "$tmp_oracle/local-golden.edn"; fi
  if [ -f results/diff-bb.edn ]; then cp -f results/diff-bb.edn "$tmp_oracle/diff-bb.edn"; fi
  touch "$tmp_oracle/ok"
  mkdir -p "$VARV_CACHE/cas"
  tmp_stage=$(mktemp -d "$VARV_CACHE/cas/.snabb-oracle-$oracle_key.tmp.XXXXXX")
  cp -a "$tmp_oracle/." "$tmp_stage/"
  rm -rf "$tmp_oracle"
  if [ "${FRESH:-0}" = 1 ] && [ -e "$oracle_cache" ]; then
    old_stage="$VARV_CACHE/cas/.snabb-oracle-$oracle_key.old.$$.$RANDOM"
    mv "$oracle_cache" "$old_stage" 2>/dev/null || true
    rm -rf "$old_stage" 2>/dev/null || true
  fi
  mv -T "$tmp_stage" "$oracle_cache" 2>/dev/null || rm -rf "$tmp_stage"
fi

# Namespace images (runtime/ns_image.zig), built as each case first
# loads: the run under pressure below then maps them, so the two runs also
# compare loading with mapping.
mkdir -p /tmp/ns-images
export FBB_NS_IMAGE_DIR=/tmp/ns-images FBB_NS_IMAGE_SYNC=1
snabb diff snabb | tee /tmp/diff.txt
echo "ns images: $(find "$FBB_NS_IMAGE_DIR" -name 'ns-*.img' | wc -l) built"

if [ "${SNABB_FAST:-0}" = 1 ]; then
  exit 0
fi
# Under address-space caps (runtime/memcap.zig): 2 GB and
# 512 MB give snabb's results but for corpus/capped.edn's cases; snabb
# starts, runs daemon-like work and fails cleanly under 2 GB, 512 MB, 128 MB.
for rt in snabb-2g snabb-512m; do
  snabb diff "$rt" > "/tmp/diff-$rt.txt"
  snabb capped "$rt"
done
test/runtime/memcap.sh
# What a long-running snabb gives back: dead regexes, children's pipes.
FBB_GC_BUDGET_KB=4096 build/snabb test/runtime/leaks.clj
# io_uring scheduler and proactive I/O edge cases (and poll fallback parity).
build/snabb test/runtime/uring.clj
FBB_NO_URING=1 build/snabb test/runtime/uring.clj
# snabb.pty: programs on a pseudo-terminal of their own.
build/snabb test/runtime/pty.clj >/dev/null
FBB_NO_URING=1 build/snabb test/runtime/pty.clj >/dev/null
# snabb tasks lists bb.edn's tasks in the file's order, as bb does.
build/snabb test/runtime/tasks_order.clj build/snabb
# A dead server's keep-alive connection is not handed out again.
build/snabb test/runtime/http_pool.clj build/snabb
# gzip and deflate responses of every shape, as Java inflates them.
build/snabb test/runtime/http_gzip.clj
# fs/create-dirs from several processes at once.
build/snabb test/runtime/mkdirs_race.clj build/snabb
# The collector under pressure: a 256 KB budget collects thousands of
# times a run, so a root it misses shows as a case that fails only here.
if [ "${FAST:-}" != 1 ]; then
  FBB_GC_BUDGET_KB=256 snabb diff snabb > /tmp/diff-gc.txt
  if ! diff <(grep -E '^(diff|failing)' /tmp/diff.txt) <(grep -E '^(diff|failing)' /tmp/diff-gc.txt); then
    echo 'diff snabb: results differ when the collector runs often'; exit 1
  fi
  echo 'gc stress: same results with FBB_GC_BUDGET_KB=256, namespace images mapped'
  # Arena mode (FBB_ARENA=1, heap.zig): nothing collected, the same results.
  FBB_ARENA=1 snabb diff snabb > /tmp/diff-arena.txt
  if ! diff <(grep -E '^(diff|failing)' /tmp/diff.txt) <(grep -E '^(diff|failing)' /tmp/diff-arena.txt); then
    echo 'diff snabb: results differ in arena mode'; exit 1
  fi
  echo 'arena: same results with FBB_ARENA=1'
fi
# Flat values (lib_flat.zig) round-trip, and survive collections.
build/snabb test/runtime/flat.clj
FBB_GC_BUDGET_KB=256 build/snabb test/runtime/flat.clj
# snabb.facts reads hold their results across collections (f117), from a
# scratch store daemon; a FAIL line names the seed to replay.
build/snabb test/runtime/facts_gc.clj build/snabb "$PWD/build/facts-daemon"
# Property tests for VM/JIT parity, minor-GC write barriers, HostIC, flat and parallel.
build/snabb test/runtime/vm_jit_gc_props.clj build/snabb
FBB_GC_VERIFY=1 FBB_GC_BUDGET_KB=64 build/snabb test/runtime/vm_jit_gc_props.clj build/snabb
# The collector at every allocation (FBB_GC_STRESS, ~11k collections in
# a second), then with each minor collection checked against a full trace.
FBB_GC_STRESS=1 build/snabb test/runtime/gc_stress.clj
FBB_GC_VERIFY=1 FBB_GC_STRESS=1 build/snabb test/runtime/gc_stress.clj
# -Dgc-stress binary: GC-root property test across facts, flat, zip, and core collections.
if [ "${FAST:-}" != 1 ]; then
  build/snabb test/runtime/gc_roots_props.clj build/snabb-gc-stress "$PWD/build/facts-daemon"
fi
# At a real terminal, a Rex pane (guix's desktop/build/rexdrive): read-line
# reads what is typed, Ctrl+C ends a script with 130, a shell child gets
# the terminal. Exit 2 means no rexdrive was found: skipped.
status=0; snabb test/rex_cli.clj build/snabb || status=$?
if [ $status = 2 ]; then echo 'skip rex_cli: no rexdrive (REXDRIVE)'; elif [ $status != 0 ]; then exit $status; fi
# The harness must catch a runtime that is wrong on purpose (bench/mutant.clj).
if snabb diff mutant > /tmp/mutant.txt; then
  echo 'diff mutant: the harness passed a broken runtime'; exit 1
fi
grep -E '^diff mutant' /tmp/mutant.txt | sed 's/^/caught: /'
