# Zero-copy and collector measurements

Run pinned to a performance core, from the repo root:

    taskset -c 6 build/snabb bench/zero-copy/flat-read.clj          # parse against snabb.flat/read
    taskset -c 6,7 build/snabb bench/zero-copy/handoff.clj build/snabb # child to parent: text pipe against /dev/shm
    FBB_STATS=1 taskset -c 6 build/snabb bench/zero-copy/daemon.clj 400000   # add FBB_GC_BUDGET_KB=32768 or FBB_ARENA=1
    taskset -c 6 build/snabb bench/zero-copy/map-literal-slow.clj   # the 4.4x edn/read-string slowdown in a map literal

flat-read.clj and handoff.clj expect /tmp/snabb-zc-golden.edn (a copy of corpus/golden.edn)
and /tmp/snabb-zc-router.jsonl (any JSON Lines file of a few MB, such as a chat log); handoff.clj
also reads /tmp/snabb-zc-router.flat, which flat-read.clj writes.
