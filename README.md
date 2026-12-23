# snabb

Run Babashka scripts in a millisecond and a few megabytes: a drop-in `bb`
for the scripts it supports, written in Zig.

    $ hyperfine -N 'bb hello.clj' 'snabb hello.clj'
    bb hello.clj    10.1 ms   59.5 MiB
    snabb hello.clj    0.6 ms    3.0 MiB

It runs on **Linux on 64-bit ARM (aarch64) only** for now, and covers most,
not all, of what bb does. The site says what works, what does not, and how
it is built: https://doueng.github.io/snabb/

## Install

You need Zig 0.17.1 (it also compiles the C parts), `tar`, and `curl` or `wget`.
On Guix, `guix shell -e '(load "zig.scm")'` gives you that Zig.

    git clone https://github.com/doueng/snabb && cd snabb
    ./deps.sh                        # PCRE2, SQLite and zlib sources, checksummed
    zig build -p build --release     # makes build/snabb, one static file
    cp build/snabb ~/.local/bin/

Guix users can run `guix build -f guix.scm` instead.

## Use

    $ snabb -e '(+ 1 2)'
    3
    $ cat longest.clj
    (require '[babashka.fs :as fs] '[cheshire.core :as json])
    (->> (fs/glob "runtime" "*.zig")
         (map (fn [f] {:file (fs/file-name f) :lines (count (fs/read-all-lines f))}))
         (sort-by :lines >) (take 3) json/generate-string println)
    $ snabb longest.clj
    [{"file":"builtins.zig","lines":2047},{"file":"lib_ref.zig","lines":1606},{"file":"lib_str.zig","lines":1191}]

`snabb` takes bb's flags: `-e`, `-cp`, `-m`, `--config`, `-f`, and bb.edn
tasks (`snabb tasks`, `snabb run TASK`).

## Develop

`./check.sh` runs every gate: the differential harness against real
Babashka, the Quint models and memory caps (`FAST=1` skips the slow
ones). The timed gates, the benchmark budgets of bench/budgets.edn and the
microbenchmarks against bench/baseline.json, fail on a machine loaded by other
work, so they are not in it: run `./check.sh --perf` by hand on a quiet
machine. The parts that run programs do so inside `test/hermetic/run.sh`,
with a network and a /tmp of their own, so nothing else on the machine can
change a result. `snabb soak [N]` looks for flakes: new property-test seeds,
and cases that fail under load. Machine-specific additions, such as a
corpus of your own scripts, live outside the repo; see
src/snabb/local.clj.

## Licence

MIT, see LICENSE.
