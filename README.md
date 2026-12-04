# fastbb

Run Babashka scripts in a millisecond and a few megabytes: a drop-in `bb`
for the scripts it supports, written in Zig.

    $ hyperfine -N 'bb hello.clj' 'fbb hello.clj'
    bb hello.clj    10.1 ms   59.5 MiB
    fbb hello.clj    0.6 ms    3.0 MiB

It runs on **Linux on 64-bit ARM (aarch64) only** for now, and covers most,
not all, of what bb does. The site says what works, what does not, and how
it is built: https://doueng.github.io/fastbb/

## Install

You need Zig 0.17.1 (it also compiles the C parts), `tar`, and `curl` or `wget`.
On Guix, `guix shell -e '(load "zig.scm")'` gives you that Zig.

    git clone https://github.com/doueng/fastbb && cd fastbb
    ./deps.sh                        # PCRE2, SQLite and zlib sources, checksummed
    zig build -p build --release     # makes build/fbb, one static file
    cp build/fbb ~/.local/bin/

Guix users can run `guix build -f guix.scm` instead.

## Use

    $ fbb -e '(+ 1 2)'
    3
    $ cat longest.clj
    (require '[babashka.fs :as fs] '[cheshire.core :as json])
    (->> (fs/glob "runtime" "*.zig")
         (map (fn [f] {:file (fs/file-name f) :lines (count (fs/read-all-lines f))}))
         (sort-by :lines >) (take 3) json/generate-string println)
    $ fbb longest.clj
    [{"file":"builtins.zig","lines":2047},{"file":"lib_ref.zig","lines":1606},{"file":"lib_str.zig","lines":1191}]

`fbb` takes bb's flags: `-e`, `-cp`, `-m`, `--config`, `-f`, and bb.edn
tasks (`fbb tasks`, `fbb run TASK`).

## Develop

`./check.sh` runs every gate: the differential harness against real
Babashka, the Quint models, memory caps and the benchmark budgets
(`FAST=1` skips the slow ones). Machine-specific additions, such as a
corpus of your own scripts, live outside the repo; see
src/fastbb/local.clj.

## Licence

MIT, see LICENSE.
