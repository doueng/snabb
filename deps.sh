#!/bin/sh
# Downloads and unpacks the C sources snabb compiles in (PCRE2, SQLite and
# zlib) where build.zig looks for them, ~/.cache/snabb/src, after checking
# each tarball's SHA-256. Run it once before zig build -p build --release.
set -eu
dir="${SNABB_SRC:-$HOME/.cache/snabb/src}"
mkdir -p "$dir"
cd "$dir"

fetch() { # name url sha256
  if [ -d "$1" ]; then echo "have $1"; return; fi
  file=$(basename "$2")
  if command -v curl >/dev/null; then curl -fsSL -o "$file" "$2"; else wget -q -O "$file" "$2"; fi
  echo "$3  $file" | sha256sum -c -
  tar xf "$file"
  rm "$file"
  echo "unpacked $1"
}

fetch pcre2-10.47 \
  https://github.com/PCRE2Project/pcre2/releases/download/pcre2-10.47/pcre2-10.47.tar.bz2 \
  47fe8c99461250d42f89e6e8fdaeba9da057855d06eb7fc08d9ca03fd08d7bc7
fetch sqlite-autoconf-3530400 \
  https://sqlite.org/2026/sqlite-autoconf-3530400.tar.gz \
  0e9483900e92cd5de8fd48d16bf9200145a61f7fd5be542a5ac81d8a9516eb9c
fetch zlib-1.3.1 \
  https://zlib.net/fossils/zlib-1.3.1.tar.gz \
  9a93b2b7dfdac77ceba5a558a580e74667dd6fede4585b91eefb60f03b72df23

if [ "$dir" != "$HOME/.cache/snabb/src" ]; then
  echo "build with: zig build -p build --release -Dpcre2=$dir/pcre2-10.47 -Dsqlite=$dir/sqlite-autoconf-3530400 -Dzlib=$dir/zlib-1.3.1"
fi
