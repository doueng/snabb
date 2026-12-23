#!/usr/bin/env bash
# Makes the certificates internet.mjs serves, into test/hermetic/certs. Run
# by hand, only to change them (openssl 3.2 or later):
#   guix shell openssl -- test/hermetic/gen-certs.sh
# The two CA keys are thrown away, so nothing else can ever be signed by them.
set -euo pipefail
out=$(cd "$(dirname "$0")" && pwd)/certs
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir -p "$out"
rm -f "$out"/*
cd "$work"

key() { openssl genpkey -algorithm EC -pkeyopt ec_paramgen_curve:P-256 -out "$1"; }
from=20200101000000Z to=21200101000000Z

ca() { # NAME CN
  key "$1.key"
  openssl req -x509 -new -key "$1.key" -subj "/CN=$2" -not_before $from -not_after $to \
    -addext basicConstraints=critical,CA:TRUE -addext keyUsage=critical,keyCertSign -out "$1.pem"
}
leaf() { # NAME CA NOT_AFTER HOST...
  local name=$1 ca=$2 after=$3; shift 3
  key "$out/$name.key"
  printf 'basicConstraints=CA:FALSE\nsubjectAltName=%s\n' "$(printf ',DNS:%s' "$@" | cut -c2-)" > "$name.ext"
  openssl req -new -key "$out/$name.key" -subj "/CN=$1" -out "$name.csr"
  openssl x509 -req -in "$name.csr" -CA "$ca.pem" -CAkey "$ca.key" -not_before $from -not_after "$after" \
    -extfile "$name.ext" -out "$out/$name.pem"
}

ca trusted 'snabb test CA'
ca untrusted 'snabb test CA nobody trusts'
leaf site trusted $to clojure.org www.clojure.org www.postman-echo.com raw.githubusercontent.com
leaf expired trusted 20210101000000Z expired.badssl.com
leaf untrusted-root untrusted $to untrusted-root.badssl.com
key "$out/self-signed.key"
openssl req -x509 -new -key "$out/self-signed.key" -subj /CN=self-signed.badssl.com -not_before $from -not_after $to \
  -addext subjectAltName=DNS:self-signed.badssl.com -out "$out/self-signed.pem"

cp trusted.pem "$out/ca.pem"
openssl pkcs12 -export -nokeys -in trusted.pem -jdktrust anyExtendedKeyUsage -passout pass:changeit -out "$out/ca.p12"
