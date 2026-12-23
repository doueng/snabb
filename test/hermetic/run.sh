#!/usr/bin/env bash
# run.sh CMD [ARG...]: runs CMD with a network and a /tmp of its own, so that
# no other process, earlier run or outside server can change its result:
#   - only loopback, with every port free: a case may use a fixed port, two
#     checks may run at once, and nothing reaches the internet;
#   - the hosts the corpus names answer from internet.mjs, over TLS;
#   - /tmp starts empty and is deleted afterwards;
#   - signals start at their defaults: a check started in the background (cmd &)
#     inherits SIGINT ignored, and a program under test then never sees it.
# Needs unprivileged user namespaces, ip (iproute2), env (coreutils 8.31) and node.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)

if [ "${1:-}" != --inside ]; then
  tmp=$(mktemp -d /tmp/snabb-hermetic.XXXXXX)
  trap 'rm -rf "$tmp"' EXIT
  unshare --user --map-root-user --net --mount --propagation private -- \
    "$here/run.sh" --inside "$tmp" "$(id -u)" "$(id -g)" "$@"
  exit
fi

tmp=$2 uid=$3 gid=$4
shift 4
ip link set lo up

hosts=$tmp/hosts
{ echo '127.0.0.1 localhost'; echo '::1 localhost'
  echo '127.0.0.1 clojure.org www.clojure.org www.postman-echo.com raw.githubusercontent.com'
  echo '127.0.0.1 expired.badssl.com self-signed.badssl.com untrusted-root.badssl.com'; } > "$hosts"
mount --bind "$hosts" /etc/hosts
echo 'nameserver 127.0.0.1' > "$tmp/resolv.conf"
mount --bind "$tmp/resolv.conf" /etc/resolv.conf
# nscd answers over a unix socket, which a network namespace does not cut off.
if [ -d /var/run/nscd ]; then mount -t tmpfs none /var/run/nscd; fi

# A checkout under /tmp stays where it was.
mkdir "$tmp/tmp"
case $PWD/ in /tmp/*) mkdir -p "$tmp$PWD"; mount --bind "$PWD" "$tmp$PWD";; esac
mkfifo "$tmp/tmp/ready"
mount --rbind "$tmp/tmp" /tmp

node "$here/internet.mjs" /tmp/ready &
internet=$!
trap 'kill $internet 2>/dev/null || true' EXIT
# Opened for writing here too, or this open would wait for ever for a node
# that never started.
exec 3<> /tmp/ready
until read -r -t 1 _ <&3; do
  if ! kill -0 $internet 2>/dev/null; then
    status=0; wait $internet || status=$?
    echo "hermetic/run.sh: internet.mjs ended (exit $status) before it was ready" >&2
    exit 1
  fi
done
exec 3>&-
rm /tmp/ready

export SNABB_HERMETIC=1 TMPDIR=/tmp
export SSL_CERT_FILE=$here/certs/ca.pem SNABB_TRUST_STORE=$here/certs/ca.p12
# The caller's own uid again: a test that expects a permission error must not
# run as root.
unshare --user --map-user="$uid" --map-group="$gid" -- env --default-signal "$@"
