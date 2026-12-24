#!/usr/bin/env bash
# run.sh CMD [ARG...]: runs CMD with a network, PID namespace, and tmpfs /tmp
# of its own, so that no other process, earlier run or outside server can
# change its result, and the kernel cleans up /tmp and child servers on SIGKILL:
#   - only loopback, with every port free: a case may use a fixed port, two
#     checks may run at once, and nothing reaches the internet;
#   - the hosts the corpus names answer from internet.mjs, over TLS;
#   - /tmp is a private tmpfs, empty at start and reclaimed automatically on exit;
#   - signals start at their defaults: a check started in the background (cmd &)
#     inherits SIGINT ignored, and a program under test then never sees it.
# Needs unprivileged user namespaces, ip (iproute2), env (coreutils 8.31) and node.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)

if [ "${1:-}" != --inside ]; then
  exec unshare --user --map-root-user --net --mount --pid --fork --mount-proc --kill-child --propagation private -- \
    "$here/run.sh" --inside "$(id -u)" "$(id -g)" "$@"
fi

uid=$2 gid=$3
shift 3
# A service's PATH may lack sbin, where ip lives (varv super runs the merge check).
PATH=$PATH:/run/current-system/profile/sbin:/usr/sbin:/sbin ip link set lo up

# Private tmpfs for /tmp; preserve a checkout under /tmp if PWD lives there.
case $PWD/ in
  /tmp/*)
    mount -t tmpfs -o mode=1777 none /var/tmp
    mkdir -p "/var/tmp${PWD#/tmp}"
    mount --bind "$PWD" "/var/tmp${PWD#/tmp}"
    mount --move /var/tmp /tmp
    ;;
  *)
    mount -t tmpfs -o mode=1777 none /tmp
    ;;
esac

mkdir /tmp/.hermetic
{ echo '127.0.0.1 localhost'; echo '::1 localhost'
  echo '127.0.0.1 clojure.org www.clojure.org www.postman-echo.com raw.githubusercontent.com'
  echo '127.0.0.1 expired.badssl.com self-signed.badssl.com untrusted-root.badssl.com'; } > /tmp/.hermetic/hosts
mount --bind /tmp/.hermetic/hosts /etc/hosts
echo 'nameserver 127.0.0.1' > /tmp/.hermetic/resolv.conf
mount --bind /tmp/.hermetic/resolv.conf /etc/resolv.conf
rm -rf /tmp/.hermetic
# nscd answers over a unix socket, which a network namespace does not cut off.
if [ -d /var/run/nscd ]; then mount -t tmpfs none /var/run/nscd; fi

mkfifo /tmp/ready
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
