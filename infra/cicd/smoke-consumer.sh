#!/bin/sh
set -eu
fail() { printf '%s\n' "$*" >&2; exit 1; }

[ "$#" -eq 1 ] || [ "$#" -eq 3 ] || fail "Usage: $0 NEO_BINARY [FRAMEWORK_REPOSITORY FRAMEWORK_COMMIT]"
case "$1" in
    /*) neo=$1 ;;
    *) neo="$(pwd -P)/$1" ;;
esac
[ -x "$neo" ] || fail "NeoHaskell CLI is not executable at $neo"
command -v lsof >/dev/null || fail "lsof is required to identify the health server"
port=${PORT:-8080}
unset NEO_NEOHASKELL_SOURCE NEO_SKIP_NETWORK PORT
work=$(mktemp -d "${TMPDIR:-/tmp}/neo-consumer.XXXXXXXX")

group_alive() { ps -ax -o pgid= -o stat= | awk -v g="$pid" '$1 == g && $2 !~ /^Z/ { live = 1 } END { exit !live }'; }
require_free_port() {
    if curl --noproxy '*' -s --max-time 1 -o /dev/null "http://127.0.0.1:$1/"; then fail "Port $1 already serves HTTP"; fi
}
cleanup() {
    status=$1
    trap - EXIT
    trap '' INT TERM
    set +u
    pid=$!
    if [ -n "$pid" ]; then
        if ! kill -s TERM -- "-$pid" 2>/dev/null && [ "$(ps -o ppid= -p "$pid" | awk '{print $1}')" = "$$" ]; then
            kill -s TERM "$pid" 2>/dev/null || :
        fi
        for delay in 1 1; do
            group_alive || break
            sleep "$delay"
            kill -s KILL -- "-$pid" 2>/dev/null || :
        done
        wait "$pid" 2>/dev/null || :
        if group_alive; then fail "neo run left live processes in group $pid"; fi
    fi
    rm -rf "$work"
    exit "$status"
}
trap 'cleanup "$?"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
if [ "$#" -eq 3 ]; then
    git clone --quiet --shared --no-checkout -- "$2" "$work/framework"
    [ "$(git -C "$work/framework" rev-parse --verify --end-of-options "$3^{commit}")" = "$3" ] ||
        fail "Expected a full framework commit ID, got $3"
    git -C "$work/framework" checkout --quiet --detach "$3"
    export NEO_NEOHASKELL_SOURCE="$work/framework" NEO_SKIP_NETWORK=1
    printf 'Testing framework commit %s\n' "$3"
fi
cd "$work"
"$neo" --ci new smoke-consumer
cd smoke-consumer
"$neo" --ci build --skip-lock-check
if [ "$#" -eq 3 ]; then
    if ! grep -Fq "?rev=$3\"" flake.nix || ! grep -Fq "neohaskellCommit = \"$3\"" flake.nix ||
       ! grep -Fqx "  tag: $3" cabal.project; then fail "Generated project did not select framework commit $3"; fi
fi
require_free_port 8080
"$neo" --ci test
require_free_port "$port"
url="http://127.0.0.1:$port/health"
PORT="$port" perl -MPOSIX=setsid -e 'defined setsid() or die "setsid: $!"; exec @ARGV or die "exec: $!"' \
    "$neo" --ci run >"$work/run.log" 2>&1 &
run_pid=$!
deadline=$(($(date +%s) + 240))
while [ "$(date +%s)" -lt "$deadline" ] && kill -0 "$run_pid" 2>/dev/null; do
    response=$(curl --noproxy '*' -s --max-time 2 -w '%{http_code}' "$url") || response=
    case "$response" in *'"status":"ok"'*200)
        if lsof -nP -a -g "$run_pid" -iTCP:"$port" -sTCP:LISTEN -t >/dev/null; then
            printf 'GET /health returned 200 and status ok\n'
            cleanup 0
        fi ;;
    esac
    sleep 1
done
tail -n 40 "$work/run.log" >&2
fail "neo run did not return HTTP 200 with status ok at $url"
