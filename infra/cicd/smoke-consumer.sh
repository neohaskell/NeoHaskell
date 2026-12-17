#!/bin/sh
set -eu
fail() { printf '%s\n' "$*" >&2; exit 1; }
[ "$#" -eq 1 ] || [ "$#" -eq 3 ] || fail "Usage: $0 NEO_BINARY [FRAMEWORK_REPOSITORY FRAMEWORK_COMMIT]"
case "$1" in /*) neo=$1 ;; *) neo="$(pwd -P)/$1" ;; esac
[ -x "$neo" ] || fail "NeoHaskell CLI is not executable at $neo"
command -v lsof >/dev/null || fail "lsof is required to identify the health server"
port=${PORT:-8080}
unset NEO_NEOHASKELL_SOURCE NEO_SKIP_NETWORK PORT
work=$(mktemp -d "${TMPDIR:-/tmp}/neo-consumer.XXXXXXXX")
start_neo_session() { python3 -c 'import os, sys; os.setsid(); os.execv(sys.argv[1], sys.argv[1:])' "$neo" --ci "$@" & }
run() { start_neo_session "$@"; wait "$!"; completed=$!; }
cleanup() {
    result=$1; trap - EXIT; trap '' INT TERM
    set +u
    if [ -n "$!" ] && [ "$!" != "$completed" ]; then
        python3 -c '
import os, signal, subprocess, sys, time
from contextlib import suppress
session, owner = map(int, sys.argv[1:])
def signal_session(sig):
    alive = False
    rows = subprocess.check_output(["ps", "-axo", "pid=,ppid=,stat="], text=True).splitlines()
    for pid, parent, state in map(str.split, rows):
        with suppress(ProcessLookupError, PermissionError):
            pid = int(pid)
            if not state.startswith("Z") and (os.getsid(pid) == session or (pid, int(parent)) == (session, owner)):
                os.kill(pid, sig)
                alive = True
    return alive
for sig in (signal.SIGTERM, signal.SIGKILL):
    if signal_session(sig): time.sleep(0.25)
sys.exit(f"NeoHaskell smoke left live processes in session {session}" if signal_session(0) else 0)
' "$!" "$$" || result=1
        wait "$!" 2>/dev/null || :
    fi
    rm -rf "$work"
    exit "$result"
}
trap 'cleanup "$?"' EXIT
trap 'exit 130' INT; trap 'exit 143' TERM
if [ "$#" -eq 3 ]; then
    [ -z "${EXPECTED_TOOLCHAIN:-}" ] || fail "EXPECTED_TOOLCHAIN requires the shipped starter"
    git clone --quiet --shared --no-checkout -- "$2" "$work/framework"
    [ "$(git -C "$work/framework" rev-parse --verify --end-of-options "$3^{commit}")" = "$3" ] || fail "Expected a full framework commit ID, got $3"
    git -C "$work/framework" checkout --quiet --detach "$3"
    export NEO_NEOHASKELL_SOURCE="$work/framework" NEO_SKIP_NETWORK=1
fi
if [ -n "${NEO_CI_CONSUMER_SHA:-}" ]; then
    [ "$#" -eq 3 ] && [ "$NEO_CI_CONSUMER_SHA" = "$3" ] || fail "CI consumer requires the tested checkout"
fi
cd "$work"
run new smoke-consumer
cd smoke-consumer
if [ -n "${EXPECTED_TOOLCHAIN:-}" ]; then
    system=$(nix eval --impure --raw --expr builtins.currentSystem)
    selected=$(nix eval --option max-jobs 0 --option builders '' --raw --no-update-lock-file ".#.neoToolchains.$system.storePath")
    [ "$selected" = "$EXPECTED_TOOLCHAIN" ] || fail "Starter selected $selected, expected $EXPECTED_TOOLCHAIN"
    nix build --offline --no-link --option max-jobs 0 --option builders '' "$selected"
fi
run build
if [ "$#" -eq 3 ] && { ! grep -Fq "?rev=$3\"" flake.nix || ! grep -Fq "neohaskellCommit = \"$3\"" flake.nix ||
    ! grep -Fqx "  tag: $3" cabal.project; }; then
    fail "Generated project did not select framework commit $3"
fi
if [ -n "${NEO_CI_CONSUMER_SHA:-}" ]; then
    [ "$(grep -Fxc "  tag: $3" cabal.project)" = 2 ] || fail "Expected both Cabal pins at $3"
    python3 - "$3" <<'PYTHON'
import json, sys
from pathlib import Path

sha = sys.argv[1]
nodes = json.loads(Path("flake.lock").read_text())["nodes"]
locked = nodes[nodes["root"]["inputs"]["neohaskell"]]["locked"]
if locked["rev"] != sha:
    sys.exit(f"Unexpected locked framework revision {locked['rev']}")
plan = json.loads(Path("dist-newstyle/cache/plan.json").read_text())
print("Consumer compiler", plan["compiler-id"])
for package, directory in [("nhcore", "core"), ("nhintegrations", "integrations")]:
    units = [u for u in plan["install-plan"] if u["pkg-name"] == package]
    if not units:
        sys.exit(f"Missing {package} in consumer plan")
    for unit in units:
        repo = unit["pkg-src"]["source-repo"]
        if (repo["type"], repo["location"], repo["tag"], repo["subdir"]) != ("git", locked["url"], sha, directory):
            sys.exit(f"Unexpected {package} source {repo}")
        print(unit["id"], sha)
PYTHON
    [ -n "$(find tests -name '*.hurl' -type f -print -quit)" ] || fail "Missing starter Hurl tests"
fi
free_port() { if curl --noproxy '*' -s --max-time 1 -o /dev/null "http://127.0.0.1:$1/"; then fail "Port $1 already serves HTTP"; fi; }
free_port 8080
run test
free_port "$port"
PORT="$port" start_neo_session run >"$work/run.log" 2>&1
deadline=$(($(date +%s) + 240))
while [ "$(date +%s)" -lt "$deadline" ] && kill -0 "$!" 2>/dev/null; do
    response=$(curl --noproxy '*' -s --max-time 2 -w '%{http_code}' "http://127.0.0.1:$port/health") || response=
    case "$response" in *'"status":"ok"'*200)
        if lsof -nP -a -g "$!" -iTCP:"$port" -sTCP:LISTEN -t >/dev/null; then
            printf 'GET /health returned 200 and status ok\n'; cleanup 0
        fi ;;
    esac
    sleep 1
done
tail -n 40 "$work/run.log" >&2; fail "neo run did not return HTTP 200 with status ok at http://127.0.0.1:$port/health"
