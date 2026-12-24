#!/bin/sh
set -eu
fail() { printf '%s\n' "$*" >&2; exit 1; }

verify_plan() {
    [ -r .neo/env-cache.sh ] || fail "No cached shell from neo build in $PWD"
    verify_python=$(python3 -c 'import sys; print(sys.executable)')
    verify_override=${NEO_NEOHASKELL_SOURCE:-}
    verify_revision=
    if [ -n "$verify_override" ]; then
        verify_revision=$(git -C "$verify_override" rev-parse HEAD)
    fi
    bash -e -c 'source .neo/env-cache.sh; exec "$@"' bash \
        "$verify_python" - "${1:-}" "$(command -v nix)" "$verify_override" "$verify_revision" <<'PY'
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

expected_revision, nix, override, override_revision = sys.argv[1:]
app = json.loads(Path("neo.json").read_text())["name"]
lock = json.loads(Path("flake.lock").read_text())
locked = lock["nodes"][lock["nodes"][lock["root"]]["inputs"]["neohaskell"]]["locked"]
revision = override_revision if override else locked.get("rev")
if not revision or (expected_revision and revision != expected_revision):
    sys.exit(f"Selected framework revision {revision}, expected {expected_revision}")

plan = json.loads(Path("dist-newstyle/cache/plan.json").read_text())
units = plan["install-plan"]
application = [unit for unit in units if unit["pkg-name"] == app and unit.get("style") == "local"]
framework = [unit for unit in units if unit["pkg-name"] in {"nhcore", "nhintegrations"}
             or unit["pkg-name"].startswith("nh-")]
if not application or not {"nhcore", "nhintegrations"} <= {unit["pkg-name"] for unit in framework}:
    sys.exit(f"Cabal plan for {app} lacks the application, nhcore or nhintegrations")

ghc = os.environ["NIX_GHC"]
ghc_pkg = os.environ["NIX_GHCPKG"]
version = subprocess.check_output([ghc, "--numeric-version"], text=True).strip()
path_ghc = shutil.which("ghc")
if plan["compiler-id"] != f"ghc-{version}" or not path_ghc or not os.path.samefile(ghc, path_ghc):
    sys.exit(f"Cabal compiler {plan['compiler-id']} does not match the cached GHC {ghc}")

if override:
    system = f"{plan['arch']}-{plan['os'].replace('osx', 'darwin')}"
    source = f"git+{Path(override).as_uri()}?rev={revision}"
    outputs = json.loads(subprocess.check_output(
        [nix, "eval", "--offline", "--no-accept-flake-config", "--no-write-lock-file", "--json",
         f"{source}#legacyPackages.{system}.ciOwned", "--apply", "builtins.mapAttrs (_: pkg: pkg.outPath)"],
        text=True,
    ))
else:
    outputs = {}

package_fields = subprocess.check_output(
    [ghc_pkg, "field", "--global", "nh*", "name,id,import-dirs"], text=True,
)
registrations = {
    unit_id: (name, directory)
    for name, unit_id, directory in re.findall(
        r"(?m)^name: (\S+)\nid: (\S+)\nimport-dirs: (\S+)", package_fields
    )
}
for unit in framework:
    name, unit_id = unit["pkg-name"], unit["id"]
    if unit["type"] != "pre-existing":
        sys.exit(f"Cabal did not use a pre-existing package for {unit_id}: {unit['type']}")
    registered, directory = registrations.get(unit_id, (None, None))
    if registered != name:
        sys.exit(f"GHC global package database has no library for {name} ({unit_id})")
    store_path = Path(directory).resolve().parts[:4]
    if store_path[:3] != ("/", "nix", "store") or len(store_path) != 4:
        sys.exit(f"GHC registered {unit_id} outside the Nix store: {directory}")
    unit["store-path"] = str(Path(*store_path))
    if override and unit["store-path"] != outputs.get(name):
        sys.exit(f"GHC registered {unit_id} at {unit['store-path']}, expected {outputs.get(name)}")

paths = sorted({unit["store-path"] for unit in framework})
store = json.loads(subprocess.check_output(
    [nix, "path-info", "--json", "--json-format", "1", "--sigs", "--stdin"],
    input="\n".join(paths) + "\n", text=True,
))
manifest = Path(f"{app}.cabal").read_text()
plan["install-plan"] = application + framework
print(json.dumps({
    "project": app,
    "framework-revision": revision,
    "locked-framework": locked,
    "local-framework-override": override or None,
    "compiler": ghc,
    "compiler-info": subprocess.check_output([ghc, "--info"], text=True),
    "nix-c-flags": os.environ.get("NIX_CFLAGS_COMPILE"),
    "nix-linker-flags": os.environ.get("NIX_LDFLAGS"),
    "package-tool": ghc_pkg,
    "package-db": str(Path(os.environ["NIX_GHC_LIBDIR"]) / "package.conf.d"),
    "cabal-project": Path("cabal.project").read_text(),
    "cabal-ghc-options": re.findall(r"(?m)^  ghc-options:([^\n]*(?:\n    [^\n]+)*)", manifest),
    "plan": plan,
    "framework-store-paths": {
        path: {field: info.get(field) for field in ("deriver", "narHash", "narSize", "signatures")}
        for path, info in store.items()
    },
}, indent=2))
PY
}

verify_default_shell() {
    bash -e -c '
        unset PATH
        source .neo/env-cache.sh
        [ "$(command -v ghc)" = "$NIX_GHC" ] || { printf "%s\n" "The cached shell does not prioritize wrapped GHC" >&2; exit 1; }
        [ "$(command -v ghc-pkg)" = "$NIX_GHCPKG" ] || { printf "%s\n" "The cached shell does not prioritize wrapped ghc-pkg" >&2; exit 1; }
        pkg-config --cflags --libs libpq zlib >/dev/null
        if command -v postgres >/dev/null || command -v ffmpeg >/dev/null; then
            printf "%s\n" "The default CI shell includes capability runtime tools" >&2
            exit 1
        fi
    '
}

if [ "${1:-}" = --verify-plan ]; then
    [ "$#" -le 2 ] || fail "Usage: $0 --verify-plan [FRAMEWORK_COMMIT]"
    verify_plan "${2:-}"
    exit
fi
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
    export NEO_NEOHASKELL_SOURCE="$work/framework"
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
if [ -r .neo/env-cache.sh ]; then
    verify_default_shell
fi
if [ "$#" -eq 3 ] || [ -n "${EXPECTED_TOOLCHAIN:-}" ] || [ -r .neo/env-cache.sh ]; then
    verify_plan "${3:-}"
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
