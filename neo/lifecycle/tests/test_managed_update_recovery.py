#!/usr/bin/env python3

import argparse
import base64
from dataclasses import dataclass
from functools import partial
from hashlib import sha256
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import platform
import pwd
import re
import shutil
import subprocess
import tempfile
import threading
import tomllib

from test_native_terminal import drive


ROOT = Path(__file__).resolve().parents[3]
NIX = Path("/nix/var/nix/profiles/default/bin/nix")
CACHE = "https://neohaskell.cachix.org"
KEY_NAME = "neohaskell.cachix.org-1"
MEMBER = Path("share/neohaskell/toolchain")
TRANSITION_PREVIOUS = "0.20.0"
TARGETS = {"aarch64": ("aarch64-linux", "aarch64-unknown-linux-gnu"),
           "x86_64": ("x86_64-linux", "x86_64-unknown-linux-gnu")}


@dataclass
class Release:
    version: str
    candidate_id: str
    pair: Path
    toolchain: Path
    package: Path
    archive: Path


def run(*arguments, **kwargs):
    return subprocess.check_output(arguments, **kwargs).decode().strip()


def nix(*arguments):
    return run(NIX, *arguments)


def fixture_module():
    import sys

    sys.path.insert(0, str(ROOT / "installer/release/fixtures"))
    import generate_fixtures
    return generate_fixtures


def setup_key(directory):
    key = directory / "fixture-signing.der"
    key.write_bytes(bytes.fromhex("302e020100300506032b657004220420") + bytes([73]) * 32)
    public = subprocess.check_output(
        ["openssl", "pkey", "-in", key, "-inform", "DER", "-pubout", "-outform", "DER"]
    )[-32:]
    secret = directory / "fixture-signing.key"
    secret.write_text(KEY_NAME + ":" + base64.b64encode(bytes([73]) * 32 + public).decode() + "\n")
    return secret, KEY_NAME + ":" + base64.b64encode(public).decode()


def package_pair(version):
    expression = r"""
      let
        make = name: script: derivation {
          inherit name;
          system = builtins.currentSystem;
          builder = "/bin/bash";
          args = [ "-ec" script ];
        };
        neo = make "neo" ''
          /bin/mkdir -p "$out/bin"
          /bin/cat > "$out/bin/neo" <<'EOF'
    #!/bin/bash
    [[ "$1" == "--version" ]] && echo "neo @VERSION@"
    EOF
          /bin/chmod +x "$out/bin/neo"
        '';
        neoctl = make "neoctl" ''
          /bin/mkdir -p "$out/bin"
          /bin/cat > "$out/bin/neoctl" <<'EOF'
    #!/bin/bash
    case "$*" in
      --version) echo "neoctl @VERSION@" ;;
      --help|-h) echo "Usage: neoctl [OPTIONS]" ;;
      *) echo "Invalid arguments. Run neoctl --help for usage." >&2; exit 2 ;;
    esac
    EOF
          /bin/chmod +x "$out/bin/neoctl"
        '';
        toolchain = make "neo-toolchain" ''
          /bin/mkdir -p "$out/bin"
          /bin/cat > "$out/bin/fixture-tool" <<'EOF'
    #!/bin/bash
    echo "toolchain @VERSION@"
    EOF
          /bin/chmod +x "$out/bin/fixture-tool"
        '';
      in make "neo-pair" ''
        /bin/mkdir -p "$out/bin" "$out/share/neohaskell"
        /bin/ln -s ${neo}/bin/neo "$out/bin/neo"
        /bin/ln -s ${neoctl}/bin/neoctl "$out/bin/neoctl"
        /bin/ln -s ${toolchain} "$out/share/neohaskell/toolchain"
      ''
    """
    import textwrap
    return Path(nix("--store", "local", "build", "--no-link", "--print-out-paths", "--impure",
                    "--expr", textwrap.dedent(expression).replace("@VERSION@", version)))


def release_fixture(version, source, snapshot, projection, public_root, cache, key, executable):
    fixture = fixture_module()
    system, target = TARGETS[platform.machine()]
    pair = package_pair(version)
    toolchain = (pair / MEMBER).resolve(strict=True)
    package = (pair / "bin/neo").resolve(strict=True).parent.parent
    nix("--store", "local", "store", "sign", "--recursive", "--key-file", key, pair)
    nix("copy", "--from", "local", "--to", cache.as_uri(), pair)
    info = json.loads(nix("--store", "local", "path-info", "--json", "--json-format", "1",
                          "--sigs", "--recursive", pair))
    roots, paths, closures, _ = fixture._closure_material()
    for path in roots[system].values():
        del paths[path]
        del closures[path]
    roots[system] = {"pair": str(pair), "neo": str(package),
                     "neoctl": str((pair / "bin/neoctl").resolve(strict=True).parent.parent)}
    for path, row in info.items():
        signatures = [sig for sig in row["signatures"] if sig.startswith(KEY_NAME + ":")]
        assert len(signatures) == 1, (path, signatures)
        paths[path] = {"store_path": path, "nar_hash": row["narHash"], "nar_size": row["narSize"],
                       "references": sorted(row["references"]),
                       "locations": [{"cache": CACHE, "signatures": signatures}]}
    for path in roots[system].values():
        seen, pending = set(), [path]
        while pending:
            item = pending.pop()
            if item not in seen:
                seen.add(item)
                pending.extend(paths[item]["references"])
        closures[path] = fixture.candidate._closure_digest(sorted(seen), paths)
    encode = fixture.candidate.canonical_json
    table = encode({"schema_version": 1, "roots": roots, "paths": [paths[path] for path in sorted(paths)]})
    _, files = fixture._candidate_payload(version, source, snapshot, projection,
                                           (roots, paths, closures, table), seeded=version != tomllib.loads((ROOT / "neo/Cargo.toml").read_text())["package"]["version"])
    core = json.loads(files["candidate.json"])
    core["native_installers"][target]["file"] = fixture._identity(
        core["native_installers"][target]["file"]["name"], executable.read_bytes()
    )
    files["build-receipts.json"] = fixture._receipt_table(core)
    core["build_receipts"] = fixture._identity("build-receipts.json", files["build-receipts.json"])
    files["candidate.json"] = encode(core)
    release_root = public_root / "neohaskell/NeoHaskell/releases/download" / f"neo-v{version}"
    release_root.mkdir(parents=True)
    for name, contents in files.items():
        (release_root / name).write_bytes(contents)
    last = max(package, toolchain)
    narinfo = cache / (last.name.split("-", 1)[0] + ".narinfo")
    archive, = [line.removeprefix("URL: ") for line in narinfo.read_text().splitlines() if line.startswith("URL: ")]
    return Release(version, sha256(files["candidate.json"]).hexdigest(),
                   pair, toolchain, package, cache / archive)


def fixture_invoker(root, executable, user, legacy=None):
    def invoke(operation, argument, *, installer=executable, prompt_reply=None, interrupt_when=None,
               bootstrap_locator=None, expect_review=True):
        command = [str(installer), "--exact", "installation::dashboard::tests::terminal_owner_fixture",
                   "--ignored", "--nocapture"]
        scenario = {"operation": operation, "version": argument}
        if bootstrap_locator is not None:
            scenario["bootstrap_locator"] = f"{bootstrap_locator.version}@{bootstrap_locator.candidate_id}"
        (root / "scenario.json").write_text(json.dumps(scenario))
        (root / "result.json").unlink(missing_ok=True)
        approval = None
        if expect_review:
            approval = b"\r" if installer == legacy and operation == "update" else b"i"
        status, transcript = drive(command, root, "signed-owner", approval, piped=True, shell="/bin/bash", user=user,
                                   prompt_reply=prompt_reply, interrupt_when=interrupt_when)
        assert status == 0, transcript
        result = json.loads((root / "result.json").read_text())
        result["transcript"] = transcript.decode(errors="replace")
        if result["outcome"] == "failed":
            print(result["transcript"].split("\x1b[?1049l")[-1], flush=True)
        print(f"{installer.name} {operation} {argument}: {result['outcome']}", flush=True)
        return result

    return invoke


def exercise_transition(root, executable, old, target, legacy, invoke):
    state = root / "state"
    active = state / "active"
    receipt = state / "installation.json"

    def selection(release):
        return {"version": release.version, "candidate_id": release.candidate_id}

    def check_active(release):
        assert active.resolve(strict=True) == release.pair
        committed = json.loads(receipt.read_bytes())["committed"]
        assert committed["active"]["selection"] == selection(release), committed
        env = dict(os.environ, HOME=str(root), XDG_STATE_HOME=str(root))
        for tool in ("neo", "neoctl"):
            command = root / "bin" / tool
            assert command.resolve(strict=True) == (release.pair / "bin" / tool).resolve(strict=True)
            assert run(command, "--version", env=env) == f"{tool} {release.version}"
        return committed

    report = invoke("install", old.version, installer=legacy)
    assert report["outcome"] == "complete", report
    check_active(old)
    old_receipt = receipt.read_bytes()
    old_link = (active.readlink(), active.lstat().st_ino)

    report = invoke("update", target.version, installer=legacy, expect_review=False)
    assert report["outcome"] == "failed", report
    assert 'Verification("complete snapshot")' in report["transcript"], report
    assert (active.readlink(), active.lstat().st_ino) == old_link
    assert receipt.read_bytes() == old_receipt
    check_active(old)
    print(f"PASS {old.version} rejected the tag-free {target.version} snapshot without changing activation.",
          flush=True)

    report = invoke("install", None, installer=executable, bootstrap_locator=target)
    assert report["outcome"] == "complete", report
    assert check_active(target)["previous"]["selection"] == selection(old)

    report = invoke("rollback", None, installer=executable)
    assert report["outcome"] == "complete", report
    check_active(old)
    print(f"PASS bootstrap activated {target.version}@{target.candidate_id} and rollback restored {old.version}.",
          flush=True)


def transition_source(snapshot):
    project = Path("neo/starter/cabal.project")
    if (snapshot / project).read_bytes() != b"packages:\n  *.cabal\n":
        raise ValueError("The transition target must use the tag-free starter Cabal project")
    prior_project = subprocess.check_output([
        "git", "-C", ROOT, "show", f"neo-v{TRANSITION_PREVIOUS}:{project}",
    ])
    lock = json.loads((snapshot / "neo/starter/flake.lock").read_bytes())
    revision = lock["nodes"]["neohaskell"]["locked"]["rev"].encode("ascii")
    prior_project, count = re.subn(rb"(?m)^(  tag: )[0-9a-f]{40}$",
                                   lambda match: match[1] + revision, prior_project)
    if count == 0:
        raise ValueError("The previous starter Cabal project must contain framework tags")
    previous_snapshot = snapshot.with_name("source-legacy")
    shutil.copytree(snapshot, previous_snapshot)
    (previous_snapshot / project).write_bytes(prior_project)
    return previous_snapshot


def exercise(root, executable, user, old, target, sudoers, legacy=None):
    state = root / "state"
    active = state / "active"
    trace = state / "fixture-operations.jsonl"
    invoke = fixture_invoker(root, executable, user, legacy)

    report = invoke("install", old.version, installer=legacy or executable)
    assert report["outcome"] == "complete", report
    assert active.resolve(strict=True) == old.pair
    if legacy is None:
        nix("--store", "local", "store", "delete", target.pair)
        assert not target.pair.exists()
    repair_paths = sorted([target.package, target.toolchain])
    binaries = {target.package: target.package / "bin/neo",
                target.toolchain: target.toolchain / "bin/fixture-tool"}
    originals = {path: binaries[path].read_bytes() for path in repair_paths}
    for path in repair_paths:
        binaries[path].chmod(0o755)
        binaries[path].write_bytes(b"damaged fixture contents\n")

    if legacy is not None:
        before = len(trace.read_text().splitlines())
        report = invoke("update", target.version, installer=legacy)
        assert report["outcome"] == "failed", report
        assert active.resolve(strict=True) == old.pair
        assert (state / "resources/prepared").resolve(strict=True) == target.pair
        assert (state / "resources" / f"candidate-{target.candidate_id}").resolve(strict=True) == target.pair
        assert json.loads((state / "installation.json").read_text())["pinned"] == {
            "version": target.version, "candidate_id": target.candidate_id,
        }
        assert any(
            operation.get("VerifyContents", {}).get("pair") == str(target.pair)
            for operation in map(json.loads, trace.read_text().splitlines()[before:])
            if isinstance(operation, dict)
        )
        print(f"PASS {old.version} left {target.version} prepared after verification failed.", flush=True)

    sudoers.write_text(f'Defaults:{user.pw_name} passprompt="neo-fixture-password:"\n'
                       f"{user.pw_name} ALL=(root) PASSWD: /bin/sh\n")
    report = invoke("update", target.version, prompt_reply=(b"neo-fixture-password:", b"\x03"))
    assert report["outcome"] in {"failed", "stopped"}, report
    assert active.resolve(strict=True) == old.pair
    assert all(binaries[path].read_bytes() != originals[path] for path in repair_paths)
    assert target.pair.exists() == (legacy is not None)

    sudoers.write_text(f"{user.pw_name} ALL=(root) NOPASSWD: /bin/sh\n")
    withheld = target.archive.with_suffix(target.archive.suffix + ".withheld")
    target.archive.rename(withheld)
    first, second = repair_paths
    os.mkfifo(target.archive)
    def first_repaired():
        try:
            return binaries[first].read_bytes() == originals[first]
        except FileNotFoundError:
            return False

    try:
        report = invoke("update", target.version, interrupt_when=first_repaired)
        assert report["outcome"] in {"failed", "stopped"}, report
        assert active.resolve(strict=True) == old.pair
        assert target.pair.exists() == (legacy is not None)
        assert binaries[first].read_bytes() == originals[first], "first repair did not complete"
        assert binaries[second].read_bytes() != originals[second], "withheld NAR unexpectedly repaired"
        first_identity = binaries[first].stat().st_ino
    finally:
        target.archive.unlink()
        withheld.rename(target.archive)

    before_retry = len(trace.read_text().splitlines())
    report = invoke("update", target.version)
    assert report["outcome"] == "complete", report
    if legacy is not None:
        assert not any("AcquireRetained" in json.loads(line)
                       for line in trace.read_text().splitlines()[before_retry:])
    assert active.resolve(strict=True) == target.pair
    assert binaries[first].stat().st_ino == first_identity, "retry replaced the already repaired file"
    assert all(binaries[path].read_bytes() == originals[path] for path in repair_paths)
    gcroot = state / "resources" / ("toolchain-" + target.toolchain.name.split("-", 1)[0])
    assert gcroot.resolve(strict=True) == target.toolchain
    live = run(NIX.with_name("nix-store"), "--store", "local", "--gc", "--print-live").splitlines()
    assert str(target.toolchain) in live
    assert run(gcroot / "bin/fixture-tool") == f"toolchain {target.version}"
    active_identity = active.lstat().st_ino
    before = len(trace.read_text().splitlines())
    package_identities = {path: binary.stat().st_ino for path, binary in binaries.items()}
    report = invoke("update", target.version)
    assert report["outcome"] == "complete", report
    assert active.lstat().st_ino == active_identity
    assert not any("RecoverCandidatePath" in json.loads(line)
                   for line in trace.read_text().splitlines()[before:])
    assert {path: binary.stat().st_ino for path, binary in binaries.items()} == package_identities
    route = "resumed the legacy prepared pair" if legacy is not None else "fetched the missing pair"
    print("PASS declined repair and interrupted update preserved the active release. "
          f"Retry recovered the other path, {route}, and retained a working toolchain. "
          "A healthy rerun kept the active link and package files.")

    report = invoke("rollback", None)
    assert report["outcome"] == "complete", report
    assert active.resolve(strict=True) == old.pair
    report = invoke("install", None, bootstrap_locator=target)
    assert report["outcome"] == "complete", report
    assert active.resolve(strict=True) == target.pair
    record = json.loads((state / "installation.json").read_text())
    assert record["committed"]["active"]["selection"] == {
        "version": target.version,
        "candidate_id": target.candidate_id,
    }
    print(f"PASS no-version bootstrap rerun selected signed locator {target.version}@{target.candidate_id}.",
          flush=True)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--test-binary", type=Path, required=True)
    parser.add_argument("--legacy-binary", type=Path,
                        help="lifecycle test binary from neo-v0.19.1, or neo-v0.20.0 with --starter-transition")
    parser.add_argument("--starter-transition", action="store_true",
                        help="check the tag-free starter transition and bootstrap rollback")
    parser.add_argument("--user", default="jess")
    args = parser.parse_args()
    if args.starter_transition and args.legacy_binary is None:
        parser.error("--starter-transition requires --legacy-binary from neo-v0.20.0")
    if not Path("/.dockerenv").is_file() or os.geteuid() != 0:
        parser.error("run as root inside a disposable Docker container with its own Nix store")
    assert platform.machine() in TARGETS
    user = pwd.getpwnam(args.user)
    nix_dir = Path("/etc/nix")
    sudoers = Path("/etc/sudoers.d/neo-managed-update-fixture")
    assert not sudoers.exists()
    fixture = fixture_module()
    binary = args.test_binary.resolve(strict=True)
    with tempfile.TemporaryDirectory(prefix="managed-update-", dir=user.pw_dir) as temporary:
        root = Path(temporary)
        executable = root / "neo-lifecycle-test"
        shutil.copyfile(binary, executable)
        executable.chmod(0o755)
        legacy = None
        if args.legacy_binary is not None:
            legacy_version = TRANSITION_PREVIOUS if args.starter_transition else "0.19.1"
            legacy = root / f"neo-lifecycle-{legacy_version}"
            shutil.copyfile(args.legacy_binary, legacy)
            legacy.chmod(0o755)
        state = root / "state"
        state.mkdir(mode=0o700)
        cache = state / "fixture-cache"
        projection, snapshot = fixture._write_source_snapshot(ROOT, root)
        key, public_key = setup_key(root)
        caches = projection["registry"]["trusted_cache_keys"]
        urls = " ".join(entry["cache"] for entry in caches)
        keys = " ".join(entry["key"] for entry in caches)
        (nix_dir / "nix.conf").write_text(f"experimental-features = nix-command flakes\n"
            f"substituters = {urls}\ntrusted-public-keys = {public_key} {keys}\n"
            f"trusted-users = root {user.pw_name}\n"
            "sandbox = false\nbuild-users-group =\nrequire-sigs = true\n")
        sudoers.touch(mode=0o440)
        public_root = root / "releases"
        public_root.mkdir()
        (state / "fixture-nix-cache-public-key").write_text(public_key + "\n")
        daemon = subprocess.Popen([NIX, "daemon"], stderr=None)
        try:
            version = tomllib.loads((ROOT / "neo/Cargo.toml").read_text())["package"]["version"]
            major, minor, patch = (int(value) for value in version.split("."))
            previous = "0.19.1" if legacy is not None else f"{major}.{minor}.{patch - 1}"
            if args.starter_transition:
                previous = TRANSITION_PREVIOUS
                old_snapshot = transition_source(snapshot)
                with fixture._committed_source(old_snapshot) as source:
                    old = release_fixture(previous, source, old_snapshot, projection, public_root,
                                          cache, key, legacy)
            with fixture._committed_source(snapshot) as source:
                if not args.starter_transition:
                    old = release_fixture(previous, source, snapshot, projection, public_root,
                                          cache, key, legacy or executable)
                target = release_fixture(version, source, snapshot, projection, public_root,
                                         cache, key, executable)
            for path in [root, state, cache, *cache.rglob("*"), state / "fixture-nix-cache-public-key"]:
                os.chown(path, user.pw_uid, user.pw_gid)
            server = ThreadingHTTPServer(("127.0.0.1", 18766),
                                         partial(SimpleHTTPRequestHandler, directory=public_root))
            server_thread = threading.Thread(target=server.serve_forever)
            server_thread.start()
            try:
                if args.starter_transition:
                    invoke = fixture_invoker(root, executable, user, legacy)
                    exercise_transition(root, executable, old, target, legacy, invoke)
                else:
                    exercise(root, executable, user, old, target, sudoers, legacy)
            finally:
                server.shutdown()
                server_thread.join()
                server.server_close()
        finally:
            daemon.terminate()
            daemon.wait(timeout=10)
            sudoers.unlink()


if __name__ == "__main__":
    main()
