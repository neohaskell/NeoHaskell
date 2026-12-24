#!/usr/bin/env python3

import argparse
import base64
from dataclasses import dataclass, replace
from functools import partial
from hashlib import sha256
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import platform
import pwd
import shutil
import subprocess
import tempfile
import threading

from test_native_terminal import drive


ROOT = Path(__file__).resolve().parents[3]
NIX = Path("/nix/var/nix/profiles/default/bin/nix")
CACHE = "https://neohaskell.cachix.org"
KEY_NAME = "neohaskell.cachix.org-1"
MEMBER = Path("share/neohaskell/toolchain")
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

    def selection(self):
        return {"version": self.version, "candidate_id": self.candidate_id}


def run(*arguments, **kwargs):
    return subprocess.check_output(arguments, **kwargs).decode().strip()


def nix(*arguments):
    return run(NIX, *arguments)


def fixture_module():
    import sys

    fixture_path = str(ROOT / "installer/release/fixtures")
    if fixture_path not in sys.path:
        sys.path.insert(0, fixture_path)
    import generate_fixtures
    return generate_fixtures


def fixture_versions(source_root=ROOT):
    candidate = fixture_module().candidate
    manifest = "neo/Cargo.toml"
    current = candidate._package_version(
        manifest, "neo", (source_root / manifest).read_bytes())
    return current, candidate.release.bump(current, "compatible")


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
    return Path(nix("--store", "local", "build", "--offline", "--no-link", "--print-out-paths", "--impure",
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
    current, _ = fixture_versions(snapshot)
    _, files = fixture._candidate_payload(version, source, snapshot, projection,
                                           (roots, paths, closures, table), seeded=version != current)
    core = json.loads(files["candidate.json"])
    installer_name = core["native_installers"][target]["file"]["name"]
    files[installer_name] = executable.read_bytes()
    core["native_installers"][target]["file"] = fixture._identity(installer_name, files[installer_name])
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


def fixture_invoker(root, executable, user):
    def invoke(operation, argument, *, prompt_reply=None, interrupt_when=None,
               bootstrap_locator=None, expect_review=True):
        command = [str(executable), "--exact", "installation::dashboard::tests::terminal_owner_fixture",
                   "--ignored", "--nocapture"]
        scenario = [operation]
        if argument is not None:
            scenario.extend(["--version", argument])
        if bootstrap_locator is not None:
            locator = f"{bootstrap_locator.version}@{bootstrap_locator.candidate_id}"
            scenario.extend(["--candidate-locator", locator])
        (root / "scenario.json").write_text(json.dumps(scenario))
        (root / "result.json").unlink(missing_ok=True)
        approval = b"i" if expect_review else None
        status, transcript = drive(command, root, "signed-owner", approval, piped=True, shell="/bin/bash", user=user,
                                   prompt_reply=prompt_reply, interrupt_when=interrupt_when)
        assert status == 0, transcript
        result = json.loads((root / "result.json").read_text())
        result["transcript"] = transcript.decode(errors="replace")
        if result["outcome"] == "failed":
            print(result["transcript"].split("\x1b[?1049l")[-1], flush=True)
        print(f"{executable.name} {operation} {argument}: {result['outcome']}", flush=True)
        return result

    return invoke


def exercise(root, executable, user, initial, target, sudoers):
    state = root / "state"
    active = state / "active"
    receipt = state / "installation.json"
    trace = state / "fixture-operations.jsonl"
    invoke = fixture_invoker(root, executable, user)

    def committed():
        return json.loads(receipt.read_bytes())["committed"]

    def check_active(release, previous=None):
        assert active.resolve(strict=True) == release.pair
        record = committed()
        assert record["active"]["selection"] == release.selection(), record
        if previous is None:
            assert record["previous"] is None, record
        else:
            assert record["previous"]["selection"] == previous.selection(), record
        env = dict(os.environ, HOME=str(root), XDG_STATE_HOME=str(root))
        for tool in ("neo", "neoctl"):
            command = root / "bin" / tool
            assert command.resolve(strict=True) == (release.pair / "bin" / tool).resolve(strict=True)
            assert run(command, "--version", env=env) == f"{tool} {release.version}"

    report = invoke("install", initial.version)
    assert report["outcome"] == "complete", report
    check_active(initial)
    initial_receipt = committed()
    initial_link = (active.readlink(), active.lstat().st_ino)
    nix("--store", "local", "store", "delete", target.pair)
    assert not target.pair.exists()
    repair_paths = sorted([target.package, target.toolchain])
    binaries = {target.package: target.package / "bin/neo",
                target.toolchain: target.toolchain / "bin/fixture-tool"}
    originals = {path: binaries[path].read_bytes() for path in repair_paths}
    for path in repair_paths:
        binaries[path].chmod(0o755)
        binaries[path].write_bytes(b"damaged fixture contents\n")

    sudoers.write_text(f'Defaults:{user.pw_name} passprompt="neo-fixture-password:"\n'
                       f"{user.pw_name} ALL=(root) PASSWD: /bin/sh\n")
    report = invoke("update", target.version, prompt_reply=(b"neo-fixture-password:", b"\x03"))
    assert report["outcome"] in {"failed", "stopped"}, report
    assert (active.readlink(), active.lstat().st_ino) == initial_link
    assert committed() == initial_receipt
    check_active(initial)
    assert all(binaries[path].read_bytes() != originals[path] for path in repair_paths)
    assert not target.pair.exists()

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
        assert (active.readlink(), active.lstat().st_ino) == initial_link
        assert committed() == initial_receipt
        check_active(initial)
        assert not target.pair.exists()
        assert binaries[first].read_bytes() == originals[first], "first repair did not complete"
        assert binaries[second].read_bytes() != originals[second], "withheld NAR unexpectedly repaired"
        first_identity = binaries[first].stat().st_ino
    finally:
        target.archive.unlink()
        withheld.rename(target.archive)

    report = invoke("update", target.version)
    assert report["outcome"] == "complete", report
    check_active(target, initial)
    assert binaries[first].stat().st_ino == first_identity, "retry replaced the already repaired file"
    assert all(binaries[path].read_bytes() == originals[path] for path in repair_paths)
    gcroot = state / "resources" / ("toolchain-" + target.toolchain.name.split("-", 1)[0])
    assert gcroot.resolve(strict=True) == target.toolchain
    live = run(NIX.with_name("nix-store"), "--store", "local", "--gc", "--print-live").splitlines()
    assert str(target.toolchain) in live
    assert run(gcroot / "bin/fixture-tool") == f"toolchain {target.version}"
    active_identity = (active.readlink(), active.lstat().st_ino)
    active_receipt = committed()
    before = len(trace.read_text().splitlines())
    package_identities = {path: binary.stat().st_ino for path, binary in binaries.items()}
    report = invoke("update", target.version)
    assert report["outcome"] == "complete", report
    assert (active.readlink(), active.lstat().st_ino) == active_identity
    assert committed() == active_receipt
    check_active(target, initial)
    assert not any("RecoverCandidatePath" in json.loads(line)
                   for line in trace.read_text().splitlines()[before:])
    assert {path: binary.stat().st_ino for path, binary in binaries.items()} == package_identities
    print("PASS declined repair and interrupted update preserved the active release. "
          "Retry recovered the other path, fetched the missing pair, and retained a working toolchain. "
          "A healthy rerun kept the active link and package files.")

    unchanged_receipt = receipt.read_bytes()
    wrong_locator = replace(initial, candidate_id=target.candidate_id)
    report = invoke("install", None, bootstrap_locator=wrong_locator, expect_review=False)
    assert report["outcome"] == "failed", report
    assert 'Verification("bootstrap executor identity")' in report["transcript"], report
    assert (active.readlink(), active.lstat().st_ino) == active_identity
    assert receipt.read_bytes() == unchanged_receipt
    check_active(target, initial)

    report = invoke("install", None, bootstrap_locator=initial)
    assert report["outcome"] == "complete", report
    check_active(initial, target)
    print(f"PASS exact bootstrap rejected a mismatched digest and activated {initial.version}@{initial.candidate_id}.",
          flush=True)

    report = invoke("rollback", None)
    assert report["outcome"] == "complete", report
    check_active(target, initial)
    print(f"PASS rollback restored {target.version}@{target.candidate_id}.", flush=True)


def main():
    parser = argparse.ArgumentParser(description="Exercise managed update recovery with current-source candidates.")
    parser.add_argument("--test-binary", type=Path, required=True, help="lifecycle test binary built from current source")
    parser.add_argument("--user", default="jess")
    args = parser.parse_args()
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
        state = root / "state"
        state.mkdir(mode=0o700)
        cache = state / "fixture-cache"
        projection, snapshot = fixture._write_source_snapshot(ROOT, root)
        key, public_key = setup_key(root)
        # Mirror the full runtime policy for its preflight. All package reads
        # use the signed fixture cache, including recovery of damaged files.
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
            initial_version, target_version = fixture_versions(snapshot)
            with fixture._committed_source(snapshot) as source:
                initial = release_fixture(initial_version, source, snapshot, projection, public_root,
                                          cache, key, executable)
                target = release_fixture(target_version, source, snapshot, projection, public_root,
                                         cache, key, executable)
            for path in [root, state, cache, *cache.rglob("*"), state / "fixture-nix-cache-public-key"]:
                os.chown(path, user.pw_uid, user.pw_gid)
            server = ThreadingHTTPServer(("127.0.0.1", 18766),
                                         partial(SimpleHTTPRequestHandler, directory=public_root))
            server_thread = threading.Thread(target=server.serve_forever)
            server_thread.start()
            try:
                exercise(root, executable, user, initial, target, sudoers)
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
