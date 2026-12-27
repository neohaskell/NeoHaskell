"""Generate isolated signed handoff artifacts from the current source snapshot."""
import base64
import json
from pathlib import Path
import shutil
import subprocess
import tempfile

import assemble_candidate as assemble
import candidate
import installer_platform as platform
from fixtures import generate_fixtures as fixtures


CACHE = "https://rehearsal.invalid"
NAR_HASH = "sha256-" + base64.b64encode(bytes(32)).decode()


def _executable(path, identity):
    path.write_text("#!/bin/sh\nprintf '%s\\n' '" + identity + "'\n")
    path.chmod(0o755)
    return path


def _signed_rows(directory, roots, toolchain, key):
    paths = {**roots, "toolchain": toolchain}
    rows = []
    for number, (role, path) in enumerate(paths.items(), 1):
        references = sorted([roots["neo"], roots["neoctl"], toolchain]) if role == "pair" else []
        fingerprint = f"1;{path};sha256:{'0' * 52};{number};{','.join(references)}"
        message, signature = directory / "fingerprint", directory / "signature"
        message.write_bytes(fingerprint.encode())
        subprocess.run(["openssl", "pkeyutl", "-sign", "-rawin", "-inkey", str(key),
                        "-in", str(message), "-out", str(signature)], check=True,
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        rows.append({"store_path": path, "nar_hash": NAR_HASH, "nar_size": number,
                     "references": references, "locations": [{"cache": CACHE, "signatures": [
                         "rehearsal-1:" + base64.b64encode(signature.read_bytes()).decode()]}]})
    return rows


def _platform(root, system, plan, inputs, tree, public_key, signing_directory, key):
    target = assemble.TARGETS[system]
    directory = root / ("release-platform-" + system)
    directory.mkdir()
    starter = {role: assemble.file_identity(inputs / ("neo-starter-" + name))["sha256"]
               for role, name in assemble.STARTER.items()}
    starter_hashes = {name: starter[role] for role, name in assemble.STARTER.items()}
    number = list(assemble.TARGETS).index(system) * 4 + 1
    paths = {role: fixtures._store_path(number + offset, f"neo-pair-{plan['version']}" if role == "pair"
                                        else f"handoff-{system}-{role}")
             for offset, role in enumerate(("neo", "neoctl", "pair"))}
    toolchain = fixtures._store_path(number + 3, "neo-toolchain")
    binary_directory = root.parent / ("synthetic-bin-" + system)
    binary_directory.mkdir()
    binaries = {name: _executable(binary_directory / name, name + " " + plan["version"])
                for name in ("neo", "neoctl")}
    installer = _executable(directory / ("neo-installer-" + target),
                           f"neo-installer {plan['version']} ({plan['build_revision']}, {target})")
    tool_versions = {"synthetic_current_source": plan["build_revision"]}
    observations = {"native-installer": platform.observe_versions(
        {"neo-installer": installer}, plan["version"], plan["build_revision"], target, tool_versions)}
    native = {"native-installer": assemble.file_identity(installer)}
    if target in candidate.contract_registry_projection()["resolved"]["native_neo"]["targets"]:
        binary = directory / ("neo-" + target)
        shutil.copyfile(binaries["neo"], binary)
        binary.chmod(0o755)
        native["native-neo"] = assemble.file_identity(binary)
        observations["native-neo"] = platform.observe_versions(
            {"neo": binary}, plan["version"], plan["build_revision"], target, tool_versions)
        receipt = {"attempt": plan["id"], "revision": plan["build_revision"],
                   "binary_hash": native["native-neo"]["sha256"]}
        assemble.write_metadata(directory, "receipt-" + target + ".json", {
            **receipt, "target": target, "group": "platform", "native_verified": True,
            "starter_hashes": starter_hashes})
        if system == "x86_64-linux":
            assemble.write_metadata(directory, "consumer.json", {**receipt, "verified": True})
    for role in paths:
        programs = ("neo", "neoctl") if role == "pair" else (role,)
        observations["nix-" + role] = platform.observe_versions(
            {name: binaries[name] for name in programs}, plan["version"], plan["build_revision"],
            target, tool_versions)
    rows = _signed_rows(signing_directory, paths, toolchain, key)
    assemble.write_metadata(directory, "platform-" + target + ".json", {
        "attempt": plan["id"], "revision": plan["build_revision"], "version": plan["version"],
        "system": system, "target": target, "roots": paths, "toolchain": toolchain,
        "paths": rows, "observations": observations, "native": native,
        "starter_hashes": starter_hashes, "rehearsal_key": public_key})
    outputs = []
    for role, path in {**paths, "toolchain": toolchain}.items():
        row = next(item for item in rows if item["store_path"] == path)
        release = {"drvPath": path + ".drv", "outPath": path,
                   "narHash": row["nar_hash"], "narSize": row["nar_size"]}
        outputs.append({"attr": {"pair": "neo-pair", "toolchain": "neo-toolchain"}.get(role, role),
                        "release": release})
    assemble.write_metadata(directory, "reuse-" + system + ".json", {
        "system": system, "target": target, "tree": tree,
        "inputs": {"plan": plan, "starter": starter}, "outputs": outputs})
    prefix = "" if system == "aarch64-darwin" else "./"
    (directory / "PLATFORM-SHA256SUMS").write_text("".join(
        f"{assemble.file_identity(path)['sha256']}  {prefix}{path.name}\n"
        for path in sorted(directory.iterdir())))


def generate(root):
    root = Path(root).resolve()
    root.mkdir(parents=True, exist_ok=True)
    corpus = fixtures.CandidateFixtureCorpus(candidate.release.ROOT, root / "corpus")
    source = root / "source"
    shutil.copytree(corpus.root / "source", source)
    shutil.copyfile(Path(__file__).parents[1] / "rehearsal.py", source / "installer/release/rehearsal.py")
    revision = fixtures._commit_source(source)
    fixtures._git(source, "branch", "-M", "main")
    plan = assemble.release_plan(source, revision, revision, corpus.version)
    prepared = root / "prepared"
    shutil.copytree(corpus.root / "current", prepared)
    fixtures.prepare_release_candidate(prepared, source, plan)
    inputs = root / "release-inputs"
    inputs.mkdir()
    for name in assemble.STARTER.values():
        shutil.copyfile(prepared / ("neo-starter-" + name), inputs / ("neo-starter-" + name))
    lock = json.loads((inputs / "neo-starter-flake.lock").read_bytes())["nodes"]["neohaskell"]["locked"]
    assemble.write_metadata(inputs, "neo-compatibility.json", {
        "schema": "neo-compat/v1", "neo_version": plan["version"],
        "neohaskell": {"repo": lock["url"], "ref": lock.get("ref", "main"), "source_revision": revision}})
    assemble.write_metadata(inputs, "plan.json", plan)
    (inputs / "publish").write_text("false\n")
    (inputs / "commit-object").write_bytes(fixtures._git(source, "cat-file", "commit", revision))
    (inputs / "release-notes.md").write_text("Read-only current-source synthetic release rehearsal.\n")
    assemble.stage(source, plan, inputs)
    platforms = root / "platforms"
    platforms.mkdir()
    tree = fixtures._git(source, "rev-parse", revision + "^{tree}").decode().strip()
    with tempfile.TemporaryDirectory(prefix="signing-", dir=root) as temporary:
        signing_directory = Path(temporary)
        key = signing_directory / "key.pem"
        subprocess.run(["openssl", "genpkey", "-algorithm", "ED25519", "-out", str(key)],
                       check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        public_der = subprocess.check_output(["openssl", "pkey", "-in", str(key), "-pubout", "-outform", "DER"])
        public_key = "rehearsal-1:" + base64.b64encode(public_der[-32:]).decode()
        for system in assemble.TARGETS:
            if system == "aarch64-darwin":
                continue
            _platform(platforms, system, plan, inputs, tree, public_key, signing_directory, key)
        (source / "advanced-main").write_text("Disposable main advanced after the frozen Linux artifacts.\n")
        fixtures._commit_source(source)
        fixtures._git(source, "checkout", "-q", "--detach", revision)
        assemble.stage(source, plan, inputs)
        _platform(platforms, "aarch64-darwin", plan, inputs, tree, public_key, signing_directory, key)
    return source, inputs, platforms, plan
