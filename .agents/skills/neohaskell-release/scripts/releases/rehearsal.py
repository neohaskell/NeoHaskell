"""Build reviewed main with finite cache retention and non-release evidence."""
import argparse
from dataclasses import asdict, dataclass
from hashlib import sha256
import http.client
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from zipfile import ZipFile

sys.dont_write_bytecode = True

from cabal_identity import PHASES as CABAL_PHASES
from assemble_candidate import STARTER, TARGETS, file_identity
import candidate
import engine as release
import installer_platform as platform


CALLER = ".github/workflows/release-rehearsal.yml"
WORKER = ".github/workflows/release-build.yml"
RELEASE_SKILL = ".agents/skills/neohaskell-release"
CONSUMER = ".agents/skills/neohaskell-consumer-verification/scripts"
RECIPE = [CALLER, WORKER, f"{RELEASE_SKILL}/scripts/releases/rehearsal.py", f"{RELEASE_SKILL}/scripts/release-timing",
          f"{RELEASE_SKILL}/scripts/neo-release", f"{CONSUMER}/neo-consumer-contract", f"{CONSUMER}/neo-toolchain-smoke",
          f"{RELEASE_SKILL}/scripts/releases/cabal_identity.py", "neo/lifecycle/contract/registry.json",
          "neo/Cargo.toml", "neo/Cargo.lock", "flake.lock"]
STARTER_FILES = {"neo-starter-" + name: "neo/starter/" + name for name in STARTER.values()}
SEED = "seed.json"
SEED_FILES = {*STARTER_FILES, "neo-compatibility.json"}
LAYOUT = "rehearsal-v1"
KEEP_DAYS = 1
MAX_CLOSURE_BYTES_BY_SYSTEM = {
    "aarch64-darwin": 16 * 1024**3,
    "aarch64-linux": 12 * 1024**3,
    "x86_64-linux": 12 * 1024**3,
}
PIN_API_HOST = "app.cachix.org"
PIN_LIST_LIMIT = 2 * 1024**2


@dataclass(frozen=True)
class RehearsalRun:
    repository: str
    run_id: int
    run_attempt: int
    event_sha: str
    workflow_sha: str
    tooling_sha: str
    source_sha: str
    version: str
    registry_sha256: str
    recipe_sha256: str

    @property
    def prefix(self):
        return f"ci-rehearsal-neohaskell-{self.run_id}-{self.run_attempt}"

    def pin(self, system):
        return f"{self.prefix}-{system}"

    def artifact(self, role):
        return f"{self.prefix}-{role}"


def require(condition, message):
    if not condition:
        raise ValueError(message)


def source_run(repo, revision, run_id, run_attempt):
    require(release.SHA.fullmatch(revision) and repo.revision(revision) == revision, "Expected an immutable source SHA")
    require(type(run_id) is int and type(run_attempt) is int and run_id > 0 and run_attempt > 0,
            "Invalid rehearsal run identity")
    registry = candidate._registry()[1]
    _, index = candidate._git_tree(repo.root, revision, registry["limits"])
    paths = sorted(set(registry["source_inputs"]["recipe"] + RECIPE))
    recipe_hash, files = candidate._source_inputs(repo.root, index, paths)
    candidate._assert_worktree_matches(repo.root, paths, files)
    projection = files["neo/lifecycle/contract/registry.json"]
    require(projection == candidate.contract_registry_bytes(), "Rehearsal registry projection differs from its owner")
    version = candidate._package_version("neo/Cargo.toml", "neo", files["neo/Cargo.toml"])
    require(version == candidate._package_version("neo/Cargo.lock", "neo", files["neo/Cargo.lock"]), "Committed CLI versions disagree")
    return RehearsalRun(release.REPOSITORY, run_id, run_attempt, revision, revision, revision, revision,
                        version, sha256(projection).hexdigest(), recipe_hash)


def authorized_run(repo, environ):
    expected = {"GITHUB_ACTIONS": "true", "GITHUB_REPOSITORY": release.REPOSITORY,
                "GITHUB_REF": "refs/heads/main", "GITHUB_REF_PROTECTED": "true", "RUNNER_ENVIRONMENT": "github-hosted",
                "GITHUB_EVENT_NAME": "workflow_dispatch",
                "GITHUB_WORKFLOW_REF": f"{release.REPOSITORY}/{CALLER}@refs/heads/main"}
    require(all(environ.get(name) == value for name, value in expected.items()), "Rehearsal requires hosted protected-main dispatch")
    revision = environ.get("GITHUB_SHA", "")
    require(release.SHA.fullmatch(revision) and environ.get("GITHUB_WORKFLOW_SHA") == revision and
            repo.revision("HEAD") == revision and not repo.git("status", "--porcelain"),
            "Rehearsal event, workflow and clean checkout must share one immutable SHA")
    return source_run(repo, revision, int(environ.get("GITHUB_RUN_ID", "0")), int(environ.get("GITHUB_RUN_ATTEMPT", "0")))


def native_targets(repo, run):
    policy = release.source_target_policy(repo, run.source_sha)
    require(policy == release.TARGET_POLICY, "Rehearsal requires the current release target policy")
    require(set(TARGETS) == set(candidate._registry()[1]["roles"]["nix_packages"]["systems"]),
            "Rehearsal target systems and installer registry disagree")
    return release.targets_for({"target_policy": policy})


def seed_payload(repo, run, files):
    require(files.keys() == SEED_FILES, "Unexpected rehearsal seed files")
    registry = candidate._registry()[1]
    _, index = candidate._git_tree(repo.root, run.source_sha, registry["limits"])
    overlays = {path: files[name] for name, path in STARTER_FILES.items()}
    candidate._validate_release_starter(repo.root, index, run.source_sha, overlays)
    lock = json.loads(files["neo-starter-flake.lock"])["nodes"]["neohaskell"]["locked"]
    candidate._valid_sri(lock["narHash"], "Rehearsal starter")
    require(json.loads(files["neo-compatibility.json"]) == {
        "schema": "neo-compat/v1", "neo_version": run.version,
        "neohaskell": {"repo": lock["url"], "ref": lock.get("ref", "main"), "source_revision": run.source_sha},
    }, "Rehearsal starter compatibility differs from committed version or source")
    return {"schema": LAYOUT, "run": asdict(run), "files": {name: sha256(data).hexdigest() for name, data in files.items()}}


def seed_files(directory):
    return {name: candidate._read_worktree_file(directory, name, 2 * 1024**2) for name in SEED_FILES}


def freeze(repo, run, out):
    out.mkdir(parents=True)
    platform.seed_starter(repo, run.source_sha, out)
    (out / SEED).write_bytes(candidate.canonical_json(seed_payload(repo, run, seed_files(out))))


def apply_seed(repo, run, inputs):
    require({path.name for path in inputs.iterdir()} == SEED_FILES | {SEED}, "Unexpected rehearsal seed layout")
    files = seed_files(inputs)
    seed = seed_payload(repo, run, files)
    require(candidate._read_worktree_file(inputs, SEED, 2 * 1024**2) == candidate.canonical_json(seed), "Rehearsal seed provenance mismatch")
    for name, path in STARTER_FILES.items():
        (repo.root / path).write_bytes(files[name])
    return seed["files"]


def pin_snapshot(name):
    connection = http.client.HTTPSConnection(PIN_API_HOST, timeout=15)
    try:
        connection.request("GET", f"/api/v1/cache/{platform.CACHE_NAME}/pin", headers={"Accept": "application/json"})
        with connection.getresponse() as response:
            require(response.status == 200, f"Cachix pin list returned HTTP {response.status}")
            raw = response.read(PIN_LIST_LIMIT + 1)
    finally:
        connection.close()
    rows = candidate._loads(raw, PIN_LIST_LIMIT, 15, 100000)
    require(isinstance(rows, list) and all(isinstance(row, dict) and isinstance(row.get("name"), str) for row in rows),
            "Cachix pin list is not a complete pin array")
    matches = [row for row in rows if row["name"] == name]
    require(len(matches) <= 1, "Cachix returned duplicate rehearsal pins")
    return matches[0] if matches else None


def verify_pin(row, name, root):
    keep = row.get("keep") if isinstance(row, dict) else None
    require(isinstance(keep, dict) and row.get("name") == name and type(keep.get("contents")) is int and
            keep == {"tag": "Days", "contents": KEEP_DAYS},
            "Cachix did not confirm the finite rehearsal pin")
    last = row.get("lastRevision")
    require(isinstance(last, dict) and last.get("storePath") == root and type(last.get("revision")) is int and
            last["revision"] == 1 and last.get("orphaned") is False, "Cachix rehearsal pin has the wrong root or revision")
    return {"name": name, "root": root, "keep_days": KEEP_DAYS, "revision": 1}


def upload_observation(log, local):
    if log.strip() == "Nothing to push - all store paths are already on Cachix.":
        return {"condition": "deduplicated", "paths": 0, "logical_nar_bytes": 0}
    count = re.findall(r"(?m)^Pushing (\d+) paths \(\d+ are already present\) using .+ to cache neohaskell .+$", log)
    paths = set(re.findall(r"(?m)^(?:retry #\d+ )?Pushing (/nix/store/[^\s]+) \(", log))
    require(len(count) == 1 and paths and len(paths) == int(count[0]) and paths <= local.keys() and
            log.rstrip().endswith("All done."), "Unsupported Cachix push evidence")
    return {"condition": "uploaded", "paths": len(paths), "logical_nar_bytes": sum(local[path]["narSize"] for path in paths)}


def publish(run, system, built, local, caches, token):
    pair = built.roots["pair"]
    total = sum(item["narSize"] for item in local.values())
    require(0 < total <= MAX_CLOSURE_BYTES_BY_SYSTEM[system], "Rehearsal closure exceeds the cache admission limit")
    require(token, "Rehearsal cache writer token is missing")
    name = run.pin(system)
    require(pin_snapshot(name) is None, "Rehearsal pin already exists. Rerun all jobs with a new attempt")
    cli = platform.output("cachix", "--version")
    push_help = platform.output("cachix", "push", "--help")
    require("--keep-days" in platform.output("cachix", "pin", "--help") and
            all(flag in push_help for flag in ("--jobs", "--num-concurrent-chunks")),
            "Installed Cachix does not expose verified finite pin or push limits")
    env = {**os.environ, "CACHIX_AUTH_TOKEN": token, "NO_COLOR": "1"}
    prefix = ["cachix", "--hostname", "https://cachix.org"]
    with platform.timed_stage("cache-push"):
        pushed = subprocess.run([*prefix, "push", "--jobs", "4", "--num-concurrent-chunks", "2", platform.CACHE_NAME, pair],
                                env=env, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                encoding="utf-8", check=True, timeout=900)
        upload = upload_observation(pushed.stdout, local)
    with platform.timed_stage("cache-metadata"):
        rows = platform.closure_rows(local, {**built.roots, "toolchain": built.toolchain}, caches, built.openssl)
    with platform.timed_stage("cache-pin"):
        require(pin_snapshot(name) is None, "Rehearsal pin collided before creation")
        subprocess.run([*prefix, "pin", platform.CACHE_NAME, name, pair, "--keep-days", str(KEEP_DAYS)],
                       env=env, stdin=subprocess.DEVNULL, check=True, timeout=60)
        pin = verify_pin(pin_snapshot(name), name, pair)
    return {"cli": cli, "upload": upload, "pin": pin, "verified_paths": len(rows), "closure_nar_bytes": total,
            "closure_sha256": candidate._closure_digest(list(local), {row["store_path"]: row for row in rows})}


def build(repo, run, target, inputs, out, token):
    system = platform.SYSTEMS[target]
    native = target in native_targets(repo, run)
    require(platform.output("nix", "eval", "--raw", "--impure", "--expr", "builtins.currentSystem") == system and
            os.environ.get("ImageOS") and os.environ.get("ImageVersion"), "Rehearsal requires the matching hosted runner image")
    require(token, "Rehearsal cache writer token is missing")
    hashes = apply_seed(repo, run, inputs)
    directory = out / LAYOUT
    directory.mkdir(parents=True)
    binary = None
    if native:
        with platform.timed_stage("standalone"):
            binary = platform.build_native_neo(repo, run.version, target, inputs, directory / "standalone", "neo-" + target)
    caches = candidate._registry()[1]["trusted_cache_keys"]
    with platform.build_platform(repo, run.source_sha, run.version, target, directory / "installer", binary) as built:
        local = platform.package_closure(built.roots, built.toolchain, system)
        network = publish(run, system, built, local, caches, token)
        with platform.timed_stage("empty-store-acquisition"):
            acquisition = platform.verify_clean_store(built.roots["pair"], local, system, caches, built.workspace)
        cabal_evidence = directory / "cabal" if system == "x86_64-linux" else None
        with platform.timed_stage("package-smoke"):
            platform.smoke_package(repo, built.roots, built.toolchain, run.version, run.source_sha, target, built.workspace,
                                   cabal_evidence=cabal_evidence)
        if system == "x86_64-linux":
            with platform.timed_stage("generated-consumer"):
                platform.run_consumer_contract(repo, binary, cabal_evidence=cabal_evidence)
        report = {"schema": LAYOUT, "run": asdict(run), "system": system, "target": target, "seed_hashes": hashes,
                  "image": os.environ["ImageOS"], "image_version": os.environ["ImageVersion"], "network": network,
                  "acquisition": acquisition, "roots": built.roots, "toolchain": built.toolchain,
                  "observations": built.observations, "consumer": system == "x86_64-linux",
                  "files": {str(path.relative_to(directory)): file_identity(path)
                            for path in sorted(directory.rglob("*")) if path.is_file()}}
    (directory / "bundle.json").write_bytes(candidate.canonical_json(report))


def archive_json(archive, name, limit=2 * 1024**2):
    require(archive.getinfo(name).file_size <= limit, "Oversized rehearsal JSON: " + name)
    return candidate._loads(archive.read(name), limit, 30, 2500000)


def archive_file(archive, name):
    digest = sha256()
    with archive.open(name) as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return {"name": name.rsplit("/", 1)[-1], "sha256": digest.hexdigest(), "size": archive.getinfo(name).file_size}


def archive_seed(repo, run, archive):
    require(sorted(archive.namelist()) == sorted(SEED_FILES | {SEED}), "Unexpected rehearsal seed archive layout")
    require(all(archive.getinfo(name).file_size <= 2 * 1024**2 for name in SEED_FILES), "Oversized rehearsal seed")
    seed = seed_payload(repo, run, {name: archive.read(name) for name in SEED_FILES})
    require(archive_json(archive, SEED) == seed, "Transferred rehearsal seed has the wrong identity")
    return seed["files"]


def archive_platform(archive, run, system, native, hashes):
    target = TARGETS[system]
    prefix = LAYOUT + "/"
    bundle = prefix + "bundle.json"
    report = archive_json(archive, bundle)
    consumer = system == "x86_64-linux"
    require(report["schema"] == LAYOUT and report["run"] == asdict(run) and report["system"] == system and
            report["target"] == target and report["seed_hashes"] == hashes and report["consumer"] is consumer,
            "Transferred rehearsal platform has the wrong identity")
    expected = {f"installer/neo-installer-{target}"}
    if native:
        expected |= {f"standalone/neo-{target}", *("standalone/" + name for name in SEED_FILES)}
    if consumer:
        expected |= {f"cabal/{phase}/{name}" for phase in CABAL_PHASES for name in ("plan.json", "identity.json")}
    require(sorted(archive.namelist()) == sorted({bundle, *(prefix + name for name in expected)}),
            "Unexpected rehearsal platform archive layout")
    observed = {name: archive_file(archive, prefix + name) for name in expected}
    require(observed == report["files"], "Transferred rehearsal files differ from their report")
    if native:
        require(all(observed["standalone/" + name]["sha256"] == digest for name, digest in hashes.items()),
                "Transferred standalone starter differs from the rehearsal seed")
    if consumer:
        for phase in CABAL_PHASES:
            directory = f"cabal/{phase}/"
            identity = archive_json(archive, prefix + directory + "identity.json")
            require(identity["plan_sha256"] == observed[directory + "plan.json"]["sha256"] and identity["registrations"],
                    "Cabal plan differs from its command evidence")
    network, acquired = report["network"], report["acquisition"]
    require(network["pin"] == {"name": run.pin(system), "root": report["roots"]["pair"], "keep_days": KEEP_DAYS, "revision": 1} and
            0 < network["verified_paths"] == acquired["closure_paths"] and
            0 < network["closure_nar_bytes"] == acquired["installed_nar_bytes"] <= MAX_CLOSURE_BYTES_BY_SYSTEM[system] and
            acquired["build_recipes"] == acquired["post_gc_download_paths"] == 0 and
            re.fullmatch(r"[0-9a-f]{64}", network["closure_sha256"]), "Invalid rehearsal retention or acquisition evidence")
    upload = network["upload"]
    require((upload == {"condition": "deduplicated", "paths": 0, "logical_nar_bytes": 0}) or
            (upload["condition"] == "uploaded" and 0 < upload["paths"] <= network["verified_paths"] and
             0 < upload["logical_nar_bytes"] <= network["closure_nar_bytes"]), "Invalid rehearsal upload evidence")
    return report


def verify_transfer(repo, run, archives, out):
    native = native_targets(repo, run)
    roles = ("seed", *TARGETS)
    require({path.name for path in archives.iterdir()} == {run.artifact(role) for role in roles},
            "Transfer did not download exactly the current run's rehearsal archives")
    hashes, digests = None, {}
    for role in roles:
        name = run.artifact(role)
        entries = list((archives / name).iterdir())
        require(len(entries) == 1 and entries[0].is_file() and not entries[0].is_symlink(), "Expected a single raw rehearsal archive")
        path = entries[0]
        digests[name] = "sha256:" + file_identity(path)["sha256"]
        with ZipFile(path) as archive:
            if role == "seed":
                hashes = archive_seed(repo, run, archive)
            else:
                archive_platform(archive, run, role, TARGETS[role] in native, hashes)
    out.write_bytes(candidate.canonical_json({"schema": LAYOUT, "run": asdict(run), "archives": digests}))


def main():
    token = os.environ.pop("CACHIX_AUTH_TOKEN", None)
    os.environ.pop("CACHIX_SIGNING_KEY", None)
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("seed").add_argument("out", type=Path)
    worker = commands.add_parser("platform")
    worker.add_argument("target", choices=platform.SYSTEMS)
    worker.add_argument("inputs", type=Path)
    worker.add_argument("out", type=Path)
    evidence = commands.add_parser("transfer")
    evidence.add_argument("archives", type=Path)
    evidence.add_argument("out", type=Path)
    args = parser.parse_args()
    repo = release.Repo()
    run = authorized_run(repo, os.environ)
    if args.command == "seed":
        freeze(repo, run, args.out)
    elif args.command == "platform":
        build(repo, run, args.target, args.inputs, args.out, token)
    else:
        verify_transfer(repo, run, args.archives, args.out)


if __name__ == "__main__":
    main()
