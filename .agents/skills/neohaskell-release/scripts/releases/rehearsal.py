"""Build reviewed main with finite cache retention and non-release evidence."""
import argparse
from dataclasses import asdict, dataclass
from hashlib import sha256
import http.client
import json
import os
from pathlib import Path
import subprocess
import sys

sys.dont_write_bytecode = True

from assemble_candidate import STARTER, TARGETS
import candidate
import engine as release
import installer_platform as platform


CALLER = ".github/workflows/release-rehearsal.yml"
WORKER = ".github/workflows/release-build.yml"
RELEASE_SKILL = ".agents/skills/neohaskell-release"
CONSUMER = ".agents/skills/neohaskell-consumer-verification/scripts"
RECIPE = [CALLER, WORKER, f"{RELEASE_SKILL}/scripts/releases/rehearsal.py",
          f"{RELEASE_SKILL}/scripts/neo-release", f"{CONSUMER}/neo-consumer-contract", f"{CONSUMER}/neo-toolchain-smoke",
          "neo/lifecycle/contract/registry.json",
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


def publish(run, system, built, local, caches, token):
    pair = built.roots["pair"]
    total = sum(item["narSize"] for item in local.values())
    require(0 < total <= MAX_CLOSURE_BYTES_BY_SYSTEM[system], "Rehearsal closure exceeds the cache admission limit")
    require(token, "Rehearsal cache writer token is missing")
    name = run.pin(system)
    require(pin_snapshot(name) is None, "Rehearsal pin already exists. Rerun all jobs with a new attempt")
    push_help = platform.output("cachix", "push", "--help")
    require("--keep-days" in platform.output("cachix", "pin", "--help") and
            all(flag in push_help for flag in ("--jobs", "--num-concurrent-chunks")),
            "Installed Cachix lacks finite pin or push limits")
    env = {**os.environ, "CACHIX_AUTH_TOKEN": token}
    prefix = ["cachix", "--hostname", "https://cachix.org"]
    subprocess.run([*prefix, "push", "--jobs", "4", "--num-concurrent-chunks", "2", platform.CACHE_NAME, pair],
                   env=env, stdin=subprocess.DEVNULL, check=True, timeout=900)
    platform.closure_rows(local, {**built.roots, "toolchain": built.toolchain}, caches, built.openssl)
    require(pin_snapshot(name) is None, "Rehearsal pin collided before creation")
    subprocess.run([*prefix, "pin", platform.CACHE_NAME, name, pair, "--keep-days", str(KEEP_DAYS)],
                   env=env, stdin=subprocess.DEVNULL, check=True, timeout=60)
    verify_pin(pin_snapshot(name), name, pair)
    print(f"Verified the signed Nix closure and one-day Cachix pin {name} for {pair}", flush=True)


def build(repo, run, target, inputs, out, token):
    system = platform.SYSTEMS[target]
    native = target in native_targets(repo, run)
    require(platform.output("nix", "eval", "--raw", "--impure", "--expr", "builtins.currentSystem") == system,
            "Rehearsal requires a matching native runner")
    require(token, "Rehearsal cache writer token is missing")
    apply_seed(repo, run, inputs)
    directory = out / LAYOUT
    directory.mkdir(parents=True)
    binary = None
    if native:
        binary = platform.build_native_neo(repo, run.version, target, inputs, directory / "standalone", "neo-" + target)
    caches = candidate._registry()[1]["trusted_cache_keys"]
    with platform.build_platform(repo, run.source_sha, run.version, target, directory / "installer", binary) as built:
        local = platform.package_closure(built.roots, built.toolchain, system)
        publish(run, system, built, local, caches, token)
        platform.verify_clean_store(built.roots["pair"], local, system, caches, built.workspace)
        platform.smoke_package(repo, built.roots, built.toolchain, run.version, run.source_sha, target, built.workspace)
        if system == "x86_64-linux":
            platform.run_consumer_contract(repo, binary)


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
    args = parser.parse_args()
    repo = release.Repo()
    run = authorized_run(repo, os.environ)
    if args.command == "seed":
        freeze(repo, run, args.out)
    else:
        build(repo, run, args.target, args.inputs, args.out, token)


if __name__ == "__main__":
    main()
