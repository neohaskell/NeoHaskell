"""Build, test and upload the Mac tools for a frozen release run."""
import argparse
from contextlib import contextmanager
import fcntl
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tempfile

import assemble_candidate

REPOSITORY = "neohaskell/NeoHaskell"
REMOTE = "https://github.com/neohaskell/NeoHaskell.git"
SYSTEM = "aarch64-darwin"
TARGET = "aarch64-apple-darwin"
RUST = "1.94.0"
CACHE = Path.home() / "Library/Caches/NeoHaskell/macos-release"
SHA = re.compile(r"[0-9a-f]{40}")


def require(condition, message):
    if not condition:
        raise ValueError(message)


def read_json(path):
    return json.loads(path.read_bytes())


def files(directory):
    result = {}
    for path in sorted(directory.iterdir()):
        require(path.is_file() and not path.is_symlink(), f"Expected a regular file at {path}")
        result[path.name] = assemble_candidate.file_identity(path)["sha256"]
    return result


def clean_environment():
    allowed = {"PATH", "HOME", "USER", "LOGNAME", "TMPDIR", "LANG", "LC_ALL", "TERM", "SHELL"}
    return {key: value for key, value in os.environ.items() if key in allowed}


def github_environment():
    env = clean_environment()
    for key in ("GH_TOKEN", "GITHUB_TOKEN", "GH_CONFIG_DIR"):
        if key in os.environ:
            env[key] = os.environ[key]
    return env


def execute(*args, cwd=None, env=None, capture=False):
    result = subprocess.run([str(arg) for arg in args], cwd=cwd, env=env or clean_environment(),
                            check=True, stdout=subprocess.PIPE if capture else None, text=capture)
    return result.stdout.strip() if capture else None


def api(endpoint):
    return json.loads(execute("gh", "api", f"repos/{REPOSITORY}/{endpoint}", env=github_environment(), capture=True))


def validate_run(run, run_id, publish):
    require(run.get("id") == run_id and run.get("status") == "completed" and run.get("conclusion") == "success",
            "The selected Linux release run must have completed successfully")
    require(run.get("path") == ".github/workflows/release.yml"
            and run.get("head_repository", {}).get("full_name", "").lower() == REPOSITORY.lower(),
            "The run did not originate from the repository release workflow")
    require(isinstance(run.get("head_sha"), str) and SHA.fullmatch(run["head_sha"]), "Invalid run revision")
    branch, event = run.get("head_branch", ""), run.get("event")
    main = event == "workflow_dispatch" and branch == "main"
    require(main or (event == "push" and re.fullmatch(r"release-rehearsal/[A-Za-z0-9._/-]+", branch)),
            "Only main dispatches and release rehearsal pushes are supported")
    require(not publish or main, "Publication requires an intentional main release run")


def validate_inputs(inputs, run, publish):
    plan = read_json(inputs / "plan.json")
    require(plan["build_revision"] == run["head_sha"], "Frozen plan revision differs from the selected run")
    require(isinstance(plan["change_source"], str) and SHA.fullmatch(plan["change_source"]), "Invalid verified source")
    intent = (inputs / "publish").read_text().strip()
    require(intent in ("true", "false"), "Invalid frozen publication intent")
    require(not publish or intent == "true", "This handoff did not authorize publication")
    return plan


def verify_toolchain(toolchain, env):
    tools = toolchain / "bin"
    for name in ("ghc", "cabal"):
        version = execute(tools / name, "--numeric-version", env=env, capture=True)
        require(re.fullmatch(r"[0-9]+(?:\.[0-9]+)+", version), f"Invalid {name} version in {toolchain}")
    hls = tools / "haskell-language-server"
    if os.path.lexists(hls) or os.path.lexists(tools / "haskell-language-server-wrapper"):
        execute("codesign", "--verify", "--strict", hls, env=env)


def native_build(checkout, inputs, out, work, plan, env):
    pair = work / "neo-pair"
    execute("python3", "-B", "installer/release/assemble_candidate.py", "stage", "--inputs", inputs, cwd=checkout, env=env)
    build_env = {**env, "RUSTUP_TOOLCHAIN": RUST, "NEO_SOURCE_REVISION": plan["build_revision"],
                 "CARGO_TARGET_DIR": str(work / "cargo")}
    cache = work / "native"
    identity = {"plan": plan, "inputs": files(inputs), "rust": RUST}
    if cache.exists():
        receipt = read_json(cache / "receipt.json")
        require(receipt["identity"] == identity, "Cached Mac build belongs to different frozen inputs")
        require(receipt["files"] == files(cache / "binaries"), "Cached Mac binaries were changed")
        require(pair.resolve(strict=True).as_posix() == receipt["pair"], "Cached Mac package pair changed")
        shutil.copytree(cache / "binaries", out)
        for path in out.iterdir():
            if path.suffix != ".json":
                path.chmod(0o755)
        print("Reusing the verified native Mac build", flush=True)
        return pair, build_env
    out.mkdir()
    execute("python3", "-B", "installer/release/reuse_outputs.py", "--system", SYSTEM,
            "--inputs", inputs, "--pair", pair, "--receipt", out / f"reuse-{SYSTEM}.json", cwd=checkout, env=env)
    execute("rustup", "toolchain", "install", RUST, "--profile", "minimal", "--target", TARGET, env=env)
    execute("cargo", "build", "--release", "--locked", "--manifest-path", "neo/Cargo.toml", "--target", TARGET,
            "--package", "neo-lifecycle", "--bin", "neo-installer", cwd=checkout, env=build_env)
    installer = out / f"neo-installer-{TARGET}"
    shutil.copyfile(work / "cargo" / TARGET / "release/neo-installer", installer)
    binary = out / f"neo-{TARGET}"
    shutil.copyfile(pair / "bin/neo", binary)
    binary.chmod(0o755)
    installer.chmod(0o755)
    linkage = execute("otool", "-L", binary, env=env, capture=True)
    for line in linkage.splitlines()[1:]:
        dependency = line.strip().split()[0]
        if re.fullmatch(r"/nix/store/[^/]+-libiconv-[^/]+/lib/libiconv\.2\.dylib", dependency):
            execute("install_name_tool", "-change", dependency, "/usr/lib/libiconv.2.dylib", binary, env=env)
    for path, identifier in ((installer, "neo-installer"), (binary, "neo")):
        execute("codesign", "--force", "--sign", "-", "--timestamp=none", "--options", "runtime,library",
                "--identifier", "org.neohaskell." + identifier, path, env=env)
        execute("codesign", "--verify", "--strict", path, env=env)
        require("/nix/store/" not in execute("otool", "-l", path, env=env, capture=True),
                f"Native binary references the Nix store at {path}")
    toolchain = (pair / "share/neohaskell/toolchain").resolve(strict=True)
    verify_toolchain(toolchain, env)
    execute("sh", "infra/cicd/smoke-consumer.sh", binary, cwd=checkout,
            env={**build_env, "EXPECTED_TOOLCHAIN": str(toolchain)})
    with tempfile.TemporaryDirectory(prefix="native-", dir=work) as temporary:
        saved = Path(temporary) / "complete"
        saved.mkdir()
        shutil.copytree(out, saved / "binaries")
        assemble_candidate.write_metadata(saved, "receipt.json", {"identity": identity, "files": files(out),
                                                                 "pair": pair.resolve(strict=True).as_posix()})
        saved.rename(cache)
    return pair, build_env


def verify_mac(checkout, inputs, out, pair, env, publish):
    command = ["python3", "-B", "installer/release/installer_platform.py", "--target", TARGET,
               "--out", out, "--pair", pair, "--inputs", inputs]
    if publish:
        openssl = execute("nix", "build", "--accept-flake-config", "--no-link", "--print-out-paths",
                          f".#legacyPackages.{SYSTEM}.openssl.bin", cwd=checkout, env=env, capture=True)
        command += ["--openssl", str(Path(openssl) / "bin/openssl")]
        env = {**env, "CACHIX_AUTH_TOKEN": os.environ["CACHIX_AUTH_TOKEN"]}
    execute(*command, cwd=checkout, env=env)
    (out / "PLATFORM-SHA256SUMS").write_text("".join(f"{value}  {name}\n" for name, value in files(out).items()
                                                               if name != "PLATFORM-SHA256SUMS"))


@contextmanager
def exclusive(work):
    work.mkdir(parents=True, exist_ok=True, mode=0o700)
    with (work / "lock").open("w") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise ValueError("Another finalizer is running for this release") from None
        yield


def upload(plan, out, run_id):
    tag = "neo-v" + plan["version"]
    release = json.loads(execute("gh", "release", "view", tag, "--repo", REPOSITORY, "--json",
                                 "databaseId,isDraft,isPrerelease,targetCommitish", env=github_environment(), capture=True))
    require(release["isDraft"] is True and release["isPrerelease"] is False
            and release["targetCommitish"] == plan["build_revision"],
            "The existing draft release has a different revision or publication policy")
    execute("gh", "release", "upload", tag, *sorted(out.iterdir()), "--repo", REPOSITORY, "--clobber",
            env=github_environment())
    expected = files(out)
    assets = api(f"releases/{release['databaseId']}/assets?per_page=100")
    for name, value in expected.items():
        matches = [row for row in assets if row["name"] == name]
        require(len(matches) == 1 and matches[0].get("digest") == "sha256:" + value
                and matches[0]["state"] == "uploaded", "Uploaded Mac asset differs from the verified file " + name)
    execute("gh", "workflow", "run", "release.yml", "--repo", REPOSITORY, "--ref", "main",
            "-f", f"finish_run={run_id}", "-f", "publish=true",
            "-f", "mac_sha256=" + expected["PLATFORM-SHA256SUMS"], env=github_environment())


def finish(run_id, publish):
    require(platform.system() == "Darwin" and platform.machine() == "arm64", "Run this command on an Apple silicon Mac")
    if publish:
        require(bool(os.environ.get("CACHIX_AUTH_TOKEN")), "Set CACHIX_AUTH_TOKEN for explicit publication")
    run = api(f"actions/runs/{run_id}")
    validate_run(run, run_id, publish)
    work = CACHE / str(run_id)
    with exclusive(work), tempfile.TemporaryDirectory(prefix="attempt-", dir=work) as temporary:
        attempt = Path(temporary)
        inputs = attempt / "release-inputs"
        execute("gh", "run", "download", str(run_id), "--repo", REPOSITORY, "--name", "release-inputs",
                "--dir", inputs, env=github_environment())
        plan = validate_inputs(inputs, run, publish)
        checkout = attempt / "source"
        env = clean_environment()
        execute("git", "clone", "--no-checkout", "--", REMOTE, checkout, env=env)
        execute("git", "fetch", "origin", plan["build_revision"], cwd=checkout, env=env)
        execute("git", "checkout", "--detach", plan["build_revision"], cwd=checkout, env=env)
        require(execute("git", "rev-parse", "HEAD", cwd=checkout, capture=True) == plan["build_revision"],
                "Checkout differs from frozen revision")
        source = execute("git", "hash-object", "-t", "commit", "-w", inputs / "commit-object", cwd=checkout, capture=True)
        require(source == plan["change_source"], "Verified source commit object digest differs")
        require(execute("git", "rev-parse", source + "^{tree}", cwd=checkout, capture=True)
                == execute("git", "rev-parse", "HEAD^{tree}", cwd=checkout, capture=True),
                "Verified source tree differs from build revision")
        execute("python3", "-B", "installer/release/assemble_candidate.py", "validate", "--inputs", inputs,
                cwd=checkout, env=env)
        if run["event"] == "push":
            execute("nix", "flake", "prefetch",
                    f"git+https://github.com/neohaskell/neohaskell.git?ref=refs/heads/{run['head_branch']}&rev={plan['build_revision']}",
                    cwd=checkout, env=env)
        out = attempt / "macos"
        pair, build_env = native_build(checkout, inputs, out, work, plan, env)
        verify_mac(checkout, inputs, out, pair, build_env, publish)
        destination = work / ("publish-macos" if publish else "rehearsal-macos")
        if destination.exists():
            shutil.rmtree(destination)
        shutil.copytree(out, destination)
        if publish:
            upload(plan, destination, run_id)
        print(f"Verified Mac outputs saved to {destination}")
        if publish:
            print("Uploaded Mac outputs and requested GitHub release completion")


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("run_id", type=int)
    parser.add_argument("--publish", action="store_true", help="Upload verified Mac files and request GitHub completion")
    args = parser.parse_args(argv)
    require(args.run_id > 0, "Expected a positive GitHub run ID")
    finish(args.run_id, args.publish)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, KeyError, OSError, subprocess.CalledProcessError) as error:
        print(f"Mac release finalization failed: {error}", file=sys.stderr)
        raise SystemExit(1)
