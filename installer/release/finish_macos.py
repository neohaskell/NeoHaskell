"""Rehearse all three platforms locally, or explicitly publish a frozen main release."""
import argparse
from contextlib import contextmanager
from datetime import datetime, timezone
import fcntl
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tempfile
import time
import zipfile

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


def api(endpoint, *, paginate=False):
    flags = ["--paginate", "--slurp"] if paginate else []
    return json.loads(execute("gh", "api", *flags, f"repos/{REPOSITORY}/{endpoint}",
                              env=github_environment(), capture=True))


def validate_run(run, run_id, publish):
    require(run.get("id") == run_id and run.get("path") == ".github/workflows/release.yml"
            and run.get("head_repository", {}).get("full_name", "").lower() == REPOSITORY.lower(),
            "The run did not originate from the repository release workflow")
    require(isinstance(run.get("head_sha"), str) and SHA.fullmatch(run["head_sha"]), "Invalid run revision")
    branch, event = run.get("head_branch", ""), run.get("event")
    main = branch == "main" and event in ("push", "workflow_dispatch")
    require(main or (event == "push" and re.fullmatch(r"release-rehearsal/[A-Za-z0-9._/-]+", branch)),
            "Expected a main release run or a release rehearsal push")
    require(not publish or main, "Publication requires a main release run")


def validate_inputs(inputs, run, publish):
    plan = read_json(inputs / "plan.json")
    require(plan["build_revision"] == run["head_sha"], "Frozen plan revision differs from the selected run")
    require(isinstance(plan["change_source"], str) and SHA.fullmatch(plan["change_source"]), "Invalid verified source")
    require(re.fullmatch(r"(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)", plan["version"]),
            "Invalid frozen release version")
    intent = (inputs / "publish").read_text().strip()
    require(intent in ("true", "false"), "Invalid frozen publication intent")
    require(not publish or intent == "true", "This handoff did not authorize publication")
    require(publish or intent == "false", "Expected a read-only release run")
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


def verify_mac(checkout, inputs, out, pair, env, openssl, publish):
    command = ["python3", "-B", "installer/release/installer_platform.py", "--target", TARGET,
               "--out", out, "--pair", pair, "--inputs", inputs]
    command += ["--openssl" if publish else "--rehearsal-openssl", openssl]
    if publish:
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
            raise ValueError("Another Mac command is running for this release") from None
        yield


def release_metadata(tag):
    return json.loads(execute("gh", "release", "view", tag, "--repo", REPOSITORY, "--json",
                              "databaseId,isDraft,isPrerelease,targetCommitish,body",
                              env=github_environment(), capture=True))


def published(plan):
    release = release_metadata("neo-v" + plan["version"])
    require(release["targetCommitish"] == plan["build_revision"] and release["isPrerelease"] is False
            and type(release["isDraft"]) is bool, "Release reservation differs from the frozen plan")
    if not release["isDraft"]:
        print(f"NeoHaskell {plan['version']} is already published at {plan['build_revision']}")
        return True
    return False


def validate_staging(release, revision, artifacts):
    require(release["isDraft"] is True and release["isPrerelease"] is False
            and release["targetCommitish"] == revision,
            "Mac staging draft differs from the frozen plan")
    require(json.loads(release["body"]) == artifacts, "Linux artifacts differ from the frozen handoff")
    require(type(release["databaseId"]) is int and release["databaseId"] > 0, "Invalid Mac staging draft ID")


def mac_archive(out, archive):
    with zipfile.ZipFile(archive, "x") as bundle:
        for path in sorted(out.iterdir()):
            require(path.is_file() and not path.is_symlink(), f"Expected a regular file at {path}")
            with path.open("rb") as source, bundle.open(zipfile.ZipInfo(path.name), "w") as target:
                shutil.copyfileobj(source, target)
    digest = assemble_candidate.file_identity(archive)["sha256"]
    return archive.rename(archive.with_name(f"mac-{digest}.zip")), digest


def archive_asset(assets, digest):
    matches = [asset for asset in assets if re.fullmatch(rf"mac-{digest}(?:-[0-9]+)?[.]zip", asset["name"])]
    for asset in matches:
        if asset["state"] == "uploaded":
            require(asset.get("digest") == "sha256:" + digest, "Staged Mac archive differs from the verified archive")
            return asset["name"], True
    require(all(row["state"] == "starter" for row in matches), "Invalid Mac upload state")
    suffix = "-" + str(max(int(row["id"]) for row in matches)) if matches else ""
    return f"mac-{digest}{suffix}.zip", False


def staged_archive(release_id, digest):
    pages = api(f"releases/{release_id}/assets?per_page=100", paginate=True)
    return archive_asset((asset for page in pages for asset in page), digest)


def stage_archive(plan, run_id, out, attempt, artifacts):
    tag = f"neo-mac-handoff-{run_id}"
    if published(plan):
        return None
    archive, digest = mac_archive(out, attempt / "mac.zip")
    try:
        release = release_metadata(tag)
        validate_staging(release, plan["build_revision"], artifacts)
        name, uploaded = staged_archive(release["databaseId"], digest)
        if not uploaded:
            archive = archive.rename(archive.with_name(name))
            upload_error = None
            try:
                execute("gh", "release", "upload", tag, archive, "--repo", REPOSITORY, env=github_environment())
            except subprocess.CalledProcessError as error:
                upload_error = error
            _, uploaded = staged_archive(release["databaseId"], digest)
            if not uploaded and upload_error is not None:
                raise upload_error
            require(uploaded, "Missing completed Mac upload")
    except subprocess.CalledProcessError:
        if published(plan):
            return None
        raise
    return digest


def request_completion(run_id, digest, hosted):
    if hosted:
        with Path(os.environ["GITHUB_OUTPUT"]).open("a") as output:
            print(f"mac_sha256={digest}", file=output)
        return
    execute("gh", "workflow", "run", "release.yml", "--repo", REPOSITORY, "--ref", "main",
            "-f", f"finish_run={run_id}", "-f", "publish=true",
            "-f", f"mac_sha256={digest}", env=github_environment())


def timestamp(value):
    return datetime.fromisoformat(value.replace("Z", "+00:00"))


def handoff_job(run):
    pages = api(f"actions/runs/{run['id']}/jobs?filter=all&per_page=100", paginate=True)
    jobs = [job for page in pages for job in page["jobs"] if job["name"] == "Prepare the Mac command"
            and job["run_id"] == run["id"] and job["head_sha"] == run["head_sha"]
            and job["status"] == "completed" and job["conclusion"] == "success"]
    require(jobs, "Missing successful Linux handoff job for the frozen revision")
    return min(jobs, key=lambda job: timestamp(job["completed_at"]))


def frozen_artifacts(run, now):
    listing = api(f"actions/runs/{run['id']}/artifacts?per_page=100")
    result = {}
    names = ["release-inputs", *("release-platform-" + s for s in assemble_candidate.TARGETS if s != SYSTEM)]
    for name in names:
        matches = [artifact for artifact in listing["artifacts"] if artifact["name"] == name]
        require(len(matches) == 1, "Missing or duplicate artifact " + name)
        row = matches[0]
        require(row["expired"] is False and timestamp(row["expires_at"]) > now, "Expired artifact " + name)
        require(row["workflow_run"]["id"] == run["id"] and row["workflow_run"]["head_sha"] == run["head_sha"]
                and type(row["id"]) is int and re.fullmatch("sha256:[0-9a-f]{64}", row["digest"] or ""),
                "Invalid artifact identity for " + name)
        result[name] = {"id": row["id"], "digest": row["digest"]}
    return result


def download_artifact(artifact, destination):
    with tempfile.TemporaryFile() as archive:
        subprocess.run(["gh", "api", f"repos/{REPOSITORY}/actions/artifacts/{artifact['id']}/zip"],
                       env=github_environment(), check=True, stdout=archive)
        archive.seek(0)
        digest = hashlib.sha256()
        for block in iter(lambda: archive.read(1024 * 1024), b""):
            digest.update(block)
        require("sha256:" + digest.hexdigest() == artifact["digest"], "Artifact digest differs for " + destination.name)
        destination.mkdir()
        with zipfile.ZipFile(archive) as bundle:
            for entry in bundle.infolist():
                require(re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9_.-]*", entry.filename), "Invalid artifact filename")
                with bundle.open(entry) as source, (destination / entry.filename).open("xb") as target:
                    shutil.copyfileobj(source, target)


def finish(run_id, publish, hosted=False):
    require(platform.system() == "Darwin" and platform.machine() == "arm64", "Run this command on an Apple silicon Mac")
    invoked = datetime.now(timezone.utc)
    started = time.monotonic()
    run = api(f"actions/runs/{run_id}")
    validate_run(run, run_id, publish)
    work = CACHE / str(run_id)
    with exclusive(work), tempfile.TemporaryDirectory(prefix="attempt-", dir=work) as temporary:
        attempt = Path(temporary)
        inputs = attempt / "release-inputs"
        artifacts = frozen_artifacts(run, invoked)
        handoff = timestamp(handoff_job(run)["completed_at"])
        frozen = work / ("frozen-artifacts.json" if publish else "rehearsal-inputs.json")
        if frozen.exists():
            require(read_json(frozen) == artifacts, "Linux artifacts changed since the first attempt")
        download_artifact(artifacts["release-inputs"], inputs)
        plan = validate_inputs(inputs, run, publish)
        if publish:
            if published(plan):
                return
            try:
                staging = release_metadata(f"neo-mac-handoff-{run_id}")
            except subprocess.CalledProcessError:
                if published(plan):
                    return
                raise
            validate_staging(staging, plan["build_revision"], artifacts)
            require(bool(os.environ.get("CACHIX_AUTH_TOKEN")), "Set CACHIX_AUTH_TOKEN for publication")
        else:
            platforms = attempt / "platforms"
            platforms.mkdir()
            for name, artifact in artifacts.items():
                if name != "release-inputs":
                    download_artifact(artifact, platforms / name)
        assemble_candidate.write_metadata(attempt, frozen.name, artifacts)
        (attempt / frozen.name).replace(frozen)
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
        if run["head_branch"] != "main":
            execute("nix", "flake", "prefetch",
                    f"git+https://github.com/neohaskell/neohaskell.git?ref=refs/heads/{run['head_branch']}&rev={plan['build_revision']}",
                    cwd=checkout, env=env)
        out = attempt / "macos" if publish else platforms / ("release-platform-" + SYSTEM)
        pair, build_env = native_build(checkout, inputs, out, work, plan, env)
        openssl = execute("nix", "build", "--accept-flake-config", "--no-link", "--print-out-paths",
                          f".#legacyPackages.{SYSTEM}.openssl.bin", cwd=checkout, env=env, capture=True)
        openssl = Path(openssl) / "bin/openssl"
        destination = work / ("publish-macos" if publish else "rehearsal-macos")
        receipt_name = destination.name + ".json"
        if destination.exists():
            expected = read_json(work / receipt_name)
            require(files(destination) == expected and all(expected.get(k) == v for k, v in files(out).items()),
                    "Cached Mac verification differs from the frozen build")
            shutil.copytree(destination, out, dirs_exist_ok=True)
        else:
            verify_mac(checkout, inputs, out, pair, build_env, openssl, publish)
            assemble_candidate.write_metadata(attempt, receipt_name, files(out))
            (attempt / receipt_name).replace(work / receipt_name)
            saved = attempt / "verified-macos"
            shutil.copytree(out, saved)
            saved.rename(destination)
        if not publish:
            verified = time.monotonic()
            receipt = attempt / "rehearsal.json"
            execute("python3", "-B", "installer/release/rehearsal.py", "--inputs", inputs, "--platforms", platforms,
                    "--openssl", openssl, "--receipt", receipt, cwd=checkout, env=env)
            assembled = time.monotonic()
            stages = {"start_to_handoff": (handoff - timestamp(run["created_at"])).total_seconds(),
                      "wait": (invoked - handoff).total_seconds(), "mac": verified - started,
                      "assembly": assembled - verified}
            result = {**read_json(receipt), "run_id": run_id, "artifacts": artifacts,
                      "milliseconds": {k: round(v * 1000) for k, v in stages.items()}}
            assemble_candidate.write_metadata(attempt, receipt.name, result)
            receipt.replace(work / receipt.name)
            print(f"Verified read-only distribution. Receipt saved to {work / receipt.name}")
        if publish:
            digest = stage_archive(plan, run_id, out, attempt, artifacts)
            if digest is not None:
                request_completion(run_id, digest, hosted)
                print(f"Staged verified Mac archive {digest}")
        print(f"Verified Mac outputs saved to {destination}")


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("run_id", type=int)
    parser.add_argument("--publish", action="store_true", help="Stage verified Mac files for GitHub completion")
    parser.add_argument("--hosted", action="store_true", help="Return the archive digest to the running workflow")
    args = parser.parse_args(argv)
    require(args.run_id > 0, "Expected a positive GitHub run ID")
    finish(args.run_id, args.publish, args.hosted)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, KeyError, OSError, zipfile.BadZipFile, subprocess.CalledProcessError) as error:
        print(f"Mac release finalization failed: {error}", file=sys.stderr)
        raise SystemExit(1)
