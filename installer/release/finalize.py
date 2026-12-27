"""Recover a frozen handoff and reconcile its canonical GitHub release."""

import argparse
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
from tempfile import TemporaryDirectory
import zipfile

import assemble_candidate as assembly
import candidate
import finish_macos as mac
from finish_macos import read_json, require
import installer_platform as native
import rehearsal


TAG = re.compile(r"neo-v((?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*))")
DIGEST = re.compile(r"[0-9a-f]{64}")
CHECKSUMS = "SHA256SUMS"
MAC_SYSTEM = "aarch64-darwin"


def gh(*arguments, capture=False):
    return mac.execute("gh", *arguments, env=mac.github_environment(), capture=capture)


def records(endpoint):
    pages = mac.api(f"{endpoint}?per_page=100", paginate=True)
    return [record for page in pages for record in page]


def stable_releases(releases):
    return [row for row in releases if TAG.fullmatch(row["tag_name"]) and row["prerelease"] is False]


def release_version(release):
    return tuple(map(int, release["tag_name"].removeprefix("neo-v").split(".")))


def select_release(releases, revision):
    stable = stable_releases(releases)
    matching = [row for row in stable if row["target_commitish"] == revision]
    require(len(matching) == 1, "Expected one canonical release for the frozen revision")
    release, = matching
    previous = max((row for row in stable if not row["draft"] and row["id"] != release["id"]),
                   key=release_version, default=None)
    if previous is not None and release_version(previous) > release_version(release):
        return release, previous, "superseded"
    require(not release["draft"] or all(not row["draft"] or row["id"] == release["id"] for row in stable),
            "A competing stable draft is selected")
    return release, previous, "draft" if release["draft"] else "published"


def staging_release(releases, run):
    tag = f"neo-mac-handoff-{run['id']}"
    matching = [row for row in releases if row["tag_name"] == tag or (
        re.fullmatch(r"untagged-[0-9a-f]+", row["tag_name"])
        and re.fullmatch(rf"{tag} sha256:[0-9a-f]{{64}}", row["name"] or ""))]
    require(len(matching) <= 1, "Duplicate Mac staging drafts")
    if not matching:
        return None
    row, = matching
    require(row["draft"] is True and row["prerelease"] is False and row["target_commitish"] == run["head_sha"],
            "The Mac staging release is not a draft for the frozen revision")
    return row


def selected_mac_digest(staging, requested):
    tag = staging["tag_name"]
    if staging["name"] == tag:
        return requested
    title = re.fullmatch(rf"{re.escape(tag)} sha256:([0-9a-f]{{64}})", staging["name"])
    require(title is not None, "The Mac staging draft has an invalid archive selection")
    return title[1]


def release_assets(release_id):
    rows = records(f"releases/{release_id}/assets")
    assets = {row["name"]: row for row in rows}
    require(len(assets) == len(rows), "Duplicate GitHub release assets")
    return assets


def unpack_mac(archive, destination):
    target = assembly.TARGETS[MAC_SYSTEM]
    expected = {f"neo-{target}", f"neo-installer-{target}", f"platform-{target}.json",
                f"receipt-{target}.json", f"reuse-{MAC_SYSTEM}.json", "PLATFORM-SHA256SUMS"}
    limits = candidate._registry()[1]["limits"]
    with zipfile.ZipFile(archive) as bundle:
        entries = bundle.infolist()
        require(len(entries) == len(expected) and {entry.filename for entry in entries} == expected,
                "Unexpected files in the staged Mac archive")
        destination.mkdir()
        for entry in entries:
            limit = limits["max_native_file_bytes" if entry.filename.startswith("neo-") else "max_metadata_file_bytes"]
            require(stat.S_IFMT(entry.external_attr >> 16) in (0, stat.S_IFREG) and 0 < entry.file_size <= limit,
                    f"Invalid staged Mac file {entry.filename}")
            with bundle.open(entry) as source, (destination / entry.filename).open("xb") as output:
                shutil.copyfileobj(source, output)


def download_mac(staging, digest, directory):
    filename, uploaded = mac.archive_asset(release_assets(staging["id"]).values(), digest)
    require(uploaded, "The staged Mac archive is missing or its digest changed")
    archive = directory / filename
    gh("release", "download", staging["tag_name"], "--repo", mac.REPOSITORY, "--pattern", filename,
       "--dir", directory)
    require(assembly.file_identity(archive)["sha256"] == digest, "Downloaded Mac archive differs from the submitted digest")
    unpack_mac(archive, directory / "platforms" / f"release-platform-{MAC_SYSTEM}")
    archive.unlink()


def recover(run_id, mac_digest, directory):
    require(run_id > 0 and DIGEST.fullmatch(mac_digest), "Expected a positive release run ID and a Mac archive SHA256")
    run = mac.api(f"actions/runs/{run_id}")
    mac.validate_run(run, run_id, True)
    mac.handoff_job(run)
    revision = run["head_sha"]
    releases = records("releases")
    release, previous, disposition = select_release(releases, revision)
    tag = release["tag_name"]
    result = {"release": release["id"], "tag": tag, "revision": revision, "version": tag.removeprefix("neo-v"), "run_id": run_id,
              "previous": previous["tag_name"] if previous else None, "disposition": disposition}
    if disposition == "superseded":
        return result
    staging = staging_release(releases, run)
    result["staging"] = staging["id"] if staging else None
    result["verify_only"] = staging is not None and staging["tag_name"].startswith("untagged-")
    if disposition == "published":
        return result
    require(release["name"] == f"{tag} (run {run_id})", "The canonical draft is reserved for a different Linux run")
    require(staging is not None, "The selected draft has no frozen Mac handoff")
    if result["verify_only"]:
        require(staging["name"] == f"neo-mac-handoff-{run_id} sha256:{mac_digest}",
                "The untagged Mac archive differs from the requested digest")
        result["mac_digest"] = mac_digest
    else:
        result["mac_digest"] = selected_mac_digest(staging, mac_digest)
    artifacts = mac.frozen_artifacts(run, datetime.now(timezone.utc))
    require(json.loads(staging["body"]) == artifacts, "Linux artifacts changed after the handoff")
    inputs = directory / "release-inputs"
    mac.download_artifact(artifacts["release-inputs"], inputs)
    plan = mac.validate_inputs(inputs, run, True)
    require(plan["version"] == result["version"], "Frozen version differs from the canonical release")
    require(release["body"].strip() == (inputs / "release-notes.md").read_text().strip(),
            "The canonical draft has different release notes")
    platforms = directory / "platforms"
    platforms.mkdir()
    for name in artifacts.keys() - {"release-inputs"}:
        mac.download_artifact(artifacts[name], platforms / name)
    download_mac(staging, result["mac_digest"], directory)
    return result


def assemble(directory, root):
    inputs = directory / "release-inputs"
    plan = read_json(inputs / "plan.json")
    commit = mac.execute("git", "hash-object", "-t", "commit", "-w", inputs / "commit-object", cwd=root, capture=True)
    require(commit == plan["change_source"], "Frozen verified source commit differs from the plan")
    assets = directory / "platform-assets"
    assets.mkdir()
    for system in assembly.TARGETS:
        rehearsal.collect(directory / "platforms" / f"release-platform-{system}", system, assets)
    distribution = directory / "release-assets"
    assembly.assemble(root, plan, inputs, distribution, assets)
    files = rehearsal.verify_bundle(distribution, plan)
    (distribution / CHECKSUMS).write_text("".join(f"{files[name]}  {name}\n" for name in sorted(files)))


def verify_signed_roots(distribution, source, openssl):
    table = read_json(distribution / "closures.json")
    manifest = read_json(distribution / "release-manifest.json")
    roots = {f"{system}/{role}": path for system, roles in table["roots"].items() for role, path in roles.items()}
    for system, receipt in manifest["reuse"].items():
        toolchain, = (row["release"]["outPath"] for row in receipt["outputs"] if row["attr"] == "neo-toolchain")
        roots[f"{system}/toolchain"] = toolchain
    rows = {row["store_path"]: row for row in table["paths"]}
    metadata = {path: {"narHash": rows[path]["nar_hash"], "narSize": rows[path]["nar_size"],
                       "references": rows[path]["references"]} for path in roots.values()}
    caches = candidate.active_build_caches((source / "flake.nix").read_bytes(), candidate._registry()[1])
    require(len(metadata) == 4 * len(assembly.TARGETS), "The release does not have twelve distinct signed roots")
    native.closure_rows(metadata, roots, caches, openssl)


def select_mac_archive(info):
    stage_id = info["staging"]
    stage = mac.api(f"releases/{stage_id}")
    run = {"id": info["run_id"], "head_sha": info["revision"]}
    require(staging_release([stage], run) is not None, "The Mac staging draft changed")
    digest = info["mac_digest"]
    if info["verify_only"]:
        require(stage["name"] == f"neo-mac-handoff-{info['run_id']} sha256:{digest}",
                "The selected Mac staging draft changed")
        return
    require(selected_mac_digest(stage, digest) == digest, "A different Mac archive was selected during finalization")
    title = f"{stage['tag_name']} sha256:{digest}"
    if stage["name"] == stage["tag_name"]:
        gh("api", "--method", "PATCH", f"repos/{mac.REPOSITORY}/releases/{stage_id}", "-f", f"tag_name={stage['tag_name']}",
           "-f", f"name={title}", capture=True)
        require(mac.api(f"releases/{stage_id}")["name"] == title, "GitHub did not persist the verified Mac archive selection")


def upload_distribution(info, distribution):
    release = mac.api(f"releases/{info['release']}")
    require(release["tag_name"] == info["tag"] and release["target_commitish"] == info["revision"]
            and release["draft"] is True and release["prerelease"] is False, "The canonical draft changed before upload")
    expected = {path.name: "sha256:" + assembly.file_identity(path)["sha256"] for path in distribution.iterdir()}
    if info.get("verify_only"):
        select_mac_archive(info)
        verify_assets(info, expected)
        return
    assets = release_assets(info["release"])
    require(assets.keys() <= expected.keys(), "The canonical draft has unexpected assets")
    for name, row in assets.items():
        require(row["state"] == "starter" or (row["state"] == "uploaded" and row.get("digest") == expected[name]),
                f"The canonical draft has conflicting bytes for {name}")
    select_mac_archive(info)
    for name, row in assets.items():
        if row["state"] == "starter":
            gh("api", "--method", "DELETE", f"repos/{mac.REPOSITORY}/releases/assets/{row['id']}")
            expected_path = distribution / name
            gh("release", "upload", info["tag"], expected_path, "--repo", mac.REPOSITORY)
    missing = [distribution / name for name in sorted(expected.keys() - assets.keys())]
    if missing:
        gh("release", "upload", info["tag"], *missing, "--repo", mac.REPOSITORY)
    verify_assets(info, expected)


def verify_assets(info, expected):
    assets = release_assets(info["release"])
    require(assets.keys() == expected.keys() and all(row["state"] == "uploaded" and row.get("digest") == expected[name]
                for name, row in assets.items()), "GitHub release asset digests differ from the verified distribution")


def recover_published(info, distribution):
    gh("release", "download", info["tag"], "--repo", mac.REPOSITORY, "--pattern", "*", "--dir", distribution)
    core_bytes = (distribution / "candidate.json").read_bytes()
    core = json.loads(core_bytes)
    require(core["version"] == info["version"] and core["context"]["kind"] == "release"
            and core["context"]["build_revision"] == info["revision"], "Published candidate is not this frozen release")
    checksums = (distribution / CHECKSUMS).read_bytes()
    manifest = read_json(distribution / "release-manifest.json")
    plan = manifest["plan"]
    require(plan["version"] == info["version"] and plan["build_revision"] == info["revision"]
            and plan["change_source"] == core["context"]["change_source"], "Published manifest is not this frozen release")
    with TemporaryDirectory(dir=distribution.parent) as directory:
        candidate_assets = Path(directory)
        for path in distribution.iterdir():
            if path.name != CHECKSUMS:
                os.link(path, candidate_assets / path.name)
        files = rehearsal.verify_bundle(candidate_assets, plan)
        (candidate_assets / "release-bundle.zip").unlink()
        (candidate_assets / "release-manifest.json").unlink()
        (candidate_assets / "candidate.locator").unlink()
        candidate.parse_candidate(core_bytes, candidate_assets)
    require(checksums == "".join(f"{files[name]}  {name}\n" for name in sorted(files)).encode(),
            "Published checksums differ from the distribution")
    expected = {name: "sha256:" + digest for name, digest in files.items()}
    expected[CHECKSUMS] = "sha256:" + assembly.file_identity(distribution / CHECKSUMS)["sha256"]
    verify_assets(info, expected)


def cleanup(info, run_id):
    if info["staging"] is None:
        return
    release = mac.api(f"releases/{info['release']}")
    require(release["tag_name"] == info["tag"] and release["target_commitish"] == info["revision"]
            and release["draft"] is False and release["prerelease"] is False, "The canonical release is not published")
    staging = mac.api(f"releases/{info['staging']}")
    staging_release([staging], {"id": run_id, "head_sha": info["revision"]})
    require(staging["tag_name"] == f"neo-mac-handoff-{run_id}", "Refusing to delete an unexpected stage")
    gh("api", "--method", "DELETE", f"repos/{mac.REPOSITORY}/releases/{info['staging']}")


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    recover_args = commands.add_parser("recover")
    recover_args.add_argument("run_id", type=int)
    recover_args.add_argument("mac_digest")
    recover_args.add_argument("directory", type=Path)
    assemble_args = commands.add_parser("assemble")
    assemble_args.add_argument("directory", type=Path)
    assemble_args.add_argument("root", type=Path)
    signed_args = commands.add_parser("verify-signed-roots")
    signed_args.add_argument("distribution", type=Path)
    signed_args.add_argument("root", type=Path)
    signed_args.add_argument("openssl", type=Path)
    for command in ("upload", "readback", "cleanup"):
        command_args = commands.add_parser(command)
        command_args.add_argument("state", type=Path)
        if command == "cleanup":
            command_args.add_argument("run_id", type=int)
        else:
            command_args.add_argument("distribution", type=Path)
    args = parser.parse_args(argv)
    if args.command == "recover":
        print(json.dumps(recover(args.run_id, args.mac_digest, args.directory)))
    elif args.command == "assemble":
        assemble(args.directory, args.root)
    elif args.command == "verify-signed-roots":
        verify_signed_roots(args.distribution, args.root, args.openssl)
    elif args.command == "upload":
        upload_distribution(read_json(args.state), args.distribution)
    elif args.command == "readback":
        recover_published(read_json(args.state), args.distribution)
    elif args.command == "cleanup":
        cleanup(read_json(args.state), args.run_id)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, KeyError, OSError, zipfile.BadZipFile, subprocess.CalledProcessError) as error:
        sys.exit(f"Release finalization failed: {error}")
