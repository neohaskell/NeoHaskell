"""Verify the frozen handoff in a disposable distribution directory."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import tempfile
from threading import Event
import time
import zipfile

import assemble_candidate as assembly
import candidate
import installer_platform as native


def verify_signatures(report, openssl, verification):
    key = report["rehearsal_key"]
    name, raw = candidate._split_key(key)
    if name != "rehearsal-1" or len(raw) != 32:
        raise ValueError("Expected a disposable rehearsal key")

    def verify(row):
        location, = row["locations"]
        signature, = location["signatures"]
        if location["cache"] != candidate.REHEARSAL_CACHE or not signature.startswith("rehearsal-1:"):
            raise ValueError("Expected an isolated rehearsal signature")
        metadata = {"narHash": row["nar_hash"], "narSize": row["nar_size"], "references": row["references"]}
        native.verify_metadata_signature(openssl, row["store_path"], metadata, key, [signature], verification)

    with ThreadPoolExecutor(max_workers=native.METADATA_WORKERS) as pool:
        for _ in pool.map(verify, report["paths"]):
            pass


def collect(directory, system, assets):
    target = assembly.TARGETS[system]
    names = {f"neo-installer-{target}", f"platform-{target}.json", f"reuse-{system}.json"}
    if target in candidate.contract_registry_projection()["resolved"]["native_neo"]["targets"]:
        names.update({f"neo-{target}", f"receipt-{target}.json"})
    if system == "x86_64-linux":
        names.add("consumer.json")
    if ({p.name for p in directory.iterdir()} != names | {"PLATFORM-SHA256SUMS"}
            or any(p.is_symlink() or not p.is_file() for p in directory.iterdir())):
        raise ValueError("Unexpected platform files for " + system)
    prefix = "./" if system.endswith("-linux") else ""
    hashes = {name: assembly.file_identity(directory / name)["sha256"] for name in sorted(names)}
    expected = [f"{digest}  {prefix}{name}" for name, digest in hashes.items()]
    checksums = directory / "PLATFORM-SHA256SUMS"
    if sorted(checksums.read_text().splitlines()) != sorted(expected):
        raise ValueError("Platform checksums differ for " + system)
    for name in names:
        os.link(directory / name, assets / name)
    return assembly.file_identity(checksums)["sha256"]


def verify_bundle(directory, plan):
    bundle = directory / "release-bundle.zip"
    manifest = json.loads((directory / "release-manifest.json").read_bytes())
    files = {path.name: assembly.file_identity(path)["sha256"] for path in directory.iterdir()}
    contents = {k: v for k, v in files.items() if k != bundle.name}
    if (manifest["plan"] != plan or manifest["revision"] != plan["build_revision"]
            or manifest["assets"] != {k: v for k, v in contents.items() if k != "release-manifest.json"}):
        raise ValueError("Manifest differs from the frozen distribution")
    with zipfile.ZipFile(bundle) as archive:
        if sorted(archive.namelist()) != sorted(contents) or any(
                candidate._sha256(archive.read(name)) != digest for name, digest in contents.items()):
            raise ValueError("Bundle differs from the verified assets")
    return files


def rehearse(root, inputs, platforms, openssl):
    if (inputs / "publish").read_text().strip() != "false":
        raise ValueError("Expected a nonpublishing handoff")
    plan = json.loads((inputs / "plan.json").read_bytes())
    with tempfile.TemporaryDirectory(dir=platforms.parent) as scratch:
        assets = Path(scratch) / "assets"
        assets.mkdir()
        distribution = Path(scratch) / "distribution"
        hashes = {system: collect(platforms / ("release-platform-" + system), system, assets)
                  for system in assembly.TARGETS}
        verification = native.MetadataVerification(scratch, time.monotonic() + native.METADATA_STAGE_TIMEOUT, Event())
        for target in assembly.TARGETS.values():
            report = json.loads((assets / f"platform-{target}.json").read_bytes())
            verify_signatures(report, openssl, verification)
        assembly.assemble(root, plan, inputs, distribution, assets, rehearsal=True)
        return {"plan": plan, "platform_checksums": hashes, "assets": verify_bundle(distribution, plan),
                "cache": candidate.REHEARSAL_CACHE}


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--inputs", type=Path, required=True)
    parser.add_argument("--platforms", type=Path, required=True)
    parser.add_argument("--openssl", type=Path, required=True)
    parser.add_argument("--receipt", type=Path, required=True)
    args = parser.parse_args()
    result = rehearse(Path.cwd(), args.inputs, args.platforms, args.openssl)
    args.receipt.write_bytes(candidate.canonical_json(result))
