"""Assemble the installer release from immutable preparation inputs and native build reports."""
import argparse
import hashlib
import json
import re
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import zipfile

import candidate
import product


TARGETS = {
    "aarch64-darwin": "aarch64-apple-darwin",
    "aarch64-linux": "aarch64-unknown-linux-gnu",
    "x86_64-linux": "x86_64-unknown-linux-gnu",
}
STARTER = {"flake": "flake.nix", "lock": "flake.lock", "cabal_project": "cabal.project"}


def file_identity(path):
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return {"name": path.name, "sha256": digest.hexdigest(), "size": path.stat().st_size}


def write_metadata(directory, name, value):
    path = directory / name
    path.write_bytes(candidate.canonical_json(value))
    return file_identity(path)


def release_plan(root, source, revision, version):
    product.version(version)
    limits = candidate._registry()[1]["limits"]
    source_tree, _ = candidate._git_tree(root, source, limits)
    revision_tree, _ = candidate._git_tree(root, revision, limits)
    if source_tree != revision_tree:
        raise ValueError("The merge-group and main source trees differ")
    identity = {
        "change_source": source,
        "build_revision": revision,
        "version": version,
        "contract_registry_sha256": candidate.contract_registry_sha256(),
    }
    return {**identity, "id": candidate._canonical_digest(identity)}


def seed(root, plan, directory):
    directory.mkdir()
    revision = plan["build_revision"]
    with tempfile.TemporaryDirectory() as temporary:
        starter = Path(temporary) / "starter"
        shutil.copytree(root / "neo/starter", starter)
        flake = starter / "flake.nix"
        flake.write_text(re.sub(r'(neohaskellCommit = ")[0-9a-f]{40}', r"\g<1>" + revision,
                               re.sub(r"(?<=\?rev=)[0-9a-f]{40}", revision, flake.read_text())))
        project = starter / "cabal.project"
        project.write_text(re.sub(r"(?m)^(\s*tag:\s*)[0-9a-f]{40}", r"\g<1>" + revision, project.read_text()))
        subprocess.run(["nix", "flake", "update", "neohaskell"], cwd=starter, check=True)
        for name in STARTER.values():
            shutil.copyfile(starter / name, directory / ("neo-starter-" + name))
    locked = json.loads((directory / "neo-starter-flake.lock").read_bytes())["nodes"]["neohaskell"]["locked"]
    write_metadata(directory, "neo-compatibility.json", {
        "schema": "neo-compat/v1", "neo_version": plan["version"],
        "neohaskell": {"repo": locked["url"], "ref": locked.get("ref", "main"), "source_revision": revision},
    })
    release_inputs(root, plan, revision, directory, candidate._registry()[1])
    write_metadata(directory, "plan.json", plan)


def stage(root, plan, directory):
    revision = plan["build_revision"]
    if candidate._git(root, "rev-parse", "HEAD").decode().strip() != revision:
        raise ValueError("Build checkout differs from the verified main commit")
    registry = candidate._registry()[1]
    _, index = candidate._git_tree(root, revision, registry["limits"])
    version_files = candidate.version_overlays(root, index, plan["version"])
    starter_files = {registry["source_inputs"]["build"]["starter"][role]:
                     (directory / ("neo-starter-" + name)).read_bytes() for role, name in STARTER.items()}
    candidate._validate_release_starter(root, index, revision, starter_files)
    for path, data in {**version_files, **starter_files}.items():
        (root / path).write_bytes(data)


def release_inputs(root, plan, revision, directory, registry):
    source = plan["change_source"]
    inputs = registry["source_inputs"]
    source_tree, source_index = candidate._git_tree(root, source, registry["limits"])
    prep_tree, prep_index = candidate._git_tree(root, revision, registry["limits"])
    recipe_digest, _ = candidate._source_inputs(root, source_index, candidate.PRODUCER_RECIPE)
    version_files = candidate.version_overlays(root, prep_index, plan["version"])
    starter_files = {}
    starter = {}
    for role, name in STARTER.items():
        raw = (directory / ("neo-starter-" + name)).read_bytes()
        starter_files[inputs["build"]["starter"][role]] = raw
        starter[role + "_sha256"] = candidate._sha256(raw)
    candidate._validate_release_starter(root, prep_index, revision, starter_files)
    overlays = {**version_files, **starter_files}
    lock = json.loads(starter_files[inputs["build"]["starter"]["lock"]])
    framework = lock["nodes"]["neohaskell"]["locked"]
    starter.update(framework_revision=framework["rev"], framework_nar_hash=framework["narHash"])
    build = {"recipe_set_sha256": recipe_digest, "starter": starter}
    for field in ("flake_lock", "cargo_lock"):
        build[field + "_sha256"] = candidate._sha256(
            candidate._tree_file(root, prep_index, inputs["build"][field], overlays))
    context = {
        "kind": "release", "change_source": source, "build_revision": revision,
        "plan_id": plan["id"], "source_tree_sha256": candidate._tree_digest(source_tree),
        "build_tree_sha256": candidate._tree_digest(candidate._overlay_tree_bytes(prep_tree, overlays)),
        "seed_receipt_sha256": candidate._canonical_digest({
            "schema_version": 1, "plan_id": plan["id"], "build_revision": revision, **starter}),
    }
    return context, build


def add_path(paths, row):
    path = row["store_path"]
    if path not in paths:
        paths[path] = row
        return
    existing = paths[path]
    if candidate._closure_identity(existing) != candidate._closure_identity(row):
        raise ValueError("Conflicting NAR metadata for " + path)
    if existing["locations"][0]["cache"] == candidate.REHEARSAL_CACHE:
        return
    locations = {}
    for location in existing["locations"] + row["locations"]:
        locations.setdefault(location["cache"], set()).update(location["signatures"])
    existing["locations"] = [{"cache": cache, "signatures": sorted(signatures)}
                             for cache, signatures in sorted(locations.items())]


def reachable(paths, root):
    result = set()
    pending = [root]
    while pending:
        path = pending.pop()
        if path not in result:
            result.add(path)
            if path not in paths:
                raise ValueError("Missing reference in platform closure: " + path)
            pending.extend(paths[path]["references"])
    return result


def read_platform_report(platforms, plan, revision, system, starter_hashes, registry, *, rehearsal=False):
    target = TARGETS[system]
    report = json.loads((platforms / f"platform-{target}.json").read_bytes())
    expected = {"attempt": plan["id"], "revision": revision, "version": plan["version"],
                "system": system, "target": target, "starter_hashes": starter_hashes}
    if any(report.get(key) != value for key, value in expected.items()):
        raise ValueError("Native build identity or starter inputs differ for " + system)
    if ("rehearsal_key" in report) != rehearsal:
        raise ValueError("Wrong cache evidence for " + system)
    primary = candidate.REHEARSAL_CACHE if rehearsal else "https://neohaskell.cachix.org"
    roots = report["roots"]
    if set(roots) != set(registry["roles"]["nix_packages"]["outputs"]):
        raise ValueError("Native build is missing package outputs for " + system)
    for path in roots.values():
        candidate._valid_store_path(path, registry["limits"])
    platform_paths = {row["store_path"]: row for row in report["paths"]}
    pair = roots["pair"]
    if len(platform_paths) != len(report["paths"]) or reachable(platform_paths, pair) != set(platform_paths):
        raise ValueError("Unexpected or duplicate closure path in native report for " + system)
    references = platform_paths[pair]["references"]
    if not {roots["neo"], roots["neoctl"]} <= set(references) or len(set(roots.values())) != len(roots):
        raise ValueError("Published pair has incorrect package members for " + system)
    toolchain = candidate._valid_store_path(report.get("toolchain"), registry["limits"])
    if (Path(toolchain).name.split("-", 1)[-1] != "neo-toolchain"
            or toolchain not in references
            or not any(location["cache"] == primary
                       for location in platform_paths[toolchain]["locations"])):
        raise ValueError("Missing or inconsistent published starter toolchain for " + system)
    return report, platform_paths


def build_manifest(root, plan, revision, directory, platforms, *, rehearsal):
    projection = candidate.contract_registry_projection()
    registry, resolved = projection["registry"], projection["resolved"]
    context, build = release_inputs(root, plan, revision, directory, registry)
    core = {
        "schema_version": 2, "version": plan["version"], "policy": registry["policy"],
        "contract_registry_sha256": candidate.contract_registry_sha256(),
        "context": context, "build_inputs": build,
        "native_installers": {}, "native_neo": {}, "bootstraps": {}, "packages": {},
        "auxiliary_assets": {name: file_identity(directory / name) for name in resolved["auxiliary_assets"]},
    }
    paths, roots, observations, reuse = {}, {}, {}, {}
    toolchains = set()
    starter_hashes = {name: build["starter"][role + "_sha256"] for role, name in STARTER.items()}
    for system in registry["roles"]["nix_packages"]["systems"]:
        target = TARGETS[system]
        report, platform_paths = read_platform_report(platforms, plan, revision, system, starter_hashes, registry,
                                                      rehearsal=rehearsal)
        reuse_receipt = json.loads((platforms / f"reuse-{system}.json").read_bytes())
        if (reuse_receipt["system"] != system or reuse_receipt["inputs"]["plan"] != plan
                or reuse_receipt["target"] != target
                or reuse_receipt["tree"] != candidate._git(root, "rev-parse", revision + "^{tree}").decode().strip()
                or reuse_receipt["inputs"]["starter"] != {role: starter_hashes[name] for role, name in STARTER.items()}):
            raise ValueError("Release reuse receipt differs from the frozen build for " + system)
        roots[system] = report["roots"]
        toolchain = report["toolchain"]
        released = {row["attr"]: row["release"] for row in reuse_receipt["outputs"]}
        for attr, path in {"neo": roots[system]["neo"], "neoctl": roots[system]["neoctl"],
                           "neo-pair": roots[system]["pair"], "neo-toolchain": toolchain}.items():
            info = platform_paths[path]
            if (released[attr]["outPath"], released[attr]["narHash"], released[attr]["narSize"]) != (
                    path, info["nar_hash"], info["nar_size"]):
                raise ValueError(f"Release reuse receipt disagrees with the verified NAR for {system} {attr}")
        reuse[system] = reuse_receipt
        if toolchain in toolchains:
            raise ValueError("Duplicate published starter toolchain for " + system)
        toolchains.add(toolchain)
        for row in platform_paths.values():
            add_path(paths, row)
        filenames = {"native-installer": "neo-installer-" + target}
        if target in resolved["native_neo"]["targets"]:
            filenames["native-neo"] = "neo-" + target
        roles = set(filenames) | {"nix-" + role for role in roots[system]}
        if set(report["observations"]) != roles or set(report["native"]) != set(filenames):
            raise ValueError("Native report has incorrect executable observations for " + system)
        for role, name in filenames.items():
            if role == "native-installer":
                shutil.copyfile(platforms / name, directory / name)
            identity = file_identity(directory / name)
            if report["native"][role] != identity:
                raise ValueError("Observed binary differs from release asset " + name)
            if role == "native-neo":
                observed = {"attempt": plan["id"], "revision": revision, "binary_hash": identity["sha256"]}
                receipt = {**observed, "target": target, "group": "platform", "native_verified": True,
                           "starter_hashes": starter_hashes}
                if (directory / f"receipt-{target}.json").read_bytes() != candidate.canonical_json(receipt):
                    raise ValueError("Native verification receipt differs for " + system)
                if system == "x86_64-linux" and (directory / "consumer.json").read_bytes() != candidate.canonical_json(
                        {**observed, "verified": True}):
                    raise ValueError("Consumer verification receipt differs for " + system)
            field = "native_installers" if role == "native-installer" else "native_neo"
            core[field][target] = {"file": identity}
        for role, observation in report["observations"].items():
            observations[(role, target if role in filenames else system)] = (system, observation)
    for system, outputs in roots.items():
        packages = {}
        for role, path in outputs.items():
            row = paths[path]
            packages[role] = {key: row[key] for key in ("store_path", "nar_hash", "nar_size")}
            packages[role]["closure_id"] = candidate._closure_digest(reachable(paths, path), paths)
        packages["pair"]["members"] = {name: outputs[name] for name in ("neo", "neoctl")}
        core["packages"][system] = packages
    core["closures"] = write_metadata(directory, "closures.json", {
        "schema_version": 1, "roots": roots, "paths": [paths[path] for path in sorted(paths)]})
    receipts = []
    for key, (entry, identity, _) in sorted(candidate._expected_output_receipts(core).items()):
        role, platform = key
        system, observation = observations[key]
        receipt = {"role": role, "platform": platform, "builder_system": system,
                   "version": plan["version"], "output_identity": identity,
                   "verification_observations": observation,
                   "context_sha256": candidate._canonical_digest(context),
                   "build_inputs_sha256": candidate._canonical_digest(build),
                   "source_tree_sha256": context["source_tree_sha256"],
                   "build_tree_sha256": context["build_tree_sha256"],
                   "producer_sha256": build["recipe_set_sha256"],
                   "recipe_set_sha256": build["recipe_set_sha256"]}
        entry["build_receipt_sha256"] = candidate._canonical_digest(receipt)
        receipts.append(receipt)
    core["build_receipts"] = write_metadata(directory, "build-receipts.json", {
        "schema_version": 1, "receipts": receipts})
    generator = root / registry["source_inputs"]["bootstrap_generator"]
    generate = [sys.executable, str(generator), "--version", plan["version"], "--output-dir", str(directory)]
    subprocess.run([*generate, "--artifacts-dir", str(directory)], check=True)
    english = file_identity(root / registry["source_inputs"]["english_resource"])["sha256"]
    recipe = file_identity(generator)["sha256"]
    for role, bootstrap in registry["roles"]["bootstraps"].items():
        core["bootstraps"][role] = {"file": file_identity(directory / bootstrap["filename"]),
                                    "generator_recipe_sha256": recipe, "english_source_sha256": english,
                                    "locator_input": bootstrap["locator_input"]}
    write_metadata(directory, "candidate.json", core)
    core_bytes = (directory / "candidate.json").read_bytes()
    if rehearsal:
        candidate.verify_rehearsal(core_bytes, directory, root)
    else:
        candidate.bind_source(candidate.parse_candidate(core_bytes, directory), root)
    subprocess.run([*generate, "--candidate-json", str(directory / "candidate.json")], check=True)
    return reuse


def assemble(root, plan, inputs, artifacts, platforms, *, rehearsal=False):
    revision = plan["build_revision"]
    if plan != release_plan(root, plan["change_source"], revision, plan["version"]):
        raise ValueError("Release inputs differ from the verified source plan")
    projection = candidate.contract_registry_projection()["resolved"]
    starter_assets = {"neo-starter-" + name for name in STARTER.values()} | {"neo-compatibility.json"}
    artifacts.mkdir()
    for name in projection["required_assets"]:
        producer = inputs if name in starter_assets else platforms
        shutil.copyfile(producer / name, artifacts / name)
    reuse = build_manifest(root, plan, revision, artifacts, platforms, rehearsal=rehearsal)
    write_metadata(artifacts, "release-manifest.json", {
        "plan": plan, "revision": revision, "reuse": reuse,
        "assets": {path.name: file_identity(path)["sha256"] for path in sorted(artifacts.iterdir())},
    })

    files = sorted(artifacts.iterdir())
    with zipfile.ZipFile(artifacts / "release-bundle.zip", "w", compression=zipfile.ZIP_STORED) as bundle:
        for path in files:
            entry = zipfile.ZipInfo(path.name)
            entry.external_attr = 0o100644 << 16
            bundle.writestr(entry, path.read_bytes())


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path.cwd())
    commands = parser.add_subparsers(dest="command", required=True)
    seed_args = commands.add_parser("seed")
    seed_args.add_argument("--source", required=True)
    seed_args.add_argument("--revision", required=True)
    seed_args.add_argument("--version", required=True)
    seed_args.add_argument("--inputs", type=Path, required=True)
    stage_args = commands.add_parser("stage")
    stage_args.add_argument("--inputs", type=Path, required=True)
    validate_args = commands.add_parser("validate")
    validate_args.add_argument("--inputs", type=Path, required=True)
    assemble_args = commands.add_parser("assemble")
    assemble_args.add_argument("--inputs", type=Path, required=True)
    assemble_args.add_argument("--artifacts", type=Path, required=True)
    assemble_args.add_argument("--platforms", type=Path, required=True)
    args = parser.parse_args()
    root = args.root.resolve()
    if args.command == "seed":
        seed(root, release_plan(root, args.source, args.revision, args.version), args.inputs)
    else:
        plan = json.loads((args.inputs / "plan.json").read_bytes())
        if args.command == "validate":
            if plan != release_plan(root, plan["change_source"], plan["build_revision"], plan["version"]):
                raise ValueError("Release inputs differ from the verified source plan")
            release_inputs(root, plan, plan["build_revision"], args.inputs, candidate._registry()[1])
        elif args.command == "stage":
            stage(root, plan, args.inputs)
        else:
            assemble(root, plan, args.inputs, args.artifacts, args.platforms)
