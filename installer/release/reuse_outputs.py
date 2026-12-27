"""Acquire matching protected queue outputs and realize the frozen release pair."""

import argparse
import json
from pathlib import Path
import re
import subprocess
import sys

import candidate
from assemble_candidate import STARTER, TARGETS, file_identity, write_metadata
from installer_platform import isolated_store_directory, output, path_info_args


ATTRS = ("neo", "neoctl", "neo-pair", "neo-toolchain", "neo.rustDeps")
EVAL_FLAGS = ("--accept-flake-config", "--no-update-lock-file")
ACQUIRE_FLAGS = ("--option", "max-jobs", "0", "--option", "builders", "",
                 "--option", "require-sigs", "true", "--option", "narinfo-cache-negative-ttl", "0")
BUILD_LINE = re.compile(r"building '(/nix/store/[^'/]+\.drv)'(?: on .+)?\.\.\.\n?")
COPY_LINE = re.compile(r"copying path '(/nix/store/[^'/]+)' from '[^']+'\.\.\.\n?")


def queue_outputs(inputs, plan, tree, system):
    receipt = inputs / "queue-outputs.json"
    if not receipt.exists():
        return {"status": "unavailable"}, {}
    evidence = json.loads(receipt.read_bytes())
    if (evidence["commit"] != plan["change_source"] or evidence["tree"] != tree
            or not re.fullmatch(r"[0-9]+", evidence["runId"]) or evidence["system"] not in TARGETS):
        raise ValueError("Queue output evidence differs from the verified release source")
    source = {key: evidence[key] for key in ("commit", "tree", "system", "runId")}
    if source["system"] != system:
        return {**source, "status": "other-system"}, {}
    rows = {row["attr"]: row for row in evidence["outputs"]}
    if len(rows) != len(evidence["outputs"]):
        raise ValueError("Queue output evidence contains duplicate attributes")
    return {**source, "status": "available"}, rows


def frozen_outputs(system):
    expression = '''pkgs: builtins.mapAttrs (_: x: { inherit (x) drvPath; path = x.outPath; }) {
      inherit (pkgs) neo neoctl neo-pair neo-toolchain;
      "neo.rustDeps" = pkgs.neo.rustDeps;
    }'''
    values = json.loads(output("nix", "eval", *EVAL_FLAGS, "--json", f".#packages.{system}", "--apply", expression))
    return {attr: {"drvPath": row["drvPath"], "outPath": row["path"]} for attr, row in values.items()}


def compare_outputs(release, queue):
    comparisons = []
    for attr in ATTRS:
        frozen = release[attr]
        published = queue.get(attr)
        differences = ([] if published is None else
                       [key for key in ("drvPath", "outPath") if frozen[key] != published[key]])
        status = "unavailable" if published is None else "different" if differences else "match"
        comparisons.append({"attr": attr, "queue": published, "release": frozen, "match": status,
                            "differentFields": differences})
    return comparisons


def verify_matches(matches, paths, metadata):
    if set(paths) != set(metadata):
        raise ValueError("Signed readback reported a different set of release paths")
    for row in matches:
        actual = metadata[row["release"]["outPath"]]
        if any(actual[key] != row["queue"][key] for key in ("narHash", "narSize")):
            raise ValueError(f"Queue NAR identity differs from signed readback for {row['attr']}")


def acquire_matches(matches, workspace):
    paths = sorted({row["release"]["outPath"] for row in matches})
    if not paths:
        return
    _, registry = candidate._registry()
    for path in paths:
        candidate._valid_store_path(path, registry["limits"])
    caches = candidate.active_build_caches(Path("flake.nix").read_bytes(), registry)
    trusted = " ".join(cache["key"] for cache in caches)
    substituters = " ".join(cache["cache"] for cache in caches)
    with isolated_store_directory(workspace) as directory:
        store = f"local?root={directory / 'store'}"
        subprocess.run(["nix", "build", "--store", store, "--no-link", *ACQUIRE_FLAGS,
                        "--option", "trusted-public-keys", trusted, "--option", "substituters", substituters,
                        *paths], check=True)
        verify_matches(matches, paths, json.loads(output(*path_info_args("--store", store, *paths))))
        subprocess.run(["nix", "copy", "--from", store, "--option", "require-sigs", "true",
                        "--option", "trusted-public-keys", trusted, *paths], check=True)
    verify_matches(matches, paths, json.loads(output(*path_info_args(*paths))))


def realize_pair(pair, system, requested_path, reused):
    build = ["nix", "build", "--log-format", "raw", "--out-link", str(pair)]
    if reused:
        build.extend([*ACQUIRE_FLAGS, requested_path])
    else:
        build.extend([*EVAL_FLAGS, f".#packages.{system}.neo-pair"])
    derivations = set()
    substituted = set()
    with subprocess.Popen(build, text=True, stderr=subprocess.PIPE) as process:
        for line in process.stderr:
            sys.stderr.write(line)
            if built := BUILD_LINE.fullmatch(line):
                derivations.add(built[1])
            elif copied := COPY_LINE.fullmatch(line):
                substituted.add(copied[1])
        if process.wait():
            raise subprocess.CalledProcessError(process.returncode, process.args)
    return sorted(derivations), sorted(substituted)


def frozen_inputs(inputs, plan):
    paths = subprocess.check_output(["git", "diff", "--name-only", "-z", "HEAD", "--"]).decode().split("\0")
    changes = {}
    for path in filter(None, paths):
        original = subprocess.check_output(["git", "show", f"HEAD:{path}"])
        changes[path] = {"before": candidate._sha256(original), "after": file_identity(Path(path))["sha256"]}
    return {"plan": plan, "changedFiles": changes, "flakeLock": file_identity(Path("flake.lock"))["sha256"],
            "cargoLock": file_identity(Path("neo/Cargo.lock"))["sha256"],
            "starter": {role: file_identity(inputs / ("neo-starter-" + name))["sha256"]
                        for role, name in STARTER.items()}, "nixEvalFlags": list(EVAL_FLAGS)}


def realize_release(system, inputs, pair, receipt):
    plan = json.loads((inputs / "plan.json").read_bytes())
    if output("git", "rev-parse", "HEAD") != plan["build_revision"]:
        raise ValueError("Release build revision differs from frozen inputs")
    tree = output("git", "rev-parse", "HEAD^{tree}")
    queue, published = queue_outputs(inputs, plan, tree, system)
    release = frozen_outputs(system)
    comparisons = compare_outputs(release, published)
    matches = [row for row in comparisons if row["match"] == "match"]
    acquire_matches(matches, pair.parent)
    pair_path = release["neo-pair"]["outPath"]
    built, substituted = realize_pair(pair, system, pair_path, any(row["attr"] == "neo-pair" for row in matches))
    if pair.resolve(strict=True).as_posix() != pair_path:
        raise ValueError("Realized pair differs from the frozen release output")
    if any(row["release"]["drvPath"] in built for row in matches):
        raise ValueError("The release rebuilt a verified queue output")
    realized_paths = [row["release"]["outPath"] for row in comparisons
                      if Path(row["release"]["outPath"]).exists()]
    metadata = json.loads(output(*path_info_args(*realized_paths)))
    for row in comparisons:
        frozen = row["release"]
        actual = metadata.get(frozen["outPath"])
        frozen.update({key: actual[key] if actual else None for key in ("narHash", "narSize")})
        row["built"] = frozen["drvPath"] in built
    write_metadata(receipt.parent, receipt.name, {
        "schemaVersion": 1, "system": system, "target": TARGETS[system], "tree": tree,
        "queue": queue, "inputs": frozen_inputs(inputs, plan), "outputs": comparisons,
        "builtDerivations": built, "substitutedPaths": substituted, "signedReadback": [row["attr"] for row in matches],
    })


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--system", choices=TARGETS, required=True)
    parser.add_argument("--inputs", type=Path, required=True)
    parser.add_argument("--pair", type=Path, required=True)
    parser.add_argument("--receipt", type=Path, required=True)
    args = parser.parse_args()
    realize_release(args.system, args.inputs, args.pair, args.receipt)
