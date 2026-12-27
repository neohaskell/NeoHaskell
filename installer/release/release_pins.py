"""Keep the current published tool pairs protected while preparing the next release."""

import argparse
from dataclasses import dataclass
from datetime import datetime
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from tempfile import TemporaryDirectory
from typing import Optional

import candidate
import finalize
from assemble_candidate import TARGETS
from finish_macos import REPOSITORY, clean_environment, read_json, require, timestamp


ENDPOINT = "https://app.cachix.org/api/v1/cache/neohaskell/pin"
KEEP = {"tag": "Revisions", "contents": 1}
STABLE = {system: f"neo-{system}" for system in sorted(TARGETS, reverse=True)}
PENDING = {system: f"neo-pending-{system}" for system in STABLE}
MANAGED = set(STABLE.values()) | set(PENDING.values())
CORE = "candidate.json"
RFC3339 = re.compile(r"[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}"
                     r"(?:\.[0-9]+)?(?:Z|[+-](?:[01][0-9]|2[0-3]):[0-5][0-9])")


@dataclass(frozen=True)
class PinRevision:
    path: str
    version: tuple[int, int, int]
    created_at: Optional[datetime]


def selected_release(info, phase):
    release, previous, disposition = finalize.select_release(finalize.records("releases"), info["revision"])
    previous_tag = previous["tag_name"] if previous else None
    expected_disposition = "draft" if phase == "prepare" else "published"
    require(info["disposition"] in ("draft", expected_disposition) and disposition == expected_disposition
            and release["id"] == info["release"] and release["tag_name"] == info["tag"]
            and release["tag_name"] == f"neo-v{info['version']}" and previous_tag == info["previous"],
            "The GitHub release selection changed since recovery")
    if phase == "prepare":
        require(release["name"] == f"{info['tag']} (run {info['run_id']})",
                "The canonical draft is reserved for a different Linux run")
    return release, previous


def pair_version(path):
    name = path.split("-", 1)[1]
    version = name.removeprefix("neo-pair-")
    require(version != name and finalize.TAG.fullmatch(f"neo-v{version}"),
            f"Invalid versioned tool pair store path {path}")
    return tuple(map(int, version.split(".")))


def pair_paths(raw, release, limits):
    tag = release["tag_name"]
    revision = release["target_commitish"]
    core = candidate._loads(raw, limits["max_core_bytes"], limits["max_core_depth"], limits["max_json_nodes"],
                            reject_booleans=True)
    require(type(core) is dict and core.get("version") == tag.removeprefix("neo-v")
            and type(core.get("context")) is dict and core["context"].get("kind") == "release"
            and core["context"].get("build_revision") == revision and candidate.COMMIT.fullmatch(revision),
            f"{CORE} does not match the frozen release {tag}")
    packages = core.get("packages")
    require(type(packages) is dict and packages.keys() == STABLE.keys(),
            f"{CORE} for {tag} does not contain all release platforms")
    pairs = {system: candidate._valid_store_path(packages[system]["pair"]["store_path"], limits) for system in STABLE}
    require(len(set(pairs.values())) == len(pairs), f"{CORE} for {tag} repeats a pair store path")
    version = finalize.release_version(release)
    require(all(pair_version(path) == version for path in pairs.values()), f"{CORE} has a different pair version than {tag}")
    return pairs


def candidate_asset(release, limits):
    tag = release["tag_name"]
    asset = finalize.release_assets(release["id"]).get(CORE)
    require(asset is not None and asset.get("state") == "uploaded"
            and type(asset.get("size")) is int and 0 < asset["size"] <= limits["max_core_bytes"]
            and isinstance(asset.get("digest"), str) and asset["digest"].startswith("sha256:")
            and finalize.DIGEST.fullmatch(asset["digest"].removeprefix("sha256:")),
            f"Missing verified {CORE} asset for {tag}")
    return asset


def asset_pairs(path, release, asset, limits):
    tag = release["tag_name"]
    require(path.stat().st_size == asset["size"], f"{CORE} size differs from GitHub metadata for {tag}")
    raw = path.read_bytes()
    require(asset["digest"] == "sha256:" + hashlib.sha256(raw).hexdigest(),
            f"{CORE} digest differs from GitHub metadata for {tag}")
    return pair_paths(raw, release, limits)


def published_pairs(release, limits):
    asset = candidate_asset(release, limits)
    with TemporaryDirectory() as temporary:
        finalize.gh("release", "download", release["tag_name"], "--repo", REPOSITORY, "--pattern", CORE, "--dir", temporary)
        return asset_pairs(Path(temporary) / CORE, release, asset, limits)


def curl(*arguments, output, headers=None):
    command = ["curl", "-q", "-sS", "--max-time", "30", "--output", str(output), "--write-out", "%{http_code}"]
    return subprocess.run([*command, *arguments, ENDPOINT], check=True, input=headers, capture_output=True,
                          env=clean_environment(), text=True).stdout


def provider_timestamp(value):
    if not isinstance(value, str) or not RFC3339.fullmatch(value):
        return None
    try:
        return timestamp(value)
    except ValueError:
        return None


def legacy_pin(name):
    version, _, system = name.removeprefix("neo-").partition("-")
    return name.startswith("neo-") and system in STABLE and finalize.TAG.fullmatch(f"neo-v{version}") is not None


def read_pins(limits, *, require_migrated=False):
    with TemporaryDirectory() as temporary:
        path = Path(temporary) / "pins.json"
        status = curl(output=path)
        require(status == "200", f"Cachix pin inventory returned HTTP {status}")
        rows = json.loads(path.read_bytes(), object_pairs_hook=candidate._pairs_without_duplicates)
    require(type(rows) is list and all(type(row) is dict and type(row.get("name")) is str for row in rows),
            "Invalid Cachix pin inventory")
    pins = {}
    for row in rows:
        name = row["name"]
        require(not require_migrated or not legacy_pin(name),
                f"Finish the Cachix pin migration before preparing a release. Legacy pin {name} is still present")
        if name not in MANAGED:
            continue
        keep = row.get("keep")
        revision = row.get("lastRevision")
        require(name not in pins and type(keep) is dict and keep == KEEP and type(keep["contents"]) is int
                and type(revision) is dict and revision.get("orphaned") is False,
                f"Invalid managed Cachix pin {name}")
        try:
            path = candidate._valid_store_path(revision.get("storePath"), limits)
            pins[name] = PinRevision(path, pair_version(path), provider_timestamp(revision.get("createdOn")))
        except ValueError as error:
            raise ValueError(f"Invalid managed Cachix pin {name}. {error}") from error
    return pins


def write_pin(name, path):
    token = os.environ.get("CACHIX_AUTH_TOKEN", "")
    require(token and not any(character.isspace() for character in token), "Missing or invalid Cachix pinning token")
    payload = json.dumps({"name": name, "storePath": path, "artifacts": [], "keep": KEEP})
    status = curl("--header", "@-", "--header", "Content-Type: application/json", "--data-binary", payload,
                  output=os.devnull, headers=f"Authorization: Bearer {token}\n")
    require(status != "402", f"Cachix pin {name} returned HTTP 402. The cache has insufficient pin capacity")
    require(status == "200", f"Cachix pin {name} returned HTTP {status}")


def pin_changes(pins, desired, *, pending_before=None):
    changes = {}
    for name, path in desired.items():
        existing = pins.get(name)
        if existing is not None:
            if existing.path == path:
                continue
            version = pair_version(path)
            older_pending = (existing.version == version and name in PENDING.values() and pending_before is not None
                             and existing.created_at is not None and existing.created_at < pending_before)
            require(existing.version < version or older_pending,
                    f"Conflicting Cachix pin {name} has the same or a newer release version")
        changes[name] = path
    return changes


def pin_paths(pins):
    return {name: pin.path for name, pin in pins.items()}


def apply_changes(pins, changes, limits):
    if not changes:
        return pins
    for name, path in changes.items():
        write_pin(name, path)
    current = read_pins(limits)
    require(pin_paths(current) == pin_paths(pins) | changes, "Cachix pin readback differs from the intended managed pins")
    return current


def protect_with_stable(pins, pairs):
    paths = pin_paths(pins)
    for system, path in pairs.items():
        if paths.get(STABLE[system]) != path:
            require(paths.get(PENDING[system]) == path,
                    f"Neither {STABLE[system]} nor {PENDING[system]} protects the published pair {path}")
    return {STABLE[system]: path for system, path in pairs.items()}


def prepare(pins, previous, pairs, limits, candidate_uploaded_at):
    pending = pin_changes(pins, {PENDING[system]: path for system, path in pairs.items()},
                          pending_before=candidate_uploaded_at)
    if previous is None:
        require(set(pins).isdisjoint(STABLE.values()), "Unexpected stable pins without a published release")
    else:
        previous_pairs = published_pairs(previous, limits)
        stable = pin_changes(pins, protect_with_stable(pins, previous_pairs))
        pins = apply_changes(pins, stable, limits)
    apply_changes(pins, pending, limits)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("phase", choices=("prepare", "promote"))
    parser.add_argument("state", type=Path)
    parser.add_argument("candidate", type=Path)
    args = parser.parse_args(argv)
    info = read_json(args.state)
    release, previous = selected_release(info, args.phase)
    limits = candidate._registry()[1]["limits"]
    asset = candidate_asset(release, limits)
    pairs = asset_pairs(args.candidate, release, asset, limits)
    pins = read_pins(limits, require_migrated=args.phase == "prepare")
    if args.phase == "prepare":
        prepare(pins, previous, pairs, limits, provider_timestamp(asset.get("created_at")))
    else:
        stable = pin_changes(pins, protect_with_stable(pins, pairs))
        apply_changes(pins, stable, limits)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, KeyError, TypeError, OSError, subprocess.CalledProcessError) as error:
        sys.exit(f"Release pinning failed. {error}")
