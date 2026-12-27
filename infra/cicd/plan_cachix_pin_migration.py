#!/usr/bin/env python3

import argparse
import json
from pathlib import Path
import sys


MANIFEST = Path(__file__).with_name("cachix-pin-migration.json")
KEEP_ONE = {"tag": "Revisions", "contents": 1}


def unique_fields(pairs):
    fields = dict(pairs)
    if len(fields) != len(pairs):
        raise ValueError("Duplicate JSON field in pin inventory")
    return fields


def load_json(path):
    with path.open(encoding="utf-8") as source:
        return json.load(source, object_pairs_hook=unique_fields)


def index_pins(pins):
    if not isinstance(pins, list):
        raise ValueError("Expected a Cachix pin inventory array")
    indexed = {}
    for pin in pins:
        if not isinstance(pin, dict) or not isinstance(pin.get("name"), str):
            raise ValueError("Expected a pin with a string name")
        name = pin["name"]
        if name in indexed:
            raise ValueError(f"Duplicate pin {name}")
        indexed[name] = pin
    return indexed


def same_record(left, right):
    return json.dumps(left, sort_keys=True) == json.dumps(right, sort_keys=True)


def stable_target(pin, release):
    system = pin["name"].removeprefix(f"neo-{release}-")
    return {
        "name": f"neo-{system}",
        "storePath": pin["lastRevision"]["storePath"],
        "artifacts": [],
        "keep": KEEP_ONE,
    }


def stable_matches(pin, target):
    revision = pin.get("lastRevision")
    if not isinstance(revision, dict):
        return False
    if not all(
        isinstance(record.get("createdOn"), str) and record["createdOn"]
        for record in (pin, revision)
    ):
        return False
    expected = {
        "name": target["name"],
        "createdOn": pin["createdOn"],
        "keep": target["keep"],
        "lastRevision": {
            "artifacts": target["artifacts"],
            "createdOn": revision["createdOn"],
            "orphaned": False,
            "revision": 1,
            "storePath": target["storePath"],
        },
    }
    return same_record(pin, expected)


def plan_migration(manifest, pins):
    inventory = index_pins(pins)
    older = index_pins(manifest["older"])
    current = index_pins(manifest["current"])
    stable = index_pins([stable_target(pin, manifest["release"]) for pin in current.values()])
    legacy = older | current
    for name, pin in inventory.items():
        if name in legacy:
            if not same_record(pin, legacy[name]):
                raise ValueError(f"Legacy pin changed since review: {name}")
        elif name in stable:
            if not stable_matches(pin, stable[name]):
                raise ValueError(f"Stable pin conflicts with the reviewed target: {name}")
        else:
            raise ValueError(f"Pin absent from the reviewed manifest: {name}")

    older_remaining = [pin for name, pin in older.items() if name in inventory]
    current_remaining = [pin for name, pin in current.items() if name in inventory]
    stable_missing = [pin for name, pin in stable.items() if name not in inventory]
    if older_remaining and len(stable_missing) != len(stable):
        raise ValueError("Stable pins appeared before all older pins were retired")
    if stable_missing and len(current_remaining) != len(current):
        raise ValueError("A current legacy pin is missing before all stable pins match")

    plan = {"cache": manifest["cache"], "release": manifest["release"]}
    if older_remaining:
        return plan | {
            "phase": "retire-older",
            "older_pins": older_remaining,
            "protect_current_pins": current_remaining,
        }
    if stable_missing:
        return plan | {
            "phase": "create-stable",
            "missing_stable_pins": stable_missing,
            "protect_current_pins": current_remaining,
        }
    matching_stable = [inventory[name] for name in stable]
    if current_remaining:
        return plan | {
            "phase": "verify-signed-roots",
            "matching_stable_pins": matching_stable,
            "retire_current_only_after_signed_root_verification": current_remaining,
        }
    return plan | {"phase": "target-inventory", "matching_stable_pins": matching_stable}


def main():
    parser = argparse.ArgumentParser(description="Preview the one-time Cachix pin migration offline.")
    parser.add_argument("inventory", type=Path, help="saved Cachix pin inventory JSON")
    args = parser.parse_args()
    try:
        plan = plan_migration(load_json(MANIFEST), load_json(args.inventory))
    except (OSError, ValueError) as error:
        parser.exit(1, f"{parser.prog}: {error}\n")
    json.dump(plan, sys.stdout, indent=2)
    print()


if __name__ == "__main__":
    main()
