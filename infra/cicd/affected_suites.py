#!/usr/bin/env python3
"""Select local Cabal components using the dependency graph Cabal actually solved."""

import argparse
import json
from pathlib import Path
import subprocess
import sys


def changes(base):
    diff = subprocess.check_output(
        ["git", "diff", "--no-renames", "--name-only", "-z", base, "HEAD", "--"]
    )
    return [Path(p.decode("utf-8", "surrogateescape")) for p in diff.split(b"\0") if p]


def scope(paths):
    selected = "none"
    for path in paths:
        if path.suffix.lower() in {".md", ".mdx"}:
            continue
        root = path.parts[0]
        if path.parts[:2] == ("testbed", "scripts") or root == "testbed" and path.suffix == ".hurl":
            return "full"
        # These fixtures run as separate workflow steps outside Cabal's test graph.
        if path.parts[:2] == ("core", "tests") and (path.suffix == ".py" or "Compile" in path.parts):
            return "full"
        if root in {"core", "integrations", "neoctl", "packages", "testbed"}:
            selected = "affected"
        elif path.parts[:2] == ("neo", "starter"):
            return "full"
        elif root in {"docs", "website", "installer", ".agents", ".hlint", "neo"}:
            continue  # These have separate checks, including the generated consumer.
        else:
            print(f"Shared or unclassified input {path!r}: full framework checks", file=sys.stderr)
            return "full"
    return selected


def select(plan, root, paths):
    units = {unit["id"]: unit for unit in plan["install-plan"] if unit.get("style") == "local"}
    owners = {}
    consumers = {}
    for key, unit in units.items():
        directory = Path(unit["pkg-src"]["path"]).resolve().relative_to(root)
        owners.setdefault(directory, set()).add(key)
        for dependency in unit["depends"] + unit.get("exe-depends", []):
            consumers.setdefault(dependency, set()).add(key)

    affected = set()
    for path in paths:
        if scope([path]) == "none":
            continue
        # A nested test package has its own manifest. A deleted package may
        # have no owner in the new plan, so fall back to the full gate.
        directory = next((p for p in path.parents if p in owners), None)
        if directory is None or (path.suffix == ".cabal" and path.parent != directory):
            print(f"No current Cabal owner for {path!r}", file=sys.stderr)
            return None
        affected.update(owners[directory])

    pending = list(affected)
    while pending:
        for consumer in consumers.get(pending.pop(), ()):
            if consumer not in affected:
                affected.add(consumer)
                pending.append(consumer)

    build, tests = [], []
    for key in affected:
        unit = units[key]
        package, component = unit["pkg-name"], unit["component-name"]
        target = f"{package}:{component}"
        if component == "lib":
            target = f"{package}:lib:{package}"
        build.append(target)
        if component.startswith("test:"):
            tests.append(target)

    if not tests:
        print("No runnable consumer found: full framework checks", file=sys.stderr)
        return None
    return sorted(build), sorted(tests)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base")
    parser.add_argument("--scope-only", action="store_true")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    paths = changes(args.base)
    mode = scope(paths)
    if args.scope_only:
        print(mode)
        return
    if mode == "none":
        parser.error("No framework changes to test")
    if mode == "affected":
        plan = json.loads(Path("dist-newstyle/cache/plan.json").read_text())
        selected = select(plan, Path.cwd().resolve(), paths)
        if selected is not None:
            build, tests = selected
            print("Selected suites:", *tests, flush=True)
            subprocess.run(["cabal", "build", *build], check=True)
            subprocess.run(["cabal", "test", "--jobs=1", "--test-show-details=direct", *tests], check=True)
            return
    if args.output is None:
        parser.error("A full run requires the workflow's output file")
    with args.output.open("a") as output:
        print("full=true", file=output)


if __name__ == "__main__":
    main()
