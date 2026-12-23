#!/usr/bin/env python3
"""Select local Cabal components using the dependency graph Cabal actually solved."""

import argparse
import json
from pathlib import Path
import subprocess
import sys


def git_paths(*args):
    data = subprocess.check_output(["git", *args])
    return [Path(p.decode("utf-8", "surrogateescape")) for p in data.split(b"\0") if p]


def manifests():
    # These standalone fixtures build their own projects outside the workspace.
    return set(git_paths("ls-files", "-z", "--", "*.cabal",
                         ":(exclude)testbed/scripts/event-model-runtime/**",
                         ":(exclude)nix/tests/video-runtime/**"))


def classify(paths, files):
    """Route checks before setting up Nix. Only the resolved plan can select suites."""
    directories = {file.parent for file in files}
    candidates = []
    reason = None
    cabal_input = "none"
    for path in paths:
        if path.suffix.lower() in {".md", ".mdx"}:
            continue
        directory = next((p for p in path.parents if p in directories), None)
        if path.suffix == ".cabal" or directory is not None:
            # The testbed exercises the framework but isn't shipped in the CLI.
            # Its Nix recipe is independently covered by the package filters.
            if directory != Path("testbed") or (path.suffix == ".cabal" and path.parent != directory):
                cabal_input = "package"
            elif cabal_input == "none":
                cabal_input = "framework"
        if path.suffix == ".cabal":
            reason = reason or f"Package manifest changed (possible addition, removal or rename): {path!r}"
        elif (path.parts[:2] in {("neo", "starter"), ("testbed", "scripts"), ("testbed", "tests")}
              or path.suffix == ".hurl" or "Compile" in path.parts):
            reason = reason or f"Standalone scenario or compiler fixture: {path!r}"
        elif directory is not None:
            if path.suffix in {".hs", ".lhs"} or path.name == "package.nix":
                candidates.append(path)
            else:
                reason = reason or f"Unclassified package input or fixture: {path!r}"
        elif path.parts[0] not in {"docs", "website", "installer", ".agents", ".hlint", "neo"}:
            reason = reason or f"Shared or unclassified input: {path!r}"
    if reason:
        print(f"{reason}: full framework checks", file=sys.stderr)
        return "full", cabal_input, []
    return "affected" if candidates else "none", cabal_input, candidates


def graph(plan, root, files):
    entries = plan["install-plan"]
    ids = {unit["id"] for unit in entries}
    if len(ids) != len(entries):
        raise ValueError("duplicate unit IDs")
    units = {}
    owners = {}
    consumers = {}
    for unit in entries:
        if unit.get("style") != "local":
            continue
        key = unit["id"]
        directory = Path(unit["pkg-src"]["path"]).resolve().relative_to(root)
        manifest = directory / (unit["pkg-name"] + ".cabal")
        if manifest not in files or unit["pkg-src"]["type"] != "local":
            raise ValueError(f"unverified package source for {key}")
        owners.setdefault(directory, set()).add(key)
        component = unit["component-name"]
        package = unit["pkg-name"]
        units[key] = f"{package}:lib:{package}" if component == "lib" else f"{package}:{component}"
        for dependency in unit["depends"] + unit["exe-depends"]:
            if dependency not in ids:
                raise ValueError(f"missing dependency {dependency} of {key}")
            consumers.setdefault(dependency, set()).add(key)
    if len(owners) != len(files) or len(set(units.values())) != len(units):
        raise ValueError("incomplete or ambiguous local package/component coverage")
    return units, owners, consumers


def select(plan, root, paths, files):
    units, owners, consumers = graph(plan, root, files)
    directories = set()
    for path in paths:
        directory = next((p for p in path.parents if p in owners), None)
        if directory is None:
            raise ValueError(f"no current Cabal owner for {path!r}")
        directories.add(directory)

    build, tests = set(), set()
    for directory in directories:
        affected = set(owners[directory])
        pending = list(affected)
        while pending:
            for consumer in consumers.get(pending.pop(), ()):
                if consumer not in affected:
                    affected.add(consumer)
                    pending.append(consumer)

        targets = {units[key] for key in affected}
        suites = {target for target in targets if ":test:" in target}
        if not suites:
            raise ValueError(f"no runnable consumer for {directory}")
        tests.update(suites)
        build.update(targets)
    if not tests:
        raise ValueError("empty suite selection")
    return sorted(build), sorted(tests)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base")
    parser.add_argument("--scope-only", action="store_true")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    paths = git_paths("diff", "--no-renames", "--name-only", "-z", args.base, "HEAD", "--")
    files = manifests()
    mode, cabal_input, candidates = classify(paths, files)
    if args.scope_only:
        print(mode)
        if args.output:
            with args.output.open("a") as output:
                print(f"mode={mode}\ncabal-input={cabal_input}", file=output)
        return
    if mode == "none":
        parser.error("No framework changes to test")
    if mode == "affected":
        try:
            plan = json.loads(Path("dist-newstyle/cache/plan.json").read_text())
            build, tests = select(plan, Path.cwd().resolve(), candidates, files)
        except (OSError, ValueError, KeyError, TypeError, AttributeError) as error:
            print(f"Unreliable Cabal selection ({error}): full framework checks", file=sys.stderr)
        else:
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
