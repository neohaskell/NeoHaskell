#!/usr/bin/env python3
"""Select framework packages and checks whose Nix derivations changed."""

import argparse
import json
from pathlib import Path
import subprocess
import sys


WORKFLOW_INPUTS = {
    ".github/ci-paths.yml",
    ".github/workflows/cache-recovery.yml",
    ".github/workflows/ci.yml",
    ".github/workflows/dependabot-auto-merge.yml",
    ".github/workflows/ops.yml",
    ".github/workflows/release.yml",
    "infra/cicd/affected_suites.py",
    "infra/cicd/release-notes.sh",
    "infra/cicd/release_trigger.py",
    "infra/cicd/reserve_release.py",
    "infra/cicd/test_affected_suites.py",
    "infra/cicd/test_cache_recovery.py",
    "infra/cicd/test_release_trigger.py",
    "infra/cicd/test_reserve_release.py",
    "infra/cicd/tests.sh",
}


def git_paths(*args):
    data = subprocess.check_output(["git", *args])
    return [Path(p.decode("utf-8", "surrogateescape")) for p in data.split(b"\0") if p]


def manifests():
    # These standalone fixtures build their own projects outside the workspace.
    return set(git_paths("ls-files", "-z", "--", "*.cabal",
                         ":(exclude)testbed/scripts/event-model-runtime/**",
                         ":(exclude)nix/tests/video-runtime/**"))


def classify(paths, files):
    directories = {file.parent for file in files}
    package_changed = False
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
                package_changed = True
            else:
                reason = reason or f"Unclassified package input or fixture: {path!r}"
        elif path.as_posix() in WORKFLOW_INPUTS:
            continue
        elif path.parts[0] not in {"docs", "website", "installer", ".agents", ".hlint", "neo"}:
            reason = reason or f"Shared or unclassified input: {path!r}"
    if reason:
        print(f"{reason}: full framework checks", file=sys.stderr)
        return "full", cabal_input
    return "affected" if package_changed else "none", cabal_input


def derivations(flake, system):
    output = subprocess.check_output([
        "nix", "eval", "--json", "--no-update-lock-file", "--no-allow-import-from-derivation",
        f"{flake}#legacyPackages.{system}.ciFramework",
        "--apply", "builtins.mapAttrs (_: builtins.mapAttrs (_: drv: drv.drvPath))",
    ])
    return json.loads(output)


def changed_targets(base, head, system):
    prefixes = {
        "packages": "packages",
        "checks": "checks",
        "live": "packages",
    }
    targets = set()
    live = False
    if base.keys() != prefixes.keys() or head.keys() != prefixes.keys():
        raise ValueError("unrecognized framework derivation groups")
    for group, prefix in prefixes.items():
        before, after = base[group], head[group]
        if before.keys() != after.keys():
            raise ValueError(f"{group} were added, removed or renamed")
        for name, derivation in after.items():
            if before[name] != derivation:
                targets.add(f".#{prefix}.{system}.{name}")
                live = live or group == "live"
    if not targets:
        raise ValueError("no named derivations cover the changed files")
    return sorted(targets), live


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base")
    parser.add_argument("--scope-only", action="store_true")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    base_sha = subprocess.check_output(["git", "rev-parse", f"{args.base}^{{commit}}"], text=True).strip()
    paths = git_paths("diff", "--no-renames", "--name-only", "-z", base_sha, "HEAD", "--")
    files = manifests()
    mode, cabal_input = classify(paths, files)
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
            base = f"git+{Path.cwd().resolve().as_uri()}?rev={base_sha}"
            system = subprocess.check_output(
                ["nix", "eval", "--impure", "--raw", "--expr", "builtins.currentSystem"], text=True
            ).strip()
            before = derivations(base, system)
            after = derivations(".", system)
            targets, live = changed_targets(before, after, system)
        except (OSError, ValueError, subprocess.CalledProcessError) as error:
            print(f"Unreliable Nix selection ({error}): full framework checks", file=sys.stderr)
        else:
            print("Selected derivations:", *targets, flush=True)
            subprocess.run([
                "nix", "build", "--no-link", "--no-update-lock-file",
                "--no-allow-import-from-derivation", "--print-build-logs", *targets,
            ], check=True)
            if args.output:
                with args.output.open("a") as output:
                    print(f"live={str(live).lower()}", file=output)
            return
    if args.output is None:
        parser.error("A full run requires the workflow's output file")
    with args.output.open("a") as output:
        print("full=true", file=output)


if __name__ == "__main__":
    main()
