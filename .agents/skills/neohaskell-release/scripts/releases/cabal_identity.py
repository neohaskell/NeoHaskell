"""Capture a completed Cabal command's plan and effective toolchain identities."""
from hashlib import sha256
import json
from pathlib import Path
import shutil
import subprocess
import sys


PHASES = ("package-build", "package-test", "standalone-build", "standalone-test")


def tool(*args):
    return subprocess.check_output(args, text=True).strip()


def capture(project, destination):
    generation = project / ".neo/nix/current"
    shell = (generation / "dev-shell").resolve(strict=True)
    nixpkgs = (generation / "nixpkgs").resolve(strict=True)
    subprocess.run(["nix", "develop", shell, "--offline", "--option", "max-jobs", "0", "--option", "builders", "",
                    "--override-flake", "nixpkgs", f"path:{nixpkgs}",
                    "--command", sys.executable, Path(__file__).resolve(), "capture", destination],
                   cwd=project, check=True, timeout=120)


def collect(project, destination):
    raw = (project / "dist-newstyle/cache/plan.json").read_bytes()
    plan = json.loads(raw)
    paths = json.loads(tool("cabal", "path", "-v0", "--store-dir", "--output-format=json"))
    store = Path(paths["store-dir"])
    if not store.is_absolute() or not store.is_dir():
        raise ValueError("Cabal did not report an existing absolute store directory")
    store = store.resolve(strict=True)
    compiler = tool("ghc", "--numeric-version")
    if plan["compiler-id"] != "ghc-" + compiler:
        raise ValueError("Cabal plan and retained compiler disagree")
    registrations = {}
    for unit in plan["install-plan"]:
        if unit.get("pkg-name") not in {"nhcore", "nhintegrations"} or unit.get("style") != "global":
            continue
        name = unit["id"]
        if Path(name).name != name or name in {"", ".", ".."}:
            raise ValueError("Unsafe framework unit ID")
        matches = list(store.glob(f"{plan['compiler-id']}*/package.db/{name}.conf"))
        if len(matches) != 1:
            raise ValueError("Cabal store does not contain one registration for " + name)
        conf = matches[0]
        inputs = conf.parent.parent / name / "cabal-hash.txt"
        registrations[name] = {"package_db": str(conf.parent), "conf": conf.read_text(),
                               "hash_inputs": inputs.read_text()}
    if not registrations:
        raise ValueError("No registered framework units matched the Cabal plan")
    destination.mkdir(parents=True)
    (destination / "plan.json").write_bytes(raw)
    (destination / "identity.json").write_text(json.dumps({
        "plan_sha256": sha256(raw).hexdigest(), "store": str(store), "compiler": compiler,
        "compiler_path": str(Path(shutil.which("ghc")).resolve(strict=True)), "compiler_info": tool("ghc", "--info"),
        "global_package_db": tool("ghc", "--print-global-package-db"), "cabal": tool("cabal", "--numeric-version"),
        "registrations": registrations,
    }, indent=2, sort_keys=True) + "\n")


if __name__ == "__main__":
    args = sys.argv[1:]
    if len(args) == 2 and args[0] == "capture":
        collect(Path.cwd(), Path(args[1]))
    elif len(args) == 3 and args[0] in PHASES:
        phase, project, out = args
        capture(Path(project), Path(out) / phase)
    else:
        raise SystemExit("Expected a phase, project and evidence directory")
