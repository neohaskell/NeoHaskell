"""Describe the project outputs reachable from the selected Nix build roots."""

from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import re
import subprocess
import sys


def command(*args):
    return subprocess.check_output(args, text=True).strip()


def inventory(system):
    rows = json.loads(command(
        "nix", "eval", "--no-allow-import-from-derivation", "--no-update-lock-file",
        "--json", f".#legacyPackages.{system}.ciOwned", "--apply",
        "builtins.mapAttrs (attr: drv: { inherit attr; inherit (drv) drvPath; path = drv.outPath; })",
    ))
    for row in rows.values():
        row["outPath"] = row.pop("path")
    return rows


def cached(path):
    key = Path(path).name.split("-", 1)[0]
    status = command("curl", "--silent", "--show-error", "--retry", "3", "--max-time", "30",
                     "--output", "/dev/null", "--write-out", "%{http_code}",
                     f"https://neohaskell.cachix.org/{key}.narinfo")
    if status not in ("200", "404"):
        raise ValueError(f"Cache lookup for {path} returned HTTP {status}")
    return status == "200"


def outputs(owned, roots, closure):
    by_path = {row["outPath"]: row for row in owned.values()}
    if not roots or not roots <= by_path.keys():
        raise ValueError(f"Expected owned build outputs, got {roots - by_path.keys()}")
    if not roots <= closure.keys():
        raise ValueError(f"Missing Nix metadata for {roots - closure.keys()}")
    return [
        {**by_path[path], "narHash": info["narHash"], "narSize": info["narSize"],
         "references": info["references"]}
        for path, info in closure.items() if path in by_path
    ]


def cached_output(row):
    path = row["outPath"]
    metadata = json.loads(command(
        "nix", "path-info", "--store", "https://neohaskell.cachix.org",
        "--json", "--json-format", "1", path,
    ))[path]
    return {**row, "cached": True, **{
        key: metadata[key] for key in ("narHash", "narSize", "references")
    }}


def include_cached_donor(owned, roots, rows):
    if owned["neo-pair"]["outPath"] not in roots:
        return
    donor = owned["neo.rustDeps"]
    path = donor["outPath"]
    if any(row["outPath"] == path for row in rows) or not cached(path):
        return
    rows.append(cached_output(donor))


def describe(owned, roots):
    closure = json.loads(command("nix", "path-info", "-r", "--json", "--json-format", "1", *sorted(roots)))
    rows = outputs(owned, roots, closure)
    with ThreadPoolExecutor(max_workers=12) as pool:
        for row, hit in zip(rows, pool.map(cached, [row["outPath"] for row in rows])):
            row["cached"] = hit
    include_cached_donor(owned, roots, rows)
    return rows


def prepare(owned):
    core = owned["nhcore"]
    if cached(core["outPath"]):
        return [cached_output(core)]
    path = command("nix", "build", ".#nhcore", "--no-update-lock-file",
                   "--no-allow-import-from-derivation", "--no-link", "--print-out-paths")
    if path != core["outPath"]:
        raise ValueError(f"Unexpected nhcore output: {path}")
    return describe(owned, {path})


CACHE_KEYS = ("cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= "
              "neohaskell.cachix.org-1:mo2cLaGbwqbrxs9xhqKK8jeNsn3osi7t6XoAmxSZssc=")


def restore(owned, identity, stage):
    receipt = json.loads((stage / "outputs.json").read_text())
    if any(receipt[key] != value for key, value in identity.items()):
        raise ValueError("Shared receipt does not match the checkout and system")
    root = owned["nhcore"]["outPath"]
    rows = {row["outPath"]: row for row in receipt["outputs"]}
    if root not in rows or len(rows) != len(receipt["outputs"]):
        raise ValueError("Missing nhcore or duplicate shared output")
    for path, row in rows.items():
        expected = owned.get(row["attr"])
        if not expected or any(row[k] != v for k, v in expected.items()):
            raise ValueError(f"Unexpected shared derivation: {path}")
        if not isinstance(row["cached"], bool) or type(row["narSize"]) is not int or row["narSize"] <= 0:
            raise ValueError(f"Invalid shared metadata: {path}")
        for ref in [path, *row["references"]]:
            if not re.fullmatch(r"/nix/store/[0123456789abcdfghijklmnpqrsvwxyz]{32}-[A-Za-z0-9._+?=-]+", ref):
                raise ValueError(f"Invalid store path: {ref}")
    reachable = set()
    pending = {root}
    while pending:
        path = pending.pop()
        reachable.add(path)
        pending.update((set(rows[path]["references"]) & rows.keys()) - reachable)
    if reachable != rows.keys():
        raise ValueError("Shared output outside the nhcore closure")
    missing = {path for path, row in rows.items() if not row["cached"]}
    archive = stage / "outputs.zst"
    if bool(missing) != archive.is_file():
        raise ValueError("Shared archive does not match the cache misses")
    external = {ref for path in missing for ref in rows[path]["references"]} - missing
    if root not in missing:
        external.add(root)
    if external:
        keys = ["--option", "trusted-public-keys", CACHE_KEYS]
        command("nix-store", "--option", "require-sigs", "true", "--option", "builders", "",
                "--option", "max-jobs", "0", "--option", "substituters",
                "https://cache.nixos.org https://neohaskell.cachix.org", *keys, "--realise", *sorted(external))
        command("nix", "store", "verify", "--recursive", "--no-contents", "--sigs-needed", "1",
                *keys, *sorted(external))
    if missing:
        with subprocess.Popen(["zstd", "-dc", archive], stdout=subprocess.PIPE) as stream:
            imported = subprocess.check_output(["nix-store", "--import"], stdin=stream.stdout, text=True)
            stream.stdout.close()
            if stream.wait() or sorted(imported.splitlines()) != sorted(missing):
                raise ValueError("Imported paths do not match the shared archive")
    actual = json.loads(command("nix", "path-info", "-r", "--json", "--json-format", "1", root))
    for path, row in rows.items():
        if path not in actual or any(actual[path][k] != row[k] for k in ("narHash", "narSize", "references")):
            raise ValueError(f"Shared NAR mismatch or unreachable path: {path}")
        print(path, row["narHash"], row["narSize"])


def main(system, source, stage=None):
    identity = {"system": system, "commit": command("git", "rev-parse", "HEAD"),
                "tree": command("git", "rev-parse", "HEAD^{tree}")}
    if source in ("--restore", "--prepare") and identity["commit"] != os.environ["GITHUB_SHA"]:
        raise ValueError("Checkout does not match the queue commit")
    owned = inventory(system)
    if source == "--restore":
        return restore(owned, identity, Path(stage))
    if source == "--prepare":
        rows = prepare(owned)
    else:
        rows = describe(owned, set(Path(source).read_text().splitlines()))
    print(json.dumps({**identity, "outputs": rows}))


if __name__ == "__main__":
    main(*sys.argv[1:])
