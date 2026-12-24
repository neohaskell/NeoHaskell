"""Describe the project outputs reachable from the selected Nix build roots."""

from concurrent.futures import ThreadPoolExecutor
import json
from pathlib import Path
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


def include_cached_donor(owned, roots, rows):
    if owned["neo-pair"]["outPath"] not in roots:
        return
    donor = owned["neo.rustDeps"]
    path = donor["outPath"]
    if any(row["outPath"] == path for row in rows) or not cached(path):
        return
    metadata = json.loads(command(
        "nix", "path-info", "--store", "https://neohaskell.cachix.org",
        "--json", "--json-format", "1", path,
    ))[path]
    rows.append({**donor, "cached": True, **{
        key: metadata[key] for key in ("narHash", "narSize", "references")
    }})


def main(system, root_file):
    roots = set(Path(root_file).read_text().splitlines())
    closure = json.loads(command("nix", "path-info", "-r", "--json", "--json-format", "1", *sorted(roots)))
    owned = inventory(system)
    rows = outputs(owned, roots, closure)
    with ThreadPoolExecutor(max_workers=12) as pool:
        for row, hit in zip(rows, pool.map(cached, [row["outPath"] for row in rows])):
            row["cached"] = hit
    include_cached_donor(owned, roots, rows)
    print(json.dumps({"system": system, "commit": command("git", "rev-parse", "HEAD"),
                      "tree": command("git", "rev-parse", "HEAD^{tree}"), "outputs": rows}))


if __name__ == "__main__":
    main(*sys.argv[1:])
