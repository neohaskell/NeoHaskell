#!/usr/bin/env bash
# Run in either checkout after cabal build lib:nhcore. Use cabal exec so
# GHC resolves the framework from this checkout's package database.
set -euo pipefail

bench=$(cd "$(dirname "$0")" && pwd)
mkdir -p .agents-state/nh-th
work=$(mktemp -d .agents-state/nh-th/compile.XXXXXXXX)
trap 'rm -rf -- "$work"' EXIT
python3 "$bench/generate-fixture.py" "$work/src"
mkdir "$work/objects"
# Cabal may expose the launcher and the library under the same package name.
# Select local library units even when the shell has prebuilt packages.
packages=(-hide-all-packages -package base)
python3 - <<'PLAN' > "$work/units"
import json
from pathlib import Path

plan = json.loads(Path("dist-newstyle/cache/plan.json").read_text())
units = {
    unit["pkg-name"]: unit["id"]
    for unit in plan["install-plan"]
    if unit.get("style") == "local" and unit.get("component-name") == "lib"
}
print(units["nhcore"])
if "nh-th" in units:
    for name in ("nh-foundations", "nh-contracts", "nh-th"):
        print(units[name])
PLAN
while read -r unit; do
  packages+=(-package-id "$unit")
done < "$work/units"
cabal exec -- ghc --make "$work/src/Fixture.hs" "-i$work/src" -outputdir "$work/objects" \
  -no-link -j1 -O0 -XGHC2021 -XBlockArguments -XDataKinds -XDerivingStrategies \
  -XDuplicateRecordFields -XImplicitParams -XNoFieldSelectors -XOverloadedLists \
  -XOverloadedRecordDot -XOverloadedStrings -XStandaloneDeriving -XStrict \
  -XTemplateHaskell -XTypeApplications -XTypeFamilies -XTypeOperators "${packages[@]}"
for module in Slice{01..20} Fixture; do
  test -s "$work/objects/$module.o"
done
printf '%s\n' 'Compiled 20 consumer slices and the fixture entry module'
