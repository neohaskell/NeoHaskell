#!/bin/sh
set -eu

cd "$(git rev-parse --show-toplevel)"
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
git ls-files -z --cached --others --exclude-standard -- '*.hs' '*.lhs' '*.cabal' \
  neo/assets/templates/project.cabal.j2 ':(top,exclude).agents' ':(top,exclude).github' > "$scratch/paths"
python3 -B .hlint/cabal_extensions.py "$scratch"
for profile in "$scratch"/profile-*; do
  [ -d "$profile" ] || continue
  set --
  while IFS= read -r extension; do
    set -- "$@" "-X$extension"
  done < "$profile/extensions"
  status=0
  hlint --json --show -j2 "$@" "$profile/modules" > "$profile/ideas.json" || status=$?
  [ "$status" -le 1 ] || exit "$status"
  printf '%s\n' "$status" > "$profile/status"
done
python3 -B .hlint/source_rules.py "$scratch"
