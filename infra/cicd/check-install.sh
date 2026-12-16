#!/bin/sh
set -eu
helpers=$(CDPATH='' cd "$(dirname "$0")" && pwd)
installer=$(mktemp)
trap 'rm -f "$installer"' EXIT
curl --proto '=https' --tlsv1.2 -fsSL --retry 3 https://neohaskell.org/install -o "$installer"
export SHELL="${SHELL:-/bin/bash}"
sh "$installer" --yes
"$SHELL" -ls -- "$helpers/smoke-consumer.sh" <<'SH'
set -eu
neo_version=$(neo --version)
neoctl_version=$(neoctl --version)
printf '%s\n' "$neo_version" "$neoctl_version"
test "$neo_version" = "neo ${neoctl_version#neoctl }"
exec sh "$1" "$(command -v neo)"
SH
