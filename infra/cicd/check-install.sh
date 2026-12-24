#!/bin/sh
set -eu

helpers=$(CDPATH='' cd "$(dirname "$0")" && pwd)
repo=$(CDPATH='' cd "$helpers/../.." && pwd)
cd "$repo"
revision=$(git rev-parse HEAD)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# Keep the CLI and its companion on the same derivation as the checkout.
pair=$(nix build --no-update-lock-file --out-link "$work/pair" --print-out-paths .#neo-pair)
export HOME="$work/home" XDG_STATE_HOME="$work/state" XDG_CACHE_HOME="$work/cache" XDG_CONFIG_HOME="$work/config"
mkdir -p "$HOME"
profile="$work/profile"
nix profile install --offline --profile "$profile" "$pair"
export PATH="$profile/bin:$PATH"
for tool in neo neoctl; do
    test "$(realpath "$(command -v "$tool")")" = "$(realpath "$pair/bin/$tool")"
done
neo_version=$(neo --version)
neoctl_version=$(neoctl --version)
printf '%s\n' "$revision" "$pair" "$neo_version" "$neoctl_version"
test "$neo_version" = "neo ${neoctl_version#neoctl }"
sh "$helpers/smoke-consumer.sh" "$(command -v neo)" "$repo" "$revision"
