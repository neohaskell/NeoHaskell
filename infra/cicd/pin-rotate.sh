#!/bin/sh
set -eu

fail() { printf '%s\n' "$*" >&2; exit 1; }
case $# in 2|3|4) ;; *) fail "Usage: $0 --dry-run|--apply VERIFIED_VERSION|failed [PINS_JSON [RELEASES_JSON]]" ;; esac
mode=$1
current=$2
case "$mode" in
  --dry-run) ;;
  --apply) [ "$#" -eq 2 ] || fail "Apply requires live pin and release inventories" ;;
  *) fail "Use --dry-run or --apply" ;;
esac
if [ "$current" = failed ]; then
  printf '%s\n' '{"keep":[],"retire":[],"reason":"Release verification failed"}'
  exit 0
fi
printf '%s\n' "$current" | grep -Eq '^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$' || fail "Expected a stable version"
pins_endpoint=https://app.cachix.org/api/v1/cache/neohaskell/pin
if [ "${3--}" = - ]; then
  pins=$(curl --fail --silent --show-error --max-time 30 "$pins_endpoint")
else
  pins=$(cat "$3")
fi
if [ "${4--}" = - ]; then
  pages=$(gh api --paginate --slurp 'repos/neohaskell/NeoHaskell/releases?per_page=100')
  releases=$(printf '%s\n' "$pages" | jq -c 'add // []')
else
  releases=$(cat "$4")
fi
plan=$(printf '%s\n%s\n' "$pins" "$releases" | jq -es --arg current "$current" '
  def version: split(".") | map(tonumber);
  def inventory:
    if type != "array" or any(.[]; (.name | type) != "string") or (map(.name) | length != (unique | length))
    then error("Invalid Cachix inventory") else . end;
  def published($releases):
    $releases | if type != "array" then error("Invalid GitHub release inventory") else .[] end |
    select(.draft == false and .prerelease == false and any(.assets[]?; .name == "candidate.json" and .state == "uploaded")) |
    .tag_name | select(test("^neo-v(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)$")) | ltrimstr("neo-v");
  if length != 2 then error("Expected two inventories") else . end |
  .[1] as $releases | .[0] | inventory | [ .[] | . + (.name |
    capture("^neo-(?<version>(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*))-(?<system>x86_64-linux|aarch64-linux|aarch64-darwin)$")) ] |
  group_by(.version) | sort_by(.[0].version | version) as $groups |
  [published($releases)] as $versions |
  [$groups[] | .[0].version as $name | select(length == 3 and ($versions | index($name))) |
    select(all(.[]; .lastRevision.orphaned == false and
      (.version as $v | .lastRevision.storePath | test("^/nix/store/[0123456789abcdfghijklmnpqrsvwxyz]{32}-neo-pair-" + ($v | gsub("\\."; "\\.")) + "$")))) |
    $name] | .[-2:] as $keep |
  if ($keep | length) != 2 or $keep[-1] != $current then
    {keep:$keep,retire:[],reason:"Two complete published releases including the requested latest version are required"}
  else
    {keep:$keep,retire:[$groups[] | select((.[0].version | version) < ($keep[0] | version)) | .[].name]}
  end')
printf '%s\n' "$plan"
if [ "$mode" = --apply ]; then
  : "${CACHIX_AUTH_TOKEN:?Set CACHIX_AUTH_TOKEN for live retirement}"
  retire=$(printf '%s\n' "$plan" | jq -er 'if has("reason") then error(.reason) else .retire | join(" ") end')
  for pin in $retire; do
    curl --fail --silent --show-error --max-time 30 --request DELETE \
      --header "Authorization: Bearer $CACHIX_AUTH_TOKEN" "$pins_endpoint/$pin" >/dev/null
  done
fi
