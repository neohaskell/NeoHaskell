#!/bin/sh
set -eu

cd "$(git rev-parse --show-toplevel)"
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
lint_package() {
  cabal_file=$1 mode=$2
  shift 2
  extensions=$(awk -v mode="$mode" '
    function check() {
      if (component && (!language || (launcher ? !override || imported : !imported))) invalid = 1
    }
    { sub(/[[:space:]]*--.*/, "") }
    /^(common|library|executable|test-suite|benchmark|foreign-library)([[:space:]]|$)/ {
      check(); common = ($0 == "common common_cfg"); component = ($1 != "common")
      launcher = (FILENAME == "core/nhcore.cabal" && $0 == "library launcher")
      language = override = imported = active = 0
    }
    /^[[:space:]]+import:/ { imported = ($0 ~ /^  import: *common_cfg *$/); if (!imported) invalid = 1 }
    /^[[:space:]]+default-language:/ { language = ($0 ~ /^  default-language: *GHC2021 *$/); if (!language) invalid = 1 }
    /^[[:space:]]+default-extensions:/ {
      if ($0 !~ /^  default-extensions:/ || (!common && !launcher)) invalid = 1
      if (launcher) override = 1; else seen_common++
      active = (mode == "launcher" ? launcher : common)
      sub(/.*default-extensions:/, ""); if (active) print; next
    }
    active && /^[[:space:]]+[[:alnum:],[:space:]]+$/ { print; next }
    /(^|[[:space:]])-X[A-Z]/ { invalid = 1 }
    { active = 0 }
    END { check(); if (invalid || seen_common != 1) exit 1 }
  ' "$cabal_file") || { printf 'Unsupported Cabal language profile in %s\n' "$cabal_file" >&2; exit 1; }
  git ls-files -z -- "$@" > "$scratch/sources"
  [ -s "$scratch/sources" ] || return 0
  strict=false
  set -- -XGHC2021
  for extension in $(printf '%s\n' "$extensions" | tr ',' ' '); do
    case $extension in Strict) strict=true ;; NoStrict) strict=false ;; esac
    set -- "$@" "-X$extension"
  done
  mkdir "$scratch/modules"
  # shellcheck disable=SC2016
  scratch=$scratch strict=$strict xargs -0 sh -eu -c '
    for source do
      target="$scratch/modules/$source"
      mkdir -p "$(dirname "$target")"
      override=$(awk -v RS="}" "/[{]-#[[:space:]]*LANGUAGE/ {
        sub(/.*LANGUAGE/, \"\"); gsub(/[^[:alnum:]]/, \" \");
        for (i = 1; i <= NF; i++) if (\$i ~ /^(No)?Strict$/) print \$i
      }" "$source" | sort -u)
      case $override in NoStrict) inherited=false ;; ""|Strict) inherited=$strict ;; *) exit 1 ;; esac
      case $inherited:$source in
        true:*.lhs) printf "Unsupported inherited Strict in %s\n" "$source" >&2; exit 1 ;;
        # HLint reads the module pragma for its lazy-pattern hint.
        true:*) printf "{-# LANGUAGE Strict #-}\n{-# LINE 1 \"%s\" #-}\n" "$source" > "$target" ;;
      esac
      cat "$source" >> "$target"
    done
  ' sh < "$scratch/sources"
  status=0
  hlint --json --show -j2 "$@" "$scratch/modules" >> "$scratch/findings" || status=$?
  [ "$status" -le 1 ] || exit "$status"
  rm -r "$scratch/modules"
}
lint_package core/nhcore.cabal common 'core/**/*.hs' 'core/**/*.lhs' ':!core/launcher/**'
lint_package core/nhcore.cabal launcher 'core/launcher/**/*.hs' 'core/launcher/**/*.lhs'
lint_package integrations/nhintegrations.cabal common 'integrations/**/*.hs' 'integrations/**/*.lhs'
lint_package testbed/nhtestbed.cabal common 'testbed/**/*.hs' 'testbed/**/*.lhs'
lint_package neoctl/neoctl.cabal common 'neoctl/**/*.hs' 'neoctl/**/*.lhs'
lint_package neo/assets/templates/project.cabal.j2 common 'neo/starter/**/*.hs' 'neo/starter/**/*.lhs' 'website/public/examples/**/*.hs' 'website/public/examples/**/*.lhs'
jq -rs --arg scratch "$scratch/modules/" '
  .[][] | select(if .hint == "NeoHaskell candidate: Text conversion" then
    (.to // "" | test("^[ (]*\\[([A-Z][[:alnum:]_]*\\.)*fmt\\|"))
  else .severity != "Ignore" or any(.note[]; startswith("NeoHaskell ownership.")) or
    (.hint | test("^NeoHaskell: use Task\\.mapError$| for yielded unit$")) end)
  | "\(.file | ltrimstr($scratch)):\(.startLine):\(.startColumn): \(.hint)\n\(.from)"
' "$scratch/findings" > "$scratch/violations"
cat "$scratch/violations"
test ! -s "$scratch/violations"
