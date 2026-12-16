#!/bin/sh
set -eu

helpers=$(CDPATH='' cd "$(dirname "$0")" && pwd)
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
cd "$scratch"
git init -q
git config user.name Fixture
git config user.email fixture@example.invalid
git -c commit.gpgSign=false commit -q --allow-empty -m base
git tag neo-v0.20.3
mkdir core .changes
printf 'module Example where\n' > core/Example.hs
commit() { git add . && git -c commit.gpgSign=false commit -qm "$1"; }
commit feature
if "$helpers/release-notes.sh" check neo-v0.20.3; then exit 1; fi
cat > .changes/feature.md <<'NOTE'
---
group: platform
component: Framework
impact: compatible
category: Added
---

## Summary

Applications can read the stored revision.
NOTE
commit compatible
"$helpers/release-notes.sh" check neo-v0.20.3
if RELEASE_PR_TITLE='feat!: change the loader' "$helpers/release-notes.sh" check neo-v0.20.3; then exit 1; fi
cat > expected <<'MARKDOWN'
## 0.20.4

### Added

- **Framework**: Applications can read the stored revision.
MARKDOWN
"$helpers/release-notes.sh" render neo-v0.20.3 > actual
diff -u expected actual
sed 's/impact: compatible/impact: breaking/;s/category: Added/category: Breaking changes/' .changes/feature.md > .changes/breaking.md
cat >> .changes/breaking.md <<'NOTE'

## Migration

Pass a revision when loading the project.

### Verify

Build the project and run its integration tests.

## Agent prompt

```text
Update each loader to pass its revision and run the integration tests.
```
NOTE
commit breaking
RELEASE_PR_BODY='BREAKING CHANGE: loaders require a revision' "$helpers/release-notes.sh" check neo-v0.20.3
"$helpers/release-notes.sh" render neo-v0.20.3 > actual
grep -qx '## 0.21.0' actual
grep -qx '### Migration from 0.20.3' actual
jq -n '[range(10) as $i | ["aarch64-darwin","x86_64-linux","aarch64-linux"][] as $sys |
  select($i != 0 or $sys != "x86_64-linux") | "0.20.\($i)" as $v |
  {name:("neo-"+$v+"-"+$sys),lastRevision:{orphaned:false,storePath:("/nix/store/"+("0"*32)+"-neo-pair-"+$v)}}]' > pins.json
jq -n '[range(10) | {tag_name:("neo-v0.20."+tostring),draft:false,prerelease:false,body:("a"*150000),assets:[{name:"candidate.json",state:"uploaded"}]}]' > releases.json
"$helpers/pin-rotate.sh" --dry-run 0.20.9 pins.json releases.json > plan
jq -e '.keep == ["0.20.8","0.20.9"] and (.retire|length == 23) and all(.retire[]; test("^neo-0\\.20\\.[0-7]-"))' plan >/dev/null
"$helpers/pin-rotate.sh" --dry-run failed pins.json releases.json | jq -e '.retire == []' >/dev/null
printf '%s\n' 'Release fragment, semver, changelog and 29-pin retention fixtures passed.'
