#!/bin/sh
set -eu

helpers=$(CDPATH='' cd "$(dirname "$0")" && pwd)
cd "$helpers/../.."
set -- .github/workflows/ci.yml .github/workflows/release.yml .github/workflows/ops.yml
for workflow in .github/workflows/*.yml; do
  if [ "$workflow" = "$2" ]; then
    # actionlint 1.7.12 predates GitHub's queue key. Check that key exactly here.
    test "$(grep -E '^[[:space:]]+queue:' "$workflow")" = '  queue: max
      queue: max'
    actionlint -shellcheck= -ignore '^unexpected key "queue" for "concurrency" section[.]' "$workflow"
  else
    actionlint -shellcheck= "$workflow"
  fi
done
python3 -B "$helpers/test_release_trigger.py"
python3 -B "$helpers/test_reserve_release.py"
python3 -B "$helpers/test_plan_cachix_pin_migration.py"
if grep -nE 'dist-newstyle|actions/cache|nightly-bench|bench\.py' "$@" ||
   grep -nE '\.agents/' "$2" "$3" ||
   git grep -nE 'cachix[[:space:]]+push' -- 'infra/cicd/*.sh' 'infra/cicd/*.py' ':!infra/cicd/tests.sh'; then
  echo 'CI must use Nix outputs and the native, protected Cachix publisher.' >&2
  exit 1
fi
test "$(grep -l 'cachix push neohaskell' .github/workflows/*.yml)" = .github/workflows/cache-recovery.yml
test "$(grep -c 'cachix push neohaskell' .github/workflows/cache-recovery.yml)" = 1
python3 -B "$helpers/test_nix_outputs.py"
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
cd "$scratch"
git init -q
git config user.name Fixture
git config user.email fixture@example.invalid
git -c commit.gpgSign=false commit -q --allow-empty -m base
git tag neo-v0.900.3
mkdir core .changes
printf 'module Example where\n' > core/Example.hs
commit() { git add . && git -c commit.gpgSign=false commit -qm "$1"; }
commit feature
if "$helpers/release-notes.sh" check neo-v0.900.3; then exit 1; fi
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
"$helpers/release-notes.sh" check neo-v0.900.3
if RELEASE_PR_TITLE='feat!: change the loader' "$helpers/release-notes.sh" check neo-v0.900.3; then exit 1; fi
cat > expected <<'MARKDOWN'
## 0.900.4

### Added

- **Framework**: Applications can read the stored revision.
MARKDOWN
"$helpers/release-notes.sh" render neo-v0.900.3 > actual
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
RELEASE_PR_BODY='BREAKING CHANGE: loaders require a revision' "$helpers/release-notes.sh" check neo-v0.900.3
"$helpers/release-notes.sh" render neo-v0.900.3 > actual
grep -qx '## 0.901.0' actual
grep -qx '### Migration from 0.900.3' actual
printf '%s\n' 'Release fragment, semver and changelog fixtures passed.'

mkdir verified-source
git rev-parse HEAD > verified-source/commit
git rev-parse 'HEAD^{tree}' > verified-source/tree
git cat-file commit HEAD > verified-source/commit-object
export GITHUB_SHA="$(git rev-parse HEAD)" GITHUB_OUTPUT="$scratch/output"
export GITHUB_EVENT_NAME=workflow_dispatch QUEUE_COMMIT="$GITHUB_SHA"
awk '/^        id: verified$/ {selected=1}
  selected && /^        run: [|]$/ {script=1; next}
  script && /^      - / {exit}
  script {sub(/^          /, ""); print}' "$helpers/../../$2" > verify.sh
bash -eo pipefail verify.sh
grep -qx "source=$GITHUB_SHA" "$GITHUB_OUTPUT"
if QUEUE_COMMIT=$(git rev-parse HEAD~1) bash -eo pipefail verify.sh; then exit 1; fi
if GITHUB_EVENT_NAME=push bash -eo pipefail verify.sh; then exit 1; fi
other=$(git commit-tree "$(git rev-parse 'HEAD^{tree}')" -m 'same tree')
echo "$other" > verified-source/commit
git cat-file commit "$other" > verified-source/commit-object
QUEUE_COMMIT="$other" bash -eo pipefail verify.sh
grep -qx "source=$other" "$GITHUB_OUTPUT"
git rev-parse 'HEAD~1^{tree}' > verified-source/tree
if QUEUE_COMMIT="$other" bash -eo pipefail verify.sh; then exit 1; fi
git rev-parse 'HEAD^{tree}' > verified-source/tree
echo forged >> verified-source/commit-object
if QUEUE_COMMIT="$other" bash -eo pipefail verify.sh; then exit 1; fi
echo 'Verified queue commit, same-tree squash and invalid provenance cases passed.'
