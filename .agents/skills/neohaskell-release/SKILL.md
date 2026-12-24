---
name: neohaskell-release
description: Prepare NeoHaskell release notes and breaking-change migrations, validate release fragments and generated release bookkeeping, and investigate or recover a failed release. Use before final PR review and when explicitly preparing or repairing a release.
---

# NeoHaskell release workflow

Use this skill for release notes, breaking-change migrations, local release
validation, or an explicitly requested release recovery. CI performs
deterministic planning and publication. Read [Writing for Jess](references/jess-writing.md)
before drafting notes.

Generated application behavior and the embedded IDE bundle are owned by
[NeoHaskell consumer verification](../neohaskell-consumer-verification/SKILL.md).
Use that skill for `neo new` outcome checks or committed IDE bundle fidelity.
Framework export, TH marker and generated-API changes carry their starter and
testbed migrations in the same PR under that skill's verification contract.

## Before opening a pull request

1. Read the diff against the target branch. Check exported changes against the [application boundary](references/app-boundary.md).
2. Add a uniquely named Markdown file under `.changes/` using the [fragment template](assets/change.md). Choose `none` for repository-only changes, `compatible` for compatible product changes, and `breaking` for a change that requires application edits. Describe the affected component and what an application developer sees. Include the migration, verification, and agent prompt for a breaking change.
3. Run `sh infra/cicd/release-notes.sh check origin/main` from the repository root.

## Cut a release

Use the [release workflow](../../../.github/workflows/release.yml) and [CI/CD commands](../../../infra/cicd/README.md). Run `sh infra/cicd/release-notes.sh render` to preview the version and release notes. The workflow binds the main tree to its verified merge group before packaging. Rehearse install, update, and rollback with the candidate artifacts and isolated fixtures from current source. Retiring existing Cachix pins requires operator approval.
