# Build and release NeoHaskell

Pull requests run the checks selected in [CI](../../.github/workflows/ci.yml). The merge queue verifies the combined tree before it reaches main. The release workflow checks that tree identity before using its build inputs. [Operations](../../.github/workflows/ops.yml) deploys website changes and tests the public installer on a weekly schedule.

| Task | Command from the repository root |
| --- | --- |
| Check release fragments against the base | `sh infra/cicd/release-notes.sh check origin/main` |
| Preview the next version and notes | `sh infra/cicd/release-notes.sh render` |
| Check the dialect | `nix develop --command sh infra/cicd/lint-dialect.sh` |
| Test a packaged CLI against this revision | `sh infra/cicd/smoke-consumer.sh /absolute/path/to/neo "$PWD" "$(git rev-parse HEAD)"` |
| Run helper regression fixtures | `sh infra/cicd/tests.sh` |

## Release verification

For a read-only rehearsal, apply the `run-full-ci` label to a pull request in this repository targeting main. Wait for its CI gate to pass. Push that exact head to a branch under `release-rehearsal/`. The rehearsal checks the PR and CI source artifact, exercises the native platform matrix and uploads checksums.

Dispatch the [release workflow](../../.github/workflows/release.yml) on main with the successful merge queue run ID. Inspect the rehearsal artifacts before publishing. The native installer reads the candidate manifest, closures and build receipts. Its published registry digest must stay compatible with installed versions. The installer package owns those files and its fixture generator under `installer/release/`.

If publication succeeds and pinning fails, run `gh run rerun RELEASE_RUN_ID --failed` with the original release run ID. This reuses the verified artifacts and completes the missing pins. A fresh dispatch sees the published tag and waits for new release notes.

Before enabling the merge queue, configure the `ci-cache` environment for `gh-readonly-queue/main/*` branches and give it the `CI_CACHE_AUTH_TOKEN` environment secret with write access to the NeoHaskell cache. The queue checks signed substitution before its CI gate passes.

Run `sh infra/cicd/pin-rotate.sh --dry-run VERSION` to preview retention. Review the oldest retained complete stable release and every proposed deletion. Run apply only after the operator approves the plan. A failed release retires no pins.
