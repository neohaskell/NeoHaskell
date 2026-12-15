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

Use the [release workflow](../../.github/workflows/release.yml) on main. Inspect the rehearsal artifacts before publishing. The native installer reads the candidate manifest, closures and build receipts. Its published registry digest must stay compatible with installed versions. The installer package owns those files and its fixture generator under `installer/release/`.

Run `sh infra/cicd/pin-rotate.sh --dry-run VERSION` to preview retention. Review the oldest retained complete stable release and every proposed deletion. Run apply only after the operator approves the plan. A failed release retires no pins.
